(* Lower a GLSL compute shader (G_lang) to W_lang, so that the WGSL pipeline
   (W_to_imp and the checker) analyses it.

   Values of a composite type (vector, struct, matrix, small array) are split
   into scalar leaves, named by path: a local [pos] of type ivec3 is the three
   locals [pos.x], [pos.y], [pos.z], and a parameter or uniform member is split
   the same way. A function that returns a composite becomes one function per
   leaf, so the index arithmetic of helpers stays exact after inlining.

   - Each member of a buffer block is memory, named "<instance>.<member>" (the
     member alone for an anonymous block); a non-array member is a one-cell
     array. Each leaf of a uniform block member is a kernel parameter.
   - An image or texture is an array in global memory indexed by its
     coordinate: texelFetch and imageLoad read it, imageStore writes it,
     sampling reads it at an unknown index.
   - Built-in thread ids become the variables WGSL's built-ins become. Each
     subgroup built-in is a per-thread variable with no known value, and
     [subgroup_axiom] states what Vulkan guarantees about them.
   - coopMatLoad and coopMatStore touch a whole tile: see [coopmat_access].
     A cooperative matrix value is an unknown scalar.
   - barrier() is a workgroup barrier and subgroupBarrier() a subgroup
     barrier. Memory barriers order nothing. A subgroup collective becomes
     W_lang collective statements, whose results W_to_imp gives unknown
     values (see [subgroup]).
   - A user call or an atomic inside an expression is hoisted into a statement
     before it. A switch becomes a chain of ifs.
   - An operation that is neither modeled nor known to be free of memory
     effects is rejected (Unsupported), so that no access is dropped. *)
open Stage0
open Protocols
module G = G_lang
module W = W_lang

exception Unsupported of string * Location.t

let unsupported (loc : Location.t) (msg : string) = raise (Unsupported (msg, loc))

module Types = struct
  let scalar (basic : string) : W.Scalar.t option =
    let s kind width : W.Scalar.t option = Some { kind; width } in
    match basic with
    | "int" -> s Sint 4
    | "uint" -> s Uint 4
    | "float" -> s Float 4
    | "double" -> s Float 8
    | "bool" -> s Bool 4
    | "float16_t" -> s Float 2
    | "int8_t" -> s Sint 1
    | "uint8_t" -> s Uint 1
    | "int16_t" -> s Sint 2
    | "uint16_t" -> s Uint 2
    | "int64_t" -> s Sint 8
    | "uint64_t" -> s Uint 8
    | _ -> None

  let vector_size (loc : Location.t) (n : int) : W.VectorSize.t =
    match W.VectorSize.from_int n with
    | Some v -> v
    | None -> unsupported loc ("vector size " ^ string_of_int n)

  let rec tr ?(loc = Location.empty) (t : G.Type.t) : W.Type.t =
    let base : W.Type.t =
      match (scalar t.basic, t.matrix) with
      | Some s, Some (columns, rows) ->
          W.Type.make
            (Matrix
               { columns = vector_size loc columns; rows = vector_size loc rows; scalar = s })
      | Some s, None when t.vector > 1 -> W.Type.vec t.vector s
      | Some s, None -> W.Type.scalar s
      | None, _ ->
          W.Type.make
            (Struct
               {
                 members =
                   List.map
                     (fun (f : G.Type.field) : W.Type.struct_member ->
                       { name = f.name; ty = tr ~loc f.ty; binding = None; offset = 0 })
                     t.fields;
                 span = 0;
               })
    in
    List.fold_right
      (fun n ty ->
        W.Type.array ~size:(if n = 0 then W.ArraySize.Dynamic else Constant n) ty)
      t.array base

  let one (t : W.Type.t) : W.Type.t = W.Type.array ~size:(Constant 1) t
end

(* ---- Leaves ---- *)

(* A scalar leaf of a type: the suffix that names it, its index path (struct
   field, matrix column, vector component, array element), and its type. *)
type leaf = { suffix : string; path : int list; lty : G.Type.t }

exception Too_big

let max_leaves = 64
let component_names = [| "x"; "y"; "z"; "w" |]

let scalar_type (t : G.Type.t) : G.Type.t =
  { t with vector = 1; matrix = None; array = []; fields = []; sampler = None }

let rec leaves (t : G.Type.t) : leaf list =
  let l =
    match t.array with
    | n :: _ when n > 0 && n <= max_leaves ->
        let el = leaves (G.Type.element t) in
        List.concat
          (List.init n (fun i ->
               List.map
                 (fun x -> { x with suffix = Printf.sprintf "[%d]%s" i x.suffix; path = i :: x.path })
                 el))
    | _ :: _ -> raise Too_big
    | [] -> (
        match t.matrix with
        | Some (c, r) ->
            List.concat
              (List.init c (fun i ->
                   List.init r (fun j ->
                       {
                         suffix = Printf.sprintf ".c%d.%s" i component_names.(j);
                         path = [ i; j ];
                         lty = scalar_type t;
                       })))
        | None when t.fields <> [] ->
            List.concat
              (List.mapi
                 (fun k (f : G.Type.field) ->
                   List.map
                     (fun x -> { x with suffix = "." ^ f.name ^ x.suffix; path = k :: x.path })
                     (leaves f.ty))
                 t.fields)
        | None when t.vector > 1 ->
            List.init t.vector (fun k ->
                { suffix = "." ^ component_names.(k); path = [ k ]; lty = scalar_type t })
        | None -> [ { suffix = ""; path = []; lty = scalar_type t } ])
  in
  if List.length l > max_leaves then raise Too_big else l

let leaf_count (t : G.Type.t) : int = List.length (leaves t)

let rec sub (l : 'a list) (offset : int) (count : int) : 'a list =
  match l with
  | [] -> []
  | x :: rest ->
      if offset > 0 then sub rest (offset - 1) count
      else if count > 0 then x :: sub rest 0 (count - 1)
      else []

(* The leaves of field, column, component, or element [k] of [t]. *)
let child_range (loc : Location.t) (t : G.Type.t) (k : int) : int * int * G.Type.t =
  match (t.array, t.matrix, t.fields) with
  | _ :: _, _, _ ->
      let e = G.Type.element t in
      let n = leaf_count e in
      (k * n, n, e)
  | [], Some (_, r), _ -> (k * r, r, { (scalar_type t) with vector = r })
  | [], None, _ :: _ ->
      let before = List.filteri (fun i _ -> i < k) t.fields in
      let f = List.nth t.fields k in
      (List.fold_left (fun acc (g : G.Type.field) -> acc + leaf_count g.ty) 0 before, leaf_count f.ty, f.ty)
  | [], None, [] when t.vector > 1 -> (k, 1, scalar_type t)
  | [], None, [] when k = 0 -> (0, 1, t)  (* a scalar's own .x *)
  | _ -> unsupported loc "component of a scalar"

(* The type of field, column, component, or element [k] of [t], which a
   memory location needs even when [t] has too many leaves to split. *)
let child_type (loc : Location.t) (t : G.Type.t) (k : int) : G.Type.t =
  match (t.array, t.matrix, t.fields) with
  | _ :: _, _, _ -> G.Type.element t
  | [], Some (_, r), _ -> { (scalar_type t) with vector = r }
  | [], None, _ :: _ -> (List.nth t.fields k).ty
  | [], None, [] when t.vector > 1 -> scalar_type t
  | [], None, [] when k = 0 -> t
  | _ -> unsupported loc "component of a scalar"

(* ---- Context ---- *)

type global =
  | Buffer_block of { prefix : string; fields : G.Type.field list }
  | Uniform_block of { prefix : string; fields : G.Type.field list }
  | Memory of { name : string; scalar : bool }  (** shared variable *)
  | Parameter of string  (** scalar specialization constant *)
  | Image of { name : string; rank : int; base_ty : W.Type.t }

(* A local, parameter, or uniform split into scalar leaves, or one too large
   to split, whose value is unknown. *)
type split = Leaves of W.Expression.t list | Big

type fn_info = {
  kernel : string;
  result : G.Type.t;
  split_result : bool;
  param_storage : string list;  (** "in", "out", "inout", ... per parameter *)
  param_types : G.Type.t list;
}

type func = {
  mutable locals : W.LocalDeclaration.t list;
  local_vars : (int, split) Hashtbl.t;
  used_names : (string, unit) Hashtbl.t;
  params : (int, split) Hashtbl.t;
  mutable pre : W.Statement.t list;  (** hoisted statements, reversed *)
  return_leaf : int option;  (** the leaf this copy of a split function returns *)
  mutable depth : int;  (** nesting in branches and loops *)
  mutable pending : W.LocalDeclaration.t list;
      (** leaves not declared yet: the first assignment, when it is not
          nested, declares one where it stands (Let), which keeps its value
          exact when Faial inlines the function *)
}

type ctx = {
  globals : (int, global) Hashtbl.t;
  functions : (string, fn_info) Hashtbl.t;  (** by mangled name *)
  counter : int ref;
  subgroup : bool ref;  (** a subgroup built-in is used *)
  helper_globals : int list;
      (** private globals that a function other than main uses: each
          function has its own copy, so a call makes the caller's unknown *)
}

let new_func ?(return_leaf = None) () : func =
  { locals = []; local_vars = Hashtbl.create 16; used_names = Hashtbl.create 16;
    params = Hashtbl.create 8; pre = []; return_leaf; depth = 0; pending = [] }

let is_pending (f : func) (v : Variable.t) : bool =
  List.exists (fun (d : W.LocalDeclaration.t) -> Variable.equal d.var v) f.pending

(* Declare pending leaves at the start of the function. *)
let settle (f : func) (es : W.Expression.t list) : unit =
  List.iter
    (function
      | W.Expression.Ident { var; _ } when is_pending f var ->
          let d, rest = List.partition (fun (d : W.LocalDeclaration.t) -> Variable.equal d.var var) f.pending in
          f.pending <- rest;
          f.locals <- f.locals @ d
      | _ -> ())
    es

let nested (f : func) (g : unit -> 'a) : 'a =
  f.depth <- f.depth + 1;
  let r = g () in
  f.depth <- f.depth - 1;
  r

let member_name (prefix : string) (field : string) : string =
  if prefix = "" then field else prefix ^ "." ^ field

let block_prefix (name : string) : string =
  if String.starts_with ~prefix:"anon@" name then "" else name

let ident ?(kind = W.IdentKind.GlobalVariable) (name : string) (ty : W.Type.t) : W.Expression.t =
  Ident { var = Variable.from_name name; ty; kind }

let var_ident ?(kind = W.IdentKind.GlobalVariable) (var : Variable.t) (ty : W.Type.t) :
    W.Expression.t =
  Ident { var; ty; kind }

let fresh (ctx : ctx) (base : string) : Variable.t =
  incr ctx.counter;
  Variable.from_name (Printf.sprintf "@%s%d" base !(ctx.counter))

let emit (f : func) (s : W.Statement.t) : unit = f.pre <- s :: f.pre

let flush (f : func) : W.Statement.t list =
  let l = List.rev f.pre in
  f.pre <- [];
  l

let declare_local (f : func) (var : Variable.t) (ty : W.Type.t) : unit =
  f.locals <- f.locals @ [ { W.LocalDeclaration.var; init = None; ty } ]

(* The statements that [g] emits, nested in a branch or loop. *)
let capture (f : func) (g : unit -> unit) : W.Statement.t list =
  let saved = f.pre in
  f.pre <- [];
  nested f g;
  let l = flush f in
  f.pre <- saved;
  l

(* for (i = 0; i < n; i++) body(i), with a fresh counter i. *)
let for_range (ctx : ctx) (f : func) (base : string) (n : int) (body : W.Expression.t -> unit) : unit =
  let v = fresh ctx base in
  declare_local f v W.Type.u32;
  let i = var_ident ~kind:W.IdentKind.LocalVariable v W.Type.u32 in
  emit f (Store { pointer = i; value = Literal (U32 0) });
  let stmts = capture f (fun () -> body i) in
  emit f
    (Loop
       {
         body =
           If { condition = Binary { op = Less; left = i; right = Literal (U32 n) }; accept = []; reject = [ Break ] }
           :: stmts;
         continuing = [ Store { pointer = i; value = Binary { op = Add; left = i; right = Literal (U32 1) } } ];
         break_if = None;
       })

let unique_name (f : func) (name : string) : string =
  let rec pick k =
    let n = if k = 0 then name else name ^ "__" ^ string_of_int k in
    if Hashtbl.mem f.used_names n then pick (k + 1) else n
  in
  let n = pick 0 in
  Hashtbl.add f.used_names n ();
  n

(* The leaves of a source local, declared on first use. *)
let local (f : func) ~(id : int) ~(name : string) ~(loc : Location.t) (ty : G.Type.t) : split =
  match Hashtbl.find_opt f.local_vars id with
  | Some s -> s
  | None ->
      let s =
        match leaves ty with
        | exception Too_big -> Big
        | ls ->
            let base = unique_name f name in
            Leaves
              (List.map
                 (fun l ->
                   let t = Types.tr ~loc l.lty in
                   let v = Variable.make ~name:(base ^ l.suffix) ~location:loc () |> Variable.set_label (name ^ l.suffix) in
                   f.pending <- f.pending @ [ { W.LocalDeclaration.var = v; init = None; ty = t } ];
                   var_ident ~kind:W.IdentKind.LocalVariable v t)
                 ls)
      in
      Hashtbl.add f.local_vars id s;
      s

let unknown ?(ty = W.Type.i32) (args : W.Expression.t list) : W.Expression.t =
  (* Any math function except Min and Max is an unknown value to W_to_imp;
     the reads in [args] are kept, and the zero value gives the type. *)
  Math { fun_ = Abs; args = ZeroValue ty :: args }

let u32 = W.Type.u32

let builtin_component (ctx : ctx) (loc : Location.t) (b : string) (k : int) :
    W.Expression.t =
  let nth l = var_ident (List.nth l k) u32 in
  let add a b : W.Expression.t = Binary { op = Add; left = a; right = b } in
  let mul a b : W.Expression.t = Binary { op = Multiply; left = a; right = b } in
  match b with
  | "LocalInvocationID" -> nth Variable.tid_list
  | "WorkGroupID" -> nth Variable.bid_list
  | "NumWorkGroups" -> nth Variable.gdim_list
  | "WorkGroupSize" -> nth Variable.bdim_list
  | "GlobalInvocationID" ->
      add (nth Variable.tid_list) (mul (nth Variable.bid_list) (nth Variable.bdim_list))
  | "SubgroupSize" | "SubgroupInvocationID" | "SubgroupID" | "NumSubgroups" ->
      (* Per thread, unknown, and the same in every use. *)
      ctx.subgroup := true;
      ident ("gl_" ^ b) u32
  | _ -> unsupported loc ("built-in " ^ b)

(* What Vulkan guarantees about the subgroup built-ins. Which threads share a
   subgroup is up to the implementation, so this is all the checker assumes:
   a lane is below the subgroup size, a subgroup id is below the number of
   subgroups, the threads of a workgroup agree on that number, and two threads
   of one workgroup with the same subgroup id see the same subgroup size and
   have different lanes. The checker's two threads are always distinct. *)
let subgroup_axiom : Exp.bexp =
  let open Exp in
  let v b = Var (Variable.from_name ("gl_" ^ b)) in
  let lane = v "SubgroupInvocationID" and size = v "SubgroupSize" in
  let id = v "SubgroupID" and count = v "NumSubgroups" in
  let same_block = b_and_ex (List.map (fun x -> is_thread_unif (Var x)) Variable.bid_list) in
  b_and_ex
    [
      n_ge lane (Num 0);
      n_lt lane size;
      n_ge id (Num 0);
      n_lt id count;
      b_impl same_block (is_thread_unif count);
      b_impl (b_and same_block (is_thread_unif id)) (is_thread_unif size);
      b_impl (b_and same_block (is_thread_unif id)) (b_not (is_thread_unif lane));
    ]

let builtin_scalar (ctx : ctx) (loc : Location.t) (b : string) : W.Expression.t =
  match b with
  | "LocalInvocationIndex" ->
      let t k = var_ident (List.nth Variable.tid_list k) u32 in
      let d k = var_ident (List.nth Variable.bdim_list k) u32 in
      let add a b : W.Expression.t = Binary { op = Add; left = a; right = b } in
      let mul a b : W.Expression.t = Binary { op = Multiply; left = a; right = b } in
      add (t 0) (mul (add (t 1) (mul (t 2) (d 1))) (d 0))
  | _ -> builtin_component ctx loc b 0

let literal (ty : G.Type.t) (v : G.value) : W.Expression.t =
  match (v, ty.basic) with
  | Bool b, _ -> Literal (Bool b)
  (* A float literal is never a write payload, as in the CUDA front end. *)
  | Int i, "double" -> Literal (F64 (float_of_int i))
  | Int i, ("float" | "float16_t") -> Literal (F32 (float_of_int i))
  | Int i, ("uint" | "uint8_t" | "uint16_t") -> Literal (U32 i)
  | Int i, "uint64_t" -> Literal (U64 i)
  | Int i, "int64_t" -> Literal (I64 i)
  | Int i, _ -> Literal (I32 i)
  | Float x, "double" -> Literal (F64 x)
  | Float x, _ -> Literal (F32 x)
  | Null, _ -> unknown []

let binary_op : string -> W.BinaryOperator.t option = function
  | "EOpAdd" -> Some Add
  | "EOpSub" -> Some Subtract
  | "EOpMul" | "EOpVectorTimesScalar" | "EOpMatrixTimesScalar" -> Some Multiply
  | "EOpDiv" -> Some Divide
  | "EOpMod" -> Some Modulo
  | "EOpEqual" | "EOpVectorEqual" -> Some Equal
  | "EOpNotEqual" | "EOpVectorNotEqual" | "EOpLogicalXor" -> Some NotEqual
  | "EOpLessThan" -> Some Less
  | "EOpGreaterThan" -> Some Greater
  | "EOpLessThanEqual" -> Some LessEqual
  | "EOpGreaterThanEqual" -> Some GreaterEqual
  | "EOpLogicalAnd" -> Some LogicalAnd
  | "EOpLogicalOr" -> Some LogicalOr
  | "EOpAnd" -> Some And
  | "EOpInclusiveOr" -> Some InclusiveOr
  | "EOpExclusiveOr" -> Some ExclusiveOr
  | "EOpLeftShift" -> Some ShiftLeft
  | "EOpRightShift" -> Some ShiftRight
  | _ -> None

let compound_op : string -> W.BinaryOperator.t option = function
  | "EOpAddAssign" -> Some Add
  | "EOpSubAssign" -> Some Subtract
  | "EOpMulAssign" | "EOpVectorTimesScalarAssign" | "EOpMatrixTimesScalarAssign" -> Some Multiply
  | "EOpDivAssign" -> Some Divide
  | "EOpModAssign" -> Some Modulo
  | "EOpAndAssign" -> Some And
  | "EOpInclusiveOrAssign" -> Some InclusiveOr
  | "EOpExclusiveOrAssign" -> Some ExclusiveOr
  | "EOpLeftShiftAssign" -> Some ShiftLeft
  | "EOpRightShiftAssign" -> Some ShiftRight
  | _ -> None

(* Component-wise math functions. *)
let math_function : string -> W.MathFunction.t option = function
  | "EOpMin" -> Some Min
  | "EOpMax" -> Some Max
  | "EOpClamp" -> Some Clamp
  | "EOpAbs" -> Some Abs
  | "EOpSign" -> Some Sign
  | "EOpFloor" -> Some Floor
  | "EOpCeil" -> Some Ceil
  | "EOpRound" | "EOpRoundEven" -> Some Round
  | "EOpTrunc" -> Some Trunc
  | "EOpFract" -> Some Fract
  | "EOpSqrt" -> Some Sqrt
  | "EOpInverseSqrt" -> Some InverseSqrt
  | "EOpExp" -> Some Exp
  | "EOpExp2" -> Some Exp2
  | "EOpLog" -> Some Log
  | "EOpLog2" -> Some Log2
  | "EOpPow" -> Some Pow
  | "EOpSin" -> Some Sin
  | "EOpCos" -> Some Cos
  | "EOpTan" -> Some Tan
  | "EOpTanh" -> Some Tanh
  | "EOpFma" -> Some Fma
  | "EOpMix" -> Some Mix
  | "EOpStep" -> Some Step
  | "EOpSmoothStep" -> Some SmoothStep
  | "EOpBitCount" -> Some CountOneBits
  | "EOpFindLSB" -> Some FindLsb
  | "EOpFindMSB" -> Some FindMsb
  | "EOpBitfieldExtract" -> Some ExtractBits
  | "EOpBitfieldInsert" -> Some InsertBits
  | "EOpBitFieldReverse" -> Some ReverseBits
  | _ -> None

(* Operations that only compute a value (no memory effect, no out
   parameter); their result is unknown unless modeled above. *)
let is_pure_op (op : string) : bool =
  math_function op <> None
  || List.exists
       (fun p -> String.starts_with ~prefix:p op)
       [ "EOpConstruct"; "EOpPack"; "EOpUnpack"; "EOpConv"; "EOpDotPacked" ]
  || List.mem op
       [
         "EOpDot"; "EOpCross"; "EOpLength"; "EOpDistance"; "EOpNormalize"; "EOpFaceForward";
         "EOpReflect"; "EOpRefract"; "EOpAsin"; "EOpAcos"; "EOpAtan"; "EOpSinh"; "EOpCosh";
         "EOpAsinh"; "EOpAcosh"; "EOpAtanh"; "EOpRadians"; "EOpDegrees"; "EOpFloatBitsToInt";
         "EOpFloatBitsToUint"; "EOpIntBitsToFloat"; "EOpUintBitsToFloat"; "EOpAny"; "EOpAll";
         "EOpIsNan"; "EOpIsInf"; "EOpIsFinite"; "EOpLessThan"; "EOpGreaterThan"; "EOpLessThanEqual";
         "EOpGreaterThanEqual"; "EOpVectorEqual"; "EOpVectorNotEqual"; "EOpTranspose";
         "EOpDeterminant"; "EOpMatrixInverse"; "EOpOuterProduct"; "EOpMod"; "EOpLdexp";
         "EOpCopyObject"; "EOpMatrixTimesVector"; "EOpVectorTimesMatrix"; "EOpMatrixTimesMatrix";
         "EOpCooperativeMatrixMulAdd"; "EOpCooperativeMatrixMulAddNV";
       ]

let atomic_function : string -> W.AtomicFunction.t option = function
  | "EOpAtomicAdd" | "EOpImageAtomicAdd" -> Some Add
  | "EOpAtomicSubtract" -> Some Subtract
  | "EOpAtomicMin" | "EOpImageAtomicMin" -> Some Min
  | "EOpAtomicMax" | "EOpImageAtomicMax" -> Some Max
  | "EOpAtomicAnd" | "EOpImageAtomicAnd" -> Some And
  | "EOpAtomicOr" | "EOpImageAtomicOr" -> Some InclusiveOr
  | "EOpAtomicXor" | "EOpImageAtomicXor" -> Some ExclusiveOr
  | "EOpAtomicExchange" | "EOpImageAtomicExchange" -> Some (Exchange { compare = None })
  | _ -> None

let is_subgroup_op (op : string) : bool = String.starts_with ~prefix:"EOpSubgroup" op

(* The subgroup operations that read only the calling invocation's
   arguments (a ballot value and its own lane): pure, with an unknown value. *)
let is_local_subgroup_op (op : string) : bool =
  List.mem op
    [
      "EOpSubgroupInverseBallot"; "EOpSubgroupBallotBitExtract"; "EOpSubgroupBallotBitCount";
      "EOpSubgroupBallotInclusiveBitCount"; "EOpSubgroupBallotExclusiveBitCount";
      "EOpSubgroupBallotFindLSB"; "EOpSubgroupBallotFindMSB";
    ]

(* subgroupAdd, subgroupInclusiveMin, subgroupAll, ...: the W_lang operation
   and whether it reduces or scans. *)
let subgroup_reduction (op : string) : (W.SubgroupOperation.t * W.CollectiveOperation.t) option =
  let after prefix =
    if String.starts_with ~prefix op then
      Some (String.sub op (String.length prefix) (String.length op - String.length prefix))
    else None
  in
  let base, kind =
    match (after "EOpSubgroupInclusive", after "EOpSubgroupExclusive", after "EOpSubgroup") with
    | Some b, _, _ -> (b, W.CollectiveOperation.InclusiveScan)
    | None, Some b, _ -> (b, ExclusiveScan)
    | None, None, Some b -> (b, Reduce)
    | None, None, None -> ("", Reduce)
  in
  let op : W.SubgroupOperation.t option =
    match (base, kind) with
    | "All", Reduce -> Some All
    | "Any", Reduce -> Some Any
    | "Add", _ -> Some Add
    | "Mul", _ -> Some Mul
    | "Min", _ -> Some Min
    | "Max", _ -> Some Max
    | "And", _ -> Some And
    | "Or", _ -> Some Or
    | "Xor", _ -> Some Xor
    | _ -> None
  in
  Option.map (fun op -> (op, kind)) op

(* subgroupBroadcast, subgroupShuffle, ...: the W_lang gather mode, given its
   lane, mask, or delta argument. *)
let subgroup_gather (op : string) : (W.Expression.t option -> W.GatherMode.t option) =
 fun lane ->
  match (op, lane) with
  | "EOpSubgroupBroadcastFirst", None -> Some BroadcastFirst
  | "EOpSubgroupBroadcast", Some e -> Some (Broadcast e)
  | "EOpSubgroupShuffle", Some e -> Some (Shuffle e)
  | "EOpSubgroupShuffleXor", Some e -> Some (ShuffleXor e)
  | "EOpSubgroupShuffleUp", Some e -> Some (ShuffleUp e)
  | "EOpSubgroupShuffleDown", Some e -> Some (ShuffleDown e)
  | _ -> None

(* The name a subgroup operation's result carries ("subgroupAdd"), which the
   subgroup route reports. *)
let subgroup_label (op : string) : string =
  let s = if String.starts_with ~prefix:"EOp" op then String.sub op 3 (String.length op - 3) else op in
  if s = "" then "subgroup" else String.uncapitalize_ascii s

(* ---- Places ---- *)

(* A location in memory. Every access to a memory global carries exactly
   [dims] indices, the global's array dimensions (or one for a one-cell
   array): a component of an element stands for the whole element, a missing
   index is unknown, and an index inside an element is dropped. *)
type mem = {
  base : string;
  base_ty : W.Type.t;
  dims : int;
  indices : W.Expression.t list;
  mty : G.Type.t;  (** the type at this location *)
  mloc : Location.t;
}

type place =
  | Local of W.Expression.t list  (** writable scalar leaves *)
  | Fixed of W.Expression.t list  (** read-only leaves: uniforms, built-ins *)
  | Mems of mem list
  | Dyn of (W.Expression.t * W.Expression.t list) list
      (** an element of a split local chosen at run time: (index matches, leaves) *)
  | Opaque  (** a local too large to split *)

let access ?(loc = Location.empty) (base : W.Expression.t) (index : W.Expression.t) : W.Expression.t =
  Access { base; index; location = loc }

let mem_pointer (m : mem) : W.Expression.t =
  let rec fit k l =
    if k = 0 then [] else match l with x :: rest -> x :: fit (k - 1) rest | [] -> unknown [] :: fit (k - 1) []
  in
  List.fold_left (fun e i -> access ~loc:m.mloc e i) (ident m.base m.base_ty) (fit m.dims m.indices)

let mem_global ~(base : string) ~(base_ty : W.Type.t) ~(dims : int) ~(indices : W.Expression.t list)
    ~(mty : G.Type.t) ~(loc : Location.t) : mem =
  { base; base_ty; dims; indices; mty; mloc = loc }

let rec value_of_place (ctx : ctx) (f : func) (loc : Location.t) (p : place) : split =
  match p with
  | Local l ->
      settle f l;
      Leaves l
  | Fixed l -> Leaves l
  | Mems [ m ] when G.Type.is_scalar m.mty -> Leaves [ Load (mem_pointer m) ]
  | Mems [ m ] -> (
      (* One read of the element; its components are unknown. *)
      let v = fresh ctx "read" in
      declare_local f v W.Type.f32;
      emit f (Store { pointer = var_ident ~kind:W.IdentKind.LocalVariable v W.Type.f32; value = Load (mem_pointer m) });
      match leaves m.mty with ls -> Leaves (List.map (fun _ -> unknown []) ls) | exception Too_big -> Big)
  | Mems ms ->
      Leaves (List.concat_map (fun m -> match value_of_place ctx f loc (Mems [ m ]) with Leaves l -> l | Big -> [ unknown [] ]) ms)
  | Dyn cases -> (
      List.iter (fun (_, l) -> settle f l) cases;
      match List.rev cases with
      | [] -> Big
      | (_, last) :: rest ->
          Leaves
            (List.mapi
               (fun j d ->
                 List.fold_left
                   (fun acc (cond, l) -> W.Expression.Select { condition = cond; accept = List.nth l j; reject = acc })
                   d rest)
               last))
  | Opaque -> Big

let leaves_of (loc : Location.t) (v : split) : W.Expression.t list =
  match v with Leaves l -> l | Big -> unsupported loc "value too large to split"

let rec pointer_place (ctx : ctx) (f : func) (e : G.node) : place =
  match e with
  | Symbol { id; name; ty; loc; values; spec_value } -> (
      match ty.qualifier.builtin with
      | Some b when G.Type.is_scalar ty -> Fixed [ builtin_scalar ctx loc b ]
      | Some b -> Fixed (List.init ty.vector (fun k -> builtin_component ctx loc b k))
      | None -> (
          match Hashtbl.find_opt ctx.globals id with
          | Some (Memory { name; scalar }) ->
              let t = Types.tr ~loc ty in
              if scalar then
                Mems [ mem_global ~base:name ~base_ty:(Types.one t) ~dims:1 ~indices:[ Literal (I32 0) ] ~mty:ty ~loc ]
              else Mems [ mem_global ~base:name ~base_ty:t ~dims:(List.length ty.array) ~indices:[] ~mty:ty ~loc ]
          | Some (Parameter n) -> Fixed [ ident n (Types.tr ~loc ty) ]
          | Some (Image _) -> unsupported loc ("image " ^ name ^ " outside an image operation")
          | Some (Buffer_block _) -> unsupported loc ("whole buffer block " ^ name)
          | Some (Uniform_block { prefix; fields }) ->
              Fixed (List.concat_map (fun (fld : G.Type.field) -> uniform_leaves (member_name prefix fld.name) fld.ty) fields)
          | None -> (
              match Hashtbl.find_opt f.params id with
              | Some (Leaves l) -> Local l
              | Some Big -> Opaque
              (* A specialization-constant expression names its value, which
                 every invocation shares; as a local it was per-invocation. *)
              | None when Option.is_some spec_value -> (
                  match value ctx f (Option.get spec_value) with Leaves l -> Fixed l | Big -> Opaque)
              | None when values <> [] -> Fixed (constant_leaves loc ty values)
              | None -> (
                  match local f ~id ~name ~loc ty with Leaves l -> Local l | Big -> Opaque))))
  | Binary { op = "EOpIndexDirectStruct"; left = Symbol { id; loc = sloc; _ }; right = Constant { values = [ Int k ]; _ }; loc; _ }
    when (match Hashtbl.find_opt ctx.globals id with Some (Buffer_block _ | Uniform_block _) -> true | _ -> false) -> (
      match Hashtbl.find ctx.globals id with
      | Buffer_block { prefix; fields } ->
          let fld = List.nth fields k in
          let name = member_name prefix fld.name in
          let t = Types.tr ~loc:sloc fld.ty in
          if G.Type.is_array fld.ty then
            Mems [ mem_global ~base:name ~base_ty:t ~dims:(List.length fld.ty.array) ~indices:[] ~mty:fld.ty ~loc ]
          else Mems [ mem_global ~base:name ~base_ty:(Types.one t) ~dims:1 ~indices:[ Literal (I32 0) ] ~mty:fld.ty ~loc ]
      | Uniform_block { prefix; fields } ->
          let fld = List.nth fields k in
          (match uniform_leaves (member_name prefix fld.name) fld.ty with
          | [] -> Opaque
          | l -> Fixed l)
      | _ -> assert false)
  | Binary { op = "EOpIndexDirectStruct" | "EOpIndexDirect"; left; right = Constant { values = [ Int k ]; _ }; loc; _ } ->
      select loc (pointer_place ctx f left) (Option.get (G.type_of left)) k
  | Binary { op = "EOpIndexIndirect"; left; right; loc; _ } -> (
      let base = pointer_place ctx f left in
      let bty = Option.get (G.type_of left) in
      match base with
      | Mems [ m ] when G.Type.is_array bty ->
          let i = scalar ctx f right in
          Mems [ { m with indices = m.indices @ [ i ]; mty = G.Type.element bty } ]
      | Mems [ m ] ->
          (* A run-time component of an element: the whole element. *)
          ignore (scalar ctx f right);
          Mems [ { m with mty = scalar_type bty } ]
      | Opaque ->
          ignore (scalar ctx f right);
          Opaque
      | Local _ | Fixed _ | Dyn _ -> (
          (* One case per element the index can pick; an element picked at
             run time already multiplies its cases. *)
          let i = scalar ctx f right in
          let n = match bty.array with n :: _ -> n | [] -> (match bty.matrix with Some (c, _) -> c | None -> bty.vector) in
          let cases_of (outer : W.Expression.t option) (l : W.Expression.t list) =
            List.init n (fun k ->
                let offset, count, _ = child_range loc bty k in
                let eq : W.Expression.t = Binary { op = Equal; left = i; right = Literal (I32 k) } in
                let cond : W.Expression.t =
                  match outer with None -> eq | Some c -> Binary { op = LogicalAnd; left = c; right = eq }
                in
                (cond, sub l offset count))
          in
          let cases =
            match base with
            | Local l | Fixed l -> cases_of None l
            | Dyn cs -> List.concat_map (fun (c, l) -> cases_of (Some c) l) cs
            | _ -> []
          in
          if List.length cases > 256 then
            match base with Fixed _ -> Fixed (match unknown_value loc (G.Type.element bty) [ i ] with Leaves l -> l | Big -> []) | _ -> Opaque
          else match base with Fixed _ -> Fixed (leaves_of loc (value_of_place ctx f loc (Dyn cases))) | _ -> Dyn cases)
      | Mems _ -> unsupported loc "run-time index into a swizzle")
  | Binary { op = "EOpVectorSwizzle"; left; right = Aggregate { args; _ }; loc; _ } ->
      let base = pointer_place ctx f left in
      let bty = Option.get (G.type_of left) in
      let ks = List.map (function G.Constant { values = [ Int k ]; _ } -> k | _ -> unsupported loc "swizzle") args in
      let parts = List.map (fun k -> select loc base bty k) ks in
      (match parts with
      | [ p ] -> p
      | _ ->
          let all f' = List.for_all f' parts in
          if all (function Local _ -> true | _ -> false) then
            Local (List.concat_map (function Local l -> l | _ -> []) parts)
          else if all (function Mems _ -> true | _ -> false) then
            Mems (List.concat_map (function Mems m -> m | _ -> []) parts)
          else
            Fixed (List.concat_map (fun p -> leaves_of loc (value_of_place ctx f loc p)) parts))
  | Constant { ty; values; loc } -> Fixed (constant_leaves loc ty values)
  | e -> (
      (* Any other expression indexed or swizzled is a value: f()[k],
         (a + b).x. Storing to it fails as a read-only value. *)
      match value ctx f e with Leaves l -> Fixed l | Big -> Opaque)

and select (loc : Location.t) (base : place) (bty : G.Type.t) (k : int) : place =
  match base with
  | Local l | Fixed l -> (
      match child_range loc bty k with
      | exception Too_big -> unsupported loc "component of a large value"
      | offset, count, _ -> (
          let l' = sub l offset count in
          match base with Local _ -> Local l' | _ -> Fixed l'))
  | Mems [ m ] ->
      if G.Type.is_array bty then Mems [ { m with indices = m.indices @ [ Literal (I32 k) ]; mty = G.Type.element bty } ]
      else Mems [ { m with mty = child_type loc bty k } ]
  | Dyn cases -> (
      match child_range loc bty k with
      | exception Too_big -> unsupported loc "component of a large value"
      | offset, count, _ -> Dyn (List.map (fun (cond, l) -> (cond, sub l offset count)) cases))
  | Opaque -> Opaque
  | Mems _ -> unsupported loc "component of a swizzle"

and uniform_leaves (name : string) (ty : G.Type.t) : W.Expression.t list =
  match leaves ty with
  | ls -> List.map (fun l -> ident (name ^ l.suffix) (Types.tr l.lty)) ls
  | exception Too_big -> []

and constant_leaves (loc : Location.t) (ty : G.Type.t) (values : G.value list) : W.Expression.t list =
  let ls = try leaves ty with Too_big -> unsupported loc "large constant" in
  match values with
  | [ v ] -> List.map (fun l -> literal l.lty v) ls
  | _ when List.length values = List.length ls -> List.map2 (fun l v -> literal l.lty v) ls values
  | _ -> unsupported loc "constant shape"

and value (ctx : ctx) (f : func) (e : G.node) : split =
  match e with
  | Constant { ty; values; loc } -> Leaves (constant_leaves loc ty values)
  | Symbol _ | Binary { op = "EOpIndexDirectStruct" | "EOpIndexDirect" | "EOpIndexIndirect" | "EOpVectorSwizzle"; _ } ->
      value_of_place ctx f (G.loc_of e) (pointer_place ctx f e)
  | Binary { op; left; right; loc; _ } when compound_op op <> None || op = "EOpAssign" ->
      assign ctx f ~op ~left ~right ~loc;
      value_of_place ctx f loc (pointer_place ctx f left)
  | Binary { op = "EOpComma"; left; right; _ } ->
      statement_effects ctx f left;
      value ctx f right
  | Binary { op; left; right; ty; loc } when is_subgroup_op op -> subgroup ctx f ~op ~args:[ left; right ] ~ty ~loc
  | Unary { op; operand; ty; loc } when is_subgroup_op op -> subgroup ctx f ~op ~args:[ operand ] ~ty ~loc
  | Binary { op; left; right; ty; loc } -> (
      match binary_op op with
      | Some bop ->
          let a = leaves_of loc (value ctx f left) and b = leaves_of loc (value ctx f right) in
          let pairs = broadcast loc a b in
          let parts = List.map (fun (x, y) -> W.Expression.Binary { op = bop; left = x; right = y }) pairs in
          let n = try leaf_count ty with Too_big -> 1 in
          if n = 1 && List.length parts > 1 then
            (* == and != on vectors compare every component. *)
            let join : W.BinaryOperator.t = if bop = NotEqual then LogicalOr else LogicalAnd in
            Leaves [ List.fold_left (fun acc p -> W.Expression.Binary { op = join; left = acc; right = p }) (List.hd parts) (List.tl parts) ]
          else Leaves parts
      | None when is_pure_op op ->
          let args = leaves_of loc (value ctx f left) @ leaves_of loc (value ctx f right) in
          unknown_value loc ty args
      | None -> unsupported loc ("operation " ^ op))
  | Unary { op; operand; ty; loc } -> (
      let comp (u : W.UnaryOperator.t) = Leaves (List.map (fun x -> W.Expression.Unary { op = u; expr = x }) (leaves_of loc (value ctx f operand))) in
      match op with
      | "EOpNegative" -> comp Negate
      | "EOpLogicalNot" | "EOpVectorLogicalNot" -> comp LogicalNot
      | "EOpBitwiseNot" -> comp BitwiseNot
      | "EOpConvNumeric" -> Leaves (List.map (convert ty) (leaves_of loc (value ctx f operand)))
      | "EOpCopyObject" -> value ctx f operand
      | "EOpPreIncrement" | "EOpPreDecrement" ->
          increment ctx f ~op ~operand ~loc;
          value_of_place ctx f loc (pointer_place ctx f operand)
      | "EOpPostIncrement" | "EOpPostDecrement" ->
          let old = leaves_of loc (value_of_place ctx f loc (pointer_place ctx f operand)) in
          let saved =
            List.map
              (fun x ->
                let t = Types.tr ~loc (scalar_type ty) in
                let v = fresh ctx "old" in
                declare_local f v t;
                let i = var_ident ~kind:W.IdentKind.LocalVariable v t in
                emit f (Store { pointer = i; value = x });
                i)
              old
          in
          increment ctx f ~op ~operand ~loc;
          Leaves saved
      | _ when is_pure_op op -> unknown_value loc ty (leaves_of loc (value ctx f operand))
      | _ -> unsupported loc ("operation " ^ op))
  | Selection { cond; then_ = Some a; else_ = Some b; loc; _ } ->
      let c = scalar ctx f cond in
      let x = leaves_of loc (value ctx f a) and y = leaves_of loc (value ctx f b) in
      Leaves (List.map2 (fun accept reject -> W.Expression.Select { condition = c; accept; reject }) x y)
  | Aggregate { op = "EOpFunctionCall"; name = Some name; args; ty; loc; user_defined = true } -> call ctx f ~name ~args ~ty ~loc
  | Aggregate { op; args; ty; loc; _ } when String.starts_with ~prefix:"EOpConstruct" op ->
      let target = try leaves ty with Too_big -> unsupported loc "large constructor" in
      let given = List.concat_map (fun a -> leaves_of loc (value ctx f a)) args in
      let n = List.length target in
      let given =
        match given with
        | [ x ] when n > 1 && ty.fields = [] && ty.matrix = None -> List.init n (fun _ -> x)
        | _ when ty.matrix <> None && List.length given <> n -> List.init n (fun _ -> unknown given)
        | _ -> given
      in
      if List.length given < n then unsupported loc "constructor arity"
      else if ty.fields <> [] then Leaves (sub given 0 n)
      else Leaves (List.map2 (fun l x -> convert l.lty x) target (sub given 0 n))
  | Aggregate { op; args; ty; loc; _ } when atomic_function op <> None || op = "EOpAtomicCompSwap" || op = "EOpImageAtomicCompSwap" ->
      Leaves [ atomic ctx f ~op ~args ~ty ~loc ]
  | Aggregate { op = "EOpArrayLength"; args = [ a ]; loc; _ } -> (
      match pointer_place ctx f a with
      | Mems [ { indices = []; base; base_ty; _ } ] -> Leaves [ ArrayLength (ident base base_ty) ]
      | _ -> unsupported loc "length() of a non-variable array")
  | Aggregate { op = "EOpTextureFetch" | "EOpImageLoad"; args = img :: coord :: _; ty; loc; _ } ->
      let m = image_location ctx f ~img ~coord ~loc ~exact:true ~ty in
      value_of_place ctx f loc (Mems [ m ])
  | Aggregate { op; args = img :: coord :: _; ty; loc; _ }
    when (String.starts_with ~prefix:"EOpTexture" op || String.starts_with ~prefix:"EOpImageLoad" op)
         && not (List.mem op [ "EOpTextureQuerySize"; "EOpTextureQueryLevels"; "EOpTextureQuerySamples"; "EOpTextureQueryLod" ]) ->
      (* Sampling and offset fetches read at a coordinate we do not track. *)
      let m = image_location ctx f ~img ~coord ~loc ~exact:false ~ty in
      value_of_place ctx f loc (Mems [ m ])
  | Aggregate { op = "EOpTextureQuerySize" | "EOpTextureQueryLevels" | "EOpTextureQuerySamples" | "EOpImageQuerySize" | "EOpImageQuerySamples"; ty; loc; _ } ->
      unknown_value loc ty []
  | Aggregate { op; args; ty; loc; _ } when is_subgroup_op op -> subgroup ctx f ~op ~args ~ty ~loc
  | Aggregate { op; args; ty; loc; _ } when op = "EOpAny" || op = "EOpAll" ->
      let l = List.concat_map (fun a -> leaves_of loc (value ctx f a)) args in
      let join : W.BinaryOperator.t = if op = "EOpAny" then LogicalOr else LogicalAnd in
      ignore ty;
      Leaves [ List.fold_left (fun acc p -> W.Expression.Binary { op = join; left = acc; right = p }) (List.hd l) (List.tl l) ]
  | Aggregate { op = ("EOpMin" | "EOpMax") as op; args; ty; loc; _ } ->
      (* W_to_imp models min and max; other math functions are unknown. *)
      let n = try leaf_count ty with Too_big -> 1 in
      let argv = List.map (fun a -> leaves_of loc (value ctx f a)) args in
      let fun_ : W.MathFunction.t = if op = "EOpMin" then Min else Max in
      Leaves
        (List.init n (fun j ->
             W.Expression.Math { fun_; args = List.map (fun l -> match l with [ x ] -> x | _ -> List.nth l j) argv }))
  | Aggregate { op = "EOpComma"; args; loc; _ } -> (
      match List.rev args with
      | last :: rest ->
          List.iter (statement_effects ctx f) (List.rev rest);
          value ctx f last
      | [] -> unsupported loc "empty comma expression")
  | Aggregate { op; args; ty; loc; _ } when is_pure_op op ->
      unknown_value loc ty (List.concat_map (fun a -> leaves_of loc (value ctx f a)) args)
  | Aggregate { op; loc; _ } -> unsupported loc ("operation " ^ op)
  | Selection { loc; _ } | Loop { loc; _ } | Branch { loc; _ } | Switch { loc; _ } | Unknown loc ->
      unsupported loc "statement in expression position"

and scalar (ctx : ctx) (f : func) (e : G.node) : W.Expression.t =
  match value ctx f e with
  | Leaves [ x ] -> x
  | Leaves _ -> unsupported (G.loc_of e) "composite value where a scalar is expected"
  | Big -> unknown []

and unknown_value (loc : Location.t) (ty : G.Type.t) (args : W.Expression.t list) : split =
  match leaves ty with
  | ls -> Leaves (List.map (fun l -> unknown ~ty:(Types.tr ~loc l.lty) args) ls)
  | exception Too_big -> Big

(* A GLSL subgroup operation, scalar or vector, of any element type. A
   collective becomes one W_lang collective statement per leaf of its result,
   which W_to_imp gives an unknown value: subgroupAdd and its scans, the
   votes, the broadcasts and shuffles, and subgroupBallot. Another collective
   (subgroupElect, clustered, quad, partitioned, rotate) becomes a gather from
   an unknown lane of an unknown value, so the subgroup route still checks
   who reaches it; subgroupAllEqual is a vote on an unknown predicate. An
   operation on the calling invocation's own ballot value is an unknown
   value. None is rejected. *)
and subgroup (ctx : ctx) (f : func) ~(op : string) ~(args : G.node list) ~(ty : G.Type.t)
    ~(loc : Location.t) : split =
  ctx.subgroup := true;
  let argv = List.map (fun a -> match value ctx f a with Leaves l -> l | Big -> [ unknown [] ]) args in
  let all = List.concat argv in
  if is_local_subgroup_op op then unknown_value loc ty all
  else
    match leaves ty with
    | exception Too_big -> unknown_value loc ty all
    | ls ->
        let label = subgroup_label op in
        let result (kind : W.IdentKind.t) (l : leaf) : W.Ident.t =
          { var = Variable.set_location loc (fresh ctx label); ty = Types.tr ~loc l.lty; kind }
        in
        (* The operand of leaf [k]: a scalar operand serves every leaf. *)
        let data (k : int) : W.Expression.t =
          match argv with
          | ([ x ] :: _) -> x
          | (l :: _) -> (match List.nth_opt l k with Some x -> x | None -> unknown l)
          | [] -> unknown []
        in
        let scalar_arg (i : int) : W.Expression.t option =
          match List.nth_opt argv i with Some [ x ] -> Some x | Some l -> Some (unknown l) | None -> None
        in
        let each (make : int -> W.Ident.t -> W.Statement.t) (kind : W.IdentKind.t) : split =
          Leaves
            (List.mapi
               (fun k l ->
                 let r = result kind l in
                 emit f (make k r);
                 W.Expression.Ident r)
               ls)
        in
        let opaque () : split =
          (* A gather from an unknown lane: its value is unknown and differs
             between invocations. *)
          each
            (fun k r ->
              W.Statement.SubgroupGather
                { mode = Shuffle (unknown ~ty:u32 []); argument = unknown ~ty:r.ty (all @ [ data k ]); result = r })
            SubgroupOperationResult
        in
        match (op, subgroup_reduction op, subgroup_gather op (scalar_arg 1)) with
        | "EOpSubgroupBallot", _, _ -> (
            (* One ballot: its first component is the result, the others are
               unknown values of it. *)
            match ls with
            | first :: rest ->
                let r = result SubgroupBallotResult first in
                let predicate = match argv with [ [ p ] ] -> Some p | _ -> Some (unknown ~ty:W.Type.bool all) in
                emit f (SubgroupBallot { result = r; predicate });
                Leaves (Ident r :: List.map (fun l -> unknown ~ty:(Types.tr ~loc l.lty) [ W.Expression.Ident r ]) rest)
            | [] -> unknown_value loc ty all)
        | "EOpSubgroupAllEqual", _, _ ->
            each
              (fun _ r ->
                SubgroupCollectiveOperation
                  { op = All; collective_op = Reduce; argument = unknown ~ty:W.Type.bool all; result = r })
              SubgroupOperationResult
        | _, Some (sop, cop), _ when List.length args = 1 ->
            each
              (fun k r -> SubgroupCollectiveOperation { op = sop; collective_op = cop; argument = data k; result = r })
              SubgroupOperationResult
        | _, _, Some mode when List.length args = (match mode with BroadcastFirst -> 1 | _ -> 2) ->
            each (fun k r -> SubgroupGather { mode; argument = data k; result = r }) SubgroupOperationResult
        | _ -> opaque ()

and convert (ty : G.Type.t) (x : W.Expression.t) : W.Expression.t =
  match Types.scalar ty.basic with
  | Some s -> As { expr = x; kind = s.kind; convert = Some s.width }
  | None -> x

and broadcast (loc : Location.t) (a : W.Expression.t list) (b : W.Expression.t list) :
    (W.Expression.t * W.Expression.t) list =
  match (a, b) with
  | [ x ], l -> List.map (fun y -> (x, y)) l
  | l, [ y ] -> List.map (fun x -> (x, y)) l
  | _ when List.length a = List.length b -> List.combine a b
  | _ -> unsupported loc "operands of different sizes"

and image_location (ctx : ctx) (f : func) ~(img : G.node) ~(coord : G.node) ~loc ~(exact : bool)
    ~(ty : G.Type.t) : mem =
  match img with
  | Symbol { id; name; _ } -> (
      match Hashtbl.find_opt ctx.globals id with
      | Some (Image { name; rank; base_ty }) ->
          let coords = leaves_of loc (value ctx f coord) in
          let coords = if exact then coords else List.map (fun c -> unknown [ c ]) coords in
          mem_global ~base:name ~base_ty ~dims:rank ~indices:coords ~mty:ty ~loc
      | _ -> unsupported loc ("image operation on " ^ name))
  | e -> unsupported (G.loc_of e) "image expression"

and atomic (ctx : ctx) (f : func) ~(op : string) ~(args : G.node list) ~(ty : G.Type.t) ~loc : W.Expression.t =
  let image = String.starts_with ~prefix:"EOpImage" op in
  let p, rest =
    match (image, args) with
    | true, img :: coord :: rest -> (mem_pointer (image_location ctx f ~img ~coord ~loc ~exact:true ~ty), rest)
    | false, mem :: rest -> (
        match pointer_place ctx f mem with
        | Mems [ m ] -> (mem_pointer m, rest)
        | _ -> unsupported loc "atomic on a non-memory location")
    | _ -> unsupported loc op
  in
  let fun_, v =
    match (op, rest) with
    | ("EOpAtomicCompSwap" | "EOpImageAtomicCompSwap"), cmp :: v :: _ ->
        (W.AtomicFunction.Exchange { compare = Some (scalar ctx f cmp) }, scalar ctx f v)
    | _, v :: _ -> (Option.get (atomic_function op), scalar ctx f v)
    | _ -> unsupported loc op
  in
  let t = Types.tr ~loc ty in
  let r : W.Ident.t = { var = fresh ctx "atomic"; ty = t; kind = AtomicResult { comparison = false } } in
  emit f (Atomic { pointer = p; fun_; value = v; result = Some r; location = loc });
  Ident r

and call (ctx : ctx) (f : func) ~(name : string) ~(args : G.node list) ~(ty : G.Type.t) ~loc : split =
  let info =
    match Hashtbl.find_opt ctx.functions name with
    | Some i -> i
    | None -> unsupported loc ("call to undefined function " ^ name)
  in
  (* Arguments, split into the leaves of the callee's parameters; a value
     that cannot be split passes that many unknowns. *)
  let places = List.map (fun a -> match pointer_place ctx f a with p -> Some p | exception Unsupported _ -> None) args in
  let expected (i : int) : int =
    match List.nth_opt info.param_types i with
    | Some t -> (try leaf_count t with Too_big -> 1)
    | None -> 1
  in
  let arguments =
    List.concat
      (List.mapi
         (fun i (a, p) ->
           let v = match p with Some p -> value_of_place ctx f loc p | None -> value ctx f a in
           let n = expected i in
           match v with
           | Leaves l when List.length l = n -> l
           | Leaves l -> List.init n (fun _ -> unknown l)
           | Big -> List.init n (fun _ -> unknown []))
         (List.combine args places))
  in
  let result =
    if ty.basic = "void" then (
      emit f (Call { function_ = info.kernel; arguments; result = None });
      Big)
    else if info.split_result then
      Leaves
        (List.mapi
           (fun k l ->
             let t = Types.tr ~loc l.lty in
             let r : W.Ident.t = { var = fresh ctx "call"; ty = t; kind = CallResult } in
             emit f (Call { function_ = info.kernel ^ "@" ^ string_of_int k; arguments; result = Some r });
             W.Expression.Ident r)
           (leaves info.result))
    else
      let t = Types.tr ~loc ty in
      let r : W.Ident.t = { var = fresh ctx "call"; ty = t; kind = CallResult } in
      emit f (Call { function_ = info.kernel; arguments; result = Some r });
      Leaves [ Ident r ]
  in
  (* An out or inout argument may change: it gets an unknown value. *)
  List.iteri
    (fun i p ->
      match (List.nth_opt info.param_storage i, p) with
      | Some ("out" | "inout"), Some p -> store f loc p Big
      | Some ("out" | "inout"), None -> unsupported loc "out argument that is not a variable"
      | _ -> ())
    places;
  (* So may a private global that a helper uses. *)
  List.iter
    (fun id -> match Hashtbl.find_opt f.local_vars id with Some (Leaves l) -> store f loc (Local l) Big | _ -> ())
    ctx.helper_globals;
  result

and store (f : func) (loc : Location.t) (p : place) (v : split) : unit =
  match (p, v) with
  | Local l, Leaves vs ->
      List.iter2
        (fun pointer value ->
          match pointer with
          | W.Expression.Ident { var; ty; _ } when f.depth = 0 && is_pending f var ->
              f.pending <- List.filter (fun (d : W.LocalDeclaration.t) -> not (Variable.equal d.var var)) f.pending;
              emit f (Let { var; ty; value })
          | _ ->
              settle f [ pointer ];
              emit f (Store { pointer; value }))
        l (broadcast_to loc (List.length l) vs)
  | Local l, Big ->
      settle f l;
      List.iter (fun pointer -> emit f (Store { pointer; value = unknown [] })) l
  | Mems [ m ], Leaves vs ->
      let value : W.Expression.t =
        match vs with [ x ] when G.Type.is_scalar m.mty -> x | _ -> Compose { ty = Types.tr ~loc m.mty; components = vs }
      in
      emit f (Store { pointer = mem_pointer m; value })
  | Mems [ m ], Big -> emit f (Store { pointer = mem_pointer m; value = unknown [] })
  | Mems ms, Leaves vs when List.length ms = List.length vs ->
      List.iter2 (fun m x -> emit f (Store { pointer = mem_pointer m; value = x })) ms vs
  | Dyn cases, Leaves vs ->
      List.iter (fun (_, l) -> settle f l) cases;
      List.iter
        (fun (cond, l) ->
          List.iter2
            (fun pointer x -> emit f (Store { pointer; value = Select { condition = cond; accept = x; reject = pointer } }))
            l (broadcast_to loc (List.length l) vs))
        cases
  | Dyn cases, Big ->
      List.iter (fun (_, l) -> settle f l) cases;
      List.iter
        (fun (cond, l) ->
          List.iter
            (fun pointer -> emit f (Store { pointer; value = Select { condition = cond; accept = unknown []; reject = pointer } }))
            l)
        cases
  | Mems ms, Big -> List.iter (fun m -> emit f (Store { pointer = mem_pointer m; value = unknown [] })) ms
  | Opaque, _ -> ()
  | Fixed _, _ -> unsupported loc "assignment to a read-only value"
  | _ -> unsupported loc "assignment shape"

and broadcast_to (loc : Location.t) (n : int) (vs : W.Expression.t list) : W.Expression.t list =
  match vs with
  | [ x ] when n > 1 -> List.init n (fun _ -> x)
  | _ when List.length vs = n -> vs
  | _ -> unsupported loc "assignment of a different size"

and assign (ctx : ctx) (f : func) ~(op : string) ~(left : G.node) ~(right : G.node) ~loc : unit =
  let v = value ctx f right in
  let p = pointer_place ctx f left in
  let v =
    match compound_op op with
    | None -> v
    | Some bop -> (
        match (value_of_place ctx f loc p, v) with
        | Leaves cur, Leaves rhs ->
            Leaves (List.map (fun (x, y) -> W.Expression.Binary { op = bop; left = x; right = y }) (broadcast loc cur rhs))
        | _ -> Big)
  in
  store f loc p v

and increment (ctx : ctx) (f : func) ~(op : string) ~(operand : G.node) ~loc : unit =
  let p = pointer_place ctx f operand in
  let bop : W.BinaryOperator.t =
    if op = "EOpPreIncrement" || op = "EOpPostIncrement" then Add else Subtract
  in
  match value_of_place ctx f loc p with
  | Leaves cur ->
      store f loc p (Leaves (List.map (fun x -> W.Expression.Binary { op = bop; left = x; right = Literal (I32 1) }) cur))
  | Big -> store f loc p Big

(* Evaluate [e] for its effects (hoisted statements); the value is dropped. *)
and statement_effects (ctx : ctx) (f : func) (e : G.node) : unit =
  match e with
  | Binary { op; left; right; loc; _ } when compound_op op <> None || op = "EOpAssign" ->
      assign ctx f ~op ~left ~right ~loc
  | Unary { op = ("EOpPreIncrement" | "EOpPostIncrement" | "EOpPreDecrement" | "EOpPostDecrement") as op; operand; loc; _ } ->
      increment ctx f ~op ~operand ~loc
  | Aggregate { op = "EOpImageStore"; args = img :: coord :: data :: _; loc; _ } ->
      let ty = Option.get (G.type_of data) in
      let m = image_location ctx f ~img ~coord ~loc ~exact:true ~ty in
      store f loc (Mems [ m ]) (value ctx f data)
  | Aggregate { op = ("EOpCooperativeMatrixLoad" | "EOpCooperativeMatrixStore") as op; args = [ m; buf; element; stride; layout ]; loc; _ } ->
      coopmat_access ctx f ~store:(op = "EOpCooperativeMatrixStore") ~m ~buf ~element ~stride ~layout ~loc
  | Aggregate { op; loc; _ } when String.starts_with ~prefix:"EOpImageStore" op || String.starts_with ~prefix:"EOpCooperativeMatrix" op ->
      unsupported loc ("operation " ^ op)
  | _ -> ignore (value ctx f e)

(* coopMatLoad and coopMatStore move a tile between memory and a subgroup.
   Vulkan leaves open which invocation touches which element. So for a load,
   every invocation reads every element; for a store, one invocation writes
   each element, the one whose lane is an unknown function of the element (one
   function for each call site, the same in every subgroup). A row-major tile
   of R rows and C columns of b-bit components, at [element] with [stride] in
   an array of B-bit elements, covers array elements
   element + r * stride + k for r < R and k < ceil(C * b / B); a column-major
   tile swaps R and C. *)
and coopmat_access (ctx : ctx) (f : func) ~store:(is_store : bool) ~(m : G.node) ~(buf : G.node)
    ~(element : G.node) ~(stride : G.node) ~(layout : G.node) ~(loc : Location.t) : unit =
  let mty = Option.get (G.type_of m) in
  let rows, columns =
    match mty.coopmat with
    | Some { rows = Some r; columns = Some c } -> (r, c)
    | _ -> unsupported loc "cooperative matrix without constant sizes"
  in
  let column_major =
    match layout with
    | Constant { values = [ Int 0 ]; _ } -> false
    | Constant { values = [ Int 1 ]; _ } -> true
    | _ -> unsupported loc "cooperative matrix layout"
  in
  let bits (t : G.Type.t) =
    match Types.scalar t.basic with
    | Some s when t.matrix = None && t.fields = [] && t.array = [] -> s.width * 8 * t.vector
    | _ -> unsupported loc "cooperative matrix memory of this type"
  in
  let offset = scalar ctx f element in
  let stride = scalar ctx f stride in
  let mem =
    match pointer_place ctx f buf with
    | Mems [ mm ] when G.Type.is_array mm.mty && List.length mm.indices + 1 = mm.dims -> mm
    | _ -> unsupported loc "cooperative matrix memory"
  in
  let ety = G.Type.element mem.mty in
  let outer, inner = if column_major then (columns, rows) else (rows, columns) in
  let extent = ((inner * bits mty) + bits ety - 1) / bits ety in
  let add a b : W.Expression.t = Binary { op = Add; left = a; right = b } in
  let mul a b : W.Expression.t = Binary { op = Multiply; left = a; right = b } in
  let lane = builtin_component ctx loc "SubgroupInvocationID" 0 in
  incr ctx.counter;
  let owner = "coopmat.owner" ^ string_of_int !(ctx.counter) in
  if is_store then ignore (value ctx f m);
  for_range ctx f "tile_line" outer (fun o ->
      for_range ctx f "tile_k" extent (fun k ->
          let cell = mem_pointer { mem with indices = mem.indices @ [ add (add offset (mul o stride)) k ]; mty = ety } in
          if is_store then
            emit f
              (If
                 {
                   condition =
                     Binary { op = Equal; left = lane; right = Uninterpreted { name = owner; args = [ o; k ]; ty = u32 } };
                   accept = [ Store { pointer = cell; value = unknown [] } ];
                   reject = [];
                 })
          else
            let v = fresh ctx "read" in
            declare_local f v W.Type.f32;
            emit f (Store { pointer = var_ident ~kind:W.IdentKind.LocalVariable v W.Type.f32; value = Load cell })));
  if not is_store then store f loc (pointer_place ctx f m) Big

let barrier : W.Statement.t = Barrier { storage = false; work_group = true; sub_group = false }

let rec stmts (ctx : ctx) (f : func) (e : G.node option) : W.Statement.t list =
  match e with None -> [] | Some e -> stmt ctx f e

and stmt (ctx : ctx) (f : func) (e : G.node) : W.Statement.t list =
  match e with
  | Aggregate { op = "EOpSequence" | "EOpScope"; args; _ } -> List.concat_map (stmt ctx f) args
  | Aggregate { op = "EOpBarrier"; _ } -> flush f @ [ barrier ]
  | Aggregate { op = "EOpSubgroupBarrier"; _ } ->
      (* The checker tells subgroups apart by gl_SubgroupID. *)
      ctx.subgroup := true;
      flush f @ [ Barrier { storage = false; work_group = false; sub_group = true } ]
  | Aggregate { op; _ }
    when op = "EOpGroupMemoryBarrier"
         || String.starts_with ~prefix:"EOpMemoryBarrier" op
         || String.starts_with ~prefix:"EOpSubgroupMemoryBarrier" op ->
      flush f
  | Selection { ty = { basic = "void"; _ }; cond; then_; else_; _ } ->
      let condition = scalar ctx f cond in
      let pre = flush f in
      let accept = nested f (fun () -> stmts ctx f then_) in
      let reject = nested f (fun () -> stmts ctx f else_) in
      pre @ [ If { condition; accept; reject } ]
  | Loop { test_first; cond; body; incr; _ } ->
      (* A do-while runs its body once before the first test. *)
      let first = if test_first then [] else stmts ctx f body in
      nested f @@ fun () ->
      let body_stmts = stmts ctx f body in
      let continuing =
        match incr with
        | None -> []
        | Some i ->
            statement_effects ctx f i;
            flush f
      in
      let loop =
        match cond with
        | None -> [ W.Statement.Loop { body = body_stmts; continuing; break_if = None } ]
        | Some c ->
            let condition = scalar ctx f c in
            let pre = flush f in
            [
              W.Statement.Loop
                {
                  body = pre @ (If { condition; accept = []; reject = [ Break ] } :: body_stmts);
                  continuing;
                  break_if = None;
                };
            ]
      in
      first @ loop
  | Branch { op = "EOpBreak"; _ } -> [ Break ]
  | Branch { op = "EOpContinue"; _ } -> [ Continue ]
  | Branch { op = "EOpReturn"; expr = None; _ } -> flush f @ [ Return None ]
  | Branch { op = "EOpReturn"; expr = Some e; loc } ->
      let v = leaves_of loc (value ctx f e) in
      let r = match (f.return_leaf, v) with Some k, l -> List.nth l k | None, [ x ] -> x | None, _ -> unsupported loc "return of a composite" in
      flush f @ [ Return (Some r) ]
  | Branch { op = "EOpKill" | "EOpTerminateInvocation" | "EOpDemote"; _ } -> [ Kill ]
  | Branch { op; loc; _ } -> unsupported loc op
  | Switch { cond; body; loc } -> switch ctx f ~cond ~body ~loc
  | Symbol _ | Constant _ -> []
  | e ->
      statement_effects ctx f e;
      flush f

(* switch (c) { case a: s1; break; case b: case d: s2; default: s3; }
   becomes if (c == a) s1 else if (c == b || c == d) {s2; s3} else s3, each
   case running into the next until a break. A break nested deeper than the
   end of a case is not supported. *)
and switch (ctx : ctx) (f : func) ~cond ~body ~loc : W.Statement.t list =
  let selector = scalar ctx f cond in
  let pre = flush f in
  (* glslang wraps the statements of each case in a sequence. *)
  let rec flatten : G.node -> G.node list = function
    | Aggregate { op = "EOpSequence"; args; _ } -> List.concat_map flatten args
    | n -> [ n ]
  in
  let items = match body with Aggregate { op = "EOpSequence"; args; _ } -> args | b -> [ b ] in
  let groups =
    List.fold_left
      (fun acc item ->
        match (item, acc) with
        | G.Branch { op = "EOpCase"; expr = Some v; _ }, (labels, []) :: rest ->
            (labels @ [ Some v ], []) :: rest
        | G.Branch { op = "EOpDefault"; _ }, (labels, []) :: rest -> (labels @ [ None ], []) :: rest
        | G.Branch { op = "EOpCase"; expr = Some v; _ }, acc -> ([ Some v ], []) :: acc
        | G.Branch { op = "EOpDefault"; _ }, acc -> ([ None ], []) :: acc
        | s, (labels, body) :: rest -> (labels, body @ flatten s) :: rest
        | _, [] -> unsupported loc "statement before the first case")
      [] items
    |> List.rev
  in
  let ends_with_break l =
    match List.rev l with G.Branch { op = "EOpBreak"; _ } :: _ -> true | _ -> false
  in
  let drop_break l = match List.rev l with G.Branch { op = "EOpBreak"; _ } :: r -> List.rev r | _ -> l in
  let rec nested_break : G.node -> bool = function
    | Branch { op = "EOpBreak"; _ } -> true
    | Aggregate { op = "EOpSequence" | "EOpScope"; args; _ } -> List.exists nested_break args
    | Selection { then_; else_; _ } ->
        Option.fold ~none:false ~some:nested_break then_ || Option.fold ~none:false ~some:nested_break else_
    | _ -> false
  in
  let rec runs = function
    | [] -> []
    | (_, body) :: rest -> if ends_with_break body then drop_break body else body @ runs rest
  in
  let cases = List.mapi (fun i (labels, _) -> (labels, runs (List.filteri (fun j _ -> j >= i) groups))) groups in
  List.iter
    (fun (_, body) -> if List.exists nested_break body then unsupported loc "break inside a switch case")
    cases;
  let test (v : G.node) : W.Expression.t = Binary { op = Equal; left = selector; right = scalar ctx f v } in
  let default = List.find_opt (fun (labels, _) -> List.mem None labels) cases in
  nested f @@ fun () ->
  let tail = match default with Some (_, body) -> List.concat_map (stmt ctx f) body | None -> [] in
  let chain =
    List.fold_right
      (fun (labels, body) reject ->
        match List.filter_map Fun.id labels with
        | [] -> reject
        | v :: vs ->
            let condition =
              List.fold_left
                (fun acc v -> W.Expression.Binary { op = LogicalOr; left = acc; right = test v })
                (test v) vs
            in
            [ W.Statement.If { condition; accept = List.concat_map (stmt ctx f) body; reject } ])
      cases tail
  in
  pre @ flush f @ chain

(* ---- Globals and functions ---- *)

let image_rank (s : G.Type.sampler) : int =
  (match s.dim with "1D" | "Buffer" -> 1 | "2D" | "Rect" | "Subpass" -> 2 | _ -> 3)
  + if s.arrayed then 1 else 0

let classify_global (ctx : ctx) (e : G.node) : W.Declaration.t list =
  match e with
  | Symbol { id; name; ty; loc; _ } -> (
      let q = ty.qualifier in
      let binding : W.ResourceBinding.t option =
        match q.binding with
        | Some b -> Some { group = Option.value ~default:0 q.set; binding = b }
        | None -> None
      in
      match q.storage with
      | "buffer" when G.Type.is_block ty ->
          let prefix = block_prefix name in
          Hashtbl.replace ctx.globals id (Buffer_block { prefix; fields = ty.fields });
          let space : W.AddressSpace.t = Storage (if q.readonly then ReadOnly else ReadWrite) in
          List.map
            (fun (fld : G.Type.field) : W.Declaration.t ->
              let t = Types.tr ~loc fld.ty in
              let t = if G.Type.is_array fld.ty then t else Types.one t in
              { name = member_name prefix fld.name; kind = GlobalVariable { space; binding }; ty = t; init = None })
            ty.fields
      | "uniform" when G.Type.is_block ty ->
          let prefix = block_prefix name in
          Hashtbl.replace ctx.globals id (Uniform_block { prefix; fields = ty.fields });
          let space : W.AddressSpace.t = if q.push_constant then PushConstant else Uniform in
          List.concat_map
            (fun (fld : G.Type.field) ->
              match leaves fld.ty with
              | exception Too_big -> []
              | ls ->
                  List.map
                    (fun l : W.Declaration.t ->
                      { name = member_name prefix fld.name ^ l.suffix; kind = GlobalVariable { space; binding };
                        ty = Types.tr ~loc l.lty; init = None })
                    ls)
            ty.fields
      | "uniform" when ty.sampler <> None ->
          let s = Option.get ty.sampler in
          let rank = image_rank s in
          let t = List.fold_left (fun t _ -> W.Type.array t) (W.Type.vec 4 W.Scalar.f32) (List.init rank Fun.id) in
          Hashtbl.replace ctx.globals id (Image { name; rank; base_ty = t });
          let space : W.AddressSpace.t = Storage (if s.image && not q.readonly then ReadWrite else ReadOnly) in
          [ { name; kind = GlobalVariable { space; binding }; ty = t; init = None } ]
      | "shared" ->
          let scalar = not (G.Type.is_array ty) in
          Hashtbl.replace ctx.globals id (Memory { name; scalar });
          let t = Types.tr ~loc ty in
          [ { name; kind = GlobalVariable { space = WorkGroup; binding = None }; ty = (if scalar then Types.one t else t); init = None } ]
      | "const" when q.spec_constant && G.Type.is_scalar ty ->
          Hashtbl.replace ctx.globals id (Parameter name);
          [ { name; kind = Override { id = q.spec_id }; ty = Types.tr ~loc ty; init = None } ]
      | _ -> [])
  | _ -> []

let base_name (n : string) : string =
  match String.index_opt n '(' with Some i -> String.sub n 0 i | None -> n

(* Kernel names: the function name before "(", with a suffix when the name is
   overloaded; a function returning a composite is split by leaf. *)
let name_functions (ctx : ctx) (items : G.node list) : unit =
  let defs =
    List.filter_map
      (function
        | G.Aggregate { op = "EOpFunction"; name = Some n; ty; args; _ } ->
            let storage =
              match args with
              | Aggregate { op = "EOpParameters"; args = ps; _ } :: _ ->
                  List.filter_map (function G.Symbol { ty; _ } -> Some ty | _ -> None) ps
              | _ -> []
            in
            Some (n, ty, storage)
        | _ -> None)
      items
  in
  let mangled = List.map (fun (n, _, _) -> n) defs in
  List.iter
    (fun (n, (ty : G.Type.t), param_types) ->
      let param_storage = List.map (fun (t : G.Type.t) -> t.qualifier.storage) param_types in
      let b = base_name n in
      let same = List.filter (fun m -> base_name m = b) mangled in
      let kernel =
        if List.length same = 1 then b
        else
          let rec index i = function
            | [] -> 0
            | m :: rest -> if m = n then i else index (i + 1) rest
          in
          b ^ "__" ^ string_of_int (index 0 same)
      in
      let split_result = ty.basic <> "void" && (try leaf_count ty > 1 with Too_big -> false) in
      Hashtbl.replace ctx.functions n { kernel; result = ty; split_result; param_storage; param_types })
    defs

let function_entries (ctx : ctx) ~(local_size : Dim3.t) (e : G.node) (inits : G.node list) :
    W.ProgramEntry.t list =
  match e with
  | Aggregate { op = "EOpFunction"; name = Some mangled; args; ty; loc; _ } ->
      let info = Hashtbl.find ctx.functions mangled in
      let params, body =
        match args with
        | Aggregate { op = "EOpParameters"; args = ps; _ } :: rest -> (ps, rest)
        | rest -> ([], rest)
      in
      let build (return_leaf : int option) : W.Function.t =
        let f = new_func ~return_leaf () in
        let arguments =
          List.concat_map
            (function
              | G.Symbol { id; name; ty = pty; loc; _ } -> (
                  Hashtbl.add f.used_names name ();
                  match leaves pty with
                  | exception Too_big ->
                      Hashtbl.add f.params id Big;
                      [ { W.FunctionArgument.name; ty = W.Type.f32; binding = None } ]
                  | ls ->
                      let idents =
                        List.map
                          (fun l ->
                            let v = Variable.make ~name:(name ^ l.suffix) ~location:loc () in
                            var_ident ~kind:(W.IdentKind.FunctionArgument None) v (Types.tr ~loc l.lty))
                          ls
                      in
                      Hashtbl.add f.params id (Leaves idents);
                      List.map
                        (fun l -> { W.FunctionArgument.name = name ^ l.suffix; ty = Types.tr ~loc l.lty; binding = None })
                        ls)
              | _ -> [])
            params
        in
        (* Global initializers run at the start of main. *)
        let init = if info.kernel = "main" then List.concat_map (stmt ctx f) inits else [] in
        let body = init @ List.concat_map (stmt ctx f) body in
        f.locals <- f.locals @ f.pending;
        f.pending <- [];
        let result =
          match return_leaf with
          | Some k -> Some { W.FunctionResult.ty = Types.tr ~loc (List.nth (leaves ty) k).lty; binding = None }
          | None when ty.basic = "void" -> None
          | None -> Some { W.FunctionResult.ty = Types.tr ~loc ty; binding = None }
        in
        let name = match return_leaf with Some k -> info.kernel ^ "@" ^ string_of_int k | None -> info.kernel in
        { name; arguments; result; locals = f.locals; body }
      in
      if info.kernel = "main" then
        [ EntryPoint { name = "main"; function_ = build None; workgroup_size = local_size; stage = Compute } ]
      else if info.split_result then
        List.mapi (fun k _ -> W.ProgramEntry.Function (build (Some k))) (leaves ty)
      else [ Function (build None) ]
  | _ -> []

(* The private globals (module-scope variables that are not memory) that
   the functions other than main use. A private global is a local of each
   function that uses it. *)
let helper_globals (items : G.node list) : int list =
  let ids = Hashtbl.create 8 in
  let rec walk (n : G.node) : unit =
    let opt = Option.iter walk in
    match n with
    | Symbol { id; ty; _ } -> if ty.qualifier.storage = "global" then Hashtbl.replace ids id ()
    | Constant _ | Unknown _ -> ()
    | Binary { left; right; _ } -> walk left; walk right
    | Unary { operand; _ } -> walk operand
    | Aggregate { args; _ } -> List.iter walk args
    | Selection { cond; then_; else_; _ } -> walk cond; opt then_; opt else_
    | Loop { cond; body; incr; _ } -> opt cond; opt body; opt incr
    | Branch { expr; _ } -> opt expr
    | Switch { cond; body; _ } -> walk cond; walk body
  in
  List.iter
    (function
      | G.Aggregate { op = "EOpFunction"; name = Some n; args; _ } when base_name n <> "main" -> List.iter walk args
      | _ -> ())
    items;
  List.sort compare (List.of_seq (Hashtbl.to_seq_keys ids))

(* The program, and whether it uses a subgroup built-in (then the kernel
   needs [subgroup_axiom]). *)
let translate (u : G.t) : (W.Program.t * bool, string) result =
  let items = match u.root with Aggregate { op = "EOpSequence"; args; _ } -> args | r -> [ r ] in
  let linker, items =
    List.partition (function G.Aggregate { op = "EOpLinkerObjects"; _ } -> true | _ -> false) items
  in
  let ctx =
    { globals = Hashtbl.create 16; functions = Hashtbl.create 8; counter = ref 0; subgroup = ref false;
      helper_globals = helper_globals items }
  in
  try
    let declarations =
      List.concat_map
        (function G.Aggregate { args; _ } -> List.concat_map (classify_global ctx) args | _ -> [])
        linker
    in
    name_functions ctx items;
    let functions, inits =
      List.partition (function G.Aggregate { op = "EOpFunction"; _ } -> true | _ -> false) items
    in
    let local_size =
      match u.local_size with [ x; y; z ] -> Dim3.make ~x ~y ~z () | _ -> Dim3.one
    in
    let entries = List.concat_map (fun e -> function_entries ctx ~local_size e inits) functions in
    Ok (List.map (fun d -> W.ProgramEntry.Declaration d) declarations @ entries, !(ctx.subgroup))
  with Unsupported (msg, loc) ->
    Error (Printf.sprintf "%s: unsupported GLSL: %s" (Location.to_string loc) msg)
