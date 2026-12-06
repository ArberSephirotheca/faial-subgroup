(* Lower a GLSL compute shader (G_lang) to W_lang, so that the WGSL pipeline
   (W_to_imp and the checker) analyses it.

   - Each member of a buffer or uniform block becomes its own global, named
     "<instance>.<member>" (the member alone for an anonymous block). A scalar
     buffer member or scalar shared variable becomes a one-element array, since
     it is memory that threads can race on, not a kernel parameter.
   - Built-in thread ids become the variables WGSL's built-ins become. Subgroup
     built-ins differ per thread, so each use reads a fresh local with no
     known value.
   - barrier() is a workgroup barrier. Memory barriers and subgroup barriers
     order nothing here; subgroup operations give unknown values.
   - A user call or an atomic inside an expression is hoisted into a statement
     before it. A switch becomes a chain of ifs.
   - Image operations are rejected (Unsupported), so a shader that uses them
     fails explicitly instead of being checked without its image accesses. *)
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

(* What a global symbol is, by symbol id. *)
type global =
  | Block of { prefix : string; fields : G.Type.field list }
  | Memory of { name : string; scalar : bool }  (** shared variable *)
  | Parameter of string  (** spec constant: unknown at compile time *)
  | Image

type func = {
  mutable locals : W.LocalDeclaration.t list;
  local_vars : (int, Variable.t) Hashtbl.t;
  used_names : (string, unit) Hashtbl.t;
  params : (int, Variable.t) Hashtbl.t;
  mutable pre : W.Statement.t list;  (** hoisted statements, reversed *)
}

type ctx = {
  globals : (int, global) Hashtbl.t;
  functions : (string, string) Hashtbl.t;  (** mangled name -> kernel name *)
  counter : int ref;
}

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

let declare_local (f : func) ?(init = None) (var : Variable.t) (ty : W.Type.t) : unit =
  f.locals <- f.locals @ [ { W.LocalDeclaration.var; init; ty } ]

(* A local of the source program, by symbol id; shadowed names get a suffix. *)
let local (f : func) ~(id : int) ~(name : string) ~(loc : Location.t) (ty : W.Type.t) :
    Variable.t =
  match Hashtbl.find_opt f.local_vars id with
  | Some v -> v
  | None ->
      let rec pick k =
        let n = if k = 0 then name else name ^ "__" ^ string_of_int k in
        if Hashtbl.mem f.used_names n then pick (k + 1) else n
      in
      let n = pick 0 in
      Hashtbl.add f.used_names n ();
      let v = Variable.make ~name:n ~location:loc () |> Variable.set_label name in
      Hashtbl.add f.local_vars id v;
      declare_local f v ty;
      v

let u32 = W.Type.u32

let builtin_component (ctx : ctx) (f : func) (loc : Location.t) (b : string) (k : int) :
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
      (* Per thread and unknown: a fresh local with no initial value. *)
      let v = fresh ctx ("gl_" ^ b) in
      declare_local f v u32;
      var_ident ~kind:W.IdentKind.LocalVariable v u32
  | _ -> unsupported loc ("built-in " ^ b)

let builtin_scalar (ctx : ctx) (f : func) (loc : Location.t) (b : string) : W.Expression.t =
  match b with
  | "LocalInvocationIndex" ->
      let t k = var_ident (List.nth Variable.tid_list k) u32 in
      let d k = var_ident (List.nth Variable.bdim_list k) u32 in
      let add a b : W.Expression.t = Binary { op = Add; left = a; right = b } in
      let mul a b : W.Expression.t = Binary { op = Multiply; left = a; right = b } in
      add (t 0) (mul (add (t 1) (mul (t 2) (d 1))) (d 0))
  | _ -> builtin_component ctx f loc b 0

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
  | Null, _ -> Literal (F32 0.)

let constant (ty : G.Type.t) (values : G.value list) : W.Expression.t =
  match values with
  | [ v ] -> literal ty v
  | l -> Compose { ty = Types.tr ty; components = List.map (literal ty) l }

let binary_op : string -> W.BinaryOperator.t option = function
  | "EOpAdd" -> Some Add
  | "EOpSub" -> Some Subtract
  | "EOpMul" | "EOpVectorTimesScalar" | "EOpVectorTimesMatrix" | "EOpMatrixTimesVector"
  | "EOpMatrixTimesScalar" | "EOpMatrixTimesMatrix" ->
      Some Multiply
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
  | "EOpMulAssign" | "EOpVectorTimesScalarAssign" | "EOpVectorTimesMatrixAssign"
  | "EOpMatrixTimesScalarAssign" | "EOpMatrixTimesMatrixAssign" ->
      Some Multiply
  | "EOpDivAssign" -> Some Divide
  | "EOpModAssign" -> Some Modulo
  | "EOpAndAssign" -> Some And
  | "EOpInclusiveOrAssign" -> Some InclusiveOr
  | "EOpExclusiveOrAssign" -> Some ExclusiveOr
  | "EOpLeftShiftAssign" -> Some ShiftLeft
  | "EOpRightShiftAssign" -> Some ShiftRight
  | _ -> None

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
  | "EOpDot" -> Some Dot
  | "EOpLength" -> Some Length
  | "EOpNormalize" -> Some Normalize
  | "EOpFma" -> Some Fma
  | "EOpMix" -> Some Mix
  | "EOpStep" -> Some Step
  | "EOpSmoothStep" -> Some SmoothStep
  | "EOpBitCount" -> Some CountOneBits
  | "EOpFindLSB" -> Some FindLsb
  | "EOpFindMSB" -> Some FindMsb
  | "EOpBitFieldExtract" -> Some ExtractBits
  | "EOpBitFieldInsert" -> Some InsertBits
  | "EOpBitFieldReverse" -> Some ReverseBits
  | _ -> None

let atomic_function : string -> W.AtomicFunction.t option = function
  | "EOpAtomicAdd" -> Some Add
  | "EOpAtomicSubtract" -> Some Subtract
  | "EOpAtomicMin" -> Some Min
  | "EOpAtomicMax" -> Some Max
  | "EOpAtomicAnd" -> Some And
  | "EOpAtomicOr" -> Some InclusiveOr
  | "EOpAtomicXor" -> Some ExclusiveOr
  | "EOpAtomicExchange" -> Some (Exchange { compare = None })
  | _ -> None

let is_image_op (op : string) : bool =
  List.exists
    (fun p -> String.starts_with ~prefix:p op)
    [ "EOpImage"; "EOpTexture"; "EOpSparse"; "EOpSubpass"; "EOpFragment" ]

let unknown (args : W.Expression.t list) : W.Expression.t =
  (* Any math function except Min and Max is an unknown value to W_to_imp;
     the reads in [args] are kept. *)
  Math { fun_ = Abs; args }

let rec pointer (ctx : ctx) (f : func) (e : G.node) : W.Expression.t =
  match e with
  | Symbol { id; name; ty; loc; _ } -> (
      match Hashtbl.find_opt ctx.globals id with
      | Some (Memory { name; scalar }) ->
          let t = Types.tr ~loc ty in
          if scalar then Access { base = ident name (Types.one t); index = Literal (I32 0); location = loc }
          else ident name t
      | Some Image -> unsupported loc "image variable"
      | Some (Block _) -> unsupported loc ("whole block " ^ name)
      | Some (Parameter _) -> unsupported loc ("store to constant " ^ name)
      | None -> (
          match Hashtbl.find_opt f.params id with
          | Some v -> var_ident ~kind:(W.IdentKind.FunctionArgument None) v (Types.tr ~loc ty)
          | None ->
              let t = Types.tr ~loc ty in
              var_ident ~kind:W.IdentKind.LocalVariable (local f ~id ~name ~loc t) t))
  | Binary { op = "EOpIndexDirectStruct"; left = Symbol { id; loc = sloc; _ }; right; loc; _ }
    when (match Hashtbl.find_opt ctx.globals id with Some (Block _) -> true | _ -> false) -> (
      match (Hashtbl.find ctx.globals id, right) with
      | Block { prefix; fields }, Constant { values = [ Int k ]; _ } ->
          let field = List.nth fields k in
          let name = member_name prefix field.name in
          let t = Types.tr ~loc:sloc field.ty in
          if G.Type.is_scalar field.ty then
            Access { base = ident name (Types.one t); index = Literal (I32 0); location = loc }
          else ident name t
      | _ -> unsupported loc "block member")
  | Binary { op = "EOpIndexDirectStruct"; left; right = Constant { values = [ Int k ]; _ }; loc; _ } ->
      AccessIndex { base = pointer ctx f left; index = k; location = loc }
  | Binary { op = "EOpIndexDirect" | "EOpIndexIndirect"; left; right; loc; _ } ->
      let base = pointer ctx f left in
      let index = expr ctx f right in
      Access { base; index; location = loc }
  | Binary { op = "EOpVectorSwizzle"; left; right = Aggregate { args = [ Constant { values = [ Int k ]; _ } ]; _ }; loc; _ } ->
      AccessIndex { base = pointer ctx f left; index = k; location = loc }
  | e -> unsupported (G.loc_of e) "assignment target"

and load (p : W.Expression.t) : W.Expression.t =
  match p with Ident _ -> p | _ -> Load p

and expr (ctx : ctx) (f : func) (e : G.node) : W.Expression.t =
  match e with
  | Constant { ty; values; _ } -> constant ty values
  | Symbol { ty; values; loc; id; name } -> (
      match ty.qualifier.builtin with
      | Some b when G.Type.is_scalar ty -> builtin_scalar ctx f loc b
      | Some b when b = "WorkGroupSize" && values <> [] -> constant ty values
      | Some b -> unsupported loc ("whole built-in vector " ^ b)
      | None -> (
          match Hashtbl.find_opt ctx.globals id with
          | Some (Parameter n) -> ident n (Types.tr ~loc ty)
          | _ when values <> [] && Hashtbl.find_opt f.params id = None -> constant ty values
          | Some (Memory _) | None -> load (pointer ctx f e)
          | Some Image -> unsupported loc "image variable"
          | Some (Block _) -> unsupported loc ("whole block " ^ name)))
  | Binary { op = "EOpIndexDirect" | "EOpVectorSwizzle"; left = Symbol { ty = { qualifier = { builtin = Some b; _ }; _ }; _ }; right; loc; _ } -> (
      let k =
        match right with
        | Constant { values = [ Int k ]; _ } -> Some k
        | Aggregate { args = [ Constant { values = [ Int k ]; _ } ]; _ } -> Some k
        | _ -> None
      in
      match k with
      | Some k -> builtin_component ctx f loc b k
      | None -> unsupported loc ("built-in " ^ b ^ " swizzle"))
  | Binary { op = "EOpIndexDirectStruct" | "EOpIndexDirect" | "EOpIndexIndirect"; _ }
  | Binary { op = "EOpVectorSwizzle"; right = Aggregate { args = [ _ ]; _ }; _ } ->
      load (pointer ctx f e)
  | Binary { op = "EOpVectorSwizzle"; left; loc; _ } ->
      unknown [ expr ctx f left ] |> fun e -> ignore loc; e
  | Binary { op; left; right; loc; _ } when compound_op op <> None || op = "EOpAssign" ->
      assign ctx f ~op ~left ~right ~loc;
      load (pointer ctx f left)
  | Binary { op; left; right; loc; _ } -> (
      match binary_op op with
      | Some op -> Binary { op; left = expr ctx f left; right = expr ctx f right }
      | None ->
          if op = "EOpComma" then (
            statement_effects ctx f left;
            expr ctx f right)
          else unsupported loc op)
  | Unary { op; operand; ty; loc } -> (
      match op with
      | "EOpNegative" -> Unary { op = Negate; expr = expr ctx f operand }
      | "EOpLogicalNot" | "EOpVectorLogicalNot" -> Unary { op = LogicalNot; expr = expr ctx f operand }
      | "EOpBitwiseNot" -> Unary { op = BitwiseNot; expr = expr ctx f operand }
      | "EOpConvNumeric" -> (
          let inner = expr ctx f operand in
          match Types.scalar ty.basic with
          | Some s -> As { expr = inner; kind = s.kind; convert = Some s.width }
          | None -> inner)
      | "EOpCopyObject" -> expr ctx f operand
      | "EOpPreIncrement" | "EOpPreDecrement" ->
          increment ctx f ~op ~operand ~loc;
          load (pointer ctx f operand)
      | "EOpPostIncrement" | "EOpPostDecrement" ->
          let p = pointer ctx f operand in
          let t = Types.tr ~loc ty in
          let old = fresh ctx "old" in
          declare_local f old t;
          emit f (Store { pointer = var_ident ~kind:W.IdentKind.LocalVariable old t; value = load p });
          increment ctx f ~op ~operand ~loc;
          var_ident ~kind:W.IdentKind.LocalVariable old t
      | _ -> unknown [ expr ctx f operand ])
  | Selection { cond; then_ = Some a; else_ = Some b; _ } ->
      Select { condition = expr ctx f cond; accept = expr ctx f a; reject = expr ctx f b }
  | Aggregate { op = "EOpFunctionCall"; name = Some name; args; ty; loc; user_defined = true } ->
      let arguments = List.map (expr ctx f) args in
      let function_ = Option.value ~default:name (Hashtbl.find_opt ctx.functions name) in
      if ty.basic = "void" then (
        emit f (Call { function_; arguments; result = None });
        unknown [])
      else
        let t = Types.tr ~loc ty in
        let v = fresh ctx "call" in
        let r : W.Ident.t = { var = v; ty = t; kind = CallResult } in
        emit f (Call { function_; arguments; result = Some r });
        Ident r
  | Aggregate { op; args; ty; loc; _ } when String.starts_with ~prefix:"EOpConstruct" op -> (
      let components = List.map (expr ctx f) args in
      match (components, G.Type.is_scalar ty, Types.scalar ty.basic) with
      | [ c ], true, Some s -> As { expr = c; kind = s.kind; convert = Some s.width }
      | _ -> Compose { ty = Types.tr ~loc ty; components })
  | Aggregate { op; args; ty; loc; _ } when atomic_function op <> None || op = "EOpAtomicCompSwap" -> (
      match args with
      | mem :: rest ->
          let p = pointer ctx f mem in
          let fun_, value =
            match (op, rest) with
            | "EOpAtomicCompSwap", [ cmp; v ] ->
                (W.AtomicFunction.Exchange { compare = Some (expr ctx f cmp) }, expr ctx f v)
            | _, v :: _ -> (Option.get (atomic_function op), expr ctx f v)
            | _ -> unsupported loc op
          in
          let t = Types.tr ~loc ty in
          let r : W.Ident.t = { var = fresh ctx "atomic"; ty = t; kind = AtomicResult { comparison = false } } in
          emit f (Atomic { pointer = p; fun_; value; result = Some r; location = loc });
          Ident r
      | [] -> unsupported loc op)
  | Aggregate { op = "EOpArrayLength"; args = [ a ]; loc; _ } -> (
      match pointer ctx f a with
      | Ident _ as i -> ArrayLength i
      | _ -> unsupported loc "length() of a non-variable array")
  | Aggregate { op; loc; _ } when is_image_op op -> unsupported loc ("image operation " ^ op)
  | Aggregate { op; args; _ } -> (
      let args = List.map (expr ctx f) args in
      match math_function op with
      | Some fun_ -> Math { fun_; args }
      | None -> unknown args)
  | Selection { loc; _ } | Loop { loc; _ } | Branch { loc; _ } | Switch { loc; _ } | Unknown loc ->
      unsupported loc "statement in expression position"

and assign (ctx : ctx) (f : func) ~(op : string) ~(left : G.node) ~(right : G.node) ~loc : unit =
  let value = expr ctx f right in
  let p = pointer ctx f left in
  let value =
    match compound_op op with
    | Some op -> W.Expression.Binary { op; left = load p; right = value }
    | None -> value
  in
  ignore loc;
  emit f (Store { pointer = p; value })

and increment (ctx : ctx) (f : func) ~(op : string) ~(operand : G.node) ~loc : unit =
  let p = pointer ctx f operand in
  let op : W.BinaryOperator.t =
    if op = "EOpPreIncrement" || op = "EOpPostIncrement" then Add else Subtract
  in
  ignore loc;
  emit f (Store { pointer = p; value = Binary { op; left = load p; right = Literal (I32 1) } })

(* Evaluate [e] for its effects (hoisted statements); the value is dropped. *)
and statement_effects (ctx : ctx) (f : func) (e : G.node) : unit =
  match e with
  | Binary { op; left; right; loc; _ } when compound_op op <> None || op = "EOpAssign" ->
      assign ctx f ~op ~left ~right ~loc
  | Unary { op = ("EOpPreIncrement" | "EOpPostIncrement" | "EOpPreDecrement" | "EOpPostDecrement") as op; operand; loc; _ } ->
      increment ctx f ~op ~operand ~loc
  | _ -> ignore (expr ctx f e)

let barrier : W.Statement.t = Barrier { storage = false; work_group = true; sub_group = false }

let rec stmts (ctx : ctx) (f : func) (e : G.node option) : W.Statement.t list =
  match e with None -> [] | Some e -> stmt ctx f e

and stmt (ctx : ctx) (f : func) (e : G.node) : W.Statement.t list =
  match e with
  | Aggregate { op = "EOpSequence" | "EOpScope"; args; _ } -> List.concat_map (stmt ctx f) args
  | Aggregate { op = "EOpBarrier"; _ } -> flush f @ [ barrier ]
  | Aggregate { op; _ }
    when op = "EOpMemoryBarrier" || op = "EOpGroupMemoryBarrier"
         || String.starts_with ~prefix:"EOpMemoryBarrier" op
         || String.starts_with ~prefix:"EOpSubgroupBarrier" op
         || String.starts_with ~prefix:"EOpSubgroupMemoryBarrier" op ->
      flush f
  | Selection { ty = { basic = "void"; _ }; cond; then_; else_; _ } ->
      let condition = expr ctx f cond in
      let pre = flush f in
      let accept = stmts ctx f then_ in
      let reject = stmts ctx f else_ in
      pre @ [ If { condition; accept; reject } ]
  | Loop { test_first; cond; body; incr; _ } ->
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
            let condition = expr ctx f c in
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
      (* A do-while runs its body once before the first test. *)
      if test_first then loop else stmts ctx f body @ loop
  | Branch { op = "EOpBreak"; _ } -> [ Break ]
  | Branch { op = "EOpContinue"; _ } -> [ Continue ]
  | Branch { op = "EOpReturn"; expr = e; _ } ->
      let e = Option.map (expr ctx f) e in
      flush f @ [ Return e ]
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
  let selector = expr ctx f cond in
  let pre = flush f in
  (* glslang wraps the statements of each case in a sequence. *)
  let rec flatten : G.node -> G.node list = function
    | Aggregate { op = "EOpSequence"; args; _ } -> List.concat_map flatten args
    | n -> [ n ]
  in
  let items = match body with Aggregate { op = "EOpSequence"; args; _ } -> args | b -> [ b ] in
  (* Split into groups: (labels, statements), labels = None for default. *)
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
  (* The statements a case runs: its own and the following ones up to a break. *)
  let rec runs = function
    | [] -> []
    | (_, body) :: rest -> if ends_with_break body then drop_break body else body @ runs rest
  in
  let cases = List.mapi (fun i (labels, _) -> (labels, runs (List.filteri (fun j _ -> j >= i) groups))) groups in
  List.iter
    (fun (_, body) -> if List.exists nested_break body then unsupported loc "break inside a switch case")
    cases;
  let test (v : G.node) : W.Expression.t = Binary { op = Equal; left = selector; right = expr ctx f v } in
  let default = List.find_opt (fun (labels, _) -> List.mem None labels) cases in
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

let classify_global (ctx : ctx) (e : G.node) : W.Declaration.t list =
  match e with
  | Symbol { id; name; ty; loc; _ } -> (
      let q = ty.qualifier in
      let binding : W.ResourceBinding.t option =
        match (q.set, q.binding) with
        | _, Some b -> Some { group = Option.value ~default:0 q.set; binding = b }
        | _ -> None
      in
      match q.storage with
      | ("buffer" | "uniform") when G.Type.is_block ty ->
          let prefix = block_prefix name in
          Hashtbl.replace ctx.globals id (Block { prefix; fields = ty.fields });
          let space : W.AddressSpace.t =
            if q.storage = "buffer" then Storage (if q.readonly then ReadOnly else ReadWrite)
            else if q.push_constant then PushConstant
            else Uniform
          in
          List.map
            (fun (fld : G.Type.field) : W.Declaration.t ->
              let t = Types.tr ~loc fld.ty in
              let t = if q.storage = "buffer" && G.Type.is_scalar fld.ty then Types.one t else t in
              { name = member_name prefix fld.name; kind = GlobalVariable { space; binding }; ty = t; init = None })
            ty.fields
      | "uniform" when ty.sampler <> None ->
          Hashtbl.replace ctx.globals id Image;
          []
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

let function_entry (ctx : ctx) ~(local_size : Dim3.t) (e : G.node) (init : W.Statement.t list) :
    W.ProgramEntry.t option =
  match e with
  | Aggregate { op = "EOpFunction"; name = Some mangled; args; ty; loc; _ } ->
      let f =
        { locals = []; local_vars = Hashtbl.create 16; used_names = Hashtbl.create 16;
          params = Hashtbl.create 8; pre = [] }
      in
      let params, body =
        match args with
        | Aggregate { op = "EOpParameters"; args = ps; _ } :: rest -> (ps, rest)
        | rest -> ([], rest)
      in
      let arguments =
        List.filter_map
          (function
            | G.Symbol { id; name; ty; loc; _ } ->
                let v = Variable.make ~name ~location:loc () in
                Hashtbl.add f.params id v;
                Hashtbl.add f.used_names name ();
                Some { W.FunctionArgument.name; ty = Types.tr ~loc ty; binding = None }
            | _ -> None)
          params
      in
      let body = List.concat_map (stmt ctx f) body in
      let name = Option.value ~default:mangled (Hashtbl.find_opt ctx.functions mangled) in
      let result =
        if ty.basic = "void" then None else Some { W.FunctionResult.ty = Types.tr ~loc ty; binding = None }
      in
      if name = "main" then
        let function_ = { W.Function.name; arguments; result; locals = f.locals; body = init @ body } in
        Some (EntryPoint { name; function_; workgroup_size = local_size; stage = Compute })
      else Some (Function { name; arguments; result; locals = f.locals; body })
  | _ -> None

(* Kernel names: the function name before "(", with a suffix when the name is
   overloaded. *)
let name_functions (ctx : ctx) (items : G.node list) : unit =
  let mangled =
    List.filter_map (function G.Aggregate { op = "EOpFunction"; name = Some n; _ } -> Some n | _ -> None) items
  in
  let base n = match String.index_opt n '(' with Some i -> String.sub n 0 i | None -> n in
  List.iter
    (fun n ->
      let b = base n in
      let same = List.filter (fun m -> base m = b) mangled in
      let name =
        if List.length same = 1 then b
        else
          let rec index i = function
            | [] -> 0
            | m :: rest -> if m = n then i else index (i + 1) rest
          in
          b ^ "__" ^ string_of_int (index 0 same)
      in
      Hashtbl.replace ctx.functions n name)
    mangled

let translate (u : G.t) : (W.Program.t, string) result =
  let ctx = { globals = Hashtbl.create 16; functions = Hashtbl.create 8; counter = ref 0 } in
  let items = match u.root with Aggregate { op = "EOpSequence"; args; _ } -> args | r -> [ r ] in
  let linker, items =
    List.partition (function G.Aggregate { op = "EOpLinkerObjects"; _ } -> true | _ -> false) items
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
    (* Global initializers run at the start of main. *)
    let init =
      let f =
        { locals = []; local_vars = Hashtbl.create 4; used_names = Hashtbl.create 4;
          params = Hashtbl.create 1; pre = [] }
      in
      List.concat_map (stmt ctx f) inits
    in
    let local_size =
      match u.local_size with [ x; y; z ] -> Dim3.make ~x ~y ~z () | _ -> Dim3.one
    in
    let entries = List.filter_map (fun e -> function_entry ctx ~local_size e init) functions in
    Ok (List.map (fun d -> W.ProgramEntry.Declaration d) declarations @ entries)
  with Unsupported (msg, loc) ->
    Error (Printf.sprintf "%s: unsupported GLSL: %s" (Location.to_string loc) msg)
