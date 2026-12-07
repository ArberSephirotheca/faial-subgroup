(* Subgroup/matrix extraction from W_lang (the GLSL front end's output, see
   G_to_w) for the Vulkan target.

   A kernel that reaches a subgroup barrier or a subgroup collective, directly
   or through a helper, becomes a [Subgroup_builder.subgroup_kernel]; any
   other kernel stays on the ordinary route. The walk inlines helpers and
   gives every local its value as an expression of the inputs (thread and
   block variables, subgroup built-ins, kernel parameters) and of fresh
   unknowns, so a condition or an index never names a local:

   - A memory load, an atomic, a non-modeled math function, a collective
     result, and a local read before it is set are fresh unknowns. A local
     that a loop sets is a fresh unknown in the loop and after it.
   - Each site and memory effect carries the conditions around it, and the
     conditions under which no earlier statement left the block (a [return],
     [break], or [continue] in a branch).
   - A name is uniform in a subgroup when it is a block variable, a kernel
     parameter, gl_SubgroupID, gl_SubgroupSize, or gl_NumSubgroups; a loop
     unknown when every subgroup member runs the same iterations and sets it
     to uniform values; a reduction, vote, or ballot result reached under
     uniform control. Anything else, gl_SubgroupInvocationID first, differs.
   - A loop with a [break] or [return] under control that is not uniform in
     the subgroup puts every site in it under an unknown condition: in a
     later iteration only part of the subgroup may be there. *)
open Protocols
module SM = Subgroup_matrix
module B = Subgroup_builder
module W = W_lang
module StringMap = Stage0.Common.StringMap
module StringSet = Stage0.Common.StringSet

exception Unsupported of string

let unsupported (msg : string) = raise (Unsupported msg)

type value = N of Exp.nexp | Bv of Exp.bexp

let to_n : value -> Exp.nexp = function N n -> n | Bv b -> Exp.CastInt b
let to_b : value -> Exp.bexp = function Bv b -> b | N n -> Exp.CastBool n

(* ---- Conditions with true and false folded ---- *)

let is_true = function Exp.Bool true -> true | _ -> false
let is_false = function Exp.Bool false -> true | _ -> false

let band (a : Exp.bexp) (b : Exp.bexp) : Exp.bexp =
  if is_true a then b
  else if is_true b then a
  else if is_false a || is_false b then Exp.Bool false
  else Exp.b_and a b

let bor (a : Exp.bexp) (b : Exp.bexp) : Exp.bexp =
  if is_false a then b
  else if is_false b then a
  else if is_true a || is_true b then Exp.Bool true
  else Exp.b_or a b

let bnot : Exp.bexp -> Exp.bexp = function
  | Exp.Bool b -> Exp.Bool (not b)
  | b -> Exp.b_not b

(* A value grows with each branch that sets it; past this many nodes it is a
   fresh unknown instead. *)
let max_nodes = 512

let rec n_size : Exp.nexp -> int = function
  | Exp.Num _ | Exp.Var _ -> 1
  | Exp.Unary (_, e) -> 1 + n_size e
  | Exp.Binary (_, a, b) -> 1 + n_size a + n_size b
  | Exp.NIf (c, a, b) -> 1 + b_size c + n_size a + n_size b
  | Exp.NCall (_, l) -> List.fold_left (fun n e -> n + n_size e) 1 l
  | Exp.Convert { arg; _ } -> 1 + n_size arg
  | Exp.CastInt b -> 1 + b_size b
  | Exp.ReadResult _ -> 1

and b_size : Exp.bexp -> int = function
  | Exp.Bool _ -> 1
  | Exp.NRel (_, a, b) -> 1 + n_size a + n_size b
  | Exp.BRel (_, a, b) -> 1 + b_size a + b_size b
  | Exp.BNot b -> 1 + b_size b
  | Exp.Pred (_, l) | Exp.Distinct l ->
      List.fold_left (fun n e -> n + n_size e) 1 l
  | Exp.CastBool n | Exp.IsThreadUnif n -> 1 + n_size n
  | Exp.AtomicResult _ -> 1

let value_size : value -> int = function N n -> n_size n | Bv b -> b_size b

(* ---- Uniformity: every name is uniform and nothing is opaque ---- *)

let rec n_uniform (u : Variable.Set.t) : Exp.nexp -> bool = function
  | Exp.Num _ -> true
  | Exp.Var x -> Variable.Set.mem x u
  | Exp.Unary (_, e) | Exp.Convert { arg = e; _ } -> n_uniform u e
  | Exp.Binary (_, a, b) -> n_uniform u a && n_uniform u b
  | Exp.NIf (c, a, b) -> b_uniform u c && n_uniform u a && n_uniform u b
  | Exp.CastInt b -> b_uniform u b
  | Exp.NCall _ | Exp.ReadResult _ -> false

and b_uniform (u : Variable.Set.t) : Exp.bexp -> bool = function
  | Exp.Bool _ -> true
  | Exp.NRel (_, a, b) -> n_uniform u a && n_uniform u b
  | Exp.BRel (_, a, b) -> b_uniform u a && b_uniform u b
  | Exp.BNot b -> b_uniform u b
  | Exp.CastBool n -> n_uniform u n
  | Exp.Distinct l -> List.for_all (n_uniform u) l
  | Exp.Pred _ | Exp.AtomicResult _ | Exp.IsThreadUnif _ -> false

let value_uniform (u : Variable.Set.t) : value -> bool = function
  | N n -> n_uniform u n
  | Bv b -> b_uniform u b

(* ---- The program ---- *)

type program = {
  functions : W.Function.t StringMap.t;
  memory : StringSet.t;  (** storage and workgroup globals *)
  parameters : Variable.Set.t;  (** uniform, push-constant, and override names *)
  target_config : SM.Target_config.t;
  counter : int ref;
}

let builtin_names : Variable.t list =
  Variable.tid_list @ Variable.bid_list @ Variable.bdim_list @ Variable.gdim_list
  @ SM.Target_config.
      [ subgroup_id_var; subgroup_lane_var; subgroup_size_var; num_subgroups_var ]

let is_builtin (x : Variable.t) : bool = List.exists (Variable.equal x) builtin_names

(* The same in every invocation of the workgroup. *)
let workgroup_uniform (p : program) : Variable.Set.t =
  Variable.Set.of_list (Variable.bid_list @ Variable.bdim_list @ Variable.gdim_list)
  |> Variable.Set.union p.parameters

(* The same in every invocation of a subgroup. *)
let subgroup_uniform (p : program) : Variable.Set.t =
  workgroup_uniform p
  |> Variable.Set.union
       (Variable.Set.of_list
          SM.Target_config.[ subgroup_id_var; subgroup_size_var; num_subgroups_var ])

let program_of (target_config : SM.Target_config.t) (prog : W.Program.t) : program =
  List.fold_left
    (fun p -> function
      | W.ProgramEntry.Function f -> { p with functions = StringMap.add f.name f p.functions }
      | W.ProgramEntry.EntryPoint _ -> p
      | W.ProgramEntry.Declaration { name; kind; _ } -> (
          match kind with
          | GlobalVariable { space = Storage _ | WorkGroup | Handle; _ } ->
              { p with memory = StringSet.add name p.memory }
          | GlobalVariable { space = Uniform | PushConstant; _ } | Override _ | Constant ->
              { p with parameters = Variable.Set.add (Variable.from_name name) p.parameters }
          | GlobalVariable { space = Function | Private; _ } -> p))
    {
      functions = StringMap.empty;
      memory = StringSet.empty;
      parameters = Variable.Set.empty;
      target_config;
      counter = ref 0;
    }
    prog

(* ---- The walk ---- *)

type state = {
  b : B.t;  (** [b.uniform_vars]: the inputs uniform in a subgroup here *)
  env : value Variable.Map.t;
  loop_base : int option;  (** control depth at the innermost loop *)
  func_base : int;  (** control depth at the function being inlined *)
  break_divergent : bool;  (** a break of this loop under divergent control *)
  return_divergent : bool;  (** a return under divergent control *)
  continued : bool;  (** this loop has a [continue] *)
  in_loop_return : bool;  (** a return inside a loop of this function *)
  returns_rev : (Exp.bexp * value) list;  (** path condition, value *)
  active : StringSet.t;  (** functions being inlined *)
  facts : Exp.bexp list;  (** facts for memory effects (iteration counts) *)
}

(* How a statement ends: [fall] when it runs on to the next statement,
   [cont] when it ends the loop body through [continue]. *)
type flow = { fall : Exp.bexp; cont : Exp.bexp }

let falls : flow = { fall = Exp.Bool true; cont = Exp.Bool false }
let jumps : flow = { fall = Exp.Bool false; cont = Exp.Bool false }

let fresh (p : program) (base : string) : Variable.t =
  incr p.counter;
  Variable.from_name (Printf.sprintf "%s@%d" base !(p.counter))

let add_uniform (x : Variable.t) (st : state) : state =
  { st with b = { st.b with uniform_vars = Variable.Set.add x st.b.uniform_vars } }

(* A fresh unknown, uniform in a subgroup when [uniform]. *)
let unknown (p : program) ?(uniform = false) (st : state) (base : string) : state * value =
  let x = fresh p base in
  let st = if uniform then add_uniform x st else st in
  (st, N (Exp.Var x))

let is_uniform (st : state) (v : value) : bool = value_uniform st.b.uniform_vars v

let depth (st : state) : int = List.length st.b.control_stack

(* The conditions pushed since depth [base], outermost first. *)
let conditions_since (st : state) (base : int) : Exp.bexp list =
  let n = depth st - base in
  List.filteri (fun i _ -> i < n) st.b.control_stack |> List.rev

let push (c : Exp.bexp) (st : state) : state =
  { st with b = { st.b with control_stack = c :: st.b.control_stack } }

let pop (st : state) : state =
  match st.b.control_stack with
  | _ :: rest -> { st with b = { st.b with control_stack = rest } }
  | [] -> failwith "W_subgroup_source: empty control stack"

(* [c], or a fresh unknown when it is too large; for a control condition. *)
let small_condition (p : program) (st : state) (c : Exp.bexp) : state * Exp.bexp =
  if b_size c <= max_nodes then (st, c)
  else
    let st, v = unknown p ~uniform:(b_uniform st.b.uniform_vars c) st "cond" in
    (st, to_b v)

let normalize : Exp.bexp -> Exp.bexp =
  B.normalize_solver_bexp ~constants:Variable.Map.empty

(* ---- Expressions ---- *)

let n_binary (op : N_binary.t) (a : value) (b : value) : value =
  N (Exp.Binary (op, to_n a, to_n b))

let n_rel (op : N_rel.t) (a : value) (b : value) : value = Bv (Exp.NRel (op, to_n a, to_n b))

let signed = Signedness.Signed

(* The array and indices of a memory location: an access chain on a storage
   or workgroup global. *)
let rec access_chain (p : program) (e : W.Expression.t) :
    (Variable.t * W.Expression.t list * Stage0.Location.t option) option =
  match e with
  | Access { base; index; location } ->
      Option.map
        (fun (a, l, loc) -> (a, l @ [ index ], Some (Option.value loc ~default:location)))
        (access_chain p base)
  | AccessIndex { base; index; location } ->
      Option.map
        (fun (a, l, loc) ->
          (a, l @ [ W.Expression.Literal (I32 index) ], Some (Option.value loc ~default:location)))
        (access_chain p base)
  | Ident { var; kind = GlobalVariable; _ } when StringSet.mem (Variable.name var) p.memory ->
      Some (var, [], None)
  | _ -> None

let rec eval (p : program) (st : state) (e : W.Expression.t) : state * value =
  match e with
  | Literal l -> (
      match l with
      | U32 n | I32 n | U64 n | I64 n | AbstractInt n -> (st, N (Exp.Num n))
      | Bool b -> (st, Bv (Exp.Bool b))
      | F32 _ | F64 _ | AbstractFloat _ ->
          (* A float constant: the same in every invocation. *)
          unknown p ~uniform:true st "float")
  | Ident i -> ident p st i
  | Load inner -> (
      match access_chain p inner with
      | Some (array, index, location) ->
          let st = memory_effect p st ~kind:B.Ordinary_read ~mode:Access.Mode.Read ~array ~index ~location in
          unknown p st "load"
      | None -> eval p st inner)
  | Binary { op; left; right } -> (
      let st, a = eval p st left in
      let st, b = eval p st right in
      let open N_binary in
      match op with
      | Add -> (st, n_binary (Plus signed) a b)
      | Subtract -> (st, n_binary (Minus signed) a b)
      | Multiply -> (st, n_binary (Mult signed) a b)
      | Divide -> (st, n_binary (Div signed) a b)
      | Modulo -> (st, n_binary (Mod signed) a b)
      | Equal -> (st, n_rel N_rel.Eq a b)
      | NotEqual -> (st, n_rel N_rel.Neq a b)
      | Less -> (st, n_rel (N_rel.Lt signed) a b)
      | LessEqual -> (st, n_rel (N_rel.Le signed) a b)
      | Greater -> (st, n_rel (N_rel.Gt signed) a b)
      | GreaterEqual -> (st, n_rel (N_rel.Ge signed) a b)
      | And -> (st, n_binary BitAnd a b)
      | ExclusiveOr -> (st, n_binary BitXOr a b)
      | InclusiveOr -> (st, n_binary BitOr a b)
      | LogicalAnd -> (st, Bv (Exp.b_and (to_b a) (to_b b)))
      | LogicalOr -> (st, Bv (Exp.b_or (to_b a) (to_b b)))
      | ShiftLeft -> (st, n_binary LeftShift a b)
      | ShiftRight -> (st, n_binary (RightShift signed) a b))
  | Unary { op; expr } -> (
      let st, a = eval p st expr in
      match op with
      | Negate -> (st, N (Exp.Unary (N_unary.Negate, to_n a)))
      | LogicalNot -> (st, Bv (Exp.b_not (to_b a)))
      | BitwiseNot -> (st, N (Exp.Unary (N_unary.BitNot, to_n a))))
  | Select { condition; accept; reject } -> (
      let st, c = eval p st condition in
      let st, a = eval p st accept in
      let st, b = eval p st reject in
      match (a, b) with
      | Bv a, Bv b -> (st, Bv (Exp.b_or (Exp.b_and (to_b c) a) (Exp.b_and (Exp.b_not (to_b c)) b)))
      | _ -> (st, N (Exp.NIf (to_b c, to_n a, to_n b))))
  | As { expr; _ } -> eval p st expr
  | Math { fun_ = (Min | Max) as fun_; args = [ a; b ] } ->
      let st, a = eval p st a in
      let st, b = eval p st b in
      let a = to_n a and b = to_n b in
      let lt = Exp.NRel (N_rel.Lt signed, a, b) in
      (st, N (if fun_ = Min then Exp.NIf (lt, a, b) else Exp.NIf (lt, b, a)))
  | Uninterpreted { name; args; _ } ->
      let st, args = eval_list p st args in
      (st, N (Exp.NCall (name, List.map to_n args)))
  | ArrayLength (Ident { var; _ }) ->
      (* A run-time array length is a launch constant. *)
      (st, N (Exp.Var (Variable.add_suffix ".len" var)))
  | Math { args = l; _ } | Compose { components = l; _ } ->
      let st, _ = eval_list p st l in
      unknown p st "value"
  | Splat { value = e; _ }
  | Relational { argument = e; _ }
  | Derivative { expr = e; _ }
  | Swizzle { vector = e; _ }
  | ArrayLength e ->
      let st, _ = eval p st e in
      unknown p st "value"
  | ZeroValue _ -> (st, N (Exp.Num 0))
  | Access _ | AccessIndex _ -> (
      (* A location used as a value, or a component of a local. *)
      match access_chain p e with
      | Some _ -> unsupported ("memory location as a value: " ^ W.Expression.to_string e)
      | None -> unknown p st "value")
  | ImageSample _ | ImageLoad _ | ImageQuery _ ->
      unsupported ("image expression: " ^ W.Expression.to_string e)

and eval_list (p : program) (st : state) (l : W.Expression.t list) : state * value list =
  List.fold_left
    (fun (st, acc) e ->
      let st, v = eval p st e in
      (st, acc @ [ v ]))
    (st, []) l

and ident (p : program) (st : state) (i : W.Ident.t) : state * value =
  match Variable.Map.find_opt i.var st.env with
  | Some v -> (st, v)
  | None -> (
      match i.kind with
      | GlobalVariable when is_builtin i.var -> (st, N (Exp.Var (Variable.clear_location i.var)))
      | GlobalVariable | Override | Constant when Variable.Set.mem i.var p.parameters ->
          (st, N (Exp.Var (Variable.clear_location i.var)))
      | _ ->
          (* Read before it is set, or not modeled: an unknown, the same in
             every later read. *)
          let st, v = unknown p st (Variable.name i.var) in
          ({ st with env = Variable.Map.add i.var v st.env }, v))

(* An ordinary memory effect at the current control. *)
and memory_effect (p : program) (st : state) ~(kind : B.ordinary_memory_kind) ~(mode : Access.Mode.t)
    ~(array : Variable.t) ~(index : W.Expression.t list) ~(location : Stage0.Location.t option) :
    state =
  let st, index = eval_list p st index in
  let location = Option.value location ~default:Stage0.Location.empty in
  let array = Variable.set_location location (Variable.clear_location array) in
  let index = List.map (fun v -> B.normalize_solver_nexp ~constants:Variable.Map.empty (to_n v)) index in
  let access = Access.make ~array ~index ~mode in
  {
    st with
    b =
      B.record_ordinary_memory_effect ~guards:(List.map normalize st.facts) ~normalize ~kind
        ~access ~location st.b;
  }

(* ---- Statements ---- *)

let literal_payload (e : W.Expression.t) : int option =
  let rec strip : W.Expression.t -> W.Expression.t = function As { expr; _ } -> strip expr | e -> e in
  match strip e with Literal l -> W.Literal.to_int l | _ -> None

let atomic_operation (fun_ : W.AtomicFunction.t) (value : Exp.nexp) (compare : Exp.nexp option) :
    Exp.nexp Atomic.Operation.t =
  match fun_ with
  | Exchange { compare = Some _ } -> CAS { expected = compare; new_val = Some value }
  | Exchange { compare = None } -> Exch (Some value)
  | Add -> Add (Some value)
  | Subtract -> Sub (Some value)
  | And -> And (Some value)
  | ExclusiveOr -> Xor (Some value)
  | InclusiveOr -> Or (Some value)
  | Min -> Min (Some value)
  | Max -> Max (Some value)

(* "@subgroupAdd12" names a collective's result; its site is "subgroupAdd". *)
let collective_label (result : Variable.t) : string =
  let name = Variable.name result in
  let name = if String.starts_with ~prefix:"@" name then String.sub name 1 (String.length name - 1) else name in
  let rec drop_digits i = if i > 0 && name.[i - 1] >= '0' && name.[i - 1] <= '9' then drop_digits (i - 1) else i in
  match String.sub name 0 (drop_digits (String.length name)) with "" -> "subgroup" | s -> s

(* The locals a statement sets. *)
let rec assigned (acc : Variable.Set.t) : W.Statement.t -> Variable.Set.t = function
  | Store { pointer = Ident { var; _ }; _ } | Let { var; _ } -> Variable.Set.add var acc
  | Block l -> List.fold_left assigned acc l
  | If { accept; reject; _ } -> List.fold_left assigned (List.fold_left assigned acc accept) reject
  | Switch { cases; _ } ->
      List.fold_left (fun acc (c : W.Statement.switch_case) -> List.fold_left assigned acc c.body) acc cases
  | Loop { body; continuing; _ } -> List.fold_left assigned (List.fold_left assigned acc body) continuing
  | Atomic { result = Some r; _ } | Call { result = Some r; _ } | WorkGroupUniformLoad { result = r; _ } ->
      Variable.Set.add r.var acc
  | SubgroupBallot { result; _ } | SubgroupGather { result; _ } | SubgroupCollectiveOperation { result; _ } ->
      Variable.Set.add result.var acc
  | Store _ | ImageStore _ | Atomic _ | Call _ | Break | Continue | Return _ | Kill | Barrier _ -> acc

(* Whether [f] reaches a subgroup barrier or collective. *)
let rec reaches_subgroup (p : program) (visited : StringSet.t) (l : W.Statement.t list) : bool =
  List.exists
    (function
      | W.Statement.Barrier { sub_group = true; _ }
      | SubgroupBallot _ | SubgroupGather _ | SubgroupCollectiveOperation _ ->
          true
      | Block l -> reaches_subgroup p visited l
      | If { accept; reject; _ } -> reaches_subgroup p visited accept || reaches_subgroup p visited reject
      | Switch { cases; _ } ->
          List.exists (fun (c : W.Statement.switch_case) -> reaches_subgroup p visited c.body) cases
      | Loop { body; continuing; _ } -> reaches_subgroup p visited body || reaches_subgroup p visited continuing
      | Call { function_; _ } when not (StringSet.mem function_ visited) -> (
          match StringMap.find_opt function_ p.functions with
          | Some f -> reaches_subgroup p (StringSet.add function_ visited) f.body
          | None -> false)
      | _ -> false)
    l

let bind (x : Variable.t) (v : value) (st : state) : state = { st with env = Variable.Map.add x v st.env }

(* Whether [e] has the same value in every iteration of a loop that sets
   [set]: no local of [set], no memory read, no call. *)
let rec invariant (set : Variable.Set.t) (e : W.Expression.t) : bool =
  match e with
  | Literal _ | ZeroValue _ -> true
  | Ident { var; _ } -> not (Variable.Set.mem var set)
  | Binary { left; right; _ } -> invariant set left && invariant set right
  | Unary { expr; _ } | As { expr; _ } -> invariant set expr
  | Select { condition; accept; reject } ->
      invariant set condition && invariant set accept && invariant set reject
  | _ -> false

(* A local that only the loop's continuing block steps, once per iteration
   and unconditionally, by an invariant amount: [x = x + c] or [x = x - c].
   Its value in iteration k (from 0) is its entry value plus k * c. *)
let induction_step (set : Variable.Set.t) ~(body : W.Statement.t list)
    ~(continuing : W.Statement.t list) (x : Variable.t) : (bool * W.Expression.t) option =
  if Variable.Set.mem x (List.fold_left assigned Variable.Set.empty body) then None
  else
    let steps =
      List.filter_map
        (function
          | W.Statement.Store { pointer = Ident { var; _ }; value } when Variable.equal var x -> Some (Some value)
          | s when Variable.Set.mem x (assigned Variable.Set.empty s) -> Some None
          | _ -> None)
        continuing
    in
    let is_x = function W.Expression.Ident { var; _ } -> Variable.equal var x | _ -> false in
    match steps with
    | [ Some (Binary { op = Add; left; right }) ] when is_x left && invariant set right -> Some (true, right)
    | [ Some (Binary { op = Add; left; right }) ] when is_x right && invariant set left -> Some (true, left)
    | [ Some (Binary { op = Subtract; left; right }) ] when is_x left && invariant set right ->
        Some (false, right)
    | _ -> None

(* Join the values of two branches under [c]. *)
let join_env (p : program) (st : state) (c : Exp.bexp) ~(entry : value Variable.Map.t)
    ~(accept : value Variable.Map.t * flow) ~(reject : value Variable.Map.t * flow) : state =
  let env1, f1 = accept and env2, f2 = reject in
  let keys =
    Variable.Map.fold (fun x _ s -> Variable.Set.add x s) env1 Variable.Set.empty
    |> Variable.Map.fold (fun x _ s -> Variable.Set.add x s) env2
  in
  Variable.Set.fold
    (fun x st ->
      let v1 = Variable.Map.find_opt x env1 and v2 = Variable.Map.find_opt x env2 in
      if v1 = v2 then match v1 with Some v -> bind x v st | None -> st
      else if is_false f1.fall then (match v2 with Some v -> bind x v st | None -> st)
      else if is_false f2.fall then (match v1 with Some v -> bind x v st | None -> st)
      else
        let side st = function
          | Some v -> (st, v)
          | None ->
              (* Set in one branch only: unknown on the other. *)
              let st, v = unknown p st (Variable.name x) in
              ignore entry;
              (st, v)
        in
        let st, a = side st v1 in
        let st, b = side st v2 in
        let v =
          match (a, b) with
          | Bv a, Bv b -> Bv (Exp.b_or (Exp.b_and c a) (Exp.b_and (Exp.b_not c) b))
          | _ -> N (Exp.NIf (c, to_n a, to_n b))
        in
        if value_size v <= max_nodes then bind x v st
        else
          let st, u = unknown p ~uniform:(is_uniform st v) st (Variable.name x) in
          bind x u st)
    keys { st with env = Variable.Map.empty }

let rec block (p : program) (st : state) (l : W.Statement.t list) : state * flow =
  let rec go st (flow : flow) pushed = function
    | [] -> (st, flow, pushed)
    | s :: rest ->
        let st, f = stmt p st s in
        let flow = { fall = band flow.fall f.fall; cont = bor flow.cont (band flow.fall f.cont) } in
        if is_false f.fall then (st, flow, pushed)
        else if is_true f.fall then go st flow pushed rest
        else
          let st, c = small_condition p st f.fall in
          go (push c st) flow (pushed + 1) rest
  in
  let st, flow, pushed = go st falls 0 l in
  let st = List.fold_left (fun st _ -> pop st) st (List.init pushed Fun.id) in
  (st, flow)

and stmt (p : program) (st : state) (s : W.Statement.t) : state * flow =
  match s with
  | Block l -> block p st l
  | Let { var; value; _ } | Store { pointer = Ident { var; _ }; value } ->
      let st, v = eval p st value in
      (bind var v st, falls)
  | Store { pointer; value } -> (
      match access_chain p pointer with
      | Some (array, index, location) ->
          let st, _ = eval p st value in
          ( memory_effect p st ~kind:B.Ordinary_write
              ~mode:(Access.Mode.Write (literal_payload value))
              ~array ~index ~location,
            falls )
      | None -> unsupported ("store to " ^ W.Expression.to_string pointer))
  | Atomic { pointer; fun_; value; result; location } -> (
      match access_chain p pointer with
      | Some (array, index, _) ->
          let st, v = eval p st value in
          let st, compare =
            match fun_ with
            | Exchange { compare = Some c } ->
                let st, c = eval p st c in
                (st, Some (to_n c))
            | _ -> (st, None)
          in
          let atomic : Exp.nexp Atomic.t =
            { operation = atomic_operation fun_ (to_n v) compare; scope = Atomic.Scope.Device; location = Some location }
          in
          let st =
            memory_effect p st ~kind:B.Ordinary_atomic ~mode:(Access.Mode.Atomic atomic) ~array ~index
              ~location:(Some location)
          in
          let st =
            match result with
            | Some r ->
                let st, v = unknown p st (Variable.name r.var) in
                bind r.var v st
            | None -> st
          in
          (st, falls)
      | None -> unsupported ("atomic on " ^ W.Expression.to_string pointer))
  | If { condition; accept; reject } ->
      let st, c = eval p st condition in
      let st, c = small_condition p st (to_b c) in
      let entry = st.env in
      let st1, f1 = block p (push c st) accept in
      let env1 = st1.env in
      let st2, f2 = block p (push (bnot c) { (pop st1) with env = entry }) reject in
      let env2 = st2.env in
      let st = pop st2 in
      let st = join_env p st c ~entry ~accept:(env1, f1) ~reject:(env2, f2) in
      (* (c && x) || (!c && x) is x. *)
      let either a b = if a = b then a else bor (band c a) (band (bnot c) b) in
      (st, { fall = either f1.fall f2.fall; cont = either f1.cont f2.cont })
  | Loop { body; continuing; break_if } -> loop p st ~body ~continuing ~break_if
  | Break ->
      let st =
        match st.loop_base with
        | Some base when not (List.for_all (b_uniform st.b.uniform_vars) (conditions_since st base)) ->
            { st with break_divergent = true }
        | _ -> st
      in
      (st, jumps)
  | Continue -> ({ st with continued = true }, { fall = Exp.Bool false; cont = Exp.Bool true })
  | Return e ->
      let st, v =
        match e with
        | Some e ->
            let st, v = eval p st e in
            (st, Some v)
        | None -> (st, None)
      in
      let path = conditions_since st st.func_base in
      let divergent = not (List.for_all (b_uniform st.b.uniform_vars) path) in
      let st =
        {
          st with
          return_divergent = st.return_divergent || divergent;
          in_loop_return = st.in_loop_return || Option.is_some st.loop_base;
          returns_rev =
            (match v with
            | Some v -> (List.fold_left band (Exp.Bool true) path, v) :: st.returns_rev
            | None -> st.returns_rev);
        }
      in
      (st, jumps)
  | Kill ->
      if not (StringSet.is_empty st.active) then
        unsupported "an invocation terminated in a helper";
      stmt p st (Return None)
  | Barrier { work_group = true; _ } | Barrier { storage = true; _ } ->
      let site, b = B.make_site st.b ~label:"barrier" () in
      let b = b |> B.record_site_control site |> B.add_stmt (SM.Stmt.workgroup_barrier site) |> B.enter_workgroup_phase in
      ({ st with b }, falls)
  | Barrier { sub_group = true; _ } ->
      let site, b = B.make_site st.b ~label:"subgroupBarrier" () in
      let b =
        b |> B.record_site_control site |> B.add_stmt (SM.Stmt.subgroup_barrier site) |> B.enter_subgroup_phase site
      in
      ({ st with b }, falls)
  | Barrier _ -> (st, falls)
  | SubgroupBallot { result; predicate } ->
      let st, predicate =
        match predicate with
        | Some e ->
            let st, v = eval p st e in
            (st, Some (to_b v))
        | None -> (st, None)
      in
      collective p st ~result:result.var ~uniform_result:true (fun r ->
          SM.Collective.Ballot_payload { result = r; predicate })
  | SubgroupGather { mode; argument; result } ->
      let st, argument = operand p st argument in
      let st, mode =
        let lane st e =
          let st, v = eval p st e in
          (st, to_n v)
        in
        match mode with
        | BroadcastFirst -> (st, SM.Collective.Broadcast_first)
        | Broadcast e ->
            let st, e = lane st e in
            (st, SM.Collective.Broadcast e)
        | Shuffle e ->
            let st, e = lane st e in
            (st, SM.Collective.Shuffle e)
        | ShuffleDown e ->
            let st, e = lane st e in
            (st, SM.Collective.Shuffle_down e)
        | ShuffleUp e ->
            let st, e = lane st e in
            (st, SM.Collective.Shuffle_up e)
        | ShuffleXor e ->
            let st, e = lane st e in
            (st, SM.Collective.Shuffle_xor e)
      in
      (* The subgroup check takes a gather's result to differ between
         invocations. *)
      collective p st ~result:result.var ~uniform_result:false (fun r ->
          SM.Collective.Gather_payload { mode; argument; result = r })
  | SubgroupCollectiveOperation { op; collective_op; argument; result } ->
      let st, argument = operand p st argument in
      let op : SM.Collective.subgroup_operation =
        match op with
        | All -> All | Any -> Any | Add -> Add | Mul -> Mul | Min -> Min | Max -> Max
        | And -> And | Or -> Or | Xor -> Xor
      in
      let collective_op : SM.Collective.operation =
        match collective_op with
        | Reduce -> Reduce
        | InclusiveScan -> Inclusive_scan
        | ExclusiveScan -> Exclusive_scan
      in
      collective p st ~result:result.var ~uniform_result:(collective_op = Reduce) (fun r ->
          SM.Collective.Operation_payload { op; collective_op; argument; result = r })
  | Call { function_; arguments; result } -> call p st ~function_ ~arguments ~result
  | Switch _ -> unsupported "switch"
  | ImageStore _ -> unsupported "image store"
  | WorkGroupUniformLoad _ -> unsupported "workgroupUniformLoad"

and operand (p : program) (st : state) (e : W.Expression.t) : state * SM.Collective.operand =
  let st, v = eval p st e in
  match v with N n -> (st, SM.Collective.Numeric n) | Bv b -> (st, SM.Collective.Bool b)

(* A collective site. Its result is a fresh unknown, uniform in the subgroup
   for a reduction, vote, or ballot that the whole subgroup reaches (the
   control is uniform); a gather, a scan, or partial participation differs. *)
and collective (p : program) (st : state) ~(result : Variable.t) ~(uniform_result : bool)
    (payload : Variable.t -> SM.Collective.payload) : state * flow =
  let label = collective_label result in
  let r = fresh p label in
  let site, b = B.make_site st.b ?location:(Variable.location_opt result) ~label () in
  let b = B.record_site_control site b in
  let b = B.add_stmt (SM.Stmt.Subgroup_collective (SM.Collective.make site (payload r))) b in
  let st = { st with b } in
  let full = List.for_all (b_uniform st.b.uniform_vars) st.b.control_stack in
  let st = if uniform_result && full then add_uniform r st else st in
  (bind result (N (Exp.Var r)) st, falls)

and call (p : program) (st : state) ~(function_ : string) ~(arguments : W.Expression.t list)
    ~(result : W.Ident.t option) : state * flow =
  let f =
    match StringMap.find_opt function_ p.functions with
    | Some f -> f
    | None -> unsupported ("call to undefined function " ^ function_)
  in
  if StringSet.mem function_ st.active then unsupported ("recursive call to " ^ function_);
  let st, args = eval_list p st arguments in
  if List.length args <> List.length f.arguments then unsupported ("arity of a call to " ^ function_);
  let env =
    List.fold_left2
      (fun env (a : W.FunctionArgument.t) v -> Variable.Map.add (Variable.from_name a.name) v env)
      Variable.Map.empty f.arguments args
  in
  let caller = st in
  let st =
    {
      st with
      env;
      loop_base = None;
      func_base = depth st;
      break_divergent = false;
      return_divergent = false;
      continued = false;
      in_loop_return = false;
      returns_rev = [];
      active = StringSet.add function_ st.active;
    }
  in
  let st = locals p st f.locals in
  let st, flow = block p st f.body in
  (* The value: each return's value under its path condition, which the
     earlier returns exclude; unknown after a return in a loop or when no
     return is certain. *)
  let st, value =
    match (List.rev st.returns_rev, st.in_loop_return) with
    | [], _ | _, true -> unknown p st "call"
    | returns, false ->
        let rec chain = function
          | [] -> None
          | [ (_, v) ] when is_false flow.fall -> Some v
          | (c, v) :: rest -> (
              match chain rest with
              | Some r -> Some (match (v, r) with Bv a, Bv b -> Bv (Exp.b_or (Exp.b_and c a) (Exp.b_and (Exp.b_not c) b)) | _ -> N (Exp.NIf (c, to_n v, to_n r)))
              | None -> None)
        in
        (match chain returns with
        | Some v when value_size v <= max_nodes -> (st, v)
        | Some _ | None -> unknown p st "call")
  in
  let st =
    {
      st with
      env = caller.env;
      loop_base = caller.loop_base;
      func_base = caller.func_base;
      break_divergent = caller.break_divergent;
      return_divergent = caller.return_divergent;
      continued = caller.continued;
      in_loop_return = caller.in_loop_return;
      returns_rev = caller.returns_rev;
      active = caller.active;
    }
  in
  let st = match result with Some r -> bind r.var value st | None -> st in
  (st, falls)

and locals (p : program) (st : state) (l : W.LocalDeclaration.t list) : state =
  List.fold_left
    (fun st (d : W.LocalDeclaration.t) ->
      match d.init with
      | Some e ->
          let st, v = eval p st e in
          bind d.var v st
      | None -> st)
    st l

and loop (p : program) (st : state) ~(body : W.Statement.t list) ~(continuing : W.Statement.t list)
    ~(break_if : W.Expression.t option) : state * flow =
  let set = List.fold_left assigned Variable.Set.empty (body @ continuing) in
  let entry = st in
  (* One pass over the loop, with the locals in [uniform] taken to be
     uniform and, when [divergent], every site under an unknown condition. *)
  let attempt ~(uniform : Variable.Set.t) ~(divergent : bool) =
    let st, havoc =
      Variable.Set.fold
        (fun x (st, m) ->
          let unif = Variable.Set.mem x uniform in
          match (induction_step set ~body ~continuing x, Variable.Map.find_opt x entry.env) with
          | Some (up, step), Some start ->
              (* x = start +/- k * step in iteration k *)
              let st, k = unknown p ~uniform:unif st (Variable.name x ^ ".iteration") in
              let st, step = eval p st step in
              let k = to_n k and step = to_n step in
              let offset = Exp.Binary (N_binary.Mult signed, k, step) in
              let v =
                N (Exp.Binary ((if up then N_binary.Plus signed else N_binary.Minus signed), to_n start, offset))
              in
              let st = { st with facts = Exp.n_ge k (Exp.Num 0) :: st.facts } in
              (bind x v st, Variable.Map.add x v m)
          | _ ->
              let st, v = unknown p ~uniform:unif st (Variable.name x) in
              (bind x v st, Variable.Map.add x v m))
        set (entry, Variable.Map.empty)
    in
    let st, opaque =
      if divergent then
        let st, v = unknown p st "diverged" in
        (push (to_b v) st, true)
      else (st, false)
    in
    let st =
      {
        st with
        b = { st.b with loop_depth = st.b.loop_depth + 1 };
        loop_base = Some (depth st);
        break_divergent = false;
        continued = false;
      }
    in
    let st, f = block p st body in
    let reach = bor f.fall f.cont in
    let st =
      if is_false reach then st
      else if is_true reach then fst (block p st continuing)
      else
        let st, c = small_condition p st reach in
        pop (fst (block p (push c st) continuing))
    in
    let st, exits_uniform =
      match break_if with
      | Some e ->
          let st, v = eval p st e in
          (st, is_uniform st v)
      | None -> (st, true)
    in
    let divergent_exit =
      st.break_divergent || (st.return_divergent && not entry.return_divergent) || not exits_uniform
    in
    let back_edge_uniform x =
      (not st.continued)
      && match Variable.Map.find_opt x st.env with Some v -> is_uniform st v | None -> false
    in
    let st = if opaque then pop st else st in
    ignore havoc;
    (st, divergent_exit, Variable.Set.filter back_edge_uniform uniform)
  in
  let initially =
    Variable.Set.filter
      (fun x -> match Variable.Map.find_opt x st.env with Some v -> is_uniform st v | None -> false)
      set
  in
  let rec fix uniform divergent fuel =
    let st', divergent_exit, kept = attempt ~uniform ~divergent in
    if divergent_exit && not divergent then fix Variable.Set.empty true fuel
    else if Variable.Set.equal kept uniform || fuel = 0 then (st', divergent || divergent_exit, kept)
    else fix kept divergent (fuel - 1)
  in
  let st', divergent, uniform =
    fix initially false (Variable.Set.cardinal initially + 1)
  in
  (* After the loop, each local the loop sets is unknown; uniform when every
     subgroup member left the loop together after the same iterations. *)
  let st =
    {
      st' with
      env = entry.env;
      b = { st'.b with loop_depth = entry.b.loop_depth; uniform_vars = entry.b.uniform_vars };
      facts = entry.facts;
      loop_base = entry.loop_base;
      break_divergent = entry.break_divergent;
      continued = entry.continued;
    }
  in
  let st =
    Variable.Set.fold
      (fun x st ->
        let st, v = unknown p ~uniform:((not divergent) && Variable.Set.mem x uniform) st (Variable.name x) in
        bind x v st)
      set st
  in
  (* A return in the loop: the code after it runs only in invocations that
     did not return, which is unknown when the return is divergent. *)
  if st.return_divergent && not entry.return_divergent then
    let st, v = unknown p st "returned" in
    (st, { fall = to_b v; cont = Exp.Bool false })
  else (st, falls)

(* ---- Kernels ---- *)

let kernel_of_entry (p : program) (e : W.EntryPoint.t) : B.subgroup_kernel =
  let uniform = subgroup_uniform p in
  let b = B.empty ~kernel_name:e.name ~target_config:p.target_config ~uniform_vars:uniform in
  let st =
    {
      b;
      env = Variable.Map.empty;
      loop_base = None;
      func_base = 0;
      break_divergent = false;
      return_divergent = false;
      continued = false;
      in_loop_return = false;
      returns_rev = [];
      active = StringSet.empty;
      facts = [];
    }
  in
  let st = locals p st e.function_.locals in
  let st, _ = block p st e.function_.body in
  B.kernel ~uniform_vars:uniform ~memory_globals:(workgroup_uniform p) st.b

type routed = Ordinary of string | Subgroup of B.subgroup_kernel

(* Each entry point: the subgroup route when it reaches a subgroup barrier or
   collective, else the ordinary route. *)
let route_program ~(target_config : SM.Target_config.t) ?only_kernel (prog : W.Program.t) :
    (routed list, string) result =
  let prog = W.Program.map_expression W.Expression.simplify prog in
  let p = program_of target_config prog in
  try
    Ok
      (List.filter_map
         (function
           | W.ProgramEntry.EntryPoint (e : W.EntryPoint.t)
             when Option.fold ~none:true ~some:(String.equal e.name) only_kernel ->
               if reaches_subgroup p StringSet.empty e.function_.body then
                 Some (Subgroup (kernel_of_entry p e))
               else Some (Ordinary e.name)
           | _ -> None)
         prog)
  with Unsupported msg -> Error msg
