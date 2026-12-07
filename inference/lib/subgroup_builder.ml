(* The front-end-neutral part of subgroup/matrix extraction: the kernel that a
   front end hands to the subgroup check, and a builder that records, in source
   order, its subgroup/matrix sites, the control around each site, and its
   ordinary memory effects. The CUDA collector ([Subgroup_source]) and the
   W_lang one ([W_subgroup_source]) both build their kernels with it. *)
open Protocols
module SM = Subgroup_matrix
module IntMap = Stage0.Common.IntMap

type ordinary_memory_kind = Ordinary_read | Ordinary_write | Ordinary_atomic

type ordinary_memory_site = {
  id : int;
  source_order : int;
  label : string;
  location : Stage0.Location.t option;
}

type ordinary_memory_phase = { workgroup : int; subgroup : SM.Site.id list }

type ordinary_memory_effect = {
  kind : ordinary_memory_kind;
  site : ordinary_memory_site;
  access : Access.t;
  source_conditions : Exp.bexp list;
  runtime_condition : Exp.bexp option;
  phase : ordinary_memory_phase;
  target_config : SM.Target_config.t;
}

type site_control = {
  site_id : SM.Site.id;
  source_order : int;
  conditions : Exp.bexp list;
  memory_conditions : Exp.bexp list;
  uniform_vars : Variable.Set.t;
  numeric_aliases : Exp.nexp Variable.Map.t;
}

type subgroup_kernel = {
  matrix_kernel : SM.Kernel.t;
  site_controls : site_control list;
  uniform_vars : Variable.Set.t;
  memory_globals : Variable.Set.t;
  ordinary_memory_effects : ordinary_memory_effect list;
  launch_precondition : Exp.bexp;
  launch_dimensions : Exp.nexp Variable.Map.t;
}

let ordinary_memory_kind_to_string : ordinary_memory_kind -> string = function
  | Ordinary_read -> "read"
  | Ordinary_write -> "write"
  | Ordinary_atomic -> "atomic"

let ordinary_memory_effect_to_string (memory_effect : ordinary_memory_effect) :
    string =
  ordinary_memory_kind_to_string memory_effect.kind
  ^ " "
  ^ Variable.name memory_effect.access.array
  ^ Access.index_to_string memory_effect.access.index

let location_opt (location : Stage0.Location.t) : Stage0.Location.t option =
  if String.equal (Stage0.Location.filename location) "" then None
  else Some location

let ordinary_memory_site_to_string (site : ordinary_memory_site) : string =
  let location =
    site.location
    |> Option.map (fun location -> "@" ^ Stage0.Location.to_string location)
    |> Option.value ~default:""
  in
  Printf.sprintf "ordinary#%d/order#%d[%s]%s" site.id site.source_order
    site.label location

let ordinary_memory_phase_to_string (phase : ordinary_memory_phase) : string =
  let subgroup =
    match phase.subgroup with
    | [] -> "S[]"
    | ids -> "S[" ^ (ids |> List.map string_of_int |> String.concat ";") ^ "]"
  in
  Printf.sprintf "W%d/%s" phase.workgroup subgroup

let ordinary_memory_conditions_to_string (conditions : Exp.bexp list) : string =
  conditions |> Exp.b_and_ex |> Exp.b_to_string

let ordinary_memory_effect_summary (memory_effect : ordinary_memory_effect) :
    string =
  let runtime_condition =
    memory_effect.runtime_condition |> Option.map Exp.b_to_string
    |> Option.value ~default:"true"
  in
  Printf.sprintf
    "%s effect=%s access=%s phase=%s control=%s runtime=%s target=%s"
    (ordinary_memory_site_to_string memory_effect.site)
    (ordinary_memory_kind_to_string memory_effect.kind)
    (Access.to_string memory_effect.access)
    (ordinary_memory_phase_to_string memory_effect.phase)
    (ordinary_memory_conditions_to_string memory_effect.source_conditions)
    runtime_condition
    (SM.Target_config.to_string memory_effect.target_config)

let site_control_memory_conditions (control : site_control) : Exp.bexp list =
  control.memory_conditions

(* ---- Solver normalization ---- *)

let rec constant_nexp_value ~(constants : int Variable.Map.t) (expr : Exp.nexp)
    : int option =
  let binary f lhs rhs =
    match
      (constant_nexp_value ~constants lhs, constant_nexp_value ~constants rhs)
    with
    | Some lhs, Some rhs -> f lhs rhs
    | _ -> None
  in
  match expr with
  | Exp.Num value -> Some value
  | Exp.Var var -> Variable.Map.find_opt var constants
  | Exp.Unary (N_unary.Negate, expr) ->
      constant_nexp_value ~constants expr |> Option.map Int.neg
  | Exp.Unary _ -> None
  | Exp.Binary (N_binary.Plus _, lhs, rhs) ->
      binary (fun lhs rhs -> Some (lhs + rhs)) lhs rhs
  | Exp.Binary (N_binary.Minus _, lhs, rhs) ->
      binary (fun lhs rhs -> Some (lhs - rhs)) lhs rhs
  | Exp.Binary (N_binary.Mult _, lhs, rhs) ->
      binary (fun lhs rhs -> Some (lhs * rhs)) lhs rhs
  | Exp.Binary (N_binary.Div _, lhs, rhs) ->
      binary (fun lhs rhs -> if rhs = 0 then None else Some (lhs / rhs)) lhs rhs
  | Exp.Binary (N_binary.Mod _, lhs, rhs) ->
      binary
        (fun lhs rhs ->
          if rhs = 0 then None else Some (Stage0.Common.modulo lhs rhs))
        lhs rhs
  | Exp.Convert { arg; ty } ->
      Option.bind (constant_nexp_value ~constants arg) (fun value ->
          Scalar.reduce value ty)
  | Exp.Binary _ | Exp.NIf _ | Exp.NCall _ | Exp.CastInt _ | Exp.ReadResult _ ->
      None

let low_bit_mask_modulus (value : int) : int option =
  if value < 0 || value = Int.max_int then None
  else
    let modulus = value + 1 in
    if modulus land value = 0 then Some modulus else None

(* [x & (2^k - 1)] becomes [x % 2^k], which the solver handles. *)
let rec normalize_solver_nexp ~(constants : int Variable.Map.t)
    (expr : Exp.nexp) : Exp.nexp =
  let normalize = normalize_solver_nexp ~constants in
  match expr with
  | Exp.Num _ | Exp.Var _ -> expr
  | Exp.Unary (op, expr) -> Exp.Unary (op, normalize expr)
  | Exp.Binary (N_binary.BitAnd, lhs, rhs) ->
      let lhs = normalize lhs in
      let rhs = normalize rhs in
      begin match
        ( Option.bind (constant_nexp_value ~constants lhs) low_bit_mask_modulus,
          Option.bind (constant_nexp_value ~constants rhs) low_bit_mask_modulus
        )
      with
      | _, Some modulus -> Exp.n_mod lhs (Exp.Num modulus)
      | Some modulus, None -> Exp.n_mod rhs (Exp.Num modulus)
      | None, None -> Exp.Binary (N_binary.BitAnd, lhs, rhs)
      end
  | Exp.Binary (op, lhs, rhs) -> Exp.Binary (op, normalize lhs, normalize rhs)
  | Exp.NIf (cond, then_expr, else_expr) ->
      Exp.NIf
        ( normalize_solver_bexp ~constants cond,
          normalize then_expr,
          normalize else_expr )
  | Exp.NCall (name, args) -> Exp.NCall (name, List.map normalize args)
  | Exp.ReadResult read ->
      Exp.ReadResult { read with args = List.map normalize read.args }
  | Exp.Convert conversion ->
      Exp.Convert { conversion with arg = normalize conversion.arg }
  | Exp.CastInt cond -> Exp.CastInt (normalize_solver_bexp ~constants cond)

and normalize_solver_bexp ~(constants : int Variable.Map.t)
    (condition : Exp.bexp) : Exp.bexp =
  let normalize_n = normalize_solver_nexp ~constants in
  let normalize_b = normalize_solver_bexp ~constants in
  match condition with
  | Exp.Bool _ -> condition
  | Exp.NRel (op, lhs, rhs) -> Exp.NRel (op, normalize_n lhs, normalize_n rhs)
  | Exp.BRel (op, lhs, rhs) -> Exp.BRel (op, normalize_b lhs, normalize_b rhs)
  | Exp.BNot condition -> Exp.BNot (normalize_b condition)
  | Exp.Pred (name, args) -> Exp.Pred (name, List.map normalize_n args)
  | Exp.CastBool expr -> Exp.CastBool (normalize_n expr)
  | Exp.Distinct exprs -> Exp.Distinct (List.map normalize_n exprs)
  | Exp.AtomicResult { target; array; index; operation } ->
      Exp.AtomicResult
        {
          target;
          array;
          index = List.map normalize_n index;
          operation = Atomic.Operation.map normalize_n operation;
        }
  | Exp.IsThreadUnif expr -> Exp.IsThreadUnif (normalize_n expr)

let condition_free_names (conditions : Exp.bexp list) : Variable.Set.t =
  List.fold_left
    (fun names condition -> Exp.b_free_names condition names)
    Variable.Set.empty conditions

let access_definedness_conditions (access : Access.t) : Exp.bexp list =
  List.concat_map Exp.n_definedness_conditions access.index

let conditions_definedness_conditions (conditions : Exp.bexp list) :
    Exp.bexp list =
  List.concat_map Exp.b_definedness_conditions conditions

(* The equalities [x == e] of the numeric aliases that the access and the
   conditions use, transitively. *)
let relevant_numeric_alias_conditions
    ~(numeric_aliases : Exp.nexp Variable.Map.t) (access : Access.t)
    (conditions : Exp.bexp list) : Exp.bexp list =
  let initial_names =
    Access.free_names access Variable.Set.empty
    |> Variable.Set.union (condition_free_names conditions)
  in
  let rec collect seen pending conditions =
    match pending with
    | [] -> List.rev conditions
    | var :: rest when Variable.Set.mem var seen -> collect seen rest conditions
    | var :: rest -> (
        let seen = Variable.Set.add var seen in
        match Variable.Map.find_opt var numeric_aliases with
        | None -> collect seen rest conditions
        | Some expr ->
            let dependencies =
              Exp.n_free_names expr Variable.Set.empty |> Variable.Set.elements
            in
            let facts =
              Exp.n_eq (Exp.Var var) expr :: Exp.n_definedness_conditions expr
            in
            collect seen (dependencies @ rest)
              (List.rev_append facts conditions))
  in
  collect Variable.Set.empty (Variable.Set.elements initial_names) []
  |> Exp.dedup_conditions

(* ---- The builder ---- *)

type t = {
  kernel_name : string;
  next_site_id : int;
  next_memory_site_id : int;
  next_source_order : int;
  stmts_rev : SM.Stmt.t list;
  site_controls_rev : site_control list;
  ordinary_memory_effects_rev : ordinary_memory_effect list;
  site_source_orders : int IntMap.t;
  control_stack : Exp.bexp list;  (** innermost first *)
  loop_depth : int;
  workgroup_phase : int;
  subgroup_phase : SM.Site.id list;
  target_config : SM.Target_config.t;
  uniform_vars : Variable.Set.t;  (** the names uniform in a subgroup here *)
  numeric_aliases : Exp.nexp Variable.Map.t;
  launch_preconditions_rev : Exp.bexp list;
  launch_dimensions : Exp.nexp Variable.Map.t;
}

let empty ~(kernel_name : string) ~(target_config : SM.Target_config.t)
    ~(uniform_vars : Variable.Set.t) : t =
  {
    kernel_name;
    next_site_id = 0;
    next_memory_site_id = 0;
    next_source_order = 0;
    stmts_rev = [];
    site_controls_rev = [];
    ordinary_memory_effects_rev = [];
    site_source_orders = IntMap.empty;
    control_stack = [];
    loop_depth = 0;
    workgroup_phase = 0;
    subgroup_phase = [];
    target_config;
    uniform_vars;
    numeric_aliases = Variable.Map.empty;
    launch_preconditions_rev = [];
    launch_dimensions = Variable.Map.empty;
  }

(* A new subgroup/matrix site; inside a loop it may repeat. *)
let make_site (b : t) ?location ~(label : string) () : SM.Site.t * t =
  let source_order = b.next_source_order in
  let site =
    SM.Site.make ?location ~label ~may_repeat:(b.loop_depth > 0) b.next_site_id
  in
  ( site,
    {
      b with
      next_site_id = b.next_site_id + 1;
      next_source_order = source_order + 1;
      site_source_orders =
        IntMap.add (SM.Site.id site) source_order b.site_source_orders;
    } )

let add_stmt (stmt : SM.Stmt.t) (b : t) : t =
  { b with stmts_rev = stmt :: b.stmts_rev }

let enter_workgroup_phase (b : t) : t =
  { b with workgroup_phase = b.workgroup_phase + 1 }

let enter_subgroup_phase (site : SM.Site.t) (b : t) : t =
  { b with subgroup_phase = b.subgroup_phase @ [ SM.Site.id site ] }

(* The control of [site]: the conditions around it, outermost first, and the
   facts known there. *)
let record_site_control ?memory_conditions (site : SM.Site.t) (b : t) : t =
  let site_id = SM.Site.id site in
  let source_order =
    match IntMap.find_opt site_id b.site_source_orders with
    | Some source_order -> source_order
    | None -> failwith "missing source order for subgroup/matrix site"
  in
  let conditions = List.rev b.control_stack in
  let memory_conditions =
    List.rev b.launch_preconditions_rev
    @ Option.value memory_conditions ~default:conditions
  in
  {
    b with
    site_controls_rev =
      {
        site_id;
        source_order;
        conditions;
        memory_conditions;
        uniform_vars = b.uniform_vars;
        numeric_aliases = b.numeric_aliases;
      }
      :: b.site_controls_rev;
  }

let make_ordinary_memory_site (b : t) ~(kind : ordinary_memory_kind)
    ~(location : Stage0.Location.t) : ordinary_memory_site * t =
  let source_order = b.next_source_order in
  let site =
    {
      id = b.next_memory_site_id;
      source_order;
      label = "ordinary_" ^ ordinary_memory_kind_to_string kind;
      location = location_opt location;
    }
  in
  ( site,
    {
      b with
      next_memory_site_id = b.next_memory_site_id + 1;
      next_source_order = source_order + 1;
    } )

(* An ordinary memory effect under the current control. [guards] are
   conditions of the access itself, already normalized; [normalize] prepares
   a condition for the solver. *)
let record_ordinary_memory_effect ?(guards = []) ~(normalize : Exp.bexp -> Exp.bexp)
    ~(kind : ordinary_memory_kind) ~(access : Access.t)
    ~(location : Stage0.Location.t) (b : t) : t =
  let memory_conditions =
    guards
    @ (List.rev b.launch_preconditions_rev @ List.rev b.control_stack
      |> List.map normalize)
  in
  let alias_conditions =
    relevant_numeric_alias_conditions ~numeric_aliases:b.numeric_aliases access
      memory_conditions
    |> List.map normalize
  in
  let definedness_conditions =
    access_definedness_conditions access
    @ conditions_definedness_conditions memory_conditions
  in
  let site, b = make_ordinary_memory_site b ~kind ~location in
  let memory_effect =
    {
      kind;
      site;
      access;
      source_conditions =
        Exp.dedup_conditions
          (alias_conditions @ definedness_conditions @ memory_conditions);
      runtime_condition = None;
      phase = { workgroup = b.workgroup_phase; subgroup = b.subgroup_phase };
      target_config = b.target_config;
    }
  in
  {
    b with
    ordinary_memory_effects_rev =
      memory_effect :: b.ordinary_memory_effects_rev;
  }

let launch_dimension_var (var : Variable.t) : bool =
  List.exists (Variable.equal var) (Variable.bdim_list @ Variable.gdim_list)

(* Record [dimension = value]; a different earlier value is the error. *)
let record_launch_dimension (b : t) (dimension : Variable.t) (value : Exp.nexp)
    : (t, Exp.nexp) result =
  match Variable.Map.find_opt dimension b.launch_dimensions with
  | None ->
      Ok
        {
          b with
          launch_dimensions = Variable.Map.add dimension value b.launch_dimensions;
        }
  | Some previous when previous = value -> Ok b
  | Some previous -> Error previous

let launch_precondition (b : t) : Exp.bexp =
  b.launch_preconditions_rev |> List.rev |> Exp.dedup_conditions |> Exp.b_and_ex

(* The kernel built so far. *)
let kernel ~(uniform_vars : Variable.Set.t) ~(memory_globals : Variable.Set.t)
    (b : t) : subgroup_kernel =
  {
    matrix_kernel =
      SM.Kernel.make ~target_config:b.target_config ~name:b.kernel_name
        (List.rev b.stmts_rev);
    site_controls = List.rev b.site_controls_rev;
    uniform_vars;
    memory_globals;
    ordinary_memory_effects = List.rev b.ordinary_memory_effects_rev;
    launch_precondition = launch_precondition b;
    launch_dimensions = b.launch_dimensions;
  }

(* ---- Summaries ---- *)

let kernel_site_summary (kernel : SM.Kernel.t) : string list =
  Printf.sprintf "kernel %s target=%s" kernel.name
    (SM.Target_config.to_string kernel.target_config)
  :: List.map SM.Stmt.to_string kernel.body

let matrix_memory_effect_mode : SM.Matrix.memory_effect -> string = function
  | Read _ -> "read"
  | Write _ -> "write"

let matrix_footprint_summary_of_stmt (stmt : SM.Stmt.t) : string option =
  match stmt with
  | Matrix_collective collective -> (
      match collective.memory with
      | None -> None
      | Some memory ->
          let footprint = SM.Matrix.memory_effect_footprint memory in
          let indexed_access = SM.Matrix.indexed_access footprint in
          let bounds = SM.Matrix.bounds_condition footprint in
          Some
            (Printf.sprintf
               "%s matrix<%s> effect=%s base=%s indexed=%s bounds=%s"
               (SM.Site.to_string collective.site)
               (SM.Matrix.collective_kind_to_string collective.kind)
               (matrix_memory_effect_mode memory)
               (SM.Matrix.footprint_to_string footprint)
               (Access.to_string indexed_access)
               (Exp.b_to_string bounds)))
  | Workgroup_barrier _ | Subgroup_barrier _ | Subgroup_collective _ -> None

let kernel_matrix_footprint_summary (kernel : SM.Kernel.t) : string list =
  List.filter_map matrix_footprint_summary_of_stmt kernel.body

let variable_set_to_sorted_names (vars : Variable.Set.t) : string list =
  vars |> Variable.Set.elements |> List.map Variable.name
  |> List.sort String.compare

let uniform_var_summary (vars : Variable.Set.t) : string list =
  match variable_set_to_sorted_names vars with
  | [] -> [ "uniform_vars: <none>" ]
  | names -> [ "uniform_vars: " ^ String.concat ", " names ]

let memory_global_summary (vars : Variable.Set.t) : string list =
  match variable_set_to_sorted_names vars with
  | [] -> [ "memory_globals: <none>" ]
  | names -> [ "memory_globals: " ^ String.concat ", " names ]

let site_control_summary (controls : site_control list) : string list =
  let control_to_string (control : site_control) =
    let rendered =
      match control.conditions with
      | [] -> "true"
      | conditions -> Exp.b_and_ex conditions |> Exp.b_to_string
    in
    let memory_rendered =
      if control.memory_conditions = control.conditions then ""
      else
        let memory_control =
          match control.memory_conditions with
          | [] -> "true"
          | conditions -> Exp.b_and_ex conditions |> Exp.b_to_string
        in
        " memory_control=" ^ memory_control
    in
    let uniform_vars =
      match variable_set_to_sorted_names control.uniform_vars with
      | [] -> "<none>"
      | names -> String.concat ", " names
    in
    Printf.sprintf
      "site#%d order#%d control=%s%s uniform_vars=%s numeric_aliases=%d"
      control.site_id control.source_order rendered memory_rendered uniform_vars
      (Variable.Map.cardinal control.numeric_aliases)
  in
  match controls with
  | [] -> [ "site_controls: <none>" ]
  | controls -> "site_controls:" :: List.map control_to_string controls

let kernel_artifact_summary (kernel : SM.Kernel.t) : string list =
  [ "artifact: ocaml-subgroup-matrix-v1" ]
  @ kernel_site_summary kernel
  @ ("matrix_footprints:" :: kernel_matrix_footprint_summary kernel)

let subgroup_kernel_artifact_summary (subgroup : subgroup_kernel) : string list
    =
  kernel_artifact_summary subgroup.matrix_kernel
  @ uniform_var_summary subgroup.uniform_vars
  @ memory_global_summary subgroup.memory_globals
  @ site_control_summary subgroup.site_controls
  @ "ordinary_memory_effects:"
    :: List.map ordinary_memory_effect_summary subgroup.ordinary_memory_effects
