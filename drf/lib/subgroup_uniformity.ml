open Protocols
module SM = Inference.Subgroup_matrix

type error = Subgroup_config_error of SM.Target_config.error

let error_to_string : error -> string = function
  | Subgroup_config_error error -> SM.Target_config.error_to_string error

(* Why a part of a subgroup can reach a site without the rest: the
   conditions and loops around the site differ between its threads, or a
   thread can leave the code before the site ([return], [break],
   [continue]) where another does not. *)
type violation_kind = Non_uniform_control | Non_uniform_exit of string

let violation_kind_to_string : violation_kind -> string = function
  | Non_uniform_control -> "non_uniform_control"
  | Non_uniform_exit exit ->
      "non_uniform_" ^ String.map (fun c -> if c = ' ' then '_' else c) exit

(* Why the check has no answer for a site. [Unmodeled_goto]: the kernel has
   a [goto], whose jump the protocol does not have, so the check cannot say
   which threads reach the site. [Unmodeled_mask]: the operation has a mask
   that is not the constant full mask, so it names a part of the warp, and
   the rule is for the complete warp. *)
type unsupported_kind = Unmodeled_goto | Unmodeled_mask

let unsupported_kind_to_string : unsupported_kind -> string = function
  | Unmodeled_goto -> "goto_not_modeled"
  | Unmodeled_mask -> "mask_not_full"

(* A CUDA warp operation that part of a warp reaches is undefined. A Vulkan
   (GLSL) subgroup operation acts on the invocations that reach it, so there
   it is partial participation: defined, with a result that differs from the
   full subgroup's, and likely a bug. *)
type outcome =
  | Site_drf
  | Site_undefined_behavior of violation_kind
  | Site_partial_participation of violation_kind
  (* No answer: not a pass, and not a finding. *)
  | Site_unsupported of unsupported_kind

type verdict =
  | Subgroup_uniformity_drf
  | Subgroup_uniformity_undefined_behavior
  | Subgroup_uniformity_partial_participation
  | Subgroup_uniformity_unsupported

type memory_component = Memory_drf | Memory_not_drf
type full_verdict = Drf_full | Not_drf | Partial_participation

type operation =
  | Op_subgroup_barrier
  | Op_subgroup_collective of SM.Collective.kind
  | Op_matrix_collective of SM.Matrix.collective_kind
  (* A CUDA warp collective that the participation check on the protocol
     reports; the label of its site has the name of the operation. *)
  | Op_warp_collective

type proof_method = Structural | Semantic

type control = {
  conditions : Exp.bexp list;
  uniform_vars : Variable.Set.t;
  numeric_aliases : Exp.nexp Variable.Map.t;
}

type semantic_prover = control -> bool

type site_result = {
  site : SM.Site.t;
  operation : operation;
  control_depth : int;
  outcome : outcome;
  proof_method : proof_method option;
}

type function_result = { name : string; sites : site_result list }

let top_level_control : control =
  {
    conditions = [];
    uniform_vars = Variable.Set.empty;
    numeric_aliases = Variable.Map.empty;
  }

let control ~(conditions : Exp.bexp list) : control =
  {
    conditions;
    uniform_vars = Variable.Set.empty;
    numeric_aliases = Variable.Map.empty;
  }

let control_with_facts ~(conditions : Exp.bexp list)
    ~(uniform_vars : Variable.Set.t)
    ~(numeric_aliases : Exp.nexp Variable.Map.t) : control =
  { conditions; uniform_vars; numeric_aliases }

let control_depth (control : control) : int = List.length control.conditions
let sites (result : function_result) : site_result list = result.sites
let site_result_site (site : site_result) : SM.Site.t = site.site
let site_result_control_depth (site : site_result) : int = site.control_depth
let site_result_outcome (site : site_result) : outcome = site.outcome

let site_result_proof_method (site : site_result) : proof_method option =
  site.proof_method

let outcome_is_drf : outcome -> bool = function
  | Site_drf -> true
  | Site_undefined_behavior _ | Site_partial_participation _
  | Site_unsupported _ ->
      false

let verdict_is_drf : verdict -> bool = function
  | Subgroup_uniformity_drf -> true
  | Subgroup_uniformity_undefined_behavior
  | Subgroup_uniformity_partial_participation
  | Subgroup_uniformity_unsupported ->
      false

(* A finding at one site comes before a site without an answer. *)
let function_verdict (result : function_result) : verdict =
  let has f = List.exists (fun site -> f site.outcome) result.sites in
  if has (function Site_undefined_behavior _ -> true | _ -> false) then
    Subgroup_uniformity_undefined_behavior
  else if has (function Site_partial_participation _ -> true | _ -> false)
  then Subgroup_uniformity_partial_participation
  else if has (function Site_unsupported _ -> true | _ -> false) then
    Subgroup_uniformity_unsupported
  else Subgroup_uniformity_drf

let compose (memory : memory_component) (subgroup : verdict) : full_verdict =
  match (memory, subgroup) with
  | Memory_drf, Subgroup_uniformity_drf -> Drf_full
  | Memory_not_drf, _
  | _, Subgroup_uniformity_undefined_behavior
  | _, Subgroup_uniformity_unsupported ->
      Not_drf
  | Memory_drf, Subgroup_uniformity_partial_participation ->
      Partial_participation

let verdict_to_string : verdict -> string = function
  | Subgroup_uniformity_drf -> "drf"
  | Subgroup_uniformity_undefined_behavior -> "undefined_behavior"
  | Subgroup_uniformity_partial_participation -> "partial_participation"
  | Subgroup_uniformity_unsupported -> "unsupported"

let memory_component_to_string : memory_component -> string = function
  | Memory_drf -> "drf"
  | Memory_not_drf -> "not_drf"

let full_verdict_to_string : full_verdict -> string = function
  | Drf_full -> "drf"
  | Not_drf -> "not_drf"
  | Partial_participation -> "partial_participation"

let operation_to_string : operation -> string = function
  | Op_subgroup_barrier -> "subgroup_barrier"
  | Op_subgroup_collective _ | Op_warp_collective -> "subgroup_collective"
  | Op_matrix_collective kind ->
      "matrix<" ^ SM.Matrix.collective_kind_to_string kind ^ ">"

let proof_method_to_string : proof_method -> string = function
  | Structural -> "structural"
  | Semantic -> "semantic"

let outcome_to_string : outcome -> string = function
  | Site_drf -> "drf"
  | Site_undefined_behavior reason ->
      "ub(reason=" ^ violation_kind_to_string reason ^ ")"
  | Site_partial_participation reason ->
      "partial_participation(reason=" ^ violation_kind_to_string reason ^ ")"
  | Site_unsupported reason ->
      "unsupported(reason=" ^ unsupported_kind_to_string reason ^ ")"

let site_result_to_string (site : site_result) : string =
  let proof =
    site.proof_method
    |> Option.map proof_method_to_string
    |> Option.value ~default:"none"
  in
  Printf.sprintf "%s %s control_depth=%d outcome=%s proof=%s"
    (SM.Site.to_string site.site)
    (operation_to_string site.operation)
    site.control_depth
    (outcome_to_string site.outcome)
    proof

let summary_lines ~(memory : memory_component) (result : function_result) :
    string list =
  let subgroup = function_verdict result in
  [
    "kernel: " ^ result.name;
    "mem_drf: " ^ memory_component_to_string memory;
    "subgroup_uniformity: " ^ verdict_to_string subgroup;
    "drf_full: " ^ full_verdict_to_string (compose memory subgroup);
    "sites: " ^ string_of_int (List.length result.sites);
  ]
  @ List.map site_result_to_string result.sites

let site_of_stmt : SM.Stmt.t -> (SM.Site.t * operation) option = function
  | Workgroup_barrier _ -> None
  | Subgroup_barrier barrier -> Some (barrier.site, Op_subgroup_barrier)
  | Subgroup_collective collective ->
      Some
        (collective.site, Op_subgroup_collective (SM.Collective.kind collective))
  | Matrix_collective collective ->
      Some (collective.site, Op_matrix_collective collective.kind)

let subgroup_result_variables (kernel : SM.Kernel.t) : Variable.Set.t =
  List.fold_left
    (fun vars -> function
      | SM.Stmt.Subgroup_collective collective -> begin
          match SM.Collective.kind collective with
          | SM.Collective.Gather _ ->
              Variable.Set.add (SM.Collective.result collective) vars
          | Ballot | Operation _ -> vars
        end
      | Workgroup_barrier _ | Subgroup_barrier _ | Matrix_collective _ -> vars)
    Variable.Set.empty kernel.body

let site_control (site_controls : (SM.Site.id * control) list)
    (site : SM.Site.t) : control =
  List.assoc_opt (SM.Site.id site) site_controls
  |> Option.value ~default:top_level_control

let is_known_subgroup_uniform_builtin (x : Variable.t) : bool =
  List.exists (Variable.equal x)
    (Variable.bid_list @ Variable.bdim_list @ Variable.gdim_list)

let thread_coordinate_is_subgroup_uniform ~(config : SM.Target_config.t)
    (x : Variable.t) : bool =
  SM.Target_config.x_contiguous config
  && (Variable.equal x Variable.tid_y || Variable.equal x Variable.tid_z)

let is_lane_variable (x : Variable.t) : bool =
  match Variable.name x with
  | "lane" | "lane_id" | "subgroup_lane" -> true
  | _ -> false

let is_explicit_uniform_var ~(uniform_vars : Variable.Set.t) (x : Variable.t) :
    bool =
  Variable.Set.mem x uniform_vars
  || Variable.Set.exists
       (fun root ->
         String.starts_with ~prefix:(Variable.name root ^ ".") (Variable.name x))
       uniform_vars

let subgroup_size_value (config : SM.Target_config.t) :
    (int option, error) result =
  match SM.Target_config.cuda_subgroup_size config with
  | Some size -> Ok (Some (SM.Target_config.subgroup_size_value size))
  | None -> Ok None

let require_subgroup_size (config : SM.Target_config.t) : (int, error) result =
  match subgroup_size_value config with
  | Ok (Some size) -> Ok size
  | Ok None -> (
      match
        SM.Target_config.same_subgroup config
          ~left:SM.Target_config.cuda_thread_idx
          ~right:SM.Target_config.cuda_thread_idx
      with
      | Ok _ -> failwith "same_subgroup unexpectedly succeeded without size"
      | Error error -> Error (Subgroup_config_error error))
  | Error error -> Error error

let rec nexp_is_subgroup_uniform ~(config : SM.Target_config.t)
    ~(uniform_vars : Variable.Set.t) ~(varying_vars : Variable.Set.t)
    (expr : Exp.nexp) : (bool, error) result =
  let ( let* ) = Result.bind in
  let both left right =
    let* left =
      nexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars left
    in
    if not left then Ok false
    else nexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars right
  in
  match expr with
  | Num _ -> Ok true
  | Var x when Variable.Set.mem x varying_vars || is_lane_variable x -> Ok false
  | Var x when Variable.equal x Variable.tid_x -> Ok false
  | Var x
    when Variable.equal x Variable.tid_y || Variable.equal x Variable.tid_z ->
      Ok (thread_coordinate_is_subgroup_uniform ~config x)
  | Var x ->
      Ok
        (is_known_subgroup_uniform_builtin x
        || is_explicit_uniform_var ~uniform_vars x)
  | Binary (Div _, Var x, Num _)
    when Variable.equal x Variable.tid_x && SM.Target_config.is_vulkan config
    ->
      (* Vulkan does not say which invocations share a subgroup. *)
      Ok false
  | Binary (Div _, Var x, Num size) when Variable.equal x Variable.tid_x ->
      let* subgroup_size = require_subgroup_size config in
      Ok (SM.Target_config.x_contiguous config && Int.equal size subgroup_size)
  | Binary (Mod _, Var x, _) when Variable.equal x Variable.tid_x -> Ok false
  | Binary (_, left, right) -> both left right
  | Unary (_, expr) ->
      nexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars expr
  | NIf (cond, left, right) ->
      let* cond =
        bexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars cond
      in
      if not cond then Ok false else both left right
  | NCall _ | ReadResult _ -> Ok false
  | Convert conversion ->
      nexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars
        conversion.arg
  | CastInt cond ->
      bexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars cond

and bexp_is_subgroup_uniform ~(config : SM.Target_config.t)
    ~(uniform_vars : Variable.Set.t) ~(varying_vars : Variable.Set.t)
    (cond : Exp.bexp) : (bool, error) result =
  let ( let* ) = Result.bind in
  let both left right =
    let* left =
      bexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars left
    in
    if not left then Ok false
    else bexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars right
  in
  match cond with
  | Bool _ -> Ok true
  | NRel (_, left, right) ->
      let* left =
        nexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars left
      in
      if not left then Ok false
      else nexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars right
  | BRel (_, left, right) -> both left right
  | BNot cond ->
      bexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars cond
  | Pred _ -> Ok false
  | CastBool expr ->
      nexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars expr
  | Distinct exprs ->
      exprs
      |> List.fold_left
           (fun accum expr ->
             let* accum = accum in
             if not accum then Ok false
             else
               nexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars expr)
           (Ok true)
  | AtomicResult _ | IsThreadUnif _ -> Ok false

let control_is_subgroup_uniform ~(config : SM.Target_config.t)
    ~(uniform_vars : Variable.Set.t) ~(varying_vars : Variable.Set.t)
    (control : control) : (bool, error) result =
  control.conditions
  |> List.fold_left
       (fun accum cond ->
         let ( let* ) = Result.bind in
         let* accum = accum in
         if not accum then Ok false
         else bexp_is_subgroup_uniform ~config ~uniform_vars ~varying_vars cond)
       (Ok true)

let check_kernel ?(site_controls = []) ?(uniform_vars = Variable.Set.empty)
    ?semantic_prover (kernel : SM.Kernel.t) : (function_result, error) result =
  let varying_vars = subgroup_result_variables kernel in
  let check_site (site, operation) =
    let ( let* ) = Result.bind in
    let control = site_control site_controls site in
    let uniform_vars = Variable.Set.union uniform_vars control.uniform_vars in
    let control = { control with uniform_vars } in
    let* structurally_uniform =
      control_is_subgroup_uniform ~config:kernel.target_config ~uniform_vars
        ~varying_vars control
    in
    let outcome, proof_method =
      if structurally_uniform then (Site_drf, Some Structural)
      else
        match semantic_prover with
        | Some prove when prove control -> (Site_drf, Some Semantic)
        | (None | Some _) when SM.Target_config.is_vulkan kernel.target_config
          ->
            (Site_partial_participation Non_uniform_control, None)
        | None | Some _ -> (Site_undefined_behavior Non_uniform_control, None)
    in
    Ok
      {
        site;
        operation;
        control_depth = control_depth control;
        outcome;
        proof_method;
      }
  in
  kernel.body
  |> List.filter_map site_of_stmt
  |> List.fold_left
       (fun accum site ->
         let ( let* ) = Result.bind in
         let* accum = accum in
         let* site = check_site site in
         Ok (site :: accum))
       (Ok [])
  |> Result.map (fun sites -> { name = kernel.name; sites = List.rev sites })
