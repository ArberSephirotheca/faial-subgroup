(* Shared access-pair construction, subgroup events and race obligations.
   Ordinary MAP kernels retain their phase-based Symbexp.Proof route. *)
open Protocols
open Exp

(* The pair kernel is shared by phase-based subgroup checking and outstanding
   effects. Coordinates are already projected to the two symbolic instances.
   Byte witnesses are address/domain variables, never occurrence identity. *)
module Access_pair = struct
  type lifetime = Instant | Outstanding of string

  type instance = {
    access : Access.t;
    condition : Exp.bexp;
    actor : Exp.nexp list;
    generation : Exp.nexp list;
    site : string;
    lifetime : lifetime;
  }

  let candidate_pairs ~access xs =
    xs
    |> List.mapi (fun i left ->
        xs
        |> List.filteri (fun j right ->
            j >= i && Access.can_conflict (access left) (access right))
        |> List.map (fun right -> (left, right)))
    |> List.concat

  let equal_coordinates left right =
    if List.length left <> List.length right then Bool false
    else List.map2 Exp.n_eq left right |> Exp.b_and_ex

  let index_match (left : Access.t) (right : Access.t) =
    if not (Variable.equal left.array right.array) then Bool false
    else if List.length left.index <> List.length right.index then
      invalid_arg "Conflicting accesses have incompatible index dimensions"
    else
      List.map2
        (fun x y -> Exp.b_and (Exp.n_eq x y) (Exp.n_ge x (Num 0)))
        left.index right.index
      |> Exp.b_and_ex

  let conflict (left : instance) (right : instance) =
    if not (Access.can_conflict left.access right.access) then Bool false
    else
      let same_actor = equal_coordinates left.actor right.actor in
      let distinct =
        match (left.lifetime, right.lifetime) with
        | Instant, Instant -> Exp.b_not same_actor
        | _ ->
            if left.site <> right.site then Bool true
            else
              Exp.b_not
                (Exp.b_and same_actor
                   (equal_coordinates left.generation right.generation))
      in
      Exp.b_and_ex
        [
          left.condition;
          right.condition;
          distinct;
          index_match left.access right.access;
        ]

  let byte_access ~(mode : Access.Mode.t) (footprint : Async_effect.footprint)
      ~(byte : Variable.t) =
    let index =
      Binary (N_binary.Plus Signedness.Signed, footprint.offset, Var byte)
    in
    let access =
      Access.make
        ~array:(Variable.from_name footprint.resource)
        ~index:[ index ] ~mode
    in
    let condition =
      Exp.b_and
        (Exp.n_ge (Var byte) (Num 0))
        (Exp.n_lt (Var byte) (Num footprint.bytes))
    in
    (access, condition)
end

module Subgroup_event = struct
  module SM = Inference.Subgroup_matrix
  module SS = Inference.Subgroup_source

  type error =
    | Missing_explicit_target_config of {
        kernel : string;
        target_config : string;
      }
    | Ordinary_effect_target_config_mismatch of {
        expected : string;
        actual : string;
        memory_effect : string;
      }
    | Repeated_dynamic_site_unsupported of {
        kernel : string;
        site : string;
        construct : string;
      }

  let error_to_string : error -> string = function
    | Missing_explicit_target_config { kernel; target_config } ->
        Printf.sprintf
          "kernel '%s' needs explicit subgroup target configuration for \
           unified memory events; got %s"
          kernel target_config
    | Ordinary_effect_target_config_mismatch { expected; actual; memory_effect }
      ->
        Printf.sprintf
          "ordinary source memory effect target configuration mismatch: \
           expected %s, got %s for %s"
          expected actual memory_effect
    | Repeated_dynamic_site_unsupported { kernel; site; construct } ->
        Printf.sprintf
          "kernel '%s' contains %s at repeating %s; dynamic invocation \
           matching is not yet supported"
          kernel construct site

  module Phase = struct
    type t = { workgroup : int; subgroup : SM.Site.id list }

    let root : t = { workgroup = 0; subgroup = [] }

    let enter_workgroup (phase : t) : t =
      { phase with workgroup = phase.workgroup + 1 }

    let enter_subgroup (site : SM.Site.t) (phase : t) : t =
      { phase with subgroup = phase.subgroup @ [ SM.Site.id site ] }

    let subgroup_to_string (subgroup : SM.Site.id list) : string =
      match subgroup with
      | [] -> "S[]"
      | ids -> "S[" ^ (ids |> List.map string_of_int |> String.concat ";") ^ "]"

    let to_string (phase : t) : string =
      Printf.sprintf "W%d/%s" phase.workgroup
        (subgroup_to_string phase.subgroup)
  end

  type memory_origin = Ordinary_read | Ordinary_write | Ordinary_atomic

  type boundary_kind =
    | Workgroup_barrier
    | Subgroup_barrier
    | Subgroup_collective
    | Matrix_collective of SM.Matrix.collective_kind

  type memory = {
    origin : memory_origin;
    source_site : string option;
    source_order : int option;
    access : Access.t;
    source_conditions : bexp list;
    runtime_condition : bexp option;
    condition : bexp;
    phase : Phase.t;
    target_config : SM.Target_config.t;
  }

  type boundary = {
    kind : boundary_kind;
    site : SM.Site.t;
    source_order : int option;
    control_conditions : bexp list;
    uniform_vars : Variable.Set.t;
    phase_before : Phase.t;
    phase_after : Phase.t;
    target_config : SM.Target_config.t;
  }

  type event = Memory of memory | Boundary of boundary

  type t = {
    name : string;
    target_config : SM.Target_config.t;
    memory_globals : Variable.Set.t;
    uniform_vars : Variable.Set.t;
    precondition : bexp;
    events : event list;
  }

  let memory_origin_to_string : memory_origin -> string = function
    | Ordinary_read -> "ordinary_read"
    | Ordinary_write -> "ordinary_write"
    | Ordinary_atomic -> "ordinary_atomic"

  let boundary_kind_to_string : boundary_kind -> string = function
    | Workgroup_barrier -> "workgroup_barrier"
    | Subgroup_barrier -> "subgroup_barrier"
    | Subgroup_collective -> "subgroup_collective"
    | Matrix_collective kind ->
        "matrix_collective:" ^ SM.Matrix.collective_kind_to_string kind

  let memory_events (kernel : t) : memory list =
    kernel.events
    |> List.filter_map (function
      | Memory memory -> Some memory
      | Boundary _ -> None)

  let boundary_events (kernel : t) : boundary list =
    kernel.events
    |> List.filter_map (function
      | Boundary boundary -> Some boundary
      | Memory _ -> None)

  let site_control (site_controls : SS.site_control list) (site : SM.Site.t) :
      SS.site_control option =
    site_controls
    |> List.find_opt (fun (control : SS.site_control) ->
        Int.equal control.site_id (SM.Site.id site))

  let site_source_order (site_controls : SS.site_control list)
      (site : SM.Site.t) : int option =
    site_control site_controls site
    |> Option.map (fun (control : SS.site_control) -> control.source_order)

  let site_control_conditions (site_controls : SS.site_control list)
      (site : SM.Site.t) : bexp list =
    site_control site_controls site
    |> Option.map (fun (control : SS.site_control) -> control.conditions)
    |> Option.value ~default:[]

  let site_uniform_vars (site_controls : SS.site_control list)
      (site : SM.Site.t) : Variable.Set.t =
    site_control site_controls site
    |> Option.map (fun (control : SS.site_control) -> control.uniform_vars)
    |> Option.value ~default:Variable.Set.empty

  let ordinary_memory_origin : SS.ordinary_memory_kind -> memory_origin =
    function
    | SS.Ordinary_read -> Ordinary_read
    | SS.Ordinary_write -> Ordinary_write
    | SS.Ordinary_atomic -> Ordinary_atomic

  let ordinary_site_to_string (site : SS.ordinary_memory_site) : string =
    let location =
      site.location
      |> Option.map (fun location -> "@" ^ Stage0.Location.to_string location)
      |> Option.value ~default:""
    in
    Printf.sprintf "ordinary#%d/order#%d[%s]%s" site.id site.source_order
      site.label location

  let ordinary_memory (memory_effect : SS.ordinary_memory_effect) : memory =
    let runtime = memory_effect.runtime_condition |> Option.to_list in
    let phase : Phase.t =
      {
        workgroup = memory_effect.phase.workgroup;
        subgroup = memory_effect.phase.subgroup;
      }
    in
    {
      origin = ordinary_memory_origin memory_effect.kind;
      source_site = Some (ordinary_site_to_string memory_effect.site);
      source_order = Some memory_effect.site.source_order;
      access = memory_effect.access;
      source_conditions = memory_effect.source_conditions;
      runtime_condition = memory_effect.runtime_condition;
      condition = Exp.b_and_ex (memory_effect.source_conditions @ runtime);
      phase;
      target_config = memory_effect.target_config;
    }

  type builder = {
    target_config : SM.Target_config.t;
    site_controls : SS.site_control list;
    phase : Phase.t;
    events_rev : event list;
  }

  let add_boundary ~(kind : boundary_kind) ~(site : SM.Site.t)
      ~(phase_after : Phase.t) (builder : builder) : builder =
    let event =
      Boundary
        {
          kind;
          site;
          source_order = site_source_order builder.site_controls site;
          control_conditions =
            site_control_conditions builder.site_controls site;
          uniform_vars = site_uniform_vars builder.site_controls site;
          phase_before = builder.phase;
          phase_after;
          target_config = builder.target_config;
        }
    in
    {
      builder with
      phase = phase_after;
      events_rev = event :: builder.events_rev;
    }

  let add_stmt (builder : builder) (stmt : SM.Stmt.t) : builder =
    match stmt with
    | Workgroup_barrier barrier ->
        let phase_after =
          if SM.Barrier.orders_memory barrier.kind then
            Phase.enter_workgroup builder.phase
          else builder.phase
        in
        add_boundary ~kind:Workgroup_barrier ~site:barrier.site ~phase_after
          builder
    | Subgroup_barrier barrier ->
        let phase_after =
          if SM.Barrier.orders_memory barrier.kind then
            Phase.enter_subgroup barrier.site builder.phase
          else builder.phase
        in
        add_boundary ~kind:Subgroup_barrier ~site:barrier.site ~phase_after
          builder
    | Subgroup_collective collective ->
        add_boundary ~kind:Subgroup_collective ~site:collective.site
          ~phase_after:builder.phase builder
    | Matrix_collective collective ->
        add_boundary ~kind:(Matrix_collective collective.kind)
          ~site:collective.site ~phase_after:builder.phase builder

  let explicit_target_config (kernel : SM.Kernel.t) :
      (SM.Target_config.t, error) result =
    match kernel.target_config with
    | SM.Target_config.Cuda _ | SM.Target_config.Vulkan _ ->
        Ok kernel.target_config
    | SM.Target_config.Missing _ ->
        Error
          (Missing_explicit_target_config
             {
               kernel = kernel.name;
               target_config = SM.Target_config.to_string kernel.target_config;
             })

  let validate_ordinary_memory_effect_config (config : SM.Target_config.t)
      (memory_effect : SS.ordinary_memory_effect) : (unit, error) result =
    let expected = SM.Target_config.to_string config in
    let actual = SM.Target_config.to_string memory_effect.target_config in
    if String.equal expected actual then Ok ()
    else
      Error
        (Ordinary_effect_target_config_mismatch
           {
             expected;
             actual;
             memory_effect = SS.ordinary_memory_effect_to_string memory_effect;
           })

  let validate_repeated_dynamic_site ~(kernel : string) (stmt : SM.Stmt.t) :
      (unit, error) result =
    let site = SM.Stmt.site stmt in
    if not (SM.Site.may_repeat site) then Ok ()
    else
      let unsupported construct =
        Error
          (Repeated_dynamic_site_unsupported
             { kernel; site = SM.Site.to_string site; construct })
      in
      match stmt with
      | (Workgroup_barrier barrier | Subgroup_barrier barrier)
        when SM.Barrier.orders_memory barrier.kind ->
          unsupported "a memory-ordering barrier"
      | Workgroup_barrier _ | Subgroup_barrier _ | Subgroup_collective _
      | Matrix_collective _ ->
          Ok ()

  let from_subgroup_kernel (kernel : SS.subgroup_kernel) : (t, error) result =
    let ( let* ) = Result.bind in
    let matrix_kernel = kernel.matrix_kernel in
    let* target_config = explicit_target_config matrix_kernel in
    let* () =
      kernel.ordinary_memory_effects
      |> List.fold_left
           (fun result memory_effect ->
             let* () = result in
             validate_ordinary_memory_effect_config target_config memory_effect)
           (Ok ())
    in
    let* () =
      matrix_kernel.body
      |> List.fold_left
           (fun result stmt ->
             let* () = result in
             validate_repeated_dynamic_site ~kernel:matrix_kernel.name stmt)
           (Ok ())
    in
    let builder =
      {
        target_config;
        site_controls = kernel.site_controls;
        phase = Phase.root;
        events_rev = [];
      }
    in
    let events =
      List.fold_left add_stmt builder matrix_kernel.body |> fun builder ->
      List.rev builder.events_rev
    in
    let ordinary_events =
      kernel.ordinary_memory_effects
      |> List.map (fun memory_effect -> Memory (ordinary_memory memory_effect))
    in
    Ok
      {
        name = matrix_kernel.name;
        target_config;
        memory_globals = kernel.memory_globals;
        uniform_vars = kernel.uniform_vars;
        precondition = kernel.launch_precondition;
        events = events @ ordinary_events;
      }
end

module Subgroup_obligation = struct
  module SM = Inference.Subgroup_matrix
  module SS = Inference.Subgroup_source

  type error =
    | Subgroup_config_error of SM.Target_config.error
    | Invalid_block_dim of Dim3.t
    | Invalid_symbolic_checked_block_dim of string
    | Incomplete_launch_checked_block_dim of string list
    | Conflicting_checked_block_dim_inputs
    | Ordinary_effect_target_config_mismatch of {
        expected : string;
        actual : string;
        memory_effect : string;
      }
    | Repeated_dynamic_site_unsupported of {
        kernel : string;
        site : string;
        construct : string;
      }

  let error_to_string : error -> string = function
    | Subgroup_config_error error -> SM.Target_config.error_to_string error
    | Invalid_block_dim block_dim ->
        Printf.sprintf
          "invalid checked block dimensions %s: dimensions must be positive"
          (Dim3.to_string block_dim)
    | Invalid_symbolic_checked_block_dim reason ->
        "invalid symbolic checked block dimensions: " ^ reason
    | Incomplete_launch_checked_block_dim dimensions ->
        "incomplete launch-derived checked block dimensions: missing "
        ^ String.concat ", " dimensions
    | Conflicting_checked_block_dim_inputs ->
        "provide either concrete checked block dimensions or symbolic checked \
         block dimensions, not both"
    | Ordinary_effect_target_config_mismatch { expected; actual; memory_effect }
      ->
        Printf.sprintf
          "ordinary source memory effect target configuration mismatch: \
           expected %s, got %s for %s"
          expected actual memory_effect
    | Repeated_dynamic_site_unsupported { kernel; site; construct } ->
        Printf.sprintf
          "kernel '%s' contains %s at repeating %s; dynamic invocation \
           matching is not yet supported"
          kernel construct site

  let error_of_event_error : Subgroup_event.error -> error = function
    | Missing_explicit_target_config _ ->
        Subgroup_config_error
          (SM.Target_config.Unsupported_target_configuration
             {
               target = SM.Target_config.Cuda_like;
               reason = "missing explicit subgroup lane mapping";
             })
    | Ordinary_effect_target_config_mismatch { expected; actual; memory_effect }
      ->
        Ordinary_effect_target_config_mismatch
          { expected; actual; memory_effect }
    | Repeated_dynamic_site_unsupported { kernel; site; construct } ->
        Repeated_dynamic_site_unsupported { kernel; site; construct }

  module Subgroup_phase_key = struct
    type t = int list

    let root : t = []
    let push (site : SM.Site.t) (phase : t) : t = phase @ [ SM.Site.id site ]
    let equal : t -> t -> bool = List.equal Int.equal
    let to_string = Subgroup_event.Phase.subgroup_to_string
  end

  type access_origin = Subgroup_event.memory_origin =
    | Ordinary_read
    | Ordinary_write
    | Ordinary_atomic

  let access_origin_to_string : access_origin -> string =
    Subgroup_event.memory_origin_to_string

  type conditional_access = {
    origin : access_origin;
    source_site : string option;
    source_order : int option;
    access : Access.t;
    condition : Exp.bexp;
    subgroup_phase : Subgroup_phase_key.t;
  }

  type workgroup_phase = { id : int; accesses : conditional_access list }
  type phased_kernel = { name : string; phases : workgroup_phase list }

  type obligation = {
    id : int;
    phase_id : int;
    array_name : string;
    left : conditional_access;
    right : conditional_access;
    goal : Exp.bexp;
  }

  type checked_dimension = {
    checked_dimension_variable : Variable.t;
    checked_dimension_value : Exp.nexp;
    checked_dimension_upper_bound : Exp.nexp;
    checked_dimension_source : string;
    checked_dimension_positive_guard : Exp.bexp option;
  }

  type checked_block_dim = {
    checked_dim_x : checked_dimension;
    checked_dim_y : checked_dimension;
    checked_dim_z : checked_dimension;
  }

  let checked_block_dim_dimensions (checked_block_dim : checked_block_dim) :
      checked_dimension list =
    [
      checked_block_dim.checked_dim_x;
      checked_block_dim.checked_dim_y;
      checked_block_dim.checked_dim_z;
    ]

  let checked_dimension_to_string (dimension : checked_dimension) : string =
    Variable.name dimension.checked_dimension_variable
    ^ "="
    ^ Exp.n_to_string dimension.checked_dimension_value

  let checked_block_dim_to_string (checked_block_dim : checked_block_dim) :
      string =
    checked_block_dim |> checked_block_dim_dimensions
    |> List.map (fun dimension ->
        Exp.n_to_string dimension.checked_dimension_value)
    |> String.concat ", "
    |> fun body -> "[" ^ body ^ "]"

  let concrete_checked_dimension ~(variable : Variable.t) ~(value : int)
      ~(source : string) : checked_dimension =
    {
      checked_dimension_variable = variable;
      checked_dimension_value = Exp.Num value;
      checked_dimension_upper_bound = Exp.Var variable;
      checked_dimension_source = source;
      checked_dimension_positive_guard = None;
    }

  let checked_block_dim_of_dim3 (block_dim : Dim3.t) :
      (checked_block_dim, error) result =
    if not (List.for_all (fun value -> value > 0) (Dim3.to_list block_dim)) then
      Error (Invalid_block_dim block_dim)
    else
      Ok
        {
          checked_dim_x =
            concrete_checked_dimension ~variable:Variable.bdim_x
              ~value:block_dim.x ~source:"concrete Dim3.x";
          checked_dim_y =
            concrete_checked_dimension ~variable:Variable.bdim_y
              ~value:block_dim.y ~source:"concrete Dim3.y";
          checked_dim_z =
            concrete_checked_dimension ~variable:Variable.bdim_z
              ~value:block_dim.z ~source:"concrete Dim3.z";
        }

  let launch_checked_dimension ~(variable : Variable.t) (value : Exp.nexp) :
      checked_dimension =
    {
      checked_dimension_variable = variable;
      checked_dimension_value = value;
      checked_dimension_upper_bound = value;
      checked_dimension_source = "synthesized launch assertion";
      checked_dimension_positive_guard = Some (Exp.n_gt value (Exp.Num 0));
    }

  let checked_block_dim_of_launch_dimensions
      (dimensions : Exp.nexp Variable.Map.t) :
      (checked_block_dim option, error) result =
    let axes =
      [
        ("blockDim.x", Variable.bdim_x);
        ("blockDim.y", Variable.bdim_y);
        ("blockDim.z", Variable.bdim_z);
      ]
    in
    let present =
      List.filter_map
        (fun (name, variable) ->
          Variable.Map.find_opt variable dimensions
          |> Option.map (fun value -> (name, variable, value)))
        axes
    in
    match present with
    | [] -> Ok None
    | _ when List.length present <> List.length axes ->
        let missing =
          axes
          |> List.filter_map (fun (name, variable) ->
              if Variable.Map.mem variable dimensions then None else Some name)
        in
        Error (Incomplete_launch_checked_block_dim missing)
    | [ (_, _, x); (_, _, y); (_, _, z) ] ->
        Ok
          (Some
             {
               checked_dim_x =
                 launch_checked_dimension ~variable:Variable.bdim_x x;
               checked_dim_y =
                 launch_checked_dimension ~variable:Variable.bdim_y y;
               checked_dim_z =
                 launch_checked_dimension ~variable:Variable.bdim_z z;
             })
    | _ -> failwith "checked block dimension axis accounting"

  let symbolic_checked_dimension ~(variable : Variable.t) ~(parameter : string)
      ~(source : string) ~(candidate_values : int list)
      ~(positive_guard_source : string) : (checked_dimension, error) result =
    if String.equal parameter "" then
      Error
        (Invalid_symbolic_checked_block_dim
           (Variable.name variable ^ " has an empty symbolic parameter"))
    else if
      candidate_values = []
      || List.exists (fun candidate -> candidate <= 0) candidate_values
    then
      Error
        (Invalid_symbolic_checked_block_dim
           (Variable.name variable
          ^ " has missing or non-positive symbolic candidates"))
    else if String.equal positive_guard_source "" then
      Error
        (Invalid_symbolic_checked_block_dim
           (Variable.name variable ^ " is missing a positive guard"))
    else
      let parameter = Variable.from_name parameter in
      let value = Exp.Var parameter in
      Ok
        {
          checked_dimension_variable = variable;
          checked_dimension_value = value;
          checked_dimension_upper_bound = value;
          checked_dimension_source = source;
          checked_dimension_positive_guard = Some (Exp.n_gt value (Exp.Num 0));
        }

  let checked_dimension_free_names (dimension : checked_dimension)
      (fns : Variable.Set.t) : Variable.Set.t =
    let fns = Exp.n_free_names dimension.checked_dimension_value fns in
    let fns = Exp.n_free_names dimension.checked_dimension_upper_bound fns in
    match dimension.checked_dimension_positive_guard with
    | None -> fns
    | Some guard -> Exp.b_free_names guard fns

  let checked_block_dim_free_names (checked_block_dim : checked_block_dim)
      (fns : Variable.Set.t) : Variable.Set.t =
    checked_block_dim |> checked_block_dim_dimensions
    |> List.fold_left
         (fun fns dimension -> checked_dimension_free_names dimension fns)
         fns

  let task_suffix (task : Task.t) : string = "$" ^ Task.to_string task

  let project_var (task : Task.t) (x : Variable.t) : Variable.t =
    Variable.add_suffix (task_suffix task) x

  let var_is_global (globals : Variable.Set.t) (x : Variable.t) : bool =
    Variable.Set.mem x globals
    || Variable.Set.exists
         (fun root ->
           String.starts_with
             ~prefix:(Variable.name root ^ ".")
             (Variable.name x))
         globals

  let thread_projection (task : Task.t) : SM.Target_config.thread_projection =
    SM.Target_config.cuda_thread_idx_with_suffix (task_suffix task)

  (* A thread whose built-ins in [globals] keep their name, as
     [project_nexp globals] leaves them. *)
  let thread_projection_with_globals (globals : Variable.Set.t) (task : Task.t)
      : SM.Target_config.thread_projection =
    SM.Target_config.thread_idx_with_suffix ~keep:(var_is_global globals)
      (task_suffix task)

  let same_subgroup_condition (config : SM.Target_config.t) :
      (Exp.bexp, error) result =
    SM.Target_config.same_subgroup config
      ~left:(thread_projection Task.Task1)
      ~right:(thread_projection Task.Task2)
    |> Result.map_error (fun error -> Subgroup_config_error error)

  (* [same_subgroup_condition] with the names of [globals] shared by both
     threads; the same for CUDA, whose relation names thread indices only. *)
  let same_subgroup_condition_with ~(globals : Variable.Set.t)
      (config : SM.Target_config.t) : (Exp.bexp, error) result =
    SM.Target_config.same_subgroup config
      ~left:(thread_projection_with_globals globals Task.Task1)
      ~right:(thread_projection_with_globals globals Task.Task2)
    |> Result.map_error (fun error -> Subgroup_config_error error)

  (* The target's facts about the subgroup built-ins of the two threads. *)
  let subgroup_facts ~(globals : Variable.Set.t) (config : SM.Target_config.t)
      : Exp.bexp option =
    SM.Target_config.subgroup_facts config
      ~left:(thread_projection_with_globals globals Task.Task1)
      ~right:(thread_projection_with_globals globals Task.Task2)

  let not_ordered_by_subgroup_condition ?(globals = Variable.Set.empty)
      (config : SM.Target_config.t) (left : conditional_access)
      (right : conditional_access) : (Exp.bexp, error) result =
    if Subgroup_phase_key.equal left.subgroup_phase right.subgroup_phase then
      Ok (Exp.Bool true)
    else same_subgroup_condition_with ~globals config |> Result.map Exp.b_not

  let conditional_access_of_memory (memory : Subgroup_event.memory) :
      conditional_access =
    {
      origin = memory.origin;
      source_site = memory.source_site;
      source_order = memory.source_order;
      access = memory.access;
      condition = memory.condition;
      subgroup_phase = memory.phase.subgroup;
    }

  module IntMap = Map.Make (Int)

  let add_access_to_phase (phase_id : int) (access : conditional_access)
      (phases : conditional_access list IntMap.t) :
      conditional_access list IntMap.t =
    let accesses =
      IntMap.find_opt phase_id phases |> Option.value ~default:[]
    in
    IntMap.add phase_id (accesses @ [ access ]) phases

  let phases_of_unified_events (kernel : Subgroup_event.t) : phased_kernel =
    let phases =
      kernel |> Subgroup_event.memory_events
      |> List.fold_left
           (fun phases (memory : Subgroup_event.memory) ->
             add_access_to_phase memory.phase.workgroup
               (conditional_access_of_memory memory)
               phases)
           IntMap.empty
    in
    {
      name = kernel.name;
      phases =
        phases |> IntMap.bindings
        |> List.map (fun (id, accesses) -> { id; accesses });
    }

  let kernel_with_config (config : SM.Target_config.t) (kernel : SM.Kernel.t) :
      SM.Kernel.t =
    SM.Kernel.make ~target_config:config ~name:kernel.name kernel.body

  let subgroup_kernel ?config ?(site_controls = [])
      ?(memory_globals = Variable.Set.empty)
      ?(uniform_vars = Variable.Set.empty) ?(ordinary_memory_effects = [])
      ?(launch_precondition = Exp.Bool true)
      ?(launch_dimensions = Variable.Map.empty) (kernel : SM.Kernel.t) :
      SS.subgroup_kernel =
    let matrix_kernel =
      match config with
      | Some config -> kernel_with_config config kernel
      | None -> kernel
    in
    {
      matrix_kernel;
      site_controls;
      uniform_vars;
      memory_globals;
      ordinary_memory_effects;
      launch_precondition;
      launch_dimensions;
    }

  let unified_events_of_kernel ?config ?site_controls ?memory_globals
      ?uniform_vars ?ordinary_memory_effects ?launch_precondition
      (kernel : SM.Kernel.t) : (Subgroup_event.t, error) result =
    subgroup_kernel ?config ?site_controls ?memory_globals ?uniform_vars
      ?ordinary_memory_effects ?launch_precondition kernel
    |> Subgroup_event.from_subgroup_kernel
    |> Result.map_error error_of_event_error

  let phases_of_kernel ?(site_controls = []) (kernel : SM.Kernel.t) :
      phased_kernel =
    match unified_events_of_kernel ~site_controls kernel with
    | Ok events -> phases_of_unified_events events
    | Error error ->
        failwith
          ("Memory_event.Subgroup_obligation.phases_of_kernel: "
         ^ error_to_string error)

  let phases_with_ordinary_memory_effects ?(site_controls = [])
      ~(ordinary_memory_effects : SS.ordinary_memory_effect list)
      (kernel : SM.Kernel.t) : phased_kernel =
    match
      unified_events_of_kernel ~site_controls ~ordinary_memory_effects kernel
    with
    | Ok events -> phases_of_unified_events events
    | Error error ->
        failwith
          ("Memory_event.Subgroup_obligation.phases_with_ordinary_memory_effects: "
         ^ error_to_string error)

  let project_nexp (globals : Variable.Set.t) (task : Task.t) (expr : Exp.nexp)
      : Exp.nexp =
    let rec project_n (expr : Exp.nexp) : Exp.nexp =
      match expr with
      | Num _ -> expr
      | Var x when var_is_global globals x -> expr
      | Var x -> Var (project_var task x)
      | Unary (op, expr) -> Unary (op, project_n expr)
      | Binary (op, left, right) -> Binary (op, project_n left, project_n right)
      | NCall (name, exprs) -> NCall (name, List.map project_n exprs)
      | ReadResult read ->
          ReadResult { read with args = List.map project_n read.args }
      | Convert conversion ->
          Convert { conversion with arg = project_n conversion.arg }
      | NIf (cond, left, right) ->
          NIf (project_b cond, project_n left, project_n right)
      | CastInt cond -> CastInt (project_b cond)
    and project_b (cond : Exp.bexp) : Exp.bexp =
      match cond with
      | Bool _ -> cond
      | NRel (op, left, right) -> NRel (op, project_n left, project_n right)
      | BRel (op, left, right) -> BRel (op, project_b left, project_b right)
      | BNot cond -> BNot (project_b cond)
      | Pred (name, exprs) -> Pred (name, List.map project_n exprs)
      | CastBool expr -> CastBool (project_n expr)
      | Distinct exprs -> Distinct (List.map project_n exprs)
      | AtomicResult { target; array; index; operation } ->
          AtomicResult
            {
              target;
              array;
              index = List.map project_n index;
              operation = Atomic.Operation.map project_n operation;
            }
      | IsThreadUnif expr -> IsThreadUnif (project_n expr)
    in
    project_n expr

  let project_bexp (globals : Variable.Set.t) (task : Task.t) (cond : Exp.bexp)
      : Exp.bexp =
    match project_nexp globals task (CastInt cond) with
    | CastInt cond -> cond
    | _ -> failwith "internal error: boolean projection changed expression kind"

  let projected_thread_distinct : Exp.bexp =
    let neq x =
      Exp.n_neq
        (Exp.Var (project_var Task.Task1 x))
        (Exp.Var (project_var Task.Task2 x))
    in
    Exp.b_or_ex (List.map neq Variable.tid_list)

  let block_index_domain_condition : Exp.bexp =
    List.map2
      (fun block_idx grid_dim ->
        let block_idx = Exp.Var block_idx in
        Exp.b_and
          (Exp.n_ge block_idx (Exp.Num 0))
          (Exp.n_lt block_idx (Exp.Var grid_dim)))
      Variable.bid_list Variable.gdim_list
    |> Exp.b_and_ex

  let checked_invocation_domain_condition
      (checked_block_dim : checked_block_dim) : (Exp.bexp, error) result =
    let dimensions = checked_block_dim_dimensions checked_block_dim in
    let block_dim_facts =
      List.map
        (fun dimension ->
          Exp.n_eq (Exp.Var dimension.checked_dimension_variable)
            dimension.checked_dimension_value)
        dimensions
    in
    let positive_guards =
      dimensions
      |> List.filter_map (fun dimension ->
          dimension.checked_dimension_positive_guard)
    in
    let checked_precondition =
      Exp.b_and_ex (block_dim_facts @ positive_guards)
    in
    let task_bounds task =
      List.map2
        (fun thread_idx dimension ->
          let projected = Exp.Var (project_var task thread_idx) in
          Exp.b_and
            (Exp.n_ge projected (Exp.Num 0))
            (Exp.n_lt projected dimension.checked_dimension_upper_bound))
        Variable.tid_list dimensions
    in
    Ok
      (Exp.b_and_ex
         ((checked_precondition :: task_bounds Task.Task1)
         @ task_bounds Task.Task2))

  let symbolic_invocation_domain_condition : Exp.bexp =
    let dimensions =
      [
        (Variable.tid_x, Variable.bdim_x);
        (Variable.tid_y, Variable.bdim_y);
        (Variable.tid_z, Variable.bdim_z);
      ]
    in
    let positive_dimensions =
      List.map
        (fun (_, block_dim) -> Exp.n_gt (Exp.Var block_dim) (Exp.Num 0))
        dimensions
    in
    let task_bounds task =
      List.map
        (fun (thread_idx, block_dim) ->
          let projected = Exp.Var (project_var task thread_idx) in
          Exp.b_and
            (Exp.n_ge projected (Exp.Num 0))
            (Exp.n_lt projected (Exp.Var block_dim)))
        dimensions
    in
    Exp.b_and_ex
      (positive_dimensions @ task_bounds Task.Task1 @ task_bounds Task.Task2)

  let checked_block_dim_precondition (checked_block_dim : checked_block_dim) :
      Exp.bexp =
    checked_block_dim_dimensions checked_block_dim
    |> List.concat_map (fun dimension ->
        Exp.n_eq (Exp.Var dimension.checked_dimension_variable)
          dimension.checked_dimension_value
        :: Option.to_list dimension.checked_dimension_positive_guard)
    |> Exp.b_and_ex

  let invocation_domain_condition ?checked_block_dim ?block_dim () :
      (Exp.bexp, error) result =
    match (checked_block_dim, block_dim) with
    | Some _, Some _ -> Error Conflicting_checked_block_dim_inputs
    | Some checked_block_dim, None ->
        checked_invocation_domain_condition checked_block_dim
    | None, Some block_dim ->
        let ( let* ) = Result.bind in
        let* checked_block_dim = checked_block_dim_of_dim3 block_dim in
        checked_invocation_domain_condition checked_block_dim
    | None, None -> Ok symbolic_invocation_domain_condition

  let index_match_condition (left : Access.t) (right : Access.t) : Exp.bexp =
    Access_pair.index_match left right

  let obligation_goal ?(globals = Variable.Set.empty)
      ?(precondition = Exp.Bool true) ?checked_block_dim ?block_dim
      (config : SM.Target_config.t) (left : conditional_access)
      (right : conditional_access) : (Exp.bexp, error) result =
    let globals =
      globals
      |> Variable.Set.union Variable.bid_set
      |> Variable.Set.add Variable.bdim_x
      |> Variable.Set.add Variable.bdim_y
      |> Variable.Set.add Variable.bdim_z
      |> Variable.Set.add Variable.gdim_x
      |> Variable.Set.add Variable.gdim_y
      |> Variable.Set.add Variable.gdim_z
    in
    let globals =
      match checked_block_dim with
      | None -> globals
      | Some checked_block_dim ->
          checked_block_dim_free_names checked_block_dim globals
    in
    let left_access =
      Access.map (project_nexp globals Task.Task1) left.access
    in
    let right_access =
      Access.map (project_nexp globals Task.Task2) right.access
    in
    let left_condition = project_bexp globals Task.Task1 left.condition in
    let right_condition = project_bexp globals Task.Task2 right.condition in
    let left_precondition = project_bexp globals Task.Task1 precondition in
    let right_precondition = project_bexp globals Task.Task2 precondition in
    let ( let* ) = Result.bind in
    let* invocation_domain =
      invocation_domain_condition ?checked_block_dim ?block_dim ()
    in
    let* subgroup_condition =
      not_ordered_by_subgroup_condition ~globals config left right
    in
    let subgroup_facts =
      subgroup_facts ~globals config |> Option.to_list
    in
    let instance task access condition site : Access_pair.instance =
      {
        access;
        condition;
        actor = List.map (fun x -> Var (project_var task x)) Variable.tid_list;
        generation = [];
        site;
        lifetime = Access_pair.Instant;
      }
    in
    let conflict =
      Access_pair.conflict
        (instance Task.Task1 left_access left_condition "left")
        (instance Task.Task2 right_access right_condition "right")
    in
    Ok
      (Exp.b_and_ex
         ([
            invocation_domain;
            block_index_domain_condition;
            left_precondition;
            right_precondition;
            conflict;
            subgroup_condition;
          ]
         @ subgroup_facts))

  let group_by_location (accesses : conditional_access list) :
      (string * conditional_access list) list =
    let add_access groups access =
      let name = access.access.array |> Variable.name in
      let existing = List.assoc_opt name groups |> Option.value ~default:[] in
      (name, existing @ [ access ]) :: List.remove_assoc name groups
    in
    List.fold_left add_access [] accesses |> List.rev

  let candidate_pairs (accesses : conditional_access list) :
      (conditional_access * conditional_access) list =
    Access_pair.candidate_pairs ~access:(fun a -> a.access) accesses

  let obligations_of_phased ?globals ?config ?checked_block_dim ?block_dim
      (kernel : Subgroup_event.t) (phased : phased_kernel) :
      (obligation list, error) result =
    let ( let* ) = Result.bind in
    let globals = Option.value globals ~default:kernel.memory_globals in
    let config = Option.value config ~default:kernel.target_config in
    let next_id = ref 0 in
    let make_obligation phase_id array_name left right =
      let* goal =
        obligation_goal ~globals ~precondition:kernel.precondition
          ?checked_block_dim ?block_dim config left right
      in
      let id = !next_id in
      next_id := id + 1;
      Ok { id; phase_id; array_name; left; right; goal }
    in
    (* Two atomic operations of Vulkan invocations do not race. *)
    let candidate_pairs accesses =
      candidate_pairs accesses
      |> List.filter (fun (left, right) ->
          not
            (SM.Target_config.is_vulkan config
            && Access.Mode.is_atomic left.access.mode
            && Access.Mode.is_atomic right.access.mode))
    in
    let obligations_for_phase (phase : workgroup_phase) =
      group_by_location phase.accesses
      |> List.map (fun (array_name, accesses) ->
          candidate_pairs accesses
          |> List.map (fun (left, right) ->
              make_obligation phase.id array_name left right))
      |> List.concat
    in
    let obligations =
      phased.phases |> List.map obligations_for_phase |> List.concat
    in
    List.fold_right
      (fun obligation accum ->
        match (obligation, accum) with
        | Ok obligation, Ok obligations -> Ok (obligation :: obligations)
        | Error error, _ | _, Error error -> Error error)
      obligations (Ok [])

  let obligations_of_events ?globals ?config ?checked_block_dim ?block_dim
      (kernel : Subgroup_event.t) : (obligation list, error) result =
    phases_of_unified_events kernel
    |> obligations_of_phased ?globals ?config ?checked_block_dim ?block_dim
         kernel

  let obligations ?globals ?config ?checked_block_dim ?block_dim
      ?(site_controls = []) ?(ordinary_memory_effects = [])
      ?(precondition = Exp.Bool true) (kernel : SM.Kernel.t) :
      (obligation list, error) result =
    let memory_globals = Option.value globals ~default:Variable.Set.empty in
    let ( let* ) = Result.bind in
    let* events =
      unified_events_of_kernel ?config ~site_controls ~memory_globals
        ~ordinary_memory_effects ~launch_precondition:precondition kernel
    in
    obligations_of_events ~globals:memory_globals ?config ?checked_block_dim
      ?block_dim events

  let obligation_to_string (obligation : obligation) : string =
    Printf.sprintf
      "obligation#%d phase=%d array=%s left=%s/%s right=%s/%s goal=%s"
      obligation.id obligation.phase_id obligation.array_name
      (access_origin_to_string obligation.left.origin)
      (Subgroup_phase_key.to_string obligation.left.subgroup_phase)
      (access_origin_to_string obligation.right.origin)
      (Subgroup_phase_key.to_string obligation.right.subgroup_phase)
      (Exp.b_to_string obligation.goal)
end
