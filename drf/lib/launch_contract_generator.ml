type row_seed = {
  row_id : string;
  template_arg : string;
  template_value : int;
  source_branch : source_branch;
  evidence_artifact_key : string;
  timeout_ms : int;
}

and source_branch =
  | Guarded_if_branch of { condition : string }
  | Else_branch_after of { if_condition : string }

type launch_builtin_dim =
  | Block_dim_x
  | Block_dim_y
  | Block_dim_z
  | Grid_dim_x
  | Grid_dim_y
  | Grid_dim_z

type launch_nexp =
  | Launch_num of int
  | Launch_var of string
  | Launch_builtin of launch_builtin_dim
  | Launch_div of launch_nexp * launch_nexp
  | Launch_mul of launch_nexp * launch_nexp

type shape_fact =
  | Shape_eq of launch_nexp * launch_nexp
  | Shape_gt of launch_nexp * launch_nexp
  | Shape_ge of launch_nexp * launch_nexp
  | Shape_le of launch_nexp * launch_nexp

type shape_contract = {
  shape_global_ints : string list;
  shape_facts : shape_fact list;
  shape_subgroup_size : int option;
}

type contract_family =
  | Gla
  | Wkv
  | Wkv7
  | Solve_tri_fast
  | Finite_type_template

type template_domain =
  | Int_template_domain of { parameter : string; value : int }
  | Finite_type_domain of { parameter : string; values : string list }

type family_seed = {
  family : Launch_contract_rows.family;
  source_file : string;
  preprocessing_profile : string;
  extraction_fixture : string;
  block_dim_source : string;
  grid_dim_source : string;
  dynamic_shared_memory : string;
  feature_class : string;
  required_semantics : string list;
  rows : row_seed list;
}

type t = {
  contract : Launch_contract_rows.t;
  source_branch : source_branch;
  row_shape_preconditions : string list;
  source_file : string;
  preprocessing_profile : string;
  extraction_fixture : string;
  block_dim_source : string;
  grid_dim_source : string;
  dynamic_shared_memory : string;
  feature_class : string;
  required_semantics : string list;
  evidence_artifact_key : string;
  timeout_ms : int;
  shape_contract : shape_contract;
}

type selected_family = Solve_tri_fast

type finite_type_domain = {
  finite_type_parameter : string;
  finite_type_values : string list;
  finite_type_source : string;
}

type finite_type_row = {
  finite_type_row_id : string;
  finite_type_family_key : string;
  finite_type_source_file : string;
  finite_type_manifest_kernel : string;
  finite_type_source_kernel_family : string;
  finite_type_parsed_kernel : string;
  finite_type_template_arg : string;
  finite_type_domains : finite_type_domain list;
  finite_type_block_dim : int list;
  finite_type_grid_dim : int list option;
  finite_type_block_dim_source : string;
  finite_type_grid_dim_source : string;
  finite_type_dynamic_shared_memory : string;
  finite_type_positive_int_params : string list;
  finite_type_positive_shape_guards : string list;
  finite_type_memory_effects : string list;
  finite_type_preprocessing_profile : string;
  finite_type_extraction_fixture : string;
  finite_type_evidence_artifact_key : string;
  finite_type_timeout_ms : int;
}

type launch_value_role =
  | Fixed_by_launch of { value : string; evidence : string }
  | Fixed_by_model_or_template of { value : string; evidence : string }
  | User_symbolic of { domain : string; evidence : string }
  | Derived of {
      expression : string;
      dependencies : string list;
      evidence : string;
    }
  | Equal_to of { variable : string; evidence : string }
  | Profile_bounded of { bound : string; evidence : string }
  | Unknown_blocker of { reason : string }

type context_dim3 = {
  context_dim3_value : int list option;
  context_dim3_source : string;
  context_dim3_role : launch_value_role;
}

type context_positive_param = {
  context_positive_name : string;
  context_positive_guard : string;
  context_positive_role : launch_value_role;
}

type profile_launch_context = {
  context_id : string;
  context_row : finite_type_row;
  context_template_role : launch_value_role;
  context_block_dim : context_dim3;
  context_grid_dim : context_dim3;
  context_dynamic_shared_memory_role : launch_value_role;
  context_positive_params : context_positive_param list;
  context_memory_effect_roles : launch_value_role list;
  context_soundness_boundary : string;
}

type selected_row = {
  selected_row_id : string;
  selected_family : selected_family;
  selected_source_file : string;
  selected_manifest_kernel : string;
  selected_source_kernel_family : string;
  selected_parsed_kernel : string;
  selected_template_arg : string;
  selected_template_bindings : (string * int) list;
  selected_source_branch_conditions : string list;
  selected_preprocessing_profile : string;
  selected_extraction_fixture : string;
  selected_block_dim_source : string;
  selected_grid_dim_source : string;
  selected_concrete_block_dim : int list;
  selected_dynamic_shared_memory : string;
  selected_feature_class : string;
  selected_required_semantics : string list;
  selected_subgroup_helper : string;
  selected_subgroup_size : int;
  selected_evidence_artifact_key : string;
  selected_timeout_ms : int;
}

type solve_tri_fast_row_seed = {
  solve_tri_row_id : string;
  solve_tri_manifest_kernel : string;
  solve_tri_parsed_kernel : string;
  solve_tri_k_template : int;
  solve_tri_branch_case : string;
  solve_tri_preprocessing_profile : string;
  solve_tri_extraction_fixture : string;
  solve_tri_evidence_artifact_key : string;
  solve_tri_timeout_ms : int;
}

type solve_tri_fast_symbolic_row_kind =
  | Symbolic_lookup_anchor
  | Symbolic_unpromoted_candidate

type solve_tri_fast_symbolic_row = {
  solve_tri_symbolic_row_id : string;
  solve_tri_symbolic_manifest_kernel : string;
  solve_tri_symbolic_k_template : int;
  solve_tri_symbolic_branch_case : string;
  solve_tri_symbolic_row_kind : solve_tri_fast_symbolic_row_kind;
}

type solve_tri_fast_family_contract = {
  solve_tri_family : selected_family;
  solve_tri_source_file : string;
  solve_tri_source_kernel_family : string;
  solve_tri_n_template : int;
  solve_tri_block_dim_x : int;
  solve_tri_block_dim_source : string;
  solve_tri_grid_dim_source : string;
  solve_tri_dynamic_shared_memory : string;
  solve_tri_feature_class : string;
  solve_tri_required_semantics : string list;
  solve_tri_subgroup_helper : string;
  solve_tri_subgroup_size : int;
  solve_tri_lookup_rows : solve_tri_fast_row_seed list;
  solve_tri_symbolic_k_rows : solve_tri_fast_symbolic_row list;
  solve_tri_unpromoted_row_ids : string list;
  solve_tri_excluded_row_ids : string list;
}

type launch_contract_row = {
  launch_row_id : string;
  launch_family : contract_family;
  launch_manifest_kernel : string;
  launch_parsed_kernel : string;
  launch_template_arg : string;
  launch_template_param : string option;
  launch_template_value : int option;
  launch_template_bindings : (string * int) list;
  launch_template_domains : template_domain list;
  launch_shape_contract : shape_contract;
  launch_block_dim : int list option;
}

type error =
  | Unknown_generated_row of string
  | Duplicate_generated_row of string

let error_to_string = function
  | Unknown_generated_row row_id ->
      "unknown generated launch-contract row " ^ row_id
  | Duplicate_generated_row row_id ->
      "duplicate generated launch-contract row " ^ row_id

let shared_memory_required_semantics =
  [
    "ordinary_memory_effects";
    "shared_memory_address_space";
    "workgroup_barrier_phase_splitting";
    "dynamic_shared_memory_accounting_when_nonzero";
  ]

let solve_tri_fast_required_semantics =
  shared_memory_required_semantics
  @ [
      "explicit_subgroup_target_config";
      "subgroup_sync_or_shuffle_semantics";
      "separate_workgroup_and_subgroup_phases";
      "subgroup_uniform_participation_check";
    ]

let gla_seed =
  {
    family = Gla;
    source_file = "llama.cpp/ggml/src/ggml-cuda/gla.cu";
    preprocessing_profile =
      "agent_results/rewrite/component_summaries/G504R/preprocessing_profile.md";
    extraction_fixture =
      "agent_results/rewrite/component_summaries/G504R/overlay/gla.cu";
    block_dim_source = "C / H";
    grid_dim_source = "B * H";
    dynamic_shared_memory = "0";
    feature_class = "shared_memory_syncthreads";
    required_semantics = shared_memory_required_semantics;
    rows =
      [
        {
          row_id = "L072";
          template_arg = "64";
          template_value = 64;
          source_branch = Guarded_if_branch { condition = "C / H == 64" };
          evidence_artifact_key = "g504r_launch_contract";
          timeout_ms = 1000;
        };
        {
          row_id = "L073";
          template_arg = "128";
          template_value = 128;
          source_branch = Else_branch_after { if_condition = "C / H == 64" };
          evidence_artifact_key = "h501_launch_contract";
          timeout_ms = 10000;
        };
      ];
  }

let wkv_seed =
  {
    family = Wkv;
    source_file = "llama.cpp/ggml/src/ggml-cuda/wkv.cu";
    preprocessing_profile =
      "agent_results/rewrite/component_summaries/H502/preprocessing_profile.md";
    extraction_fixture =
      "agent_results/rewrite/component_summaries/G504/overlay/wkv.cu";
    block_dim_source = "C / H";
    grid_dim_source = "B * H";
    dynamic_shared_memory = "0";
    feature_class = "shared_memory_syncthreads";
    required_semantics = shared_memory_required_semantics;
    rows =
      [
        {
          row_id = "L143";
          template_arg = "CUDA_WKV_BLOCK_SIZE";
          template_value = 64;
          source_branch =
            Guarded_if_branch { condition = "C / H == CUDA_WKV_BLOCK_SIZE" };
          evidence_artifact_key = "h502_launch_contract";
          timeout_ms = 10000;
        };
        {
          row_id = "L144";
          template_arg = "CUDA_WKV_BLOCK_SIZE * 2";
          template_value = 128;
          source_branch =
            Else_branch_after { if_condition = "C / H == CUDA_WKV_BLOCK_SIZE" };
          evidence_artifact_key = "h506_launch_contract";
          timeout_ms = 10000;
        };
      ];
  }

let wkv7_seed =
  {
    family = Wkv7;
    source_file = "llama.cpp/ggml/src/ggml-cuda/wkv.cu";
    preprocessing_profile =
      "agent_results/rewrite/component_summaries/H502/preprocessing_profile.md";
    extraction_fixture =
      "agent_results/rewrite/component_summaries/G504/overlay/wkv.cu";
    block_dim_source = "C / H";
    grid_dim_source = "B * H";
    dynamic_shared_memory = "0";
    feature_class = "shared_memory_syncthreads";
    required_semantics = shared_memory_required_semantics;
    rows =
      [
        {
          row_id = "L145";
          template_arg = "CUDA_WKV_BLOCK_SIZE";
          template_value = 64;
          source_branch =
            Guarded_if_branch { condition = "C / H == CUDA_WKV_BLOCK_SIZE" };
          evidence_artifact_key = "h507_launch_contract";
          timeout_ms = 10000;
        };
        {
          row_id = "L146";
          template_arg = "CUDA_WKV_BLOCK_SIZE * 2";
          template_value = 128;
          source_branch =
            Else_branch_after { if_condition = "C / H == CUDA_WKV_BLOCK_SIZE" };
          evidence_artifact_key = "h508_launch_contract";
          timeout_ms = 10000;
        };
      ];
  }

let family_seeds = [ gla_seed; wkv_seed; wkv7_seed ]

let int_template_domain parameter value =
  Int_template_domain { parameter; value }

let finite_type_template_domain domain =
  Finite_type_domain
    {
      parameter = domain.finite_type_parameter;
      values = domain.finite_type_values;
    }

let launch_value_role_blocks_exact = function
  | Unknown_blocker _ | Profile_bounded _ -> true
  | Fixed_by_launch _ | Fixed_by_model_or_template _ | User_symbolic _
  | Derived _ | Equal_to _ ->
      false

let launch_value_role_to_string = function
  | Fixed_by_launch { value; evidence } ->
      "fixed_by_launch(" ^ value ^ ") from " ^ evidence
  | Fixed_by_model_or_template { value; evidence } ->
      "fixed_by_model_or_template(" ^ value ^ ") from " ^ evidence
  | User_symbolic { domain; evidence } ->
      "user_symbolic(" ^ domain ^ ") from " ^ evidence
  | Derived { expression; dependencies; evidence } ->
      "derived(" ^ expression ^ "; deps="
      ^ String.concat "," dependencies
      ^ ") from " ^ evidence
  | Equal_to { variable; evidence } ->
      "equal_to(" ^ variable ^ ") from " ^ evidence
  | Profile_bounded { bound; evidence } ->
      "profile_bounded(" ^ bound ^ ") from " ^ evidence
  | Unknown_blocker { reason } -> "unknown_blocker(" ^ reason ^ ")"

let profile_launch_context_roles context =
  [
    ("template", context.context_template_role);
    ("block_dim", context.context_block_dim.context_dim3_role);
    ("grid_dim", context.context_grid_dim.context_dim3_role);
    ("dynamic_shared_memory", context.context_dynamic_shared_memory_role);
  ]
  @ List.map
      (fun param ->
        ("positive:" ^ param.context_positive_name, param.context_positive_role))
      context.context_positive_params
  @ List.mapi
      (fun index role -> ("memory_effect:" ^ string_of_int index, role))
      context.context_memory_effect_roles

let profile_launch_context_blockers context =
  profile_launch_context_roles context
  |> List.filter_map (fun (field, role) ->
      if launch_value_role_blocks_exact role then
        Some (field ^ "=" ^ launch_value_role_to_string role)
      else None)

let require_exact_profile_launch_context context =
  match profile_launch_context_blockers context with
  | [] -> ()
  | blockers ->
      invalid_arg
        ("profile launch context " ^ context.context_id
       ^ " is not exact-launch-contract ready: "
        ^ String.concat "; " blockers)

let finite_type_row_of_profile_launch_context context =
  require_exact_profile_launch_context context;
  context.context_row

let eq lhs rhs = Shape_eq (lhs, rhs)
let gt lhs rhs = Shape_gt (lhs, rhs)
let le lhs rhs = Shape_le (lhs, rhs)
let num value = Launch_num value
let named name = Launch_var name
let dim dim = Launch_builtin dim
let positive name = gt (named name) (num 0)

let dim3_eq_facts = function
  | [ x; y; z ] ->
      [
        eq (dim Block_dim_x) (num x);
        eq (dim Block_dim_y) (num y);
        eq (dim Block_dim_z) (num z);
      ]
  | _ -> invalid_arg "launch shape requires a three-element dim3"

let grid_dim3_eq_facts = function
  | [ x; y; z ] ->
      [
        eq (dim Grid_dim_x) (num x);
        eq (dim Grid_dim_y) (num y);
        eq (dim Grid_dim_z) (num z);
      ]
  | _ -> invalid_arg "launch shape requires a three-element grid dim3"

let symbolic_grid_facts =
  [
    gt (dim Grid_dim_x) (num 0);
    eq (dim Grid_dim_y) (num 1);
    eq (dim Grid_dim_z) (num 1);
  ]

let standard_row_shape_contract (contract : Launch_contract_rows.t) =
  {
    shape_global_ints = [ "B"; "T"; "C"; "H"; contract.template_param ];
    shape_facts =
      [
        eq (named contract.template_param) (num contract.template_value);
        eq (dim Block_dim_x) (num contract.template_value);
        eq (dim Block_dim_y) (num 1);
        eq (dim Block_dim_z) (num 1);
        eq (Launch_div (named "C", named "H")) (num contract.template_value);
        positive "B";
        positive "T";
        positive "C";
        positive "H";
        eq (dim Grid_dim_x) (Launch_mul (named "B", named "H"));
        eq (dim Grid_dim_y) (num 1);
        eq (dim Grid_dim_z) (num 1);
      ];
    shape_subgroup_size = None;
  }

let selected_row_shape_contract (selected : selected_row) =
  {
    shape_global_ints = List.map fst selected.selected_template_bindings;
    shape_facts =
      (selected.selected_template_bindings
      |> List.concat_map (fun (name, value) ->
          [ eq (named name) (num value); gt (named name) (num 0) ]))
      @ dim3_eq_facts selected.selected_concrete_block_dim
      @ symbolic_grid_facts;
    shape_subgroup_size = Some selected.selected_subgroup_size;
  }

let finite_type_shape_contract (row : finite_type_row) =
  let grid_facts =
    match row.finite_type_grid_dim with
    | Some grid_dim -> grid_dim3_eq_facts grid_dim
    | None -> symbolic_grid_facts
  in
  {
    shape_global_ints = [];
    shape_facts =
      dim3_eq_facts row.finite_type_block_dim
      @ grid_facts
      @ List.map positive row.finite_type_positive_int_params;
    shape_subgroup_size = None;
  }

let l012_clamp_type_domain =
  {
    finite_type_parameter = "T";
    finite_type_values = [ "half"; "float" ];
    finite_type_source =
      "ggml_cuda_op_clamp dispatches GGML_TYPE_F16 to half and the fallback \
       branch to float";
  }

let l012_clamp_finite_type_row =
  {
    finite_type_row_id = "L012";
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/clamp.cu :: op_clamp_kernel";
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/clamp.cu";
    finite_type_manifest_kernel = "op_clamp_kernel<T>";
    finite_type_source_kernel_family = "op_clamp_kernel";
    finite_type_parsed_kernel = "op_clamp_kernel_l012_float";
    finite_type_template_arg = "T={half,float}";
    finite_type_domains = [ l012_clamp_type_domain ];
    finite_type_block_dim = [ 256; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source = "CUDA_CLAMP_BLOCK_SIZE";
    finite_type_grid_dim_source =
      "(k + CUDA_CLAMP_BLOCK_SIZE - 1) / CUDA_CLAMP_BLOCK_SIZE";
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "k" ];
    finite_type_positive_shape_guards = [ "k > 0" ];
    finite_type_memory_effects =
      [ "read x[i] under i < k"; "write dst[i] under i < k" ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S480/README.md";
    finite_type_extraction_fixture =
      "agent_results/rewrite/component_summaries/S480/artifacts/L012_op_clamp_kernel_production_backed.cu";
    finite_type_evidence_artifact_key = "s480_l012_production_backed_extraction";
    finite_type_timeout_ms = 10000;
  }

let l067_fill_float_domain =
  {
    finite_type_parameter = "T";
    finite_type_values = [ "float" ];
    finite_type_source =
      "ggml_cuda_op_fill dispatches GGML_TYPE_F32 to fill_kernel with float \
       storage";
  }

let l068_fill_half_domain =
  {
    finite_type_parameter = "T";
    finite_type_values = [ "half" ];
    finite_type_source =
      "ggml_cuda_op_fill dispatches GGML_TYPE_F16 to fill_kernel with half \
       storage; the S482 extraction preserves DRF address ownership while \
       abstracting element bitwidth";
  }

let l067_fill_float_finite_type_row =
  {
    finite_type_row_id = "L067";
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/fill.cu :: fill_kernel";
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/fill.cu";
    finite_type_manifest_kernel = "fill_kernel<T>";
    finite_type_source_kernel_family = "fill_kernel";
    finite_type_parsed_kernel = "fill_kernel_l067_float";
    finite_type_template_arg = "T=float";
    finite_type_domains = [ l067_fill_float_domain ];
    finite_type_block_dim = [ 256; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source = "CUDA_FILL_BLOCK_SIZE";
    finite_type_grid_dim_source =
      "(k + CUDA_FILL_BLOCK_SIZE - 1) / CUDA_FILL_BLOCK_SIZE";
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "k" ];
    finite_type_positive_shape_guards = [ "k > 0" ];
    finite_type_memory_effects = [ "write dst[i] under i < k" ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S482/README.md";
    finite_type_extraction_fixture =
      "agent_results/rewrite/component_summaries/S482/artifacts/L067_fill_kernel_float_production_backed.cu";
    finite_type_evidence_artifact_key = "s482_l067_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let l068_fill_half_finite_type_row =
  {
    finite_type_row_id = "L068";
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/fill.cu :: fill_kernel";
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/fill.cu";
    finite_type_manifest_kernel = "fill_kernel<T>";
    finite_type_source_kernel_family = "fill_kernel";
    finite_type_parsed_kernel = "fill_kernel_l068_half_profile";
    finite_type_template_arg = "T=half";
    finite_type_domains = [ l068_fill_half_domain ];
    finite_type_block_dim = [ 256; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source = "CUDA_FILL_BLOCK_SIZE";
    finite_type_grid_dim_source =
      "(k + CUDA_FILL_BLOCK_SIZE - 1) / CUDA_FILL_BLOCK_SIZE";
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "k" ];
    finite_type_positive_shape_guards = [ "k > 0" ];
    finite_type_memory_effects = [ "write dst[i] under i < k" ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S482/README.md";
    finite_type_extraction_fixture =
      "agent_results/rewrite/component_summaries/S482/artifacts/L068_fill_kernel_half_profile_backed.cu";
    finite_type_evidence_artifact_key = "s482_l068_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let l076_divide_by_count_float_domain =
  {
    finite_type_parameter = "T";
    finite_type_values = [ "float" ];
    finite_type_source =
      "ggml_cuda_op_mean launches divide_by_count<float> after the CUB \
       reduction path";
  }

let unary_float_domain source =
  {
    finite_type_parameter = "T";
    finite_type_values = [ "float" ];
    finite_type_source = source;
  }

let unary_half_float_domain source =
  {
    finite_type_parameter = "T";
    finite_type_values = [ "half"; "float" ];
    finite_type_source = source;
  }

let l076_divide_by_count_finite_type_row =
  {
    finite_type_row_id = "L076";
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/mean.cu :: divide_by_count";
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/mean.cu";
    finite_type_manifest_kernel = "divide_by_count<float>";
    finite_type_source_kernel_family = "divide_by_count";
    finite_type_parsed_kernel = "divide_by_count_l076_float";
    finite_type_template_arg = "T=float";
    finite_type_domains = [ l076_divide_by_count_float_domain ];
    finite_type_block_dim = [ 1; 1; 1 ];
    finite_type_grid_dim = Some [ 1; 1; 1 ];
    finite_type_block_dim_source = "1";
    finite_type_grid_dim_source = "1";
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "count" ];
    finite_type_positive_shape_guards = [ "count > 0" ];
    finite_type_memory_effects =
      [ "read result[0]"; "write result[0]"; "single launched thread" ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S483/README.md";
    finite_type_extraction_fixture =
      "agent_results/rewrite/component_summaries/S483/artifacts/L076_divide_by_count_float_profile_backed.cu";
    finite_type_evidence_artifact_key = "s483_l076_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let l135_swiglu_oai_finite_type_row =
  {
    finite_type_row_id = "L135";
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/unary.cu :: swiglu_oai_kernel";
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/unary.cu";
    finite_type_manifest_kernel = "swiglu_oai_kernel<T>";
    finite_type_source_kernel_family = "swiglu_oai_kernel";
    finite_type_parsed_kernel = "swiglu_oai_kernel_l135_profile";
    finite_type_template_arg = "T=float";
    finite_type_domains =
      [
        unary_float_domain
          "ggml_cuda_op_swiglu_oai requires F32 inputs and launches the float \
           swiglu_oai_kernel specialization";
      ];
    finite_type_block_dim = [ 256; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source = "CUDA_GLU_BLOCK_SIZE";
    finite_type_grid_dim_source =
      "(k + CUDA_GLU_BLOCK_SIZE - 1) / CUDA_GLU_BLOCK_SIZE";
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "k" ];
    finite_type_positive_shape_guards = [ "k > 0" ];
    finite_type_memory_effects =
      [
        "read x[i] under i < k";
        "read g[i] under i < k";
        "write dst[i] under i < k";
      ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S483/README.md";
    finite_type_extraction_fixture =
      "agent_results/rewrite/component_summaries/S483/artifacts/L135_swiglu_oai_kernel_profile_backed.cu";
    finite_type_evidence_artifact_key = "s483_l135_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let l136_xielu_finite_type_row =
  {
    finite_type_row_id = "L136";
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/unary.cu :: xielu_kernel";
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/unary.cu";
    finite_type_manifest_kernel = "xielu_kernel<T>";
    finite_type_source_kernel_family = "xielu_kernel";
    finite_type_parsed_kernel = "xielu_kernel_l136_profile";
    finite_type_template_arg = "T={half,float}";
    finite_type_domains =
      [
        unary_half_float_domain
          "ggml_cuda_op_xielu dispatches F16 and F32 to the same \
           one-dimensional xielu_kernel ownership shape";
      ];
    finite_type_block_dim = [ 256; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source = "CUDA_XIELU_BLOCK_SIZE";
    finite_type_grid_dim_source =
      "(k + CUDA_XIELU_BLOCK_SIZE) / CUDA_XIELU_BLOCK_SIZE";
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "k" ];
    finite_type_positive_shape_guards = [ "k > 0" ];
    finite_type_memory_effects =
      [ "read src[i] under i < k"; "write dst[i] under i < k" ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S483/README.md";
    finite_type_extraction_fixture =
      "agent_results/rewrite/component_summaries/S483/artifacts/L136_xielu_kernel_profile_backed.cu";
    finite_type_evidence_artifact_key = "s483_l136_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let l137_silu_back_finite_type_row =
  {
    finite_type_row_id = "L137";
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/unary.cu :: silu_back_kernel";
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/unary.cu";
    finite_type_manifest_kernel = "silu_back_kernel<T>";
    finite_type_source_kernel_family = "silu_back_kernel";
    finite_type_parsed_kernel = "silu_back_kernel_l137_profile";
    finite_type_template_arg = "T={half,float}";
    finite_type_domains =
      [
        unary_half_float_domain
          "ggml_cuda_op_silu_back dispatches F16 and F32 to the same \
           one-dimensional silu_back_kernel ownership shape";
      ];
    finite_type_block_dim = [ 256; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source = "CUDA_SILU_BACK_BLOCK_SIZE";
    finite_type_grid_dim_source =
      "(k + CUDA_SILU_BACK_BLOCK_SIZE - 1) / CUDA_SILU_BLOCK_SIZE";
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "k" ];
    finite_type_positive_shape_guards = [ "k > 0" ];
    finite_type_memory_effects =
      [
        "read x[i] under i < k";
        "read g[i] under i < k";
        "write dst[i] under i < k";
      ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S483/README.md";
    finite_type_extraction_fixture =
      "agent_results/rewrite/component_summaries/S483/artifacts/L137_silu_back_kernel_profile_backed.cu";
    finite_type_evidence_artifact_key = "s483_l137_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let l138_leaky_relu_finite_type_row =
  {
    finite_type_row_id = "L138";
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/unary.cu :: leaky_relu_kernel";
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/unary.cu";
    finite_type_manifest_kernel = "leaky_relu_kernel<T>";
    finite_type_source_kernel_family = "leaky_relu_kernel";
    finite_type_parsed_kernel = "leaky_relu_kernel_l138_profile";
    finite_type_template_arg = "T={half,float}";
    finite_type_domains =
      [
        unary_half_float_domain
          "ggml_cuda_op_leaky_relu dispatches F16 and F32 to the same \
           one-dimensional leaky_relu_kernel ownership shape";
      ];
    finite_type_block_dim = [ 256; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source = "CUDA_RELU_BLOCK_SIZE";
    finite_type_grid_dim_source =
      "(k + CUDA_RELU_BLOCK_SIZE - 1) / CUDA_RELU_BLOCK_SIZE";
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "k" ];
    finite_type_positive_shape_guards = [ "k > 0" ];
    finite_type_memory_effects =
      [ "read src[i] under i < k"; "write dst[i] under i < k" ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S483/README.md";
    finite_type_extraction_fixture =
      "agent_results/rewrite/component_summaries/S483/artifacts/L138_leaky_relu_kernel_profile_backed.cu";
    finite_type_evidence_artifact_key = "s483_l138_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let dequantize_profile_fixture family_id kernel =
  "agent_results/rewrite/component_summaries/S479/artifacts/" ^ family_id ^ "_"
  ^ kernel ^ "_s479.cu"

let dequantize_need_check_domain value source =
  {
    finite_type_parameter = "need_check";
    finite_type_values = [ value ];
    finite_type_source = source;
  }

let dequantize_finite_type_row ?(domains = []) ?(manifest_kernel = None)
    ?(template_arg = "none") ?(block_dim_source = None)
    ?(grid_dim_source = "nb") ?(evidence_task = "s485") row_id family_id kernel
    block_size =
  {
    finite_type_row_id = row_id;
    finite_type_family_key =
      "llama.cpp/ggml/src/ggml-cuda/convert.cu :: " ^ kernel;
    finite_type_source_file = "llama.cpp/ggml/src/ggml-cuda/convert.cu";
    finite_type_manifest_kernel = Option.value manifest_kernel ~default:kernel;
    finite_type_source_kernel_family = kernel;
    finite_type_parsed_kernel = kernel;
    finite_type_template_arg = template_arg;
    finite_type_domains = domains;
    finite_type_block_dim = [ block_size; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source =
      Option.value block_dim_source ~default:(string_of_int block_size);
    finite_type_grid_dim_source = grid_dim_source;
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ "nblocks" ];
    finite_type_positive_shape_guards = [ "nblocks > 0" ];
    finite_type_memory_effects =
      [
        "read src[block] under block < nblocks";
        "write dst[block * blockDim.x + lane] under block < nblocks and lane < "
        ^ string_of_int block_size;
      ];
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S481/README.md";
    finite_type_extraction_fixture = dequantize_profile_fixture family_id kernel;
    finite_type_evidence_artifact_key =
      evidence_task ^ "_"
      ^ String.lowercase_ascii row_id
      ^ "_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let profile_fixture family_id kernel =
  "agent_results/rewrite/component_summaries/S479/artifacts/" ^ family_id ^ "_"
  ^ kernel ^ "_s479.cu"

let finite_domain parameter value source =
  {
    finite_type_parameter = parameter;
    finite_type_values = [ value ];
    finite_type_source = source;
  }

let profile_finite_type_row ~row_id ~family_id ~family_key ~source_file
    ~manifest_kernel ~source_kernel_family ~parsed_kernel ~template_arg ~domains
    ~block_dim ~block_dim_source ~grid_dim_source ~positive_param
    ~memory_effects ~evidence_task =
  {
    finite_type_row_id = row_id;
    finite_type_family_key = family_key;
    finite_type_source_file = source_file;
    finite_type_manifest_kernel = manifest_kernel;
    finite_type_source_kernel_family = source_kernel_family;
    finite_type_parsed_kernel = parsed_kernel;
    finite_type_template_arg = template_arg;
    finite_type_domains = domains;
    finite_type_block_dim = [ block_dim; 1; 1 ];
    finite_type_grid_dim = None;
    finite_type_block_dim_source = block_dim_source;
    finite_type_grid_dim_source = grid_dim_source;
    finite_type_dynamic_shared_memory = "0";
    finite_type_positive_int_params = [ positive_param ];
    finite_type_positive_shape_guards = [ positive_param ^ " > 0" ];
    finite_type_memory_effects = memory_effects;
    finite_type_preprocessing_profile =
      "agent_results/rewrite/component_summaries/S481/README.md";
    finite_type_extraction_fixture = profile_fixture family_id parsed_kernel;
    finite_type_evidence_artifact_key =
      evidence_task ^ "_"
      ^ String.lowercase_ascii row_id
      ^ "_exact_launch_contract";
    finite_type_timeout_ms = 10000;
  }

let conv2d_dw_profile_row row_id layout =
  profile_finite_type_row ~row_id ~family_id:"F016"
    ~family_key:"llama.cpp/ggml/src/ggml-cuda/conv2d-dw.cu :: conv2d_dw_kernel"
    ~source_file:"llama.cpp/ggml/src/ggml-cuda/conv2d-dw.cu"
    ~manifest_kernel:("conv2d_dw_kernel<float, " ^ layout ^ ">")
    ~source_kernel_family:"conv2d_dw_kernel" ~parsed_kernel:"conv2d_dw_kernel"
    ~template_arg:("T=float, layout=" ^ layout)
    ~domains:
      [
        finite_domain "T" "float"
          ("conv2d_dw " ^ layout ^ " host dispatch fixes T=float");
        finite_domain "layout" layout
          ("conv2d_dw launch branch fixes layout=" ^ layout);
      ]
    ~block_dim:256 ~block_dim_source:"CUDA_CONV2D_DW_BLOCK_SIZE"
    ~grid_dim_source:"blocks" ~positive_param:"total"
    ~memory_effects:
      [
        "read input[global_idx] under global_idx < total";
        "read weight[global_idx] under global_idx < total";
        "write output[global_idx] under global_idx < total";
      ]
    ~evidence_task:"s486b"

let conv2d_transpose_profile_row row_id element_type =
  profile_finite_type_row ~row_id ~family_id:"F017"
    ~family_key:
      "llama.cpp/ggml/src/ggml-cuda/conv2d-transpose.cu :: \
       conv2d_transpose_kernel"
    ~source_file:"llama.cpp/ggml/src/ggml-cuda/conv2d-transpose.cu"
    ~manifest_kernel:("conv2d_transpose_kernel<" ^ element_type ^ ">")
    ~source_kernel_family:"conv2d_transpose_kernel"
    ~parsed_kernel:"conv2d_transpose_kernel" ~template_arg:("T=" ^ element_type)
    ~domains:
      [
        finite_domain "T" element_type
          ("conv2d_transpose host dispatch fixes T=" ^ element_type);
      ]
    ~block_dim:256 ~block_dim_source:"CUDA_CONV2D_TRANSPOSE_BLOCK_SIZE"
    ~grid_dim_source:"blocks" ~positive_param:"total"
    ~memory_effects:
      [
        "read input[global_idx] under global_idx < total";
        "read weight[global_idx] under global_idx < total";
        "write output[global_idx] under global_idx < total";
      ]
    ~evidence_task:"s486b"

let cpy_profile_row ~row_id ~family_id ~kernel ~helper ~qk =
  let family_key = "llama.cpp/ggml/src/ggml-cuda/cpy.cu :: " ^ kernel in
  profile_finite_type_row ~row_id ~family_id ~family_key
    ~source_file:"llama.cpp/ggml/src/ggml-cuda/cpy.cu"
    ~manifest_kernel:(kernel ^ "<" ^ helper ^ ", " ^ qk ^ ">")
    ~source_kernel_family:kernel ~parsed_kernel:kernel
    ~template_arg:(helper ^ ", " ^ qk)
    ~domains:
      [
        finite_domain "copy_helper" helper
          ("cpy.cu launch fixes copy helper " ^ helper);
        finite_domain "QK" qk ("cpy.cu launch fixes quantization block " ^ qk);
      ]
    ~block_dim:1 ~block_dim_source:"1" ~grid_dim_source:"num_blocks"
    ~positive_param:"num_blocks"
    ~memory_effects:
      [
        "read source block[block] under block < num_blocks";
        "write destination block[block] under block < num_blocks";
      ]
    ~evidence_task:"s486b"

let conv_profile_rows =
  [
    conv2d_dw_profile_row "L018" "whcn_layout";
    conv2d_dw_profile_row "L019" "cwhn_layout";
    conv2d_transpose_profile_row "L020" "half";
    conv2d_transpose_profile_row "L021" "float";
  ]

let cpy_profile_rows =
  [
    cpy_profile_row ~row_id:"L046" ~family_id:"F041" ~kernel:"cpy_f32_q"
      ~helper:"cpy_blck_f32_q8_0" ~qk:"QK8_0";
    cpy_profile_row ~row_id:"L048" ~family_id:"F041" ~kernel:"cpy_f32_q"
      ~helper:"cpy_blck_f32_q4_0" ~qk:"QK4_0";
    cpy_profile_row ~row_id:"L050" ~family_id:"F041" ~kernel:"cpy_f32_q"
      ~helper:"cpy_blck_f32_q4_1" ~qk:"QK4_1";
    cpy_profile_row ~row_id:"L052" ~family_id:"F041" ~kernel:"cpy_f32_q"
      ~helper:"cpy_blck_f32_q5_0" ~qk:"QK5_0";
    cpy_profile_row ~row_id:"L054" ~family_id:"F041" ~kernel:"cpy_f32_q"
      ~helper:"cpy_blck_f32_q5_1" ~qk:"QK5_1";
    cpy_profile_row ~row_id:"L056" ~family_id:"F041" ~kernel:"cpy_f32_q"
      ~helper:"cpy_blck_f32_iq4_nl" ~qk:"QK4_NL";
    cpy_profile_row ~row_id:"L047" ~family_id:"F042" ~kernel:"cpy_q_f32"
      ~helper:"cpy_blck_q8_0_f32" ~qk:"QK8_0";
    cpy_profile_row ~row_id:"L049" ~family_id:"F042" ~kernel:"cpy_q_f32"
      ~helper:"cpy_blck_q_f32<dequantize_q4_0, QK4_0>" ~qk:"QK4_0";
    cpy_profile_row ~row_id:"L051" ~family_id:"F042" ~kernel:"cpy_q_f32"
      ~helper:"cpy_blck_q_f32<dequantize_q4_1, QK4_1>" ~qk:"QK4_1";
    cpy_profile_row ~row_id:"L053" ~family_id:"F042" ~kernel:"cpy_q_f32"
      ~helper:"cpy_blck_q_f32<dequantize_q5_0, QK5_0>" ~qk:"QK5_0";
    cpy_profile_row ~row_id:"L055" ~family_id:"F042" ~kernel:"cpy_q_f32"
      ~helper:"cpy_blck_q_f32<dequantize_q5_1, QK5_1>" ~qk:"QK5_1";
  ]

let im2col_type_domain =
  Finite_type_domain { parameter = "T"; values = [ "half"; "float" ] }

let im2col_bounded_block_shape_contract =
  {
    shape_global_ints = [ "local_extent"; "CUDA_IM2COL_BLOCK_SIZE" ];
    shape_facts =
      [
        eq (named "CUDA_IM2COL_BLOCK_SIZE") (num 256);
        positive "local_extent";
        gt (dim Block_dim_x) (num 0);
        le (dim Block_dim_x) (named "local_extent");
        le (dim Block_dim_x) (named "CUDA_IM2COL_BLOCK_SIZE");
        eq (dim Block_dim_y) (num 1);
        eq (dim Block_dim_z) (num 1);
        gt (dim Grid_dim_x) (num 0);
        gt (dim Grid_dim_y) (num 0);
        gt (dim Grid_dim_z) (num 0);
      ];
    shape_subgroup_size = None;
  }

let im2col_symbolic_block_launch_contract_row ~row_id ~manifest_kernel
    ~parsed_kernel ~block_dim_source ~grid_dim_source =
  {
    launch_row_id = row_id;
    launch_family = Finite_type_template;
    launch_manifest_kernel = manifest_kernel;
    launch_parsed_kernel = parsed_kernel;
    launch_template_arg =
      "T={half,float}; blockDim.x=" ^ block_dim_source ^ "; gridDim="
      ^ grid_dim_source;
    launch_template_param = None;
    launch_template_value = None;
    launch_template_bindings = [];
    launch_template_domains = [ im2col_type_domain ];
    launch_shape_contract = im2col_bounded_block_shape_contract;
    launch_block_dim = None;
  }

let im2col_symbolic_block_launch_contract_rows =
  [
    im2col_symbolic_block_launch_contract_row ~row_id:"L074"
      ~manifest_kernel:"im2col_kernel<T>" ~parsed_kernel:"im2col_kernel"
      ~block_dim_source:"MIN(IC_KH_KW, CUDA_IM2COL_BLOCK_SIZE)"
      ~grid_dim_source:"block_nums";
    im2col_symbolic_block_launch_contract_row ~row_id:"L075"
      ~manifest_kernel:"im2col_3d_kernel<T>" ~parsed_kernel:"im2col_3d_kernel"
      ~block_dim_source:"MIN(IC_KD_KH_KW, CUDA_IM2COL_BLOCK_SIZE)"
      ~grid_dim_source:"block_nums";
  ]

let dequantize_need_check_finite_type_rows =
  [
    dequantize_finite_type_row "L024" "F020" "dequantize_block_q8_0_f16" 32
      ~manifest_kernel:(Some "dequantize_block_q8_0_f16<need_check>")
      ~template_arg:"need_check=false" ~block_dim_source:(Some "WARP_SIZE")
      ~grid_dim_source:"num_blocks" ~evidence_task:"s486a"
      ~domains:
        [
          dequantize_need_check_domain "false"
            "convert.cu line 508 branch-local const bool need_check = false";
        ];
    dequantize_finite_type_row "L025" "F020" "dequantize_block_q8_0_f16" 32
      ~manifest_kernel:(Some "dequantize_block_q8_0_f16<need_check>")
      ~template_arg:"need_check=true" ~block_dim_source:(Some "WARP_SIZE")
      ~grid_dim_source:"num_blocks" ~evidence_task:"s486a"
      ~domains:
        [
          dequantize_need_check_domain "true"
            "convert.cu line 511 branch-local const bool need_check = true";
        ];
  ]

let dequantize_finite_type_rows =
  [
    dequantize_finite_type_row "L026" "F021" "dequantize_block_q2_K" 64;
    dequantize_finite_type_row "L027" "F022" "dequantize_block_q3_K" 64;
    dequantize_finite_type_row "L028" "F023" "dequantize_block_q4_0" 32;
    dequantize_finite_type_row "L029" "F024" "dequantize_block_q4_1" 32;
    dequantize_finite_type_row "L030" "F025" "dequantize_block_q4_K" 32;
    dequantize_finite_type_row "L031" "F026" "dequantize_block_q5_K" 64;
    dequantize_finite_type_row "L032" "F027" "dequantize_block_q6_K" 64;
    dequantize_finite_type_row "L033" "F028" "dequantize_block_iq2_xxs" 32;
    dequantize_finite_type_row "L034" "F029" "dequantize_block_iq2_xs" 32;
    dequantize_finite_type_row "L035" "F030" "dequantize_block_iq2_s" 32;
    dequantize_finite_type_row "L036" "F031" "dequantize_block_iq3_xxs" 32;
    dequantize_finite_type_row "L037" "F032" "dequantize_block_iq3_s" 32;
    dequantize_finite_type_row "L038" "F033" "dequantize_block_iq1_s" 32;
    dequantize_finite_type_row "L039" "F034" "dequantize_block_iq4_nl" 32;
    dequantize_finite_type_row "L040" "F035" "dequantize_block_iq1_m" 32;
    dequantize_finite_type_row "L041" "F036" "dequantize_block_iq4_xs" 32;
    dequantize_finite_type_row "L042" "F037" "dequantize_block_mxfp4" 32;
    dequantize_finite_type_row "L043" "F038" "dequantize_block_nvfp4" 32;
  ]

let fixed_by_launch value evidence = Fixed_by_launch { value; evidence }

let fixed_by_model_or_template value evidence =
  Fixed_by_model_or_template { value; evidence }

let user_symbolic domain evidence = User_symbolic { domain; evidence }

let derived expression dependencies evidence =
  Derived { expression; dependencies; evidence }

let finite_type_context context_id row ~template_role ~block_dim_role
    ~grid_dim_role ~positive_param_roles ~memory_effect_roles
    ~soundness_boundary =
  let positive_param_role name =
    match List.assoc_opt name positive_param_roles with
    | Some role -> role
    | None ->
        Unknown_blocker
          { reason = "missing role for positive parameter " ^ name }
  in
  {
    context_id;
    context_row = row;
    context_template_role = template_role;
    context_block_dim =
      {
        context_dim3_value = Some row.finite_type_block_dim;
        context_dim3_source = row.finite_type_block_dim_source;
        context_dim3_role = block_dim_role;
      };
    context_grid_dim =
      {
        context_dim3_value = row.finite_type_grid_dim;
        context_dim3_source = row.finite_type_grid_dim_source;
        context_dim3_role = grid_dim_role;
      };
    context_dynamic_shared_memory_role =
      fixed_by_launch row.finite_type_dynamic_shared_memory
        ("dynamic shared-memory source for " ^ row.finite_type_row_id);
    context_positive_params =
      List.map
        (fun name ->
          {
            context_positive_name = name;
            context_positive_guard = name ^ " > 0";
            context_positive_role = positive_param_role name;
          })
        row.finite_type_positive_int_params;
    context_memory_effect_roles = memory_effect_roles;
    context_soundness_boundary = soundness_boundary;
  }

let one_dim_grid_context row =
  derived row.finite_type_grid_dim_source
    [ "k"; row.finite_type_block_dim_source ]
    ("production launch expression for " ^ row.finite_type_row_id)

let one_dim_memory_context row =
  let dependencies = [ "i"; "blockIdx.x"; "blockDim.x"; "threadIdx.x" ] in
  let evidence = "S481/S48x ownership profile for " ^ row.finite_type_row_id in
  let role memory_effect = derived memory_effect dependencies evidence in
  List.map role row.finite_type_memory_effects

let dequantize_memory_context row =
  let dependencies =
    [ "block"; "lane"; "blockIdx.x"; "threadIdx.x"; "blockDim.x" ]
  in
  let evidence =
    "dequantize production profile for " ^ row.finite_type_row_id
  in
  let role memory_effect = derived memory_effect dependencies evidence in
  List.map role row.finite_type_memory_effects

let dequantize_need_check_profile_context row =
  finite_type_context
    ("S486A-" ^ row.finite_type_row_id)
    row
    ~template_role:
      (fixed_by_model_or_template row.finite_type_template_arg
         "convert.cu branch-local need_check const bool")
    ~block_dim_role:
      (fixed_by_launch "WARP_SIZE = 32" "convert.cu q8_0_f16 launch block size")
    ~grid_dim_role:
      (derived row.finite_type_grid_dim_source [ "nblocks" ]
         ("convert.cu q8_0_f16 launch grid for " ^ row.finite_type_row_id))
    ~positive_param_roles:
      [
        ( "nblocks",
          user_symbolic "positive dequantize block count"
            "S481 dequantize q8_0_f16 production profile" );
      ]
    ~memory_effect_roles:(dequantize_memory_context row)
    ~soundness_boundary:
      "S486-A exact q8_0_f16 need_check launch-contract evidence for DRF \
       block/lane ownership; not numeric dequantization equivalence or full \
       host translation-unit parsing"

let dequantize_profile_context row =
  finite_type_context
    ("S485-" ^ row.finite_type_row_id)
    row
    ~template_role:
      (fixed_by_model_or_template "no runtime template parameter"
         "convert.cu dequantize kernel launch")
    ~block_dim_role:
      (fixed_by_launch row.finite_type_block_dim_source
         "convert.cu dequantize launch block size")
    ~grid_dim_role:
      (derived row.finite_type_grid_dim_source [ "nblocks" ]
         ("convert.cu dequantize launch grid for " ^ row.finite_type_row_id))
    ~positive_param_roles:
      [
        ( "nblocks",
          user_symbolic "positive dequantize block count"
            "S481 dequantize production profile" );
      ]
    ~memory_effect_roles:(dequantize_memory_context row)
    ~soundness_boundary:
      "S485 exact dequantize launch-contract evidence for DRF block/lane \
       ownership; not numeric dequantization equivalence or full host \
       translation-unit parsing"

let conv_memory_context row =
  let dependencies =
    [ "global_idx"; "blockIdx.x"; "blockDim.x"; "threadIdx.x" ]
  in
  let evidence =
    "S486-B conv production profile for " ^ row.finite_type_row_id
  in
  let role memory_effect = derived memory_effect dependencies evidence in
  List.map role row.finite_type_memory_effects

let conv_profile_context row =
  finite_type_context
    ("S486B-" ^ row.finite_type_row_id)
    row
    ~template_role:
      (fixed_by_model_or_template row.finite_type_template_arg
         "conv2d host dispatch finite template/layout branch")
    ~block_dim_role:
      (fixed_by_launch row.finite_type_block_dim_source
         "conv2d production launch block size")
    ~grid_dim_role:
      (derived row.finite_type_grid_dim_source [ "total" ]
         ("conv2d production launch grid for " ^ row.finite_type_row_id))
    ~positive_param_roles:
      [
        ( "total",
          user_symbolic "positive linearized output extent"
            "S481 conv production profile" );
      ]
    ~memory_effect_roles:(conv_memory_context row)
    ~soundness_boundary:
      "S486-B exact conv launch-contract evidence for DRF linearized output \
       ownership; not numeric convolution equivalence or full host \
       translation-unit parsing"

let cpy_memory_context row =
  let dependencies = [ "block"; "blockIdx.x"; "blockDim.x"; "threadIdx.x" ] in
  let evidence =
    "S486-B cpy production profile for " ^ row.finite_type_row_id
  in
  let role memory_effect = derived memory_effect dependencies evidence in
  List.map role row.finite_type_memory_effects

let cpy_profile_context row =
  finite_type_context
    ("S486B-" ^ row.finite_type_row_id)
    row
    ~template_role:
      (fixed_by_model_or_template row.finite_type_template_arg
         "cpy.cu finite helper/QK launch branch")
    ~block_dim_role:
      (fixed_by_launch "1" "cpy.cu single-thread-per-block launch")
    ~grid_dim_role:
      (derived row.finite_type_grid_dim_source [ "num_blocks" ]
         ("cpy.cu production launch grid for " ^ row.finite_type_row_id))
    ~positive_param_roles:
      [
        ( "num_blocks",
          user_symbolic "positive copy block count"
            "S481 cpy production profile" );
      ]
    ~memory_effect_roles:(cpy_memory_context row)
    ~soundness_boundary:
      "S486-B exact cpy launch-contract evidence for DRF block ownership; not \
       numeric quantization/dequantization equivalence or full host \
       translation-unit parsing"

let profile_launch_contexts =
  [
    finite_type_context "S480-L012" l012_clamp_finite_type_row
      ~template_role:
        (fixed_by_model_or_template "T in {half,float}"
           "ggml_cuda_op_clamp host dispatch")
      ~block_dim_role:
        (fixed_by_launch "CUDA_CLAMP_BLOCK_SIZE = 256" "clamp.cu launch profile")
      ~grid_dim_role:(one_dim_grid_context l012_clamp_finite_type_row)
      ~positive_param_roles:
        [
          ( "k",
            user_symbolic "positive element count"
              "ggml_cuda_op_clamp launch shape" );
        ]
      ~memory_effect_roles:(one_dim_memory_context l012_clamp_finite_type_row)
      ~soundness_boundary:
        "production-backed extraction evidence for DRF ownership, not full \
         host translation-unit parsing or numeric equivalence";
    finite_type_context "S482-L067" l067_fill_float_finite_type_row
      ~template_role:(fixed_by_launch "T=float" "GGML_TYPE_F32 fill dispatch")
      ~block_dim_role:
        (fixed_by_launch "CUDA_FILL_BLOCK_SIZE = 256" "fill.cu launch profile")
      ~grid_dim_role:(one_dim_grid_context l067_fill_float_finite_type_row)
      ~positive_param_roles:
        [
          ( "k",
            user_symbolic "positive element count"
              "ggml_cuda_op_fill launch shape" );
        ]
      ~memory_effect_roles:
        (one_dim_memory_context l067_fill_float_finite_type_row)
      ~soundness_boundary:
        "S482 profile-backed exact launch-contract evidence for DRF ownership";
    finite_type_context "S482-L068" l068_fill_half_finite_type_row
      ~template_role:(fixed_by_launch "T=half" "GGML_TYPE_F16 fill dispatch")
      ~block_dim_role:
        (fixed_by_launch "CUDA_FILL_BLOCK_SIZE = 256" "fill.cu launch profile")
      ~grid_dim_role:(one_dim_grid_context l068_fill_half_finite_type_row)
      ~positive_param_roles:
        [
          ( "k",
            user_symbolic "positive element count"
              "ggml_cuda_op_fill launch shape" );
        ]
      ~memory_effect_roles:
        (one_dim_memory_context l068_fill_half_finite_type_row)
      ~soundness_boundary:
        "S482 profile-backed exact launch-contract evidence for DRF ownership";
    finite_type_context "S483-L076" l076_divide_by_count_finite_type_row
      ~template_role:(fixed_by_launch "T=float" "divide_by_count<float> launch")
      ~block_dim_role:(fixed_by_launch "[1,1,1]" "mean.cu launch profile")
      ~grid_dim_role:(fixed_by_launch "[1,1,1]" "mean.cu launch profile")
      ~positive_param_roles:
        [
          ( "count",
            user_symbolic "positive reduction divisor" "divide_by_count profile"
          );
        ]
      ~memory_effect_roles:
        (List.map
           (fun memory_effect ->
             derived memory_effect [ "gridDim"; "blockDim" ]
               "single-thread scalar ownership profile")
           l076_divide_by_count_finite_type_row.finite_type_memory_effects)
      ~soundness_boundary:
        "S483 exact single-thread scalar DRF profile; exact grid/block facts \
         are required";
    finite_type_context "S483-L135" l135_swiglu_oai_finite_type_row
      ~template_role:
        (fixed_by_model_or_template "T=float"
           "ggml_cuda_op_swiglu_oai F32-only host assertions")
      ~block_dim_role:
        (fixed_by_launch "CUDA_GLU_BLOCK_SIZE = 256" "unary.cu launch profile")
      ~grid_dim_role:(one_dim_grid_context l135_swiglu_oai_finite_type_row)
      ~positive_param_roles:
        [
          ( "k",
            user_symbolic "positive element count" "swiglu_oai launch profile"
          );
        ]
      ~memory_effect_roles:
        (one_dim_memory_context l135_swiglu_oai_finite_type_row)
      ~soundness_boundary:
        "S483 profile-backed exact launch-contract evidence for DRF ownership";
    finite_type_context "S483-L136" l136_xielu_finite_type_row
      ~template_role:
        (fixed_by_model_or_template "T in {half,float}"
           "xielu host dispatch finite element types")
      ~block_dim_role:
        (fixed_by_launch "CUDA_XIELU_BLOCK_SIZE = 256" "unary.cu launch profile")
      ~grid_dim_role:(one_dim_grid_context l136_xielu_finite_type_row)
      ~positive_param_roles:
        [ ("k", user_symbolic "positive element count" "xielu launch profile") ]
      ~memory_effect_roles:(one_dim_memory_context l136_xielu_finite_type_row)
      ~soundness_boundary:
        "S483 profile-backed exact launch-contract evidence for DRF ownership";
    finite_type_context "S483-L137" l137_silu_back_finite_type_row
      ~template_role:
        (fixed_by_model_or_template "T in {half,float}"
           "silu_back host dispatch finite element types")
      ~block_dim_role:
        (fixed_by_launch "CUDA_SILU_BACK_BLOCK_SIZE = 256"
           "unary.cu launch profile")
      ~grid_dim_role:(one_dim_grid_context l137_silu_back_finite_type_row)
      ~positive_param_roles:
        [
          ( "k",
            user_symbolic "positive element count" "silu_back launch profile" );
        ]
      ~memory_effect_roles:
        (one_dim_memory_context l137_silu_back_finite_type_row)
      ~soundness_boundary:
        "S483 profile-backed exact launch-contract evidence for DRF ownership";
    finite_type_context "S483-L138" l138_leaky_relu_finite_type_row
      ~template_role:
        (fixed_by_model_or_template "T in {half,float}"
           "leaky_relu host dispatch finite element types")
      ~block_dim_role:
        (fixed_by_launch "CUDA_RELU_BLOCK_SIZE = 256" "unary.cu launch profile")
      ~grid_dim_role:(one_dim_grid_context l138_leaky_relu_finite_type_row)
      ~positive_param_roles:
        [
          ( "k",
            user_symbolic "positive element count" "leaky_relu launch profile"
          );
        ]
      ~memory_effect_roles:
        (one_dim_memory_context l138_leaky_relu_finite_type_row)
      ~soundness_boundary:
        "S483 profile-backed exact launch-contract evidence for DRF ownership";
  ]
  @ List.map dequantize_need_check_profile_context
      dequantize_need_check_finite_type_rows
  @ List.map conv_profile_context conv_profile_rows
  @ List.map cpy_profile_context cpy_profile_rows
  @ List.map dequantize_profile_context dequantize_finite_type_rows

let finite_type_rows =
  List.map finite_type_row_of_profile_launch_context profile_launch_contexts

let solve_tri_fast_symbolic_k_rows =
  [
    {
      solve_tri_symbolic_row_id = "L117";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 32>";
      solve_tri_symbolic_k_template = 32;
      solve_tri_symbolic_branch_case = "32";
      solve_tri_symbolic_row_kind = Symbolic_lookup_anchor;
    };
    {
      solve_tri_symbolic_row_id = "L118";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 16>";
      solve_tri_symbolic_k_template = 16;
      solve_tri_symbolic_branch_case = "16";
      solve_tri_symbolic_row_kind = Symbolic_lookup_anchor;
    };
    {
      solve_tri_symbolic_row_id = "L119";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 14>";
      solve_tri_symbolic_k_template = 14;
      solve_tri_symbolic_branch_case = "14";
      solve_tri_symbolic_row_kind = Symbolic_unpromoted_candidate;
    };
    {
      solve_tri_symbolic_row_id = "L120";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 12>";
      solve_tri_symbolic_k_template = 12;
      solve_tri_symbolic_branch_case = "12";
      solve_tri_symbolic_row_kind = Symbolic_unpromoted_candidate;
    };
    {
      solve_tri_symbolic_row_id = "L121";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 10>";
      solve_tri_symbolic_k_template = 10;
      solve_tri_symbolic_branch_case = "10";
      solve_tri_symbolic_row_kind = Symbolic_unpromoted_candidate;
    };
    {
      solve_tri_symbolic_row_id = "L122";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 8>";
      solve_tri_symbolic_k_template = 8;
      solve_tri_symbolic_branch_case = "8";
      solve_tri_symbolic_row_kind = Symbolic_unpromoted_candidate;
    };
    {
      solve_tri_symbolic_row_id = "L123";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 6>";
      solve_tri_symbolic_k_template = 6;
      solve_tri_symbolic_branch_case = "6";
      solve_tri_symbolic_row_kind = Symbolic_unpromoted_candidate;
    };
    {
      solve_tri_symbolic_row_id = "L124";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 4>";
      solve_tri_symbolic_k_template = 4;
      solve_tri_symbolic_branch_case = "4";
      solve_tri_symbolic_row_kind = Symbolic_unpromoted_candidate;
    };
    {
      solve_tri_symbolic_row_id = "L125";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 2>";
      solve_tri_symbolic_k_template = 2;
      solve_tri_symbolic_branch_case = "2";
      solve_tri_symbolic_row_kind = Symbolic_unpromoted_candidate;
    };
    {
      solve_tri_symbolic_row_id = "L126";
      solve_tri_symbolic_manifest_kernel = "solve_tri_f32_fast<64, 1>";
      solve_tri_symbolic_k_template = 1;
      solve_tri_symbolic_branch_case = "1";
      solve_tri_symbolic_row_kind = Symbolic_unpromoted_candidate;
    };
  ]

let solve_tri_fast_family =
  {
    solve_tri_family = Solve_tri_fast;
    solve_tri_source_file = "llama.cpp/ggml/src/ggml-cuda/solve_tri.cu";
    solve_tri_source_kernel_family = "solve_tri_f32_fast";
    solve_tri_n_template = 64;
    solve_tri_block_dim_x = 32;
    solve_tri_block_dim_source = "threads";
    solve_tri_grid_dim_source = "grid";
    solve_tri_dynamic_shared_memory = "0";
    solve_tri_feature_class = "shared_memory_syncthreads";
    solve_tri_required_semantics = solve_tri_fast_required_semantics;
    solve_tri_subgroup_helper = "warp_reduce_sum";
    solve_tri_subgroup_size = 32;
    solve_tri_lookup_rows =
      [
        {
          solve_tri_row_id = "L117";
          solve_tri_manifest_kernel = "solve_tri_f32_fast<64, 32>";
          solve_tri_parsed_kernel = "solve_tri_f32_fast_l117";
          solve_tri_k_template = 32;
          solve_tri_branch_case = "32";
          solve_tri_preprocessing_profile =
            "agent_results/rewrite/component_summaries/H516/preprocessing_profile.md";
          solve_tri_extraction_fixture =
            "agent_results/rewrite/component_summaries/H516/artifacts/L117_solve_tri_f32_fast_l117_source_slice.cu";
          solve_tri_evidence_artifact_key = "h516_source_intake";
          solve_tri_timeout_ms = 1000;
        };
        {
          solve_tri_row_id = "L118";
          solve_tri_manifest_kernel = "solve_tri_f32_fast<64, 16>";
          solve_tri_parsed_kernel = "solve_tri_f32_fast_l118";
          solve_tri_k_template = 16;
          solve_tri_branch_case = "16";
          solve_tri_preprocessing_profile =
            "agent_results/rewrite/component_summaries/S408/preprocessing_profile.md";
          solve_tri_extraction_fixture =
            "agent_results/rewrite/component_summaries/S408/artifacts/L118_solve_tri_f32_fast_l118_source_slice.cu";
          solve_tri_evidence_artifact_key = "s408_source_intake";
          solve_tri_timeout_ms = 10000;
        };
      ];
    solve_tri_symbolic_k_rows = solve_tri_fast_symbolic_k_rows;
    solve_tri_unpromoted_row_ids =
      [ "L119"; "L120"; "L121"; "L122"; "L123"; "L124"; "L125"; "L126" ];
    solve_tri_excluded_row_ids = [ "L116"; "L127"; "L128" ];
  }

let solve_tri_fast_selected_row
    (family_contract : solve_tri_fast_family_contract)
    (row_seed : solve_tri_fast_row_seed) =
  let n_template = family_contract.solve_tri_n_template in
  let k_template = row_seed.solve_tri_k_template in
  {
    selected_row_id = row_seed.solve_tri_row_id;
    selected_family = family_contract.solve_tri_family;
    selected_source_file = family_contract.solve_tri_source_file;
    selected_manifest_kernel = row_seed.solve_tri_manifest_kernel;
    selected_source_kernel_family =
      family_contract.solve_tri_source_kernel_family;
    selected_parsed_kernel = row_seed.solve_tri_parsed_kernel;
    selected_template_arg =
      string_of_int n_template ^ ", " ^ string_of_int k_template;
    selected_template_bindings =
      [ ("n_template", n_template); ("k_template", k_template) ];
    selected_source_branch_conditions =
      [
        "n == " ^ string_of_int n_template;
        "case " ^ row_seed.solve_tri_branch_case;
      ];
    selected_preprocessing_profile = row_seed.solve_tri_preprocessing_profile;
    selected_extraction_fixture = row_seed.solve_tri_extraction_fixture;
    selected_block_dim_source = family_contract.solve_tri_block_dim_source;
    selected_grid_dim_source = family_contract.solve_tri_grid_dim_source;
    selected_concrete_block_dim =
      [ family_contract.solve_tri_block_dim_x; k_template; 1 ];
    selected_dynamic_shared_memory =
      family_contract.solve_tri_dynamic_shared_memory;
    selected_feature_class = family_contract.solve_tri_feature_class;
    selected_required_semantics = family_contract.solve_tri_required_semantics;
    selected_subgroup_helper = family_contract.solve_tri_subgroup_helper;
    selected_subgroup_size = family_contract.solve_tri_subgroup_size;
    selected_evidence_artifact_key = row_seed.solve_tri_evidence_artifact_key;
    selected_timeout_ms = row_seed.solve_tri_timeout_ms;
  }

let selected_rows =
  List.map
    (solve_tri_fast_selected_row solve_tri_fast_family)
    solve_tri_fast_family.solve_tri_lookup_rows

let launch_family_of_catalog_family = function
  | Launch_contract_rows.Gla -> Gla
  | Launch_contract_rows.Wkv -> Wkv
  | Launch_contract_rows.Wkv7 -> Wkv7

let launch_contract_row_of_generated (row : t) =
  let contract = row.contract in
  {
    launch_row_id = contract.row_id;
    launch_family = launch_family_of_catalog_family contract.family;
    launch_manifest_kernel = contract.manifest_kernel;
    launch_parsed_kernel = contract.parsed_kernel;
    launch_template_arg = contract.template_arg;
    launch_template_param = Some contract.template_param;
    launch_template_value = Some contract.template_value;
    launch_template_bindings =
      [ (contract.template_param, contract.template_value) ];
    launch_template_domains =
      [ int_template_domain contract.template_param contract.template_value ];
    launch_shape_contract = row.shape_contract;
    launch_block_dim = Some [ contract.template_value; 1; 1 ];
  }

let launch_contract_row_of_selected (selected : selected_row) =
  let n_template =
    match List.assoc_opt "n_template" selected.selected_template_bindings with
    | Some value -> value
    | None ->
        invalid_arg
          ("solve-tri selected row " ^ selected.selected_row_id
         ^ " is missing n_template")
  in
  {
    launch_row_id = selected.selected_row_id;
    launch_family = Solve_tri_fast;
    launch_manifest_kernel = selected.selected_manifest_kernel;
    launch_parsed_kernel = selected.selected_parsed_kernel;
    launch_template_arg = selected.selected_template_arg;
    launch_template_param = Some "n_template";
    launch_template_value = Some n_template;
    launch_template_bindings = selected.selected_template_bindings;
    launch_template_domains =
      List.map
        (fun (parameter, value) -> int_template_domain parameter value)
        selected.selected_template_bindings;
    launch_shape_contract = selected_row_shape_contract selected;
    launch_block_dim = Some selected.selected_concrete_block_dim;
  }

let launch_contract_row_of_finite_type (row : finite_type_row) =
  {
    launch_row_id = row.finite_type_row_id;
    launch_family = Finite_type_template;
    launch_manifest_kernel = row.finite_type_manifest_kernel;
    launch_parsed_kernel = row.finite_type_parsed_kernel;
    launch_template_arg = row.finite_type_template_arg;
    launch_template_param = None;
    launch_template_value = None;
    launch_template_bindings = [];
    launch_template_domains =
      List.map finite_type_template_domain row.finite_type_domains;
    launch_shape_contract = finite_type_shape_contract row;
    launch_block_dim = Some row.finite_type_block_dim;
  }

let contract_of_seed (family : Launch_contract_rows.family) (row : row_seed) =
  match family with
  | Launch_contract_rows.Gla ->
      Launch_contract_rows.gla ~row_id:row.row_id ~head_size:row.template_value
  | Wkv ->
      Launch_contract_rows.wkv ~row_id:row.row_id ~template_arg:row.template_arg
        ~block_size:row.template_value
  | Wkv7 ->
      Launch_contract_rows.wkv7 ~row_id:row.row_id
        ~template_arg:row.template_arg ~block_size:row.template_value

let row_shape_preconditions (contract : Launch_contract_rows.t) =
  let value = string_of_int contract.template_value in
  [
    contract.template_param ^ " == " ^ value;
    "blockDim.x == " ^ value;
    "blockDim.y == 1";
    "blockDim.z == 1";
    "C / H == " ^ value;
    "B > 0";
    "T > 0";
    "C > 0";
    "H > 0";
    "gridDim.x == B * H";
    "gridDim.y == 1";
    "gridDim.z == 1";
  ]

let generate_row (family : family_seed) (row : row_seed) =
  let contract = contract_of_seed family.family row in
  {
    contract;
    source_branch = row.source_branch;
    row_shape_preconditions = row_shape_preconditions contract;
    source_file = family.source_file;
    preprocessing_profile = family.preprocessing_profile;
    extraction_fixture = family.extraction_fixture;
    block_dim_source = family.block_dim_source;
    grid_dim_source = family.grid_dim_source;
    dynamic_shared_memory = family.dynamic_shared_memory;
    feature_class = family.feature_class;
    required_semantics = family.required_semantics;
    evidence_artifact_key = row.evidence_artifact_key;
    timeout_ms = row.timeout_ms;
    shape_contract = standard_row_shape_contract contract;
  }

let generate_family family = List.map (generate_row family) family.rows
let all = List.concat_map generate_family family_seeds
let catalog_launch_contract_rows = List.map launch_contract_row_of_generated all

let selected_launch_contract_rows =
  List.map launch_contract_row_of_selected selected_rows

let finite_type_launch_contract_rows =
  List.map launch_contract_row_of_finite_type finite_type_rows

let lookup_launch_contract_rows =
  catalog_launch_contract_rows @ selected_launch_contract_rows
  @ finite_type_launch_contract_rows
  @ im2col_symbolic_block_launch_contract_rows

let of_row_id row_id =
  match
    List.filter (fun row -> String.equal row.contract.row_id row_id) all
  with
  | [ row ] -> Ok row
  | [] -> Error (Unknown_generated_row row_id)
  | _ -> Error (Duplicate_generated_row row_id)
