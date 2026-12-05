open Protocols
open Drf
open Exp
module LC = Launch_contract
module LCG = Launch_contract_generator

let expect_ok = function
  | Ok value -> value
  | Error error -> Alcotest.fail (LC.error_to_string error)

let expect_error = function
  | Ok _ -> Alcotest.fail "expected error"
  | Error error -> error

let nvar name = Var (Variable.from_name name)

let has_conjunct expected actual =
  List.exists (( = ) expected) (b_and_split actual)

let check_conjunct name expected actual =
  Alcotest.(check bool) name true (has_conjunct expected actual)

let check_dim3 label (expected : Dim3.t) (actual : Dim3.t) =
  Alcotest.(check int) (label ^ ".x") expected.x actual.x;
  Alcotest.(check int) (label ^ ".y") expected.y actual.y;
  Alcotest.(check int) (label ^ ".z") expected.z actual.z

let catalog_contains_row row_id =
  Launch_contract.catalog_rows
  |> List.exists (fun row -> String.equal row.Launch_contract.row_id row_id)

let lookup_contains_row row_id =
  Launch_contract.lookup_rows
  |> List.exists (fun row -> String.equal row.Launch_contract.row_id row_id)

let string_contains haystack needle =
  let haystack_len = String.length haystack in
  let needle_len = String.length needle in
  let rec matches_at offset needle_offset =
    if needle_offset = needle_len then true
    else
      offset + needle_offset < haystack_len
      && Char.equal haystack.[offset + needle_offset] needle.[needle_offset]
      && matches_at offset (needle_offset + 1)
  in
  let rec search offset =
    if needle_len = 0 then true
    else if offset + needle_len > haystack_len then false
    else matches_at offset 0 || search (offset + 1)
  in
  search 0

let test_gla_l072_contract_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L072") in
  Alcotest.(check string) "row id" "L072" contract.row_id;
  Alcotest.(check string)
    "manifest kernel" "gated_linear_attn_f32<64>" contract.manifest_kernel;
  Alcotest.(check string)
    "parsed kernel" "gated_linear_attn_f32" contract.parsed_kernel;
  Alcotest.(check string) "template arg" "64" contract.template_arg;
  Alcotest.(check (option string))
    "template param" (Some "HEAD_SIZE") contract.template_param;
  Alcotest.(check (option int))
    "template value" (Some 64) contract.template_value;
  Alcotest.(check int)
    "catalog row count" 6
    (List.length Launch_contract.catalog_rows);
  let block_dim = LC.block_dim contract in
  Alcotest.(check int) "blockDim.x" 64 block_dim.x;
  Alcotest.(check int) "blockDim.y" 1 block_dim.y;
  Alcotest.(check int) "blockDim.z" 1 block_dim.z;
  Alcotest.(check (list (pair string int)))
    "required params"
    [ ("HEAD_SIZE", 64) ]
    (LC.required_params contract);
  let pre = LC.precondition contract in
  check_conjunct "HEAD_SIZE fact" (n_eq (nvar "HEAD_SIZE") (Num 64)) pre;
  check_conjunct "C/H fact" (n_eq (n_div (nvar "C") (nvar "H")) (Num 64)) pre;
  check_conjunct "B positive" (n_gt (nvar "B") (Num 0)) pre;
  check_conjunct "T positive" (n_gt (nvar "T") (Num 0)) pre;
  check_conjunct "C positive" (n_gt (nvar "C") (Num 0)) pre;
  check_conjunct "H positive" (n_gt (nvar "H") (Num 0)) pre;
  check_conjunct "symbolic gridDim.x"
    (n_eq (Var Variable.gdim_x) (n_mult (nvar "B") (nvar "H")))
    pre

let test_gla_l073_contract_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L073") in
  Alcotest.(check string) "row id" "L073" contract.row_id;
  Alcotest.(check string)
    "manifest kernel" "gated_linear_attn_f32<128>" contract.manifest_kernel;
  Alcotest.(check string) "template arg" "128" contract.template_arg;
  Alcotest.(check (option string))
    "template param" (Some "HEAD_SIZE") contract.template_param;
  Alcotest.(check (option int))
    "template value" (Some 128) contract.template_value;
  let block_dim = LC.block_dim contract in
  Alcotest.(check int) "blockDim.x" 128 block_dim.x;
  check_conjunct "C/H fact"
    (n_eq (n_div (nvar "C") (nvar "H")) (Num 128))
    (LC.precondition contract)

let test_wkv_l143_contract_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L143") in
  Alcotest.(check string) "row id" "L143" contract.row_id;
  Alcotest.(check string)
    "manifest kernel" "rwkv_wkv_f32<CUDA_WKV_BLOCK_SIZE>"
    contract.manifest_kernel;
  Alcotest.(check string) "parsed kernel" "rwkv_wkv_f32" contract.parsed_kernel;
  Alcotest.(check string)
    "template arg" "CUDA_WKV_BLOCK_SIZE" contract.template_arg;
  Alcotest.(check (option string))
    "template param" (Some "block_size") contract.template_param;
  Alcotest.(check (option int))
    "template value" (Some 64) contract.template_value;
  let block_dim = LC.block_dim contract in
  Alcotest.(check int) "blockDim.x" 64 block_dim.x;
  Alcotest.(check int) "blockDim.y" 1 block_dim.y;
  Alcotest.(check int) "blockDim.z" 1 block_dim.z;
  Alcotest.(check (list (pair string int)))
    "required params"
    [ ("block_size", 64) ]
    (LC.required_params contract);
  let pre = LC.precondition contract in
  check_conjunct "block_size fact" (n_eq (nvar "block_size") (Num 64)) pre;
  check_conjunct "C/H fact" (n_eq (n_div (nvar "C") (nvar "H")) (Num 64)) pre;
  check_conjunct "B positive" (n_gt (nvar "B") (Num 0)) pre;
  check_conjunct "T positive" (n_gt (nvar "T") (Num 0)) pre;
  check_conjunct "C positive" (n_gt (nvar "C") (Num 0)) pre;
  check_conjunct "H positive" (n_gt (nvar "H") (Num 0)) pre;
  check_conjunct "symbolic gridDim.x"
    (n_eq (Var Variable.gdim_x) (n_mult (nvar "B") (nvar "H")))
    pre

let test_wkv_l144_contract_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L144") in
  Alcotest.(check string) "row id" "L144" contract.row_id;
  Alcotest.(check string)
    "manifest kernel" "rwkv_wkv_f32<CUDA_WKV_BLOCK_SIZE * 2>"
    contract.manifest_kernel;
  Alcotest.(check string) "parsed kernel" "rwkv_wkv_f32" contract.parsed_kernel;
  Alcotest.(check string)
    "template arg" "CUDA_WKV_BLOCK_SIZE * 2" contract.template_arg;
  Alcotest.(check (option string))
    "template param" (Some "block_size") contract.template_param;
  Alcotest.(check (option int))
    "template value" (Some 128) contract.template_value;
  let block_dim = LC.block_dim contract in
  Alcotest.(check int) "blockDim.x" 128 block_dim.x;
  Alcotest.(check int) "blockDim.y" 1 block_dim.y;
  Alcotest.(check int) "blockDim.z" 1 block_dim.z;
  Alcotest.(check (list (pair string int)))
    "required params"
    [ ("block_size", 128) ]
    (LC.required_params contract);
  let pre = LC.precondition contract in
  check_conjunct "block_size fact" (n_eq (nvar "block_size") (Num 128)) pre;
  check_conjunct "C/H fact" (n_eq (n_div (nvar "C") (nvar "H")) (Num 128)) pre;
  check_conjunct "B positive" (n_gt (nvar "B") (Num 0)) pre;
  check_conjunct "T positive" (n_gt (nvar "T") (Num 0)) pre;
  check_conjunct "C positive" (n_gt (nvar "C") (Num 0)) pre;
  check_conjunct "H positive" (n_gt (nvar "H") (Num 0)) pre;
  check_conjunct "symbolic gridDim.x"
    (n_eq (Var Variable.gdim_x) (n_mult (nvar "B") (nvar "H")))
    pre

let test_wkv7_l145_contract_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L145") in
  Alcotest.(check string) "row id" "L145" contract.row_id;
  Alcotest.(check string)
    "manifest kernel" "rwkv_wkv7_f32<CUDA_WKV_BLOCK_SIZE>"
    contract.manifest_kernel;
  Alcotest.(check string) "parsed kernel" "rwkv_wkv7_f32" contract.parsed_kernel;
  Alcotest.(check string)
    "template arg" "CUDA_WKV_BLOCK_SIZE" contract.template_arg;
  Alcotest.(check (option string))
    "template param" (Some "block_size") contract.template_param;
  Alcotest.(check (option int))
    "template value" (Some 64) contract.template_value;
  let block_dim = LC.block_dim contract in
  Alcotest.(check int) "blockDim.x" 64 block_dim.x;
  Alcotest.(check int) "blockDim.y" 1 block_dim.y;
  Alcotest.(check int) "blockDim.z" 1 block_dim.z;
  Alcotest.(check (list (pair string int)))
    "required params"
    [ ("block_size", 64) ]
    (LC.required_params contract);
  let pre = LC.precondition contract in
  check_conjunct "block_size fact" (n_eq (nvar "block_size") (Num 64)) pre;
  check_conjunct "C/H fact" (n_eq (n_div (nvar "C") (nvar "H")) (Num 64)) pre;
  check_conjunct "B positive" (n_gt (nvar "B") (Num 0)) pre;
  check_conjunct "T positive" (n_gt (nvar "T") (Num 0)) pre;
  check_conjunct "C positive" (n_gt (nvar "C") (Num 0)) pre;
  check_conjunct "H positive" (n_gt (nvar "H") (Num 0)) pre;
  check_conjunct "symbolic gridDim.x"
    (n_eq (Var Variable.gdim_x) (n_mult (nvar "B") (nvar "H")))
    pre

let test_wkv7_l146_contract_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L146") in
  Alcotest.(check string) "row id" "L146" contract.row_id;
  Alcotest.(check string)
    "manifest kernel" "rwkv_wkv7_f32<CUDA_WKV_BLOCK_SIZE * 2>"
    contract.manifest_kernel;
  Alcotest.(check string) "parsed kernel" "rwkv_wkv7_f32" contract.parsed_kernel;
  Alcotest.(check string)
    "template arg" "CUDA_WKV_BLOCK_SIZE * 2" contract.template_arg;
  Alcotest.(check (option string))
    "template param" (Some "block_size") contract.template_param;
  Alcotest.(check (option int))
    "template value" (Some 128) contract.template_value;
  let block_dim = LC.block_dim contract in
  Alcotest.(check int) "blockDim.x" 128 block_dim.x;
  Alcotest.(check int) "blockDim.y" 1 block_dim.y;
  Alcotest.(check int) "blockDim.z" 1 block_dim.z;
  Alcotest.(check (list (pair string int)))
    "required params"
    [ ("block_size", 128) ]
    (LC.required_params contract);
  let pre = LC.precondition contract in
  check_conjunct "block_size fact" (n_eq (nvar "block_size") (Num 128)) pre;
  check_conjunct "C/H fact" (n_eq (n_div (nvar "C") (nvar "H")) (Num 128)) pre;
  check_conjunct "B positive" (n_gt (nvar "B") (Num 0)) pre;
  check_conjunct "T positive" (n_gt (nvar "T") (Num 0)) pre;
  check_conjunct "C positive" (n_gt (nvar "C") (Num 0)) pre;
  check_conjunct "H positive" (n_gt (nvar "H") (Num 0)) pre;
  check_conjunct "symbolic gridDim.x"
    (n_eq (Var Variable.gdim_x) (n_mult (nvar "B") (nvar "H")))
    pre

let test_unknown_row_fails_closed () : unit =
  match expect_error (LC.of_row_id "L999") with
  | LC.Unknown_row "L999" -> ()
  | error -> Alcotest.fail (LC.error_to_string error)

let test_catalog_and_contract_view_match () : unit =
  let catalog_ids = List.map (fun row -> row.LC.row_id) LC.catalog_rows in
  let contract_ids = List.map (fun row -> row.LC.row_id) LC.all in
  Alcotest.(check (list string)) "row ids" catalog_ids contract_ids

let row_ids rows = List.map (fun row -> row.LC.row_id) rows

let generated_launch_row_ids rows =
  List.map (fun row -> row.Launch_contract_generator.launch_row_id) rows

let solve_tri_seed_row_ids rows =
  List.map (fun row -> row.Launch_contract_generator.solve_tri_row_id) rows

let solve_tri_symbolic_row_ids rows =
  List.map
    (fun row -> row.Launch_contract_generator.solve_tri_symbolic_row_id)
    rows

let is_gla_contract (row : LC.t) =
  match row.family with LC.Gla -> true | _ -> false

let is_wkv_contract (row : LC.t) =
  match row.family with LC.Wkv | LC.Wkv7 -> true | _ -> false

let test_catalog_rows_are_generator_backed () : unit =
  Alcotest.(check (list string))
    "generated catalog rows"
    [ "L072"; "L073"; "L143"; "L144"; "L145"; "L146" ]
    (generated_launch_row_ids
       Launch_contract_generator.catalog_launch_contract_rows);
  Alcotest.(check (list string))
    "production catalog is generator launch-contract set"
    (generated_launch_row_ids
       Launch_contract_generator.catalog_launch_contract_rows)
    (row_ids LC.catalog_rows);
  Alcotest.(check (list string))
    "production GLA rows use generated source" [ "L072"; "L073" ]
    (LC.catalog_rows |> List.filter is_gla_contract |> row_ids);
  Alcotest.(check (list string))
    "production WKV/WKV7 rows use generated source"
    [ "L143"; "L144"; "L145"; "L146" ]
    (LC.catalog_rows |> List.filter is_wkv_contract |> row_ids)

let test_conflicting_param_fails_closed () : unit =
  let contract = expect_ok (LC.of_row_id "L072") in
  match expect_error (LC.merge_params contract [ ("HEAD_SIZE", 128) ]) with
  | LC.Conflicting_param { key = "HEAD_SIZE"; expected = 64; actual = 128 } ->
      ()
  | error -> Alcotest.fail (LC.error_to_string error)

let empty_kernel name : Kernel.t =
  {
    name;
    global_variables = Params.empty;
    local_variables = Params.empty;
    arrays = Variable.Map.empty;
    pre = Bool true;
    code = Code.Skip;
    visibility = Visibility.Global;
    grid_dim = None;
    block_dim = None;
  }

let test_apply_contract_adds_global_precondition () : unit =
  let contract = expect_ok (LC.of_row_id "L072") in
  let kernel =
    expect_ok
      (LC.apply_to_kernel contract (empty_kernel "gated_linear_attn_f32"))
  in
  List.iter
    (fun name ->
      Alcotest.(check bool)
        ("global " ^ name) true
        (Params.mem (Variable.from_name name) kernel.global_variables))
    [ "B"; "T"; "C"; "H"; "HEAD_SIZE" ];
  check_conjunct "contract precondition"
    (n_eq (n_div (nvar "C") (nvar "H")) (Num 64))
    kernel.pre

let test_kernel_mismatch_fails_closed () : unit =
  let contract = expect_ok (LC.of_row_id "L072") in
  match expect_error (LC.apply_to_kernel contract (empty_kernel "other")) with
  | LC.Kernel_mismatch { expected = "gated_linear_attn_f32"; actual = "other" }
    ->
      ()
  | error -> Alcotest.fail (LC.error_to_string error)

let test_solve_tri_l117_lookup_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L117") in
  Alcotest.(check string) "row id" "L117" contract.row_id;
  (match contract.family with
  | LC.Solve_tri_fast -> ()
  | _ -> Alcotest.fail "L117 must remain a solve-tri pending lookup row");
  Alcotest.(check string)
    "manifest kernel" "solve_tri_f32_fast<64, 32>" contract.manifest_kernel;
  Alcotest.(check string)
    "parsed kernel" "solve_tri_f32_fast_l117" contract.parsed_kernel;
  Alcotest.(check string) "template arg" "64, 32" contract.template_arg;
  Alcotest.(check (list (pair string int)))
    "template bindings"
    [ ("n_template", 64); ("k_template", 32) ]
    contract.template_bindings;
  let block_dim = LC.block_dim contract in
  Alcotest.(check int) "blockDim.x" 32 block_dim.x;
  Alcotest.(check int) "blockDim.y" 32 block_dim.y;
  Alcotest.(check int) "blockDim.z" 1 block_dim.z;
  Alcotest.(check bool)
    "L117 is lookup-only" true
    (LC.lookup_rows
    |> List.exists (fun row -> String.equal row.LC.row_id "L117"));
  Alcotest.(check bool)
    "L117 is not in ordinary catalog" false
    (LC.catalog_rows
    |> List.exists (fun row -> String.equal row.LC.row_id "L117"));
  let pre = LC.precondition contract in
  check_conjunct "n_template fact" (n_eq (nvar "n_template") (Num 64)) pre;
  check_conjunct "k_template fact" (n_eq (nvar "k_template") (Num 32)) pre;
  check_conjunct "blockDim.x fact" (n_eq (Var Variable.bdim_x) (Num 32)) pre;
  check_conjunct "blockDim.y fact" (n_eq (Var Variable.bdim_y) (Num 32)) pre

let test_solve_tri_l118_lookup_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L118") in
  Alcotest.(check string) "row id" "L118" contract.row_id;
  (match contract.family with
  | LC.Solve_tri_fast -> ()
  | _ -> Alcotest.fail "L118 must be a solve-tri pending lookup row");
  Alcotest.(check string)
    "manifest kernel" "solve_tri_f32_fast<64, 16>" contract.manifest_kernel;
  Alcotest.(check string)
    "parsed kernel" "solve_tri_f32_fast_l118" contract.parsed_kernel;
  Alcotest.(check string) "template arg" "64, 16" contract.template_arg;
  Alcotest.(check (list (pair string int)))
    "template bindings"
    [ ("n_template", 64); ("k_template", 16) ]
    contract.template_bindings;
  let block_dim = LC.block_dim contract in
  Alcotest.(check int) "blockDim.x" 32 block_dim.x;
  Alcotest.(check int) "blockDim.y" 16 block_dim.y;
  Alcotest.(check int) "blockDim.z" 1 block_dim.z;
  Alcotest.(check bool)
    "L118 is lookup-only" true
    (LC.lookup_rows
    |> List.exists (fun row -> String.equal row.LC.row_id "L118"));
  Alcotest.(check bool)
    "L118 is not in ordinary catalog" false
    (LC.catalog_rows
    |> List.exists (fun row -> String.equal row.LC.row_id "L118"));
  let pre = LC.precondition contract in
  check_conjunct "n_template fact" (n_eq (nvar "n_template") (Num 64)) pre;
  check_conjunct "k_template fact" (n_eq (nvar "k_template") (Num 16)) pre;
  check_conjunct "blockDim.x fact" (n_eq (Var Variable.bdim_x) (Num 32)) pre;
  check_conjunct "blockDim.y fact" (n_eq (Var Variable.bdim_y) (Num 16)) pre

let test_solve_tri_l117_route_options_fail_closed () : unit =
  let contract = expect_ok (LC.of_row_id "L117") in
  (match LC.check_only_kernel contract None with
  | Error
      (LC.Missing_kernel_selection
         { row_id = "L117"; expected = "solve_tri_f32_fast_l117" }) ->
      ()
  | Ok () -> Alcotest.fail "missing kernel selection unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_only_kernel contract (Some "solve_tri_f32_fast") with
  | Error
      (LC.Kernel_mismatch
         { expected = "solve_tri_f32_fast_l117"; actual = "solve_tri_f32_fast" })
    ->
      ()
  | Ok () -> Alcotest.fail "source-family kernel selection unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  expect_ok (LC.check_only_kernel contract (Some "solve_tri_f32_fast_l117"));
  let expected_block = Dim3.make ~x:32 ~y:32 () in
  (match LC.check_block_dim contract None with
  | Ok (Some actual) ->
      check_dim3 "defaulted L117 blockDim" expected_block actual
  | Ok None -> Alcotest.fail "L117 blockDim was not defaulted"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract (Some expected_block) with
  | Ok (Some actual) ->
      check_dim3 "explicit L117 blockDim" expected_block actual
  | Ok None -> Alcotest.fail "explicit L117 blockDim was dropped"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  let wrong_block = Dim3.make ~x:64 () in
  (match LC.check_block_dim contract (Some wrong_block) with
  | Error (LC.Conflicting_block_dim { expected; actual }) ->
      check_dim3 "expected L117 blockDim" expected_block expected;
      check_dim3 "actual wrong blockDim" wrong_block actual
  | Ok _ -> Alcotest.fail "wrong L117 blockDim unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  let concrete_grid = Dim3.make ~x:1 () in
  (match LC.check_grid_dim contract (Some concrete_grid) with
  | Error (LC.Grid_dim_unsupported actual) ->
      check_dim3 "unsupported concrete gridDim" concrete_grid actual
  | Ok () -> Alcotest.fail "concrete L117 gridDim unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  match LC.check_all_dims contract true with
  | Error (LC.All_dims_unsupported "L117") -> ()
  | Ok () -> Alcotest.fail "--all-dims unexpectedly worked for L117"
  | Error error -> Alcotest.fail (LC.error_to_string error)

let test_solve_tri_l118_route_options_fail_closed () : unit =
  let contract = expect_ok (LC.of_row_id "L118") in
  (match LC.check_only_kernel contract None with
  | Error
      (LC.Missing_kernel_selection
         { row_id = "L118"; expected = "solve_tri_f32_fast_l118" }) ->
      ()
  | Ok () -> Alcotest.fail "missing kernel selection unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_only_kernel contract (Some "solve_tri_f32_fast") with
  | Error
      (LC.Kernel_mismatch
         { expected = "solve_tri_f32_fast_l118"; actual = "solve_tri_f32_fast" })
    ->
      ()
  | Ok () -> Alcotest.fail "source-family kernel selection unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  expect_ok (LC.check_only_kernel contract (Some "solve_tri_f32_fast_l118"));
  let expected_block = Dim3.make ~x:32 ~y:16 () in
  (match LC.check_block_dim contract None with
  | Ok (Some actual) ->
      check_dim3 "defaulted L118 blockDim" expected_block actual
  | Ok None -> Alcotest.fail "L118 blockDim was not defaulted"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract (Some expected_block) with
  | Ok (Some actual) ->
      check_dim3 "explicit L118 blockDim" expected_block actual
  | Ok None -> Alcotest.fail "explicit L118 blockDim was dropped"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  let wrong_block = Dim3.make ~x:32 ~y:32 () in
  (match LC.check_block_dim contract (Some wrong_block) with
  | Error (LC.Conflicting_block_dim { expected; actual }) ->
      check_dim3 "expected L118 blockDim" expected_block expected;
      check_dim3 "actual wrong blockDim" wrong_block actual
  | Ok _ -> Alcotest.fail "wrong L118 blockDim unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  let concrete_grid = Dim3.make ~x:1 () in
  (match LC.check_grid_dim contract (Some concrete_grid) with
  | Error (LC.Grid_dim_unsupported actual) ->
      check_dim3 "unsupported concrete gridDim" concrete_grid actual
  | Ok () -> Alcotest.fail "concrete L118 gridDim unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  match LC.check_all_dims contract true with
  | Error (LC.All_dims_unsupported "L118") -> ()
  | Ok () -> Alcotest.fail "--all-dims unexpectedly worked for L118"
  | Error error -> Alcotest.fail (LC.error_to_string error)

let test_solve_tri_l117_subgroup_route_requires_explicit_size () : unit =
  let l117 = expect_ok (LC.of_row_id "L117") in
  Alcotest.(check bool)
    "L117 requires subgroup route" true
    (LC.requires_subgroup_route l117);
  Alcotest.(check bool)
    "L117 routes with explicit subgroup size 32" true
    (LC.allows_subgroup_route l117 ~subgroup_size:(Some 32));
  Alcotest.(check bool)
    "L117 rejects missing subgroup size" false
    (LC.allows_subgroup_route l117 ~subgroup_size:None);
  Alcotest.(check bool)
    "L117 rejects mismatched subgroup size" false
    (LC.allows_subgroup_route l117 ~subgroup_size:(Some 16));
  let l118 = expect_ok (LC.of_row_id "L118") in
  Alcotest.(check bool)
    "L118 requires subgroup route" true
    (LC.requires_subgroup_route l118);
  Alcotest.(check bool)
    "L118 routes with explicit subgroup size 32" true
    (LC.allows_subgroup_route l118 ~subgroup_size:(Some 32));
  Alcotest.(check bool)
    "L118 rejects missing subgroup size" false
    (LC.allows_subgroup_route l118 ~subgroup_size:None);
  Alcotest.(check bool)
    "L118 rejects mismatched subgroup size" false
    (LC.allows_subgroup_route l118 ~subgroup_size:(Some 16));
  let l072 = expect_ok (LC.of_row_id "L072") in
  Alcotest.(check bool)
    "ordinary rows do not require subgroup route" false
    (LC.requires_subgroup_route l072);
  Alcotest.(check bool)
    "ordinary rows do not use subgroup launch-contract route" false
    (LC.allows_subgroup_route l072 ~subgroup_size:(Some 32))

let test_l012_finite_type_launch_contract_shape () : unit =
  let contract = expect_ok (LC.of_row_id "L012") in
  Alcotest.(check string) "row id" "L012" contract.row_id;
  (match contract.family with
  | LC.Finite_type_template -> ()
  | _ -> Alcotest.fail "L012 must use finite type-template contract family");
  Alcotest.(check string)
    "manifest kernel" "op_clamp_kernel<T>" contract.manifest_kernel;
  Alcotest.(check string)
    "parsed kernel" "op_clamp_kernel_l012_float" contract.parsed_kernel;
  Alcotest.(check string) "template arg" "T={half,float}" contract.template_arg;
  Alcotest.(check (option string))
    "integer template param" None contract.template_param;
  Alcotest.(check (option int))
    "integer template value" None contract.template_value;
  Alcotest.(check (list (pair string (list string))))
    "finite type domains"
    [ ("T", [ "half"; "float" ]) ]
    (LC.finite_type_domains contract);
  Alcotest.(check (list string))
    "template domains" [ "T={half,float}" ]
    (List.map LC.template_domain_to_string (LC.template_domains contract));
  Alcotest.(check (list (pair string int)))
    "no integer params required" []
    (LC.required_params contract);
  Alcotest.(check bool) "L012 is lookup row" true (lookup_contains_row "L012");
  Alcotest.(check bool)
    "L012 is not exact catalog row" false
    (catalog_contains_row "L012");
  let block_dim = LC.block_dim contract in
  check_dim3 "L012 blockDim" (Dim3.make ~x:256 ()) block_dim;
  let pre = LC.precondition contract in
  check_conjunct "blockDim.x fact" (n_eq (Var Variable.bdim_x) (Num 256)) pre;
  check_conjunct "blockDim.y fact" (n_eq (Var Variable.bdim_y) (Num 1)) pre;
  check_conjunct "blockDim.z fact" (n_eq (Var Variable.bdim_z) (Num 1)) pre;
  check_conjunct "k positive" (n_gt (nvar "k") (Num 0)) pre;
  expect_ok (LC.check_only_kernel contract (Some "op_clamp_kernel_l012_float"));
  (match LC.check_only_kernel contract (Some "op_clamp_kernel") with
  | Error
      (LC.Kernel_mismatch
         { expected = "op_clamp_kernel_l012_float"; actual = "op_clamp_kernel" })
    ->
      ()
  | Ok () -> Alcotest.fail "L012 unexpectedly accepted source template name"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract None with
  | Ok (Some actual) -> check_dim3 "defaulted L012 blockDim" block_dim actual
  | Ok None -> Alcotest.fail "L012 blockDim was not defaulted"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract (Some (Dim3.make ~x:128 ())) with
  | Error (LC.Conflicting_block_dim { expected; actual }) ->
      check_dim3 "expected L012 blockDim" block_dim expected;
      check_dim3 "actual wrong L012 blockDim" (Dim3.make ~x:128 ()) actual
  | Ok _ -> Alcotest.fail "wrong L012 blockDim unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_grid_dim contract (Some (Dim3.make ~x:1 ())) with
  | Error (LC.Grid_dim_unsupported _) -> ()
  | Ok () -> Alcotest.fail "concrete L012 gridDim unexpectedly worked"
  | Error error -> Alcotest.fail (LC.error_to_string error));
  Alcotest.(check bool)
    "L012 does not require subgroup route" false
    (LC.requires_subgroup_route contract)

let check_fill_launch_contract row_id parsed_kernel template_arg type_domain
    artifact_label =
  let contract = expect_ok (LC.of_row_id row_id) in
  Alcotest.(check string) (row_id ^ " row id") row_id contract.row_id;
  (match contract.family with
  | LC.Finite_type_template -> ()
  | _ ->
      Alcotest.fail (row_id ^ " must use finite type-template contract family"));
  Alcotest.(check string)
    (row_id ^ " manifest kernel")
    "fill_kernel<T>" contract.manifest_kernel;
  Alcotest.(check string)
    (row_id ^ " parsed kernel")
    parsed_kernel contract.parsed_kernel;
  Alcotest.(check string)
    (row_id ^ " template arg") template_arg contract.template_arg;
  Alcotest.(check (option string))
    (row_id ^ " integer template param")
    None contract.template_param;
  Alcotest.(check (option int))
    (row_id ^ " integer template value")
    None contract.template_value;
  Alcotest.(check (list (pair string (list string))))
    (row_id ^ " finite type domains")
    [ ("T", [ type_domain ]) ]
    (LC.finite_type_domains contract);
  Alcotest.(check (list string))
    (row_id ^ " template domains")
    [ "T={" ^ type_domain ^ "}" ]
    (List.map LC.template_domain_to_string (LC.template_domains contract));
  Alcotest.(check (list (pair string int)))
    (row_id ^ " no integer params required")
    []
    (LC.required_params contract);
  Alcotest.(check bool)
    (row_id ^ " is lookup row")
    true
    (lookup_contains_row row_id);
  Alcotest.(check bool)
    (row_id ^ " is not exact catalog row")
    false
    (catalog_contains_row row_id);
  let block_dim = LC.block_dim contract in
  check_dim3 (row_id ^ " blockDim") (Dim3.make ~x:256 ()) block_dim;
  let pre = LC.precondition contract in
  check_conjunct
    (row_id ^ " blockDim.x fact")
    (n_eq (Var Variable.bdim_x) (Num 256))
    pre;
  check_conjunct
    (row_id ^ " blockDim.y fact")
    (n_eq (Var Variable.bdim_y) (Num 1))
    pre;
  check_conjunct
    (row_id ^ " blockDim.z fact")
    (n_eq (Var Variable.bdim_z) (Num 1))
    pre;
  check_conjunct (row_id ^ " k positive") (n_gt (nvar "k") (Num 0)) pre;
  expect_ok (LC.check_only_kernel contract (Some parsed_kernel));
  (match LC.check_only_kernel contract (Some "fill_kernel") with
  | Error (LC.Kernel_mismatch { expected; actual = "fill_kernel" }) ->
      Alcotest.(check string)
        (row_id ^ " expected parsed kernel")
        parsed_kernel expected
  | Ok () -> Alcotest.fail (row_id ^ " unexpectedly accepted source family name")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract None with
  | Ok (Some actual) ->
      check_dim3 (row_id ^ " default blockDim") block_dim actual
  | Ok None -> Alcotest.fail (row_id ^ " blockDim was not defaulted")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract (Some (Dim3.make ~x:128 ())) with
  | Error (LC.Conflicting_block_dim { expected; actual }) ->
      check_dim3 (row_id ^ " expected blockDim") block_dim expected;
      check_dim3
        (row_id ^ " actual wrong blockDim")
        (Dim3.make ~x:128 ()) actual
  | Ok _ -> Alcotest.fail (row_id ^ " wrong blockDim unexpectedly worked")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_grid_dim contract (Some (Dim3.make ~x:1 ())) with
  | Error (LC.Grid_dim_unsupported _) -> ()
  | Ok () -> Alcotest.fail (row_id ^ " concrete gridDim unexpectedly worked")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  Alcotest.(check bool)
    (row_id ^ " artifact label")
    true
    (string_contains artifact_label row_id);
  Alcotest.(check bool)
    (row_id ^ " does not require subgroup route")
    false
    (LC.requires_subgroup_route contract)

let test_l067_fill_float_launch_contract_shape () : unit =
  check_fill_launch_contract "L067" "fill_kernel_l067_float" "T=float" "float"
    "S482 L067 exact launch-contract row"

let test_l068_fill_half_launch_contract_shape () : unit =
  check_fill_launch_contract "L068" "fill_kernel_l068_half_profile" "T=half"
    "half" "S482 L068 exact launch-contract row"

let check_s483_profile_launch_contract row_id parsed_kernel manifest_kernel
    source_kernel template_arg type_domain block_dim_x positive_param
    ?exact_grid_x () =
  let contract = expect_ok (LC.of_row_id row_id) in
  Alcotest.(check string) (row_id ^ " row id") row_id contract.row_id;
  (match contract.family with
  | LC.Finite_type_template -> ()
  | _ -> Alcotest.fail (row_id ^ " must use finite type/profile contract family"));
  Alcotest.(check string)
    (row_id ^ " manifest kernel")
    manifest_kernel contract.manifest_kernel;
  Alcotest.(check string)
    (row_id ^ " parsed kernel")
    parsed_kernel contract.parsed_kernel;
  Alcotest.(check string)
    (row_id ^ " template arg") template_arg contract.template_arg;
  Alcotest.(check (list (pair string (list string))))
    (row_id ^ " finite type domains")
    [ ("T", type_domain) ]
    (LC.finite_type_domains contract);
  Alcotest.(check bool)
    (row_id ^ " is lookup row")
    true
    (lookup_contains_row row_id);
  Alcotest.(check bool)
    (row_id ^ " is not exact catalog row")
    false
    (catalog_contains_row row_id);
  let block_dim = LC.block_dim contract in
  check_dim3 (row_id ^ " blockDim") (Dim3.make ~x:block_dim_x ()) block_dim;
  let pre = LC.precondition contract in
  check_conjunct
    (row_id ^ " blockDim.x fact")
    (n_eq (Var Variable.bdim_x) (Num block_dim_x))
    pre;
  check_conjunct
    (row_id ^ " blockDim.y fact")
    (n_eq (Var Variable.bdim_y) (Num 1))
    pre;
  check_conjunct
    (row_id ^ " blockDim.z fact")
    (n_eq (Var Variable.bdim_z) (Num 1))
    pre;
  check_conjunct
    (row_id ^ " positive shape param")
    (n_gt (nvar positive_param) (Num 0))
    pre;
  (match exact_grid_x with
  | Some grid_x ->
      check_conjunct
        (row_id ^ " exact gridDim.x fact")
        (n_eq (Var Variable.gdim_x) (Num grid_x))
        pre
  | None ->
      check_conjunct
        (row_id ^ " symbolic positive gridDim.x fact")
        (n_gt (Var Variable.gdim_x) (Num 0))
        pre);
  expect_ok (LC.check_only_kernel contract (Some parsed_kernel));
  (match LC.check_only_kernel contract (Some source_kernel) with
  | Error (LC.Kernel_mismatch { expected; actual }) ->
      Alcotest.(check string)
        (row_id ^ " expected parsed kernel")
        parsed_kernel expected;
      Alcotest.(check string)
        (row_id ^ " rejected source family")
        source_kernel actual
  | Ok () -> Alcotest.fail (row_id ^ " unexpectedly accepted source kernel")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract None with
  | Ok (Some actual) ->
      check_dim3 (row_id ^ " default blockDim") block_dim actual
  | Ok None -> Alcotest.fail (row_id ^ " blockDim was not defaulted")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract (Some (Dim3.make ~x:128 ())) with
  | Error (LC.Conflicting_block_dim { expected; actual }) ->
      check_dim3 (row_id ^ " expected blockDim") block_dim expected;
      check_dim3
        (row_id ^ " actual wrong blockDim")
        (Dim3.make ~x:128 ()) actual
  | Ok _ -> Alcotest.fail (row_id ^ " wrong blockDim unexpectedly worked")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  Alcotest.(check bool)
    (row_id ^ " does not require subgroup route")
    false
    (LC.requires_subgroup_route contract)

let test_s483_profile_launch_contract_shapes () : unit =
  check_s483_profile_launch_contract "L076" "divide_by_count_l076_float"
    "divide_by_count<float>" "divide_by_count" "T=float" [ "float" ] 1 "count"
    ~exact_grid_x:1 ();
  check_s483_profile_launch_contract "L135" "swiglu_oai_kernel_l135_profile"
    "swiglu_oai_kernel<T>" "swiglu_oai_kernel" "T=float" [ "float" ] 256 "k" ();
  check_s483_profile_launch_contract "L136" "xielu_kernel_l136_profile"
    "xielu_kernel<T>" "xielu_kernel" "T={half,float}" [ "half"; "float" ] 256
    "k" ();
  check_s483_profile_launch_contract "L137" "silu_back_kernel_l137_profile"
    "silu_back_kernel<T>" "silu_back_kernel" "T={half,float}"
    [ "half"; "float" ] 256 "k" ();
  check_s483_profile_launch_contract "L138" "leaky_relu_kernel_l138_profile"
    "leaky_relu_kernel<T>" "leaky_relu_kernel" "T={half,float}"
    [ "half"; "float" ] 256 "k" ()

let expected_dequantize_profile_rows =
  [
    ("L026", "dequantize_block_q2_K", 64);
    ("L027", "dequantize_block_q3_K", 64);
    ("L028", "dequantize_block_q4_0", 32);
    ("L029", "dequantize_block_q4_1", 32);
    ("L030", "dequantize_block_q4_K", 32);
    ("L031", "dequantize_block_q5_K", 64);
    ("L032", "dequantize_block_q6_K", 64);
    ("L033", "dequantize_block_iq2_xxs", 32);
    ("L034", "dequantize_block_iq2_xs", 32);
    ("L035", "dequantize_block_iq2_s", 32);
    ("L036", "dequantize_block_iq3_xxs", 32);
    ("L037", "dequantize_block_iq3_s", 32);
    ("L038", "dequantize_block_iq1_s", 32);
    ("L039", "dequantize_block_iq4_nl", 32);
    ("L040", "dequantize_block_iq1_m", 32);
    ("L041", "dequantize_block_iq4_xs", 32);
    ("L042", "dequantize_block_mxfp4", 32);
    ("L043", "dequantize_block_nvfp4", 32);
  ]

let expected_dequantize_need_check_rows =
  [
    ("L024", "dequantize_block_q8_0_f16", "need_check=false", "false");
    ("L025", "dequantize_block_q8_0_f16", "need_check=true", "true");
  ]

let check_dequantize_launch_contract (row_id, kernel, block_dim_x) =
  let contract = expect_ok (LC.of_row_id row_id) in
  Alcotest.(check string) (row_id ^ " row id") row_id contract.row_id;
  Alcotest.(check string)
    (row_id ^ " manifest kernel")
    kernel contract.manifest_kernel;
  Alcotest.(check string)
    (row_id ^ " parsed kernel")
    kernel contract.parsed_kernel;
  Alcotest.(check string)
    (row_id ^ " template arg") "none" contract.template_arg;
  Alcotest.(check (list (pair string (list string))))
    (row_id ^ " finite type domains")
    []
    (LC.finite_type_domains contract);
  Alcotest.(check bool)
    (row_id ^ " is lookup row")
    true
    (lookup_contains_row row_id);
  Alcotest.(check bool)
    (row_id ^ " is not exact catalog row")
    false
    (catalog_contains_row row_id);
  let block_dim = LC.block_dim contract in
  check_dim3 (row_id ^ " blockDim") (Dim3.make ~x:block_dim_x ()) block_dim;
  let pre = LC.precondition contract in
  check_conjunct
    (row_id ^ " blockDim.x fact")
    (n_eq (Var Variable.bdim_x) (Num block_dim_x))
    pre;
  check_conjunct
    (row_id ^ " nblocks positive")
    (n_gt (nvar "nblocks") (Num 0))
    pre;
  check_conjunct
    (row_id ^ " symbolic positive gridDim.x fact")
    (n_gt (Var Variable.gdim_x) (Num 0))
    pre;
  expect_ok (LC.check_only_kernel contract (Some kernel));
  (match LC.check_block_dim contract None with
  | Ok (Some actual) ->
      check_dim3 (row_id ^ " default blockDim") block_dim actual
  | Ok None -> Alcotest.fail (row_id ^ " blockDim was not defaulted")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  match LC.check_block_dim contract (Some (Dim3.make ~x:128 ())) with
  | Error (LC.Conflicting_block_dim { expected; actual }) ->
      check_dim3 (row_id ^ " expected blockDim") block_dim expected;
      check_dim3
        (row_id ^ " actual wrong blockDim")
        (Dim3.make ~x:128 ()) actual
  | Ok _ -> Alcotest.fail (row_id ^ " wrong blockDim unexpectedly worked")
  | Error error -> Alcotest.fail (LC.error_to_string error)

let check_dequantize_need_check_launch_contract
    (row_id, kernel, template_arg, template_value) =
  let contract = expect_ok (LC.of_row_id row_id) in
  Alcotest.(check string) (row_id ^ " row id") row_id contract.row_id;
  Alcotest.(check string)
    (row_id ^ " manifest kernel")
    "dequantize_block_q8_0_f16<need_check>" contract.manifest_kernel;
  Alcotest.(check string)
    (row_id ^ " parsed kernel")
    kernel contract.parsed_kernel;
  Alcotest.(check string)
    (row_id ^ " template arg") template_arg contract.template_arg;
  Alcotest.(check (list (pair string (list string))))
    (row_id ^ " need_check domain")
    [ ("need_check", [ template_value ]) ]
    (LC.finite_type_domains contract);
  Alcotest.(check (list string))
    (row_id ^ " template domain text")
    [ "need_check={" ^ template_value ^ "}" ]
    (List.map LC.template_domain_to_string (LC.template_domains contract));
  Alcotest.(check bool)
    (row_id ^ " is lookup row")
    true
    (lookup_contains_row row_id);
  Alcotest.(check bool)
    (row_id ^ " is not exact catalog row")
    false
    (catalog_contains_row row_id);
  let block_dim = LC.block_dim contract in
  check_dim3 (row_id ^ " blockDim") (Dim3.make ~x:32 ()) block_dim;
  let pre = LC.precondition contract in
  check_conjunct
    (row_id ^ " blockDim.x fact")
    (n_eq (Var Variable.bdim_x) (Num 32))
    pre;
  check_conjunct
    (row_id ^ " nblocks positive")
    (n_gt (nvar "nblocks") (Num 0))
    pre;
  check_conjunct
    (row_id ^ " symbolic positive gridDim.x fact")
    (n_gt (Var Variable.gdim_x) (Num 0))
    pre;
  expect_ok (LC.check_only_kernel contract (Some kernel));
  (match LC.check_block_dim contract None with
  | Ok (Some actual) ->
      check_dim3 (row_id ^ " default blockDim") block_dim actual
  | Ok None -> Alcotest.fail (row_id ^ " blockDim was not defaulted")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  match LC.check_block_dim contract (Some (Dim3.make ~x:64 ())) with
  | Error (LC.Conflicting_block_dim { expected; actual }) ->
      check_dim3 (row_id ^ " expected blockDim") block_dim expected;
      check_dim3 (row_id ^ " actual wrong blockDim") (Dim3.make ~x:64 ()) actual
  | Ok _ -> Alcotest.fail (row_id ^ " wrong blockDim unexpectedly worked")
  | Error error -> Alcotest.fail (LC.error_to_string error)

let test_s486a_dequantize_need_check_launch_contract_shapes () : unit =
  List.iter check_dequantize_need_check_launch_contract
    expected_dequantize_need_check_rows

let expected_conv_cpy_profile_rows =
  [
    ( "L018",
      "conv2d_dw_kernel<float, whcn_layout>",
      "conv2d_dw_kernel",
      "T=float, layout=whcn_layout",
      [ ("T", [ "float" ]); ("layout", [ "whcn_layout" ]) ],
      256,
      "total" );
    ( "L019",
      "conv2d_dw_kernel<float, cwhn_layout>",
      "conv2d_dw_kernel",
      "T=float, layout=cwhn_layout",
      [ ("T", [ "float" ]); ("layout", [ "cwhn_layout" ]) ],
      256,
      "total" );
    ( "L020",
      "conv2d_transpose_kernel<half>",
      "conv2d_transpose_kernel",
      "T=half",
      [ ("T", [ "half" ]) ],
      256,
      "total" );
    ( "L021",
      "conv2d_transpose_kernel<float>",
      "conv2d_transpose_kernel",
      "T=float",
      [ ("T", [ "float" ]) ],
      256,
      "total" );
    ( "L046",
      "cpy_f32_q<cpy_blck_f32_q8_0, QK8_0>",
      "cpy_f32_q",
      "cpy_blck_f32_q8_0, QK8_0",
      [ ("copy_helper", [ "cpy_blck_f32_q8_0" ]); ("QK", [ "QK8_0" ]) ],
      1,
      "num_blocks" );
    ( "L048",
      "cpy_f32_q<cpy_blck_f32_q4_0, QK4_0>",
      "cpy_f32_q",
      "cpy_blck_f32_q4_0, QK4_0",
      [ ("copy_helper", [ "cpy_blck_f32_q4_0" ]); ("QK", [ "QK4_0" ]) ],
      1,
      "num_blocks" );
    ( "L050",
      "cpy_f32_q<cpy_blck_f32_q4_1, QK4_1>",
      "cpy_f32_q",
      "cpy_blck_f32_q4_1, QK4_1",
      [ ("copy_helper", [ "cpy_blck_f32_q4_1" ]); ("QK", [ "QK4_1" ]) ],
      1,
      "num_blocks" );
    ( "L052",
      "cpy_f32_q<cpy_blck_f32_q5_0, QK5_0>",
      "cpy_f32_q",
      "cpy_blck_f32_q5_0, QK5_0",
      [ ("copy_helper", [ "cpy_blck_f32_q5_0" ]); ("QK", [ "QK5_0" ]) ],
      1,
      "num_blocks" );
    ( "L054",
      "cpy_f32_q<cpy_blck_f32_q5_1, QK5_1>",
      "cpy_f32_q",
      "cpy_blck_f32_q5_1, QK5_1",
      [ ("copy_helper", [ "cpy_blck_f32_q5_1" ]); ("QK", [ "QK5_1" ]) ],
      1,
      "num_blocks" );
    ( "L056",
      "cpy_f32_q<cpy_blck_f32_iq4_nl, QK4_NL>",
      "cpy_f32_q",
      "cpy_blck_f32_iq4_nl, QK4_NL",
      [ ("copy_helper", [ "cpy_blck_f32_iq4_nl" ]); ("QK", [ "QK4_NL" ]) ],
      1,
      "num_blocks" );
    ( "L047",
      "cpy_q_f32<cpy_blck_q8_0_f32, QK8_0>",
      "cpy_q_f32",
      "cpy_blck_q8_0_f32, QK8_0",
      [ ("copy_helper", [ "cpy_blck_q8_0_f32" ]); ("QK", [ "QK8_0" ]) ],
      1,
      "num_blocks" );
    ( "L049",
      "cpy_q_f32<cpy_blck_q_f32<dequantize_q4_0, QK4_0>, QK4_0>",
      "cpy_q_f32",
      "cpy_blck_q_f32<dequantize_q4_0, QK4_0>, QK4_0",
      [
        ("copy_helper", [ "cpy_blck_q_f32<dequantize_q4_0, QK4_0>" ]);
        ("QK", [ "QK4_0" ]);
      ],
      1,
      "num_blocks" );
    ( "L051",
      "cpy_q_f32<cpy_blck_q_f32<dequantize_q4_1, QK4_1>, QK4_1>",
      "cpy_q_f32",
      "cpy_blck_q_f32<dequantize_q4_1, QK4_1>, QK4_1",
      [
        ("copy_helper", [ "cpy_blck_q_f32<dequantize_q4_1, QK4_1>" ]);
        ("QK", [ "QK4_1" ]);
      ],
      1,
      "num_blocks" );
    ( "L053",
      "cpy_q_f32<cpy_blck_q_f32<dequantize_q5_0, QK5_0>, QK5_0>",
      "cpy_q_f32",
      "cpy_blck_q_f32<dequantize_q5_0, QK5_0>, QK5_0",
      [
        ("copy_helper", [ "cpy_blck_q_f32<dequantize_q5_0, QK5_0>" ]);
        ("QK", [ "QK5_0" ]);
      ],
      1,
      "num_blocks" );
    ( "L055",
      "cpy_q_f32<cpy_blck_q_f32<dequantize_q5_1, QK5_1>, QK5_1>",
      "cpy_q_f32",
      "cpy_blck_q_f32<dequantize_q5_1, QK5_1>, QK5_1",
      [
        ("copy_helper", [ "cpy_blck_q_f32<dequantize_q5_1, QK5_1>" ]);
        ("QK", [ "QK5_1" ]);
      ],
      1,
      "num_blocks" );
  ]

let check_conv_cpy_launch_contract
    ( row_id,
      manifest_kernel,
      parsed_kernel,
      template_arg,
      expected_domains,
      block_dim_x,
      positive_param ) =
  let contract = expect_ok (LC.of_row_id row_id) in
  Alcotest.(check string) (row_id ^ " row id") row_id contract.row_id;
  Alcotest.(check string)
    (row_id ^ " manifest kernel")
    manifest_kernel contract.manifest_kernel;
  Alcotest.(check string)
    (row_id ^ " parsed kernel")
    parsed_kernel contract.parsed_kernel;
  Alcotest.(check string)
    (row_id ^ " template arg") template_arg contract.template_arg;
  Alcotest.(check (list (pair string (list string))))
    (row_id ^ " finite template domains")
    expected_domains
    (LC.finite_type_domains contract);
  Alcotest.(check bool)
    (row_id ^ " is lookup row")
    true
    (lookup_contains_row row_id);
  Alcotest.(check bool)
    (row_id ^ " is not exact catalog row")
    false
    (catalog_contains_row row_id);
  let block_dim = LC.block_dim contract in
  check_dim3 (row_id ^ " blockDim") (Dim3.make ~x:block_dim_x ()) block_dim;
  let pre = LC.precondition contract in
  check_conjunct
    (row_id ^ " blockDim.x fact")
    (n_eq (Var Variable.bdim_x) (Num block_dim_x))
    pre;
  check_conjunct
    (row_id ^ " positive param")
    (n_gt (nvar positive_param) (Num 0))
    pre;
  check_conjunct
    (row_id ^ " symbolic positive gridDim.x fact")
    (n_gt (Var Variable.gdim_x) (Num 0))
    pre;
  expect_ok (LC.check_only_kernel contract (Some parsed_kernel));
  (match LC.check_block_dim contract None with
  | Ok (Some actual) ->
      check_dim3 (row_id ^ " default blockDim") block_dim actual
  | Ok None -> Alcotest.fail (row_id ^ " blockDim was not defaulted")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  let wrong_block_dim =
    if Int.equal block_dim_x 1 then Dim3.make ~x:2 () else Dim3.make ~x:1 ()
  in
  match LC.check_block_dim contract (Some wrong_block_dim) with
  | Error (LC.Conflicting_block_dim { expected; actual }) ->
      check_dim3 (row_id ^ " expected blockDim") block_dim expected;
      check_dim3 (row_id ^ " actual wrong blockDim") wrong_block_dim actual
  | Ok _ -> Alcotest.fail (row_id ^ " wrong blockDim unexpectedly worked")
  | Error error -> Alcotest.fail (LC.error_to_string error)

let test_s486b_conv_cpy_launch_contract_shapes () : unit =
  List.iter check_conv_cpy_launch_contract expected_conv_cpy_profile_rows

let check_im2col_symbolic_block_launch_contract row_id manifest_kernel
    parsed_kernel block_dim_source =
  let contract = expect_ok (LC.of_row_id row_id) in
  Alcotest.(check string) (row_id ^ " row id") row_id contract.row_id;
  Alcotest.(check string)
    (row_id ^ " manifest kernel")
    manifest_kernel contract.manifest_kernel;
  Alcotest.(check string)
    (row_id ^ " parsed kernel")
    parsed_kernel contract.parsed_kernel;
  Alcotest.(check string)
    (row_id ^ " template arg")
    ("T={half,float}; blockDim.x=" ^ block_dim_source ^ "; gridDim=block_nums")
    contract.template_arg;
  Alcotest.(check (list (pair string (list string))))
    (row_id ^ " finite type domains")
    [ ("T", [ "half"; "float" ]) ]
    (LC.finite_type_domains contract);
  Alcotest.(check bool)
    (row_id ^ " is lookup row")
    true
    (lookup_contains_row row_id);
  Alcotest.(check bool)
    (row_id ^ " is not exact catalog row")
    false
    (catalog_contains_row row_id);
  Alcotest.(check bool)
    (row_id ^ " has symbolic blockDim")
    true
    (Option.is_none (LC.block_dim_option contract));
  let pre = LC.precondition contract in
  check_conjunct
    (row_id ^ " im2col block cap")
    (n_eq (nvar "CUDA_IM2COL_BLOCK_SIZE") (Num 256))
    pre;
  check_conjunct
    (row_id ^ " positive local extent")
    (n_gt (nvar "local_extent") (Num 0))
    pre;
  check_conjunct
    (row_id ^ " positive symbolic blockDim.x")
    (n_gt (Var Variable.bdim_x) (Num 0))
    pre;
  check_conjunct
    (row_id ^ " blockDim.x bounded by local extent")
    (n_le (Var Variable.bdim_x) (nvar "local_extent"))
    pre;
  check_conjunct
    (row_id ^ " blockDim.x bounded by macro")
    (n_le (Var Variable.bdim_x) (nvar "CUDA_IM2COL_BLOCK_SIZE"))
    pre;
  check_conjunct
    (row_id ^ " blockDim.y fact")
    (n_eq (Var Variable.bdim_y) (Num 1))
    pre;
  check_conjunct
    (row_id ^ " blockDim.z fact")
    (n_eq (Var Variable.bdim_z) (Num 1))
    pre;
  check_conjunct
    (row_id ^ " positive gridDim.x")
    (n_gt (Var Variable.gdim_x) (Num 0))
    pre;
  check_conjunct
    (row_id ^ " positive gridDim.y")
    (n_gt (Var Variable.gdim_y) (Num 0))
    pre;
  check_conjunct
    (row_id ^ " positive gridDim.z")
    (n_gt (Var Variable.gdim_z) (Num 0))
    pre;
  expect_ok (LC.check_only_kernel contract (Some parsed_kernel));
  expect_ok (LC.check_all_dims contract true);
  (match LC.check_all_dims contract false with
  | Error (LC.All_dims_required actual_row_id) ->
      Alcotest.(check string)
        (row_id ^ " all-dims required row")
        row_id actual_row_id
  | Ok () -> Alcotest.fail (row_id ^ " unexpectedly allowed default dims")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  (match LC.check_block_dim contract None with
  | Ok None -> ()
  | Ok (Some _) -> Alcotest.fail (row_id ^ " unexpectedly defaulted blockDim")
  | Error error -> Alcotest.fail (LC.error_to_string error));
  match LC.check_block_dim contract (Some (Dim3.make ~x:256 ())) with
  | Error (LC.Concrete_block_dim_unsupported { row_id = actual_row_id; actual })
    ->
      Alcotest.(check string)
        (row_id ^ " concrete blockDim rejected row")
        row_id actual_row_id;
      check_dim3
        (row_id ^ " rejected concrete blockDim")
        (Dim3.make ~x:256 ()) actual
  | Ok _ -> Alcotest.fail (row_id ^ " unexpectedly accepted concrete blockDim")
  | Error error -> Alcotest.fail (LC.error_to_string error)

let test_s486c_im2col_symbolic_block_launch_contract_shapes () : unit =
  check_im2col_symbolic_block_launch_contract "L074" "im2col_kernel<T>"
    "im2col_kernel" "MIN(IC_KH_KW, CUDA_IM2COL_BLOCK_SIZE)";
  check_im2col_symbolic_block_launch_contract "L075" "im2col_3d_kernel<T>"
    "im2col_3d_kernel" "MIN(IC_KD_KH_KW, CUDA_IM2COL_BLOCK_SIZE)"

let test_s485_dequantize_launch_contract_shapes () : unit =
  List.iter check_dequantize_launch_contract expected_dequantize_profile_rows

let profile_context_row_id (context : LCG.profile_launch_context) =
  let row = context.LCG.context_row in
  row.LCG.finite_type_row_id

let test_profile_launch_contexts_gate_exact_rows () : unit =
  let expected_context_rows =
    [ "L012"; "L067"; "L068"; "L076"; "L135"; "L136"; "L137"; "L138" ]
    @ List.map
        (fun (row_id, _, _, _) -> row_id)
        expected_dequantize_need_check_rows
    @ List.map
        (fun (row_id, _, _, _, _, _, _) -> row_id)
        expected_conv_cpy_profile_rows
    @ List.map (fun (row_id, _, _) -> row_id) expected_dequantize_profile_rows
  in
  Alcotest.(check (list string))
    "profile-backed exact context row ids" expected_context_rows
    (List.map profile_context_row_id LCG.profile_launch_contexts);
  List.iter
    (fun context ->
      Alcotest.(check (list string))
        (context.LCG.context_id ^ " exact blockers")
        []
        (LCG.profile_launch_context_blockers context))
    LCG.profile_launch_contexts;
  let l076 =
    List.find
      (fun context -> String.equal (profile_context_row_id context) "L076")
      LCG.profile_launch_contexts
  in
  let bounded =
    {
      l076 with
      LCG.context_template_role =
        LCG.Profile_bounded
          { bound = "observed T=float"; evidence = "unit test" };
    }
  in
  Alcotest.(check bool)
    "bounded context reports blocker" true
    (LCG.profile_launch_context_blockers bounded
    |> List.exists (fun blocker ->
        string_contains blocker "template=profile_bounded"));
  let rejected =
    try
      let _ = LCG.finite_type_row_of_profile_launch_context bounded in
      false
    with Invalid_argument message ->
      string_contains message "not exact-launch-contract ready"
  in
  Alcotest.(check bool) "bounded context rejects exact row" true rejected

let test_solve_tri_family_contract_guards () : unit =
  let family = Launch_contract_generator.solve_tri_fast_family in
  (match family.Launch_contract_generator.solve_tri_family with
  | Launch_contract_generator.Solve_tri_fast -> ());
  Alcotest.(check string)
    "family source file" "llama.cpp/ggml/src/ggml-cuda/solve_tri.cu"
    family.Launch_contract_generator.solve_tri_source_file;
  Alcotest.(check string)
    "family source kernel" "solve_tri_f32_fast"
    family.Launch_contract_generator.solve_tri_source_kernel_family;
  Alcotest.(check int)
    "family N template" 64 family.Launch_contract_generator.solve_tri_n_template;
  Alcotest.(check int)
    "family blockDim.x" 32
    family.Launch_contract_generator.solve_tri_block_dim_x;
  Alcotest.(check string)
    "family blockDim source" "threads"
    family.Launch_contract_generator.solve_tri_block_dim_source;
  Alcotest.(check string)
    "family grid source" "grid"
    family.Launch_contract_generator.solve_tri_grid_dim_source;
  Alcotest.(check string)
    "family dynamic smem" "0"
    family.Launch_contract_generator.solve_tri_dynamic_shared_memory;
  Alcotest.(check string)
    "family subgroup helper" "warp_reduce_sum"
    family.Launch_contract_generator.solve_tri_subgroup_helper;
  Alcotest.(check int)
    "family subgroup size" 32
    family.Launch_contract_generator.solve_tri_subgroup_size;
  Alcotest.(check (list string))
    "family lookup rows" [ "L117"; "L118" ]
    (solve_tri_seed_row_ids
       family.Launch_contract_generator.solve_tri_lookup_rows);
  Alcotest.(check (list string))
    "symbolic K candidate rows"
    [
      "L117";
      "L118";
      "L119";
      "L120";
      "L121";
      "L122";
      "L123";
      "L124";
      "L125";
      "L126";
    ]
    (solve_tri_symbolic_row_ids
       family.Launch_contract_generator.solve_tri_symbolic_k_rows);
  Alcotest.(check (list string))
    "family unpromoted rows"
    [ "L119"; "L120"; "L121"; "L122"; "L123"; "L124"; "L125"; "L126" ]
    family.Launch_contract_generator.solve_tri_unpromoted_row_ids;
  Alcotest.(check (list string))
    "family excluded rows" [ "L116"; "L127"; "L128" ]
    family.Launch_contract_generator.solve_tri_excluded_row_ids;
  Alcotest.(check (list string))
    "generated selected rows follow family lookup rows" [ "L117"; "L118" ]
    (Launch_contract_generator.selected_rows
    |> List.map (fun row -> row.Launch_contract_generator.selected_row_id))

let test_unselected_solve_tri_neighbors_are_not_lookup_rows () : unit =
  List.iter
    (fun row_id ->
      match expect_error (LC.of_row_id row_id) with
      | LC.Unknown_row actual -> Alcotest.(check string) row_id row_id actual
      | error -> Alcotest.fail (LC.error_to_string error))
    [
      "L116";
      "L119";
      "L120";
      "L121";
      "L122";
      "L123";
      "L124";
      "L125";
      "L126";
      "L127";
      "L128";
    ]

let tests =
  [
    ("GLa L072 contract shape", `Quick, test_gla_l072_contract_shape);
    ("GLa L073 contract shape", `Quick, test_gla_l073_contract_shape);
    ("WKV L143 contract shape", `Quick, test_wkv_l143_contract_shape);
    ("WKV L144 contract shape", `Quick, test_wkv_l144_contract_shape);
    ("WKV7 L145 contract shape", `Quick, test_wkv7_l145_contract_shape);
    ("WKV7 L146 contract shape", `Quick, test_wkv7_l146_contract_shape);
    ("unknown row fails closed", `Quick, test_unknown_row_fails_closed);
    ( "catalog and contract view match",
      `Quick,
      test_catalog_and_contract_view_match );
    ( "catalog rows are generator-backed",
      `Quick,
      test_catalog_rows_are_generator_backed );
    ( "conflicting param fails closed",
      `Quick,
      test_conflicting_param_fails_closed );
    ( "apply contract adds global precondition",
      `Quick,
      test_apply_contract_adds_global_precondition );
    ("kernel mismatch fails closed", `Quick, test_kernel_mismatch_fails_closed);
    ("solve-tri L117 lookup shape", `Quick, test_solve_tri_l117_lookup_shape);
    ("solve-tri L118 lookup shape", `Quick, test_solve_tri_l118_lookup_shape);
    ( "solve-tri L117 route options fail closed",
      `Quick,
      test_solve_tri_l117_route_options_fail_closed );
    ( "solve-tri L118 route options fail closed",
      `Quick,
      test_solve_tri_l118_route_options_fail_closed );
    ( "solve-tri L117 subgroup route requires explicit size",
      `Quick,
      test_solve_tri_l117_subgroup_route_requires_explicit_size );
    ( "L012 finite type launch-contract shape",
      `Quick,
      test_l012_finite_type_launch_contract_shape );
    ( "L067 fill float launch-contract shape",
      `Quick,
      test_l067_fill_float_launch_contract_shape );
    ( "L068 fill half launch-contract shape",
      `Quick,
      test_l068_fill_half_launch_contract_shape );
    ( "S483 profile launch-contract shapes",
      `Quick,
      test_s483_profile_launch_contract_shapes );
    ( "S485 dequantize launch-contract shapes",
      `Quick,
      test_s485_dequantize_launch_contract_shapes );
    ( "S486-A dequantize need_check launch-contract shapes",
      `Quick,
      test_s486a_dequantize_need_check_launch_contract_shapes );
    ( "S486-B conv/cpy launch-contract shapes",
      `Quick,
      test_s486b_conv_cpy_launch_contract_shapes );
    ( "S486-C im2col symbolic block launch-contract shapes",
      `Quick,
      test_s486c_im2col_symbolic_block_launch_contract_shapes );
    ( "profile launch contexts gate exact rows",
      `Quick,
      test_profile_launch_contexts_gate_exact_rows );
    ( "solve-tri family contract guards",
      `Quick,
      test_solve_tri_family_contract_guards );
    ( "solve-tri neighbors are not lookup rows",
      `Quick,
      test_unselected_solve_tri_neighbors_are_not_lookup_rows );
  ]

let () = Alcotest.run "Launch_contract" [ ("launch_contract", tests) ]
