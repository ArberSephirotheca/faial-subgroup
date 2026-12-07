(* The Vulkan subgroup target: subgroup membership by gl_SubgroupID, the
   facts Vulkan guarantees, and partial participation. *)
open Protocols
module SM = Inference.Subgroup_matrix
module Uniformity = Drf.Subgroup_uniformity
module Uniformity_solver = Drf.Subgroup_uniformity_solver
module Memory = Drf.Memory_event.Subgroup_obligation

let var (name : string) : Variable.t = Variable.from_name name
let v (name : string) : Exp.nexp = Exp.Var (var name)

let vulkan ?size () : SM.Target_config.t =
  SM.Target_config.vulkan (Option.map SM.Target_config.subgroup_size_exn size)

let left = SM.Target_config.cuda_thread_idx_with_suffix "$T1"
let right = SM.Target_config.cuda_thread_idx_with_suffix "$T2"

let contains ~(substring : string) (text : string) : bool =
  Stage0.Common.contains ~substring text

let test_same_subgroup_is_equal_subgroup_id () : unit =
  match SM.Target_config.same_subgroup (vulkan ()) ~left ~right with
  | Ok same ->
      Alcotest.(check string)
        "same subgroup" "gl_SubgroupID$T1 == gl_SubgroupID$T2"
        (Exp.b_to_string same)
  | Error error -> Alcotest.fail (SM.Target_config.error_to_string error)

let test_facts_only_for_vulkan () : unit =
  let cuda =
    SM.Target_config.cuda_linear (SM.Target_config.subgroup_size_exn 32)
  in
  Alcotest.(check bool)
    "no CUDA facts" true
    (Option.is_none (SM.Target_config.subgroup_facts cuda ~left ~right));
  match SM.Target_config.subgroup_facts (vulkan ~size:32 ()) ~left ~right with
  | None -> Alcotest.fail "Vulkan facts expected"
  | Some facts ->
      let text = Exp.b_to_string facts in
      List.iter
        (fun substring ->
          Alcotest.(check bool) substring true (contains ~substring text))
        [
          "gl_SubgroupInvocationID$T1 < gl_SubgroupSize$T1";
          "gl_SubgroupSize$T2 == 32";
          "gl_NumSubgroups$T1 == gl_NumSubgroups$T2";
        ]

(* A name shared by both threads keeps its name in the relation. *)
let test_globals_keep_their_name () : unit =
  let globals = Variable.Set.singleton SM.Target_config.subgroup_id_var in
  match Memory.same_subgroup_condition_with ~globals (vulkan ()) with
  | Ok same ->
      Alcotest.(check string)
        "shared id" "gl_SubgroupID == gl_SubgroupID" (Exp.b_to_string same)
  | Error error -> Alcotest.fail (Memory.error_to_string error)

let collective (id : int) : SM.Stmt.t =
  SM.Stmt.Subgroup_collective
    (SM.Collective.make
       (SM.Site.make ~label:"subgroupAdd" id)
       (SM.Collective.Operation_payload
          {
            op = SM.Collective.Add;
            collective_op = SM.Collective.Reduce;
            argument = SM.Collective.Numeric (v "x");
            result = var ("r" ^ string_of_int id);
          }))

let outcomes ?semantic_prover ~(uniform_vars : Variable.Set.t)
    (controls : Exp.bexp list list) : Uniformity.outcome list =
  let body = List.mapi (fun id _ -> collective id) controls in
  let site_controls =
    List.mapi
      (fun id conditions ->
        (id, Uniformity.control_with_facts ~conditions ~uniform_vars
               ~numeric_aliases:Variable.Map.empty))
      controls
  in
  let kernel = SM.Kernel.make ~target_config:(vulkan ~size:32 ()) ~name:"k" body in
  match
    Uniformity.check_kernel ~site_controls ?semantic_prover ~uniform_vars kernel
  with
  | Ok result -> List.map Uniformity.site_result_outcome (Uniformity.sites result)
  | Error error -> Alcotest.fail (Uniformity.error_to_string error)

let outcome_string (outcome : Uniformity.outcome) : string =
  Uniformity.outcome_to_string outcome

let test_structural_vulkan_rules () : unit =
  let uniform_vars =
    Variable.Set.of_list
      [ SM.Target_config.subgroup_id_var; SM.Target_config.subgroup_size_var ]
  in
  let got =
    outcomes ~uniform_vars
      [
        [];
        [ Exp.n_lt (v "gl_SubgroupID") (Exp.Num 2) ];
        [ Exp.n_lt (v "gl_SubgroupInvocationID") (Exp.Num 16) ];
        [ Exp.n_eq (Exp.n_div (v "threadIdx.x") (Exp.Num 32)) (Exp.Num 0) ];
        [ Exp.n_lt (v "threadIdx.y") (Exp.Num 1) ];
      ]
    |> List.map outcome_string
  in
  Alcotest.(check (list string))
    "outcomes"
    [
      "drf";
      "drf";
      "partial_participation(reason=non_uniform_control)";
      "partial_participation(reason=non_uniform_control)";
      "partial_participation(reason=non_uniform_control)";
    ]
    got

let prove (control : Uniformity.control) : bool =
  Uniformity_solver.proves_control_uniform ~globals:Variable.Set.empty
    ~precondition:(Exp.Bool true) ~target_config:(vulkan ~size:32 ())
    ~block_dim:(Dim3.make ~x:64 ())
    control

let test_semantic_vulkan_rules () : unit =
  let got =
    outcomes ~semantic_prover:prove ~uniform_vars:Variable.Set.empty
      [
        (* Two invocations of one subgroup have one id. *)
        [ Exp.n_lt (Exp.n_mult (v "gl_SubgroupID") (Exp.Num 2)) (Exp.Num 4) ];
        (* A lane is below the subgroup size. *)
        [ Exp.n_lt (v "gl_SubgroupInvocationID") (v "gl_SubgroupSize") ];
        (* Lanes 0 and 1 of one subgroup disagree. *)
        [ Exp.n_lt (v "gl_SubgroupInvocationID") (Exp.Num 1) ];
        (* Vulkan does not say which thread indices share a subgroup. *)
        [ Exp.n_lt (v "threadIdx.x") (Exp.Num 32) ];
      ]
    |> List.map outcome_string
  in
  Alcotest.(check (list string))
    "outcomes"
    [
      "drf";
      "drf";
      "partial_participation(reason=non_uniform_control)";
      "partial_participation(reason=non_uniform_control)";
    ]
    got

let test_partial_participation_verdict () : unit =
  let kernel =
    SM.Kernel.make ~target_config:(vulkan ()) ~name:"k" [ collective 0 ]
  in
  let site_controls =
    [
      ( 0,
        Uniformity.control
          ~conditions:[ Exp.n_lt (v "gl_SubgroupInvocationID") (Exp.Num 3) ] );
    ]
  in
  match Uniformity.check_kernel ~site_controls kernel with
  | Error error -> Alcotest.fail (Uniformity.error_to_string error)
  | Ok result ->
      let verdict = Uniformity.function_verdict result in
      Alcotest.(check string)
        "verdict" "partial_participation"
        (Uniformity.verdict_to_string verdict);
      Alcotest.(check string)
        "drf_full with DRF memory" "partial_participation"
        (Uniformity.full_verdict_to_string
           (Uniformity.compose Uniformity.Memory_drf verdict));
      Alcotest.(check string)
        "drf_full with racy memory" "not_drf"
        (Uniformity.full_verdict_to_string
           (Uniformity.compose Uniformity.Memory_not_drf verdict))

let () =
  Alcotest.run "subgroup_vulkan"
    [
      ( "target",
        [
          Alcotest.test_case "same subgroup is equal gl_SubgroupID" `Quick
            test_same_subgroup_is_equal_subgroup_id;
          Alcotest.test_case "facts only for Vulkan" `Quick
            test_facts_only_for_vulkan;
          Alcotest.test_case "globals keep their name" `Quick
            test_globals_keep_their_name;
        ] );
      ( "uniformity",
        [
          Alcotest.test_case "structural Vulkan rules" `Quick
            test_structural_vulkan_rules;
          Alcotest.test_case "semantic Vulkan rules" `Quick
            test_semantic_vulkan_rules;
          Alcotest.test_case "partial participation verdict" `Quick
            test_partial_participation_verdict;
        ] );
    ]
