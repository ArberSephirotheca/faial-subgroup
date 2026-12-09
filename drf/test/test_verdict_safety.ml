(* Pins the soundness rule in AGENTS.md: an unknown, timeout, unsupported, or
   racy result is never a pass, and it stays visible in the report.

   The decision tables below match on every constructor and have no
   wildcard. A new constructor in [Subgroup_solver.classification],
   [Subgroup_solver.memory_verdict], [Subgroup_uniformity.memory_component],
   [Subgroup_uniformity.verdict], [Solve_drf.Outcome.t], or
   [Analysis.Verdict.t] therefore stops this file from compiling until
   someone decides whether it is a proof. When you add that match arm, add a
   sample of the new constructor to the matching [all_*] list too. *)

open Protocols
module Memory = Drf.Memory_event.Subgroup_obligation
module Solver = Drf.Subgroup_solver
module Uniformity = Drf.Subgroup_uniformity
module Solve_drf = Drf.Solve_drf
module Analysis = Drf.Analysis
module Verdict = Drf.Analysis.Verdict

let var (name : string) : Variable.t = Variable.from_name name

let contains ~(substring : string) (text : string) : bool =
  Stage0.Common.contains ~substring text

type decision = Proof | Not_proof

let decision_to_string : decision -> string = function
  | Proof -> "proof"
  | Not_proof -> "not a proof"

let decision : decision Alcotest.testable =
  Alcotest.testable
    (fun ppf value -> Format.pp_print_string ppf (decision_to_string value))
    ( = )

let memory_verdict : Solver.memory_verdict Alcotest.testable =
  Alcotest.testable
    (fun ppf value ->
      Format.pp_print_string ppf (Solver.memory_verdict_to_string value))
    ( = )

let full_verdict : Uniformity.full_verdict Alcotest.testable =
  Alcotest.testable
    (fun ppf value ->
      Format.pp_print_string ppf (Uniformity.full_verdict_to_string value))
    ( = )

let verdict : Verdict.t Alcotest.testable =
  Alcotest.testable
    (fun ppf value -> Format.pp_print_string ppf (Verdict.to_string value))
    ( = )

let check_lines_include ~(what : string) (lines : string list)
    (expected : string) : unit =
  if not (List.exists (String.equal expected) lines) then
    Alcotest.failf "%s: no line %S in summary:\n%s" what expected
      (String.concat "\n" lines)

(* ------------------------------------------------------------------ *)
(* Subgroup route                                                      *)
(* ------------------------------------------------------------------ *)

let counts_line ?(total = 1) ?(racy = 0) ?(unknown = 0) ?(timeout = 0)
    ?(unsupported = 0) ?(pre_solver_unsat = 0) () : string =
  Printf.sprintf
    "memory_checks: %d total, %d racy, %d unknown, %d timeout, %d unsupported, \
     %d pre_solver_unsat"
    total racy unknown timeout unsupported pre_solver_unsat

(* What each classification must produce. [mem_drf] and [counts] are the
   summary lines for a report whose only obligation has this
   classification; [evidence] is the text its obligation line must hold. *)
type classification_expectation = {
  classification_decision : decision;
  expected_memory_verdict : Solver.memory_verdict;
  mem_drf : string;
  counts : string;
  evidence : string;
}

let classification_expectation :
    Solver.classification -> classification_expectation = function
  | Solver.Solver_unsat_drf ->
      {
        classification_decision = Proof;
        expected_memory_verdict = Solver.Memory_drf;
        mem_drf = "mem_drf: drf";
        counts = counts_line ();
        evidence = "solver=unsat(drf)";
      }
  | Solver.Pre_solver_unsat reason ->
      {
        classification_decision = Proof;
        expected_memory_verdict = Solver.Memory_drf;
        mem_drf = "mem_drf: drf";
        counts = counts_line ~pre_solver_unsat:1 ();
        evidence = "pre_solver=unsat(reason=" ^ reason ^ ")";
      }
  | Solver.Solver_sat_racy ->
      {
        classification_decision = Not_proof;
        expected_memory_verdict = Solver.Memory_racy;
        mem_drf = "mem_drf: not_drf";
        counts = counts_line ~racy:1 ();
        evidence = "solver=sat(racy)";
      }
  | Solver.Solver_unknown reason ->
      {
        classification_decision = Not_proof;
        expected_memory_verdict = Solver.Memory_unknown;
        mem_drf = "mem_drf: unknown";
        counts = counts_line ~unknown:1 ();
        evidence = "solver=unknown(reason=" ^ reason ^ ")";
      }
  | Solver.Solver_timeout reason ->
      {
        classification_decision = Not_proof;
        expected_memory_verdict = Solver.Memory_timeout;
        mem_drf = "mem_drf: timeout";
        counts = counts_line ~timeout:1 ();
        evidence = "solver=timeout(reason=" ^ reason ^ ")";
      }
  | Solver.Unsupported reason ->
      {
        classification_decision = Not_proof;
        expected_memory_verdict = Solver.Memory_unsupported;
        mem_drf = "mem_drf: unsupported";
        counts = counts_line ~unsupported:1 ();
        evidence = "unsupported(reason=" ^ reason ^ ")";
      }

let classification_decision (classification : Solver.classification) : decision
    =
  (classification_expectation classification).classification_decision

(* One sample of every classification constructor. *)
let all_classifications : Solver.classification list =
  [
    Solver.Solver_unsat_drf;
    Solver.Pre_solver_unsat "unit test ownership";
    Solver.Solver_sat_racy;
    Solver.Solver_unknown "incomplete quantifiers";
    Solver.Solver_timeout "timeout";
    Solver.Unsupported "not_implemented: unit test";
  ]

let proof_classifications : Solver.classification list =
  List.filter (fun c -> classification_decision c = Proof) all_classifications

let non_proof_classifications : Solver.classification list =
  List.filter
    (fun c -> classification_decision c = Not_proof)
    all_classifications

let classification_name : Solver.classification -> string =
  Solver.classification_to_string

let conditional_access : Memory.conditional_access =
  {
    origin = Memory.Ordinary_write;
    source_site = None;
    source_order = None;
    access = Access.write (var "tile") [ Exp.Var (var "base") ] None;
    condition = Exp.Bool true;
    subgroup_phase = Memory.Subgroup_phase_key.root;
  }

let obligation ~(id : int) : Memory.obligation =
  {
    id;
    phase_id = 0;
    array_name = "tile";
    left = conditional_access;
    right = conditional_access;
    goal = Exp.Bool true;
  }

let kernel_name = "verdict_safety"

(* A per-site report whose obligations carry the given classifications. The
   classification is fixed, so Z3 is not called. *)
let report_outcome (classifications : Solver.classification list) :
    Solver.memory_outcome =
  Solver.Memory_report
    {
      kernel_name;
      config = Solver.default_config;
      z3_version = Z3.Version.to_string;
      obligations =
        List.mapi
          (fun id classification ->
            Solver.evidence_of_obligation ~classification:(Some classification)
              (obligation ~id))
          classifications;
    }

let loop_protocol_outcome (classifications : Solver.classification list) :
    Solver.memory_outcome =
  Solver.loop_protocol_outcome ~kernel_name ~classifications ~evidence:[] ()

let unsupported_outcome ~(reason : string) : Solver.memory_outcome =
  Solver.Memory_unsupported
    {
      kernel_name;
      config = Solver.default_config;
      z3_version = Z3.Version.to_string;
      reason;
    }

let repeated_site_reason =
  "kernel contains a memory-ordering barrier at repeating site; dynamic \
   invocation matching is not yet supported"

(* A uniformity result with no subgroup sites, so subgroup_uniformity is
   drf. Every subgroup-route check below uses it, so only the memory
   component can block drf_full. *)
let uniform_result : Uniformity.function_result =
  { Uniformity.name = kernel_name; sites = [] }

(* The composition in drf/bin/analysis.ml ([subgroup_full_verdict]), which
   gives the CLI exit status and the JSON drf_full field. The binary's
   modules are not a library, so the test repeats the same three calls. *)
let compose_full_verdict (memory : Solver.memory_outcome)
    (uniformity : Uniformity.function_result) : Uniformity.full_verdict =
  Uniformity.compose
    (Solver.uniformity_memory_component (Solver.memory_verdict memory))
    (Uniformity.function_verdict uniformity)

let check_uniformity_is_drf () : unit =
  Alcotest.(check bool)
    "precondition: subgroup_uniformity is drf" true
    (Uniformity.verdict_is_drf (Uniformity.function_verdict uniform_result))

let test_classification_decision_table () : unit =
  Alcotest.(check bool)
    "the samples hold a proof" true
    (proof_classifications <> []);
  Alcotest.(check bool)
    "the samples hold a non-proof" true
    (non_proof_classifications <> []);
  Alcotest.(check int)
    "one sample for each classification constructor"
    (List.length all_classifications)
    (all_classifications
    |> List.map classification_name
    |> List.sort_uniq String.compare
    |> List.length);
  List.iter
    (fun classification ->
      Alcotest.(check bool)
        ("classification_is_memory_drf agrees with the table for "
        ^ classification_name classification)
        (classification_decision classification = Proof)
        (Solver.classification_is_memory_drf classification))
    all_classifications

let test_memory_verdict_for_each_classification () : unit =
  List.iter
    (fun classification ->
      let expected =
        (classification_expectation classification).expected_memory_verdict
      in
      let name = classification_name classification in
      Alcotest.check memory_verdict
        ("per-site report with " ^ name)
        expected
        (Solver.memory_verdict (report_outcome [ classification ]));
      Alcotest.check memory_verdict
        ("loop protocol with " ^ name)
        expected
        (Solver.memory_verdict (loop_protocol_outcome [ classification ])))
    all_classifications

(* Every outcome shape that the subgroup route can build around one
   classification, including the two places where drf/bin/app.ml merges a
   loop-protocol result into the per-site result. *)
let outcome_shapes (classification : Solver.classification) :
    (string * Solver.memory_outcome) list =
  let pre_solver = Solver.Pre_solver_unsat "unit test ownership" in
  [
    ("per-site report", report_outcome [ classification ]);
    ( "per-site report after proofs",
      report_outcome [ Solver.Solver_unsat_drf; pre_solver; classification ] );
    ( "per-site report before proofs",
      report_outcome [ classification; Solver.Solver_unsat_drf; pre_solver ] );
    ("loop protocol", loop_protocol_outcome [ classification ]);
    ( "loop protocol among proofs",
      loop_protocol_outcome
        [ Solver.Solver_unsat_drf; classification; Solver.Solver_unsat_drf ] );
    ( "per-site proof supplemented by protocol",
      Solver.supplement_with_protocol
        ~protocol:(loop_protocol_outcome [ classification ])
        (report_outcome [ Solver.Solver_unsat_drf ]) );
    ( "per-site result supplemented by protocol proof",
      Solver.supplement_with_protocol
        ~protocol:(loop_protocol_outcome [ Solver.Solver_unsat_drf ])
        (report_outcome [ classification ]) );
    ( "repeated-site boundary resolved by protocol",
      Solver.resolve_repeated_site_with_loop_protocol
        ~protocol:(loop_protocol_outcome [ classification ])
        (unsupported_outcome ~reason:repeated_site_reason) );
  ]

let test_non_proof_classification_blocks_drf_full () : unit =
  check_uniformity_is_drf ();
  List.iter
    (fun classification ->
      List.iter
        (fun (shape, outcome) ->
          let what = shape ^ " with " ^ classification_name classification in
          Alcotest.(check bool)
            (what ^ ": mem_drf is not drf")
            false
            (Solver.memory_verdict outcome = Solver.Memory_drf);
          Alcotest.check full_verdict (what ^ ": drf_full") Uniformity.Not_drf
            (compose_full_verdict outcome uniform_result))
        (outcome_shapes classification))
    non_proof_classifications

let test_only_proof_classifications_pass () : unit =
  check_uniformity_is_drf ();
  let expected_full (classifications : Solver.classification list) =
    if List.for_all (fun c -> classification_decision c = Proof) classifications
    then Uniformity.Drf_full
    else Uniformity.Not_drf
  in
  let check_list classifications =
    let what =
      classifications |> List.map classification_name |> String.concat ", "
    in
    Alcotest.check full_verdict
      ("per-site report [" ^ what ^ "]")
      (expected_full classifications)
      (compose_full_verdict (report_outcome classifications) uniform_result);
    Alcotest.check full_verdict
      ("loop protocol [" ^ what ^ "]")
      (expected_full classifications)
      (compose_full_verdict
         (loop_protocol_outcome classifications)
         uniform_result)
  in
  List.iter (fun c -> check_list [ c ]) all_classifications;
  List.iter
    (fun left ->
      List.iter (fun right -> check_list [ left; right ]) all_classifications)
    all_classifications;
  check_list proof_classifications

let memory_verdict_decision : Solver.memory_verdict -> decision = function
  | Solver.Memory_drf -> Proof
  | Solver.Memory_racy -> Not_proof
  | Solver.Memory_unknown -> Not_proof
  | Solver.Memory_timeout -> Not_proof
  | Solver.Memory_unsupported -> Not_proof

let all_memory_verdicts : Solver.memory_verdict list =
  [
    Solver.Memory_drf;
    Solver.Memory_racy;
    Solver.Memory_unknown;
    Solver.Memory_timeout;
    Solver.Memory_unsupported;
  ]

let memory_component_decision : Uniformity.memory_component -> decision =
  function
  | Uniformity.Memory_drf -> Proof
  | Uniformity.Memory_not_drf -> Not_proof

let test_memory_verdict_decision_table () : unit =
  List.iter
    (fun memory ->
      let name = Solver.memory_verdict_to_string memory in
      let expected = memory_verdict_decision memory in
      let component = Solver.uniformity_memory_component memory in
      Alcotest.check decision
        ("memory component for mem_drf " ^ name)
        expected
        (memory_component_decision component);
      Alcotest.check full_verdict
        ("drf_full for mem_drf " ^ name ^ " and uniform subgroups")
        (if expected = Proof then Uniformity.Drf_full else Uniformity.Not_drf)
        (Uniformity.compose component Uniformity.Subgroup_uniformity_drf);
      if expected = Not_proof then
        Alcotest.(check bool)
          ("mem_drf text for " ^ name ^ " is not drf")
          false (String.equal "drf" name))
    all_memory_verdicts

let uniformity_verdict_decision : Uniformity.verdict -> decision = function
  | Uniformity.Subgroup_uniformity_drf -> Proof
  | Uniformity.Subgroup_uniformity_undefined_behavior
  | Uniformity.Subgroup_uniformity_partial_participation
  | Uniformity.Subgroup_uniformity_unsupported ->
      Not_proof

let all_uniformity_verdicts : Uniformity.verdict list =
  [
    Uniformity.Subgroup_uniformity_drf;
    Uniformity.Subgroup_uniformity_undefined_behavior;
    Uniformity.Subgroup_uniformity_partial_participation;
    Uniformity.Subgroup_uniformity_unsupported;
  ]

(* A site that the participation check has no answer for (a mask that is
   not full, a kernel with a goto) is not a pass, and it stays in the
   report. A finding at another site of the kernel comes first. *)
let test_unsupported_site_is_not_a_pass () : unit =
  let module SM = Inference.Subgroup_matrix in
  let site (id : int) (outcome : Uniformity.outcome) : Uniformity.site_result =
    {
      site = SM.Site.make ~label:"__shfl_sync" id;
      operation = Uniformity.Op_warp_collective;
      control_depth = 0;
      outcome;
      proof_method = None;
    }
  in
  let result (outcomes : Uniformity.outcome list) : Uniformity.function_result =
    { name = "k"; sites = List.mapi site outcomes }
  in
  let verdict (outcomes : Uniformity.outcome list) : string =
    Uniformity.function_verdict (result outcomes) |> Uniformity.verdict_to_string
  in
  let mask = Uniformity.Site_unsupported Uniformity.Unmodeled_mask in
  let goto = Uniformity.Site_unsupported Uniformity.Unmodeled_goto in
  Alcotest.(check string)
    "a mask that is not full" "unsupported"
    (verdict [ Uniformity.Site_drf; mask ]);
  Alcotest.(check string) "a goto" "unsupported" (verdict [ goto; goto ]);
  Alcotest.(check string)
    "a finding at another site comes first" "undefined_behavior"
    (verdict
       [ mask; Uniformity.Site_undefined_behavior Uniformity.Non_uniform_control ]);
  Alcotest.(check bool) "the site is not a pass" false (Uniformity.outcome_is_drf mask);
  Alcotest.check full_verdict "drf_full with a memory pass" Uniformity.Not_drf
    (Uniformity.compose Uniformity.Memory_drf
       (Uniformity.function_verdict (result [ Uniformity.Site_drf; mask ])));
  let lines =
    Uniformity.summary_lines ~memory:Uniformity.Memory_drf
      (result [ Uniformity.Site_drf; mask; goto ])
  in
  let shows (substring : string) : bool = List.exists (contains ~substring) lines in
  Alcotest.(check bool) "the verdict is in the report" true
    (shows "subgroup_uniformity: unsupported");
  Alcotest.(check bool) "the mask is in the report" true
    (shows "outcome=unsupported(reason=mask_not_full)");
  Alcotest.(check bool) "the goto is in the report" true
    (shows "outcome=unsupported(reason=goto_not_modeled)")

let all_memory_components : Uniformity.memory_component list =
  [ Uniformity.Memory_drf; Uniformity.Memory_not_drf ]

let test_compose_needs_both_components () : unit =
  List.iter
    (fun memory ->
      List.iter
        (fun subgroup ->
          let both =
            memory_component_decision memory = Proof
            && uniformity_verdict_decision subgroup = Proof
          in
          let expected =
            match (memory, subgroup) with
            | _ when both -> Uniformity.Drf_full
            | ( Uniformity.Memory_drf,
                Uniformity.Subgroup_uniformity_partial_participation ) ->
                Uniformity.Partial_participation
            | _ -> Uniformity.Not_drf
          in
          Alcotest.check full_verdict
            ("compose mem="
            ^ Uniformity.memory_component_to_string memory
            ^ " subgroup="
            ^ Uniformity.verdict_to_string subgroup)
            expected
            (Uniformity.compose memory subgroup))
        all_uniformity_verdicts)
    all_memory_components

let test_unsupported_boundary_blocks_drf_full () : unit =
  check_uniformity_is_drf ();
  List.iter
    (fun reason ->
      let outcome = unsupported_outcome ~reason in
      Alcotest.check memory_verdict
        ("unsupported boundary: " ^ reason)
        Solver.Memory_unsupported
        (Solver.memory_verdict outcome);
      Alcotest.check full_verdict
        ("drf_full for unsupported boundary: " ^ reason)
        Uniformity.Not_drf
        (compose_full_verdict outcome uniform_result))
    [
      "missing checked block dimensions for subgroup memory ordering";
      repeated_site_reason;
    ];
  let from_error =
    Error
      (Memory.Invalid_symbolic_checked_block_dim
         "missing subgroup ordering dimensions")
    |> Solver.solve_obligation_result ~kernel_name
  in
  Alcotest.check full_verdict "drf_full for an obligation error"
    Uniformity.Not_drf
    (compose_full_verdict from_error uniform_result)

let test_unknown_reason_cannot_become_a_proof () : unit =
  List.iter
    (fun reason ->
      let classification = Solver.classification_of_unknown_reason reason in
      Alcotest.check decision
        ("Z3 unknown with reason " ^ String.escaped reason)
        Not_proof
        (classification_decision classification);
      Alcotest.check full_verdict
        ("drf_full for Z3 unknown with reason " ^ String.escaped reason)
        Uniformity.Not_drf
        (compose_full_verdict
           (report_outcome [ classification ])
           uniform_result))
    [
      "timeout";
      "canceled";
      "incomplete quantifiers";
      "(resource limits reached)";
      "";
      "unsat";
      "drf";
      "sat";
    ]

(* Summary lines (rule 3): every non-pass classification stays visible. *)

let check_summary ~(what : string) ~(drf_full : string)
    (expectation : classification_expectation) (lines : string list) : unit =
  check_lines_include ~what lines expectation.mem_drf;
  check_lines_include ~what lines "subgroup_uniformity: drf";
  check_lines_include ~what lines ("drf_full: " ^ drf_full)

let test_summary_shows_each_classification () : unit =
  List.iter
    (fun classification ->
      let expectation = classification_expectation classification in
      let what = "summary for " ^ classification_name classification in
      let lines =
        Solver.summary_lines ~uniformity:uniform_result
          (report_outcome [ classification ])
      in
      let drf_full =
        match expectation.classification_decision with
        | Proof -> "drf"
        | Not_proof -> "not_drf"
      in
      check_summary ~what ~drf_full expectation lines;
      check_lines_include ~what lines expectation.counts;
      Alcotest.(check bool)
        (what ^ ": obligation line holds " ^ expectation.evidence)
        true
        (List.exists
           (fun line ->
             String.starts_with ~prefix:"obligation#0 " line
             && contains ~substring:(" " ^ expectation.evidence ^ " goal=") line)
           lines))
    all_classifications

let test_summary_shows_non_pass_among_proofs () : unit =
  List.iter
    (fun classification ->
      let expectation = classification_expectation classification in
      let what =
        "summary for " ^ classification_name classification ^ " among proofs"
      in
      let lines =
        Solver.summary_lines ~uniformity:uniform_result
          (report_outcome
             [
               Solver.Solver_unsat_drf; classification; Solver.Solver_unsat_drf;
             ])
      in
      check_summary ~what ~drf_full:"not_drf" expectation lines;
      Alcotest.(check bool)
        (what ^ ": the non-pass obligation line is shown")
        true
        (List.exists
           (fun line ->
             String.starts_with ~prefix:"obligation#1 " line
             && contains ~substring:(" " ^ expectation.evidence ^ " goal=") line)
           lines);
      Alcotest.(check bool)
        (what ^ ": the counts line shows three checks")
        true
        (List.exists
           (String.starts_with ~prefix:"memory_checks: 3 total,")
           lines))
    non_proof_classifications

let test_loop_protocol_summary_shows_non_pass () : unit =
  List.iter
    (fun classification ->
      let expectation = classification_expectation classification in
      let what =
        "loop-protocol summary for " ^ classification_name classification
      in
      let lines =
        Solver.summary_lines ~uniformity:uniform_result
          (loop_protocol_outcome [ classification ])
      in
      check_summary ~what ~drf_full:"not_drf" expectation lines;
      check_lines_include ~what lines expectation.counts)
    non_proof_classifications

let test_unsupported_boundary_summary () : unit =
  let reason =
    "missing checked block dimensions for subgroup memory ordering"
  in
  let lines =
    Solver.summary_lines ~uniformity:uniform_result
      (unsupported_outcome ~reason)
  in
  let what = "unsupported-boundary summary" in
  check_lines_include ~what lines "mem_drf: unsupported";
  check_lines_include ~what lines "drf_full: not_drf";
  check_lines_include ~what lines ("unsupported(reason=" ^ reason ^ ")");
  Alcotest.(check bool)
    (what ^ ": the counts line shows the unsupported boundary")
    true
    (List.exists
       (fun line ->
         String.starts_with ~prefix:"memory_checks: " line
         && contains ~substring:", 1 unsupported," line)
       lines)

(* ------------------------------------------------------------------ *)
(* Ordinary route                                                      *)
(* ------------------------------------------------------------------ *)

let outcome_decision : Solve_drf.Outcome.t -> decision = function
  | Solve_drf.Outcome.Drf -> Proof
  | Solve_drf.Outcome.Drf_with_core _ -> Proof
  | Solve_drf.Outcome.Racy _ -> Not_proof
  | Solve_drf.Outcome.Unknown -> Not_proof

(* The kernel verdict for a report that holds only this outcome. *)
let single_outcome_verdict : Solve_drf.Outcome.t -> Verdict.t = function
  | Solve_drf.Outcome.Drf -> Verdict.Drf
  | Solve_drf.Outcome.Drf_with_core _ -> Verdict.Drf
  | Solve_drf.Outcome.Racy _ -> Verdict.Racy
  | Solve_drf.Outcome.Unknown -> Verdict.Timeout

let verdict_decision : Verdict.t -> decision = function
  | Verdict.Drf -> Proof
  | Verdict.Racy -> Not_proof
  | Verdict.Timeout -> Not_proof
  | Verdict.Vacuous -> Not_proof
  | Verdict.Zero_accesses -> Not_proof

let all_verdicts : Verdict.t list =
  [
    Verdict.Drf;
    Verdict.Racy;
    Verdict.Timeout;
    Verdict.Vacuous;
    Verdict.Zero_accesses;
  ]

let write_access : Access.t =
  Access.write (var "tile") [ Exp.Var (var "base") ] None

let ordinary_kernel ~(code : Code.t) : Kernel.t =
  {
    name = kernel_name;
    global_variables = Params.empty;
    local_variables = Params.empty;
    arrays = Variable.Map.empty;
    pre = Exp.Bool true;
    code;
    visibility = Visibility.Global;
    grid_dim = None;
    block_dim = None;
  }

let kernel_with_access : Kernel.t =
  ordinary_kernel ~code:(Code.Access write_access)

let environ : Solve_drf.Environ.t =
  { labels = Stage0.Common.StringMap.empty; variables = [] }

let witness : Solve_drf.Witness.t =
  let task : Solve_drf.TaskState.t =
    { locals = environ; access = write_access }
  in
  {
    proof_id = 0;
    array_name = "tile";
    indices = [ "0" ];
    data_approx = Variable.Set.empty;
    control_approx = Variable.Set.empty;
    tasks = (task, task);
    globals = environ;
  }

(* One sample of every outcome constructor. *)
let all_outcomes : Solve_drf.Outcome.t list =
  [
    Solve_drf.Outcome.Drf;
    Solve_drf.Outcome.Drf_with_core [ 0 ];
    Solve_drf.Outcome.Racy witness;
    Solve_drf.Outcome.Unknown;
  ]

let outcome_name : Solve_drf.Outcome.t -> string = function
  | Solve_drf.Outcome.Drf -> "drf"
  | Solve_drf.Outcome.Drf_with_core _ -> "drf_with_core"
  | Solve_drf.Outcome.Racy _ -> "racy"
  | Solve_drf.Outcome.Unknown -> "unknown"

let solution ~(id : int) (outcome : Solve_drf.Outcome.t) : Solve_drf.Solution.t
    =
  {
    proof =
      {
        id;
        kernel_name;
        array_name = "tile";
        preds = [];
        decls = [];
        labels = [];
        formula = Formula.make (Exp.Bool true);
        accesses = [];
      };
    outcome;
    logic = None;
    is_bv = false;
  }

let analysis (outcomes : Solve_drf.Outcome.t list) : Analysis.t =
  {
    kernel = kernel_with_access;
    report = List.mapi (fun id outcome -> solution ~id outcome) outcomes;
    vacuous = None;
  }

let test_outcome_decision_table () : unit =
  Alcotest.(check bool)
    "precondition: the kernel has accesses" true
    (Kernel.has_accesses kernel_with_access);
  List.iter
    (fun outcome ->
      let name = outcome_name outcome in
      let expected = outcome_decision outcome = Proof in
      Alcotest.(check bool)
        ("Outcome.is_safe " ^ name)
        expected
        (Solve_drf.Outcome.is_safe outcome);
      Alcotest.(check bool)
        ("Solution.is_safe " ^ name)
        expected
        (Solve_drf.Solution.is_safe (solution ~id:0 outcome));
      Alcotest.check verdict
        ("verdict for a report with only " ^ name)
        (single_outcome_verdict outcome)
        (Analysis.verdict (analysis [ outcome ]));
      Alcotest.(check bool)
        ("Analysis.is_safe for a report with only " ^ name)
        expected
        (Analysis.is_safe (analysis [ outcome ])))
    all_outcomes

let test_unknown_outcome_is_timeout () : unit =
  let unknown = analysis [ Solve_drf.Outcome.Unknown ] in
  Alcotest.check verdict "verdict" Verdict.Timeout (Analysis.verdict unknown);
  Alcotest.(check string)
    "verdict text" "timeout"
    (Verdict.to_string (Analysis.verdict unknown));
  Alcotest.(check bool) "is_safe" false (Analysis.is_safe unknown)

let test_unknown_outcome_not_masked_by_proofs () : unit =
  let proofs =
    [ Solve_drf.Outcome.Drf; Solve_drf.Outcome.Drf_with_core [ 1 ] ]
  in
  List.iter
    (fun (what, outcomes) ->
      let result = analysis outcomes in
      Alcotest.check verdict (what ^ ": verdict") Verdict.Timeout
        (Analysis.verdict result);
      Alcotest.(check bool) (what ^ ": is_safe") false (Analysis.is_safe result))
    [
      ("unknown first", Solve_drf.Outcome.Unknown :: proofs);
      ("unknown last", proofs @ [ Solve_drf.Outcome.Unknown ]);
      ( "unknown between proofs",
        [
          Solve_drf.Outcome.Drf;
          Solve_drf.Outcome.Unknown;
          Solve_drf.Outcome.Drf_with_core [ 1 ];
        ] );
    ]

let test_only_proof_outcomes_pass () : unit =
  List.iter
    (fun left ->
      List.iter
        (fun right ->
          let what = outcome_name left ^ ", " ^ outcome_name right in
          let result = analysis [ left; right ] in
          let both =
            outcome_decision left = Proof && outcome_decision right = Proof
          in
          Alcotest.check decision
            ("verdict decision for [" ^ what ^ "]")
            (if both then Proof else Not_proof)
            (verdict_decision (Analysis.verdict result));
          Alcotest.(check bool)
            ("is_safe for [" ^ what ^ "]")
            both (Analysis.is_safe result))
        all_outcomes)
    all_outcomes

let test_verdict_decision_table () : unit =
  List.iter
    (fun value ->
      let text = Verdict.to_string value in
      Alcotest.(check bool)
        ("verdict text " ^ text ^ " is drf only for the Drf verdict")
        (verdict_decision value = Proof)
        (String.equal "drf" text))
    all_verdicts;
  Alcotest.(check int)
    "verdict texts are distinct" (List.length all_verdicts)
    (all_verdicts |> List.map Verdict.to_string
    |> List.sort_uniq String.compare
    |> List.length)

let test_vacuous_and_access_free_verdicts () : unit =
  let vacuous = { (analysis []) with vacuous = Some (Exp.Bool false) } in
  Alcotest.check verdict "vacuous precondition" Verdict.Vacuous
    (Analysis.verdict vacuous);
  let access_free =
    { (analysis []) with kernel = ordinary_kernel ~code:Code.Skip }
  in
  Alcotest.check verdict "access-free kernel" Verdict.Zero_accesses
    (Analysis.verdict access_free);
  Alcotest.(check (list bool))
    "neither is safe" [ false; false ]
    [ Analysis.is_safe vacuous; Analysis.is_safe access_free ]

let tests : unit Alcotest.test_case list =
  [
    ( "subgroup classification decision table",
      `Quick,
      test_classification_decision_table );
    ( "subgroup memory verdict for each classification",
      `Quick,
      test_memory_verdict_for_each_classification );
    ( "subgroup non-proof classification blocks drf_full",
      `Quick,
      test_non_proof_classification_blocks_drf_full );
    ( "subgroup only proof classifications pass",
      `Quick,
      test_only_proof_classifications_pass );
    ( "subgroup memory verdict decision table",
      `Quick,
      test_memory_verdict_decision_table );
    ( "subgroup compose needs both components",
      `Quick,
      test_compose_needs_both_components );
    ( "subgroup site without an answer is not a pass",
      `Quick,
      test_unsupported_site_is_not_a_pass );
    ( "subgroup unsupported boundary blocks drf_full",
      `Quick,
      test_unsupported_boundary_blocks_drf_full );
    ( "subgroup Z3 unknown reason cannot become a proof",
      `Quick,
      test_unknown_reason_cannot_become_a_proof );
    ( "subgroup summary shows each classification",
      `Quick,
      test_summary_shows_each_classification );
    ( "subgroup summary shows a non-pass among proofs",
      `Quick,
      test_summary_shows_non_pass_among_proofs );
    ( "subgroup loop-protocol summary shows a non-pass",
      `Quick,
      test_loop_protocol_summary_shows_non_pass );
    ( "subgroup unsupported-boundary summary",
      `Quick,
      test_unsupported_boundary_summary );
    ("ordinary outcome decision table", `Quick, test_outcome_decision_table);
    ( "ordinary unknown outcome is timeout",
      `Quick,
      test_unknown_outcome_is_timeout );
    ( "ordinary unknown outcome is not masked by proofs",
      `Quick,
      test_unknown_outcome_not_masked_by_proofs );
    ("ordinary only proof outcomes pass", `Quick, test_only_proof_outcomes_pass);
    ("ordinary verdict decision table", `Quick, test_verdict_decision_table);
    ( "ordinary vacuous and access-free verdicts",
      `Quick,
      test_vacuous_and_access_free_verdicts );
  ]

let () = Alcotest.run "Verdict_safety" [ ("verdict_safety", tests) ]
