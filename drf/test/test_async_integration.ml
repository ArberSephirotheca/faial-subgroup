open Protocols
module Pair = Drf.Memory_event.Access_pair
module Memory = Drf.Memory_event.Subgroup_obligation
module Solver = Drf.Subgroup_solver
module SM = Inference.Subgroup_matrix
module Source = Inference.Subgroup_source
module Async = Drf.Async_protocol

let var = Variable.from_name
let n s = Exp.Var (var s)

let solve goal =
  Solver.solve_query (fun ctx ->
      Gen_z3.IntGen.b_to_expr ctx (Formula.make goal))

let expect label expected actual =
  Alcotest.(check string)
    label
    (Solver.classification_to_string expected)
    (Solver.classification_to_string actual)

let byte_instance ~id ~actor ~generation ~offset ~width ~outstanding ~write :
    Pair.instance =
  let f : Async_effect.footprint =
    { resource = "tile"; offset = Exp.Num offset; bytes = width }
  in
  let byte = var ("byte_" ^ id) in
  let access, condition =
    Pair.byte_access
      ~mode:(if write then Access.Mode.Write None else Read)
      f ~byte
  in
  {
    access;
    condition;
    actor = [ Exp.Num actor ];
    generation = [ Exp.Num generation ];
    site = id;
    lifetime = (if outstanding then Outstanding id else Instant);
  }

let shared_pair () =
  let left =
    byte_instance ~id:"issue" ~actor:0 ~generation:0 ~offset:0 ~width:8
      ~outstanding:true ~write:true
  in
  let right =
    byte_instance ~id:"read" ~actor:0 ~generation:0 ~offset:4 ~width:4
      ~outstanding:false ~write:false
  in
  expect "same actor partial-byte overlap" Solver.Solver_sat_racy
    (solve (Pair.conflict left right)).classification;
  let disjoint =
    byte_instance ~id:"read" ~actor:0 ~generation:0 ~offset:8 ~width:4
      ~outstanding:false ~write:false
  in
  expect "adjacent footprints are disjoint" Solver.Solver_unsat_drf
    (solve (Pair.conflict left disjoint)).classification;
  expect "ordinary same-actor order shortcut" Solver.Solver_unsat_drf
    (solve (Pair.conflict { left with lifetime = Instant } right))
      .classification;
  expect "byte witnesses do not create a second occurrence"
    Solver.Solver_unsat_drf
    (solve
       (Pair.conflict left
          { left with access = right.access; condition = right.condition }))
      .classification;
  expect "different generations retain same-actor hazards"
    Solver.Solver_sat_racy
    (solve (Pair.conflict left { left with generation = [ Exp.Num 1 ] }))
      .classification

let legacy_subgroup () =
  let config =
    SM.Target_config.cuda_x_contiguous (SM.Target_config.subgroup_size_exn 32)
  in
  let source_effect access : Source.ordinary_memory_effect =
    {
      kind = Source.Ordinary_write;
      site = { id = 0; source_order = 0; label = "ordinary"; location = None };
      access;
      source_conditions = [];
      runtime_condition = None;
      phase = { workgroup = 0; subgroup = [] };
      target_config = config;
    }
  in
  let kernel =
    SM.Kernel.make ~target_config:config ~name:"existing_source_route" []
  in
  let check index expected =
    let access = Access.write (var "tile") [ index ] None in
    let obligations =
      Memory.obligations ~config ~block_dim:(Dim3.make ~x:2 ())
        ~ordinary_memory_effects:[ source_effect access ]
        kernel
    in
    match obligations with
    | Error err -> Alcotest.fail (Memory.error_to_string err)
    | Ok [ obligation ] ->
        expect "existing subgroup pair and solver route" expected
          (Solver.solve_goal obligation.goal);
        let evidence = solve obligation.goal in
        expect "common query classification agrees" expected
          evidence.classification;
        Alcotest.(check bool)
          "common solver retained SMT" true
          (String.length evidence.smt > 0)
    | Ok _ -> Alcotest.fail "Expected one actual existing subgroup obligation"
  in
  check (Exp.Num 0) Solver.Solver_sat_racy;
  check (Exp.Var Variable.tid_x) Solver.Solver_unsat_drf

let quantified_solver () =
  let result =
    Solver.solve_query (fun ctx ->
        let x = Z3.Arithmetic.Integer.mk_const_s ctx "generation" in
        Z3.Quantifier.expr_of_quantifier
          (Z3.Quantifier.mk_exists_const ctx [ x ]
             (Z3.Arithmetic.mk_lt ctx x x)
             None [] [] None None))
  in
  expect "quantified route" Solver.Solver_unsat_drf result.classification;
  let product =
    Exp.Binary
      ( N_binary.Mult Signedness.Signed,
        Exp.Num 1_000_000_000_000,
        Exp.Num 1_000_000_000_000 )
  in
  expect "no host-integer constant-folding in supplied mathematics"
    Solver.Solver_sat_racy
    (solve (Exp.NRel (N_rel.Gt Signedness.Signed, product, Exp.Num 0)))
      .classification

let typed_validation () =
  let r : Async_effect.request =
    {
      parameters = [];
      assumptions = [];
      nonlinear = false;
    grid = None;
      actors = 1;
      resources = [ { name = "tile"; shared = true; extent = Exp.Num 4 } ];
      events =
        [
          {
            id = "read";
            iterations = Exp.Num 1;
            guard = Exp.Bool true;
            time = Exp.Num 0;
            operation =
              Read { resource = "tile"; offset = Exp.Num 0; bytes = 4 };
          };
        ];
      exit_time = Exp.Num 1;
      timeout_ms = 1000;
    }
  in
  let verdict j = Yojson.Basic.Util.(j |> member "verdict" |> to_string) in
  let check label expected r =
    Alcotest.(check string) label expected (verdict (Async.verify_request r))
  in
  check "typed entry uses shared checks" "verified" r;
  check "typed actor-domain bypass rejected" "unknown" { r with actors = 0 };
  check "typed past-exit effect rejected" "unknown"
    { r with exit_time = Exp.Num 0 };
  check "typed duplicate parameters rejected" "unknown"
    { r with parameters = [ ("N", 0, 1); ("N", 0, 1) ] };
  let bad =
    {
      (List.hd r.events) with
      operation = Read { resource = "tile"; offset = Exp.Num 0; bytes = 1 };
    }
  in
  check "typed unsupported width rejected" "unknown" { r with events = [ bad ] };
  let long_name = "p" ^ String.make 63 'x' in
  let long_expression =
    List.init 60 (fun _ -> n long_name)
    |> List.fold_left
         (fun a b -> Exp.Binary (N_binary.Plus Signedness.Signed, a, b))
         (Exp.Num 0)
  in
  check "typed expressions respect serialized replay limit" "unknown"
    {
      r with
      parameters = [ (long_name, 1, 1) ];
      resources = [ { name = "tile"; shared = true; extent = long_expression } ];
    };
  let boundary_name = "p" ^ String.make 25 'x' in
  let boundary_expression =
    List.init 70 (fun _ -> n boundary_name)
    |> List.fold_left
         (fun a b -> Exp.Binary (N_binary.Plus Signedness.Signed, a, b))
         (Exp.Num 0)
  in
  Alcotest.(check bool)
    "display printer fits old limit" true
    (String.length (Exp.n_to_string boundary_expression) <= 2048);
  check "wire parentheses count toward replay string limit" "unknown"
    {
      r with
      parameters = [ (boundary_name, 1, 1) ];
      resources =
        [ { name = "tile"; shared = true; extent = boundary_expression } ];
    };
  Alcotest.(check string)
    "serialized native model replays"
    (verdict (Async.verify_request r))
    (verdict (Async.verify_json (Async.request_to_json r)))

let serialized_arithmetic () =
  let open Exp in
  let mul a b = Binary (N_binary.Mult Signedness.Signed, a, b) in
  let sub a b = Binary (N_binary.Minus Signedness.Signed, a, b) in
  let div a b = Binary (N_binary.Div Signedness.Signed, a, b) in
  let guard =
    BRel
      ( B_rel.BOr,
        NRel (N_rel.Eq, n "g", Num 0),
        BRel
          ( B_rel.BAnd,
            NRel (N_rel.Lt Signedness.Signed, n "g", n "N"),
            BNot (NRel (N_rel.Eq, n "t", Num 1)) ) )
  in
  let request offset : Async_effect.request =
    {
      parameters = [ ("N", 1, 10) ];
      assumptions = [];
      nonlinear = false;
    grid = None;
      actors = 1;
      resources =
        [ { name = "tile"; shared = true; extent = mul (Num 8) (n "N") } ];
      events =
        [
          {
            id = "read";
            iterations = n "N";
            guard;
            time = n "g";
            operation = Read { resource = "tile"; offset; bytes = 4 };
          };
        ];
      exit_time = Binary (N_binary.Plus Signedness.Signed, n "N", Num 1);
      timeout_ms = 1000;
    }
  in
  let expressions =
    [
      ("nested constant multiplication", mul (Num 4) (mul (Num 2) (n "g")));
      ("right nested subtraction", sub (n "N") (sub (n "g") (Num 1)));
      ( "division and remainder",
        div
          (sub (n "N") (Binary (N_binary.Mod Signedness.Signed, n "g", Num 3)))
          (Num 2) );
      ( "conditional and boolean grouping",
        NIf
          ( guard,
            mul (Num 4) (div (n "g") (Num 2)),
            NIf (BNot guard, Num 0, mul (Num 8) (n "g")) ) );
    ]
  in
  let properties j =
    let open Yojson.Basic.Util in
    j |> member "properties" |> to_list
    |> List.map (fun p ->
        (p |> member "name" |> to_string, p |> member "verdict" |> to_string))
  in
  let check_replay label before =
    Alcotest.(check (list (pair string string)))
      (label ^ " preserves all property verdicts")
      (properties (Async.verify_request before))
      (properties (Async.verify_json (Async.request_to_json before)))
  in
  List.iter
    (fun (label, expression) ->
      let before = request expression in
      Async.validate_request before;
      let after = Async.parse (Async.request_to_json before) in
      let event = List.hd after.events in
      let offset =
        match event.operation with Read f -> f.offset | _ -> assert false
      in
      Alcotest.(check bool)
        (label ^ " preserves expression tree")
        true
        (Exp.n_equal expression offset);
      Alcotest.(check bool)
        (label ^ " preserves guard tree")
        true
        (Exp.b_compare guard event.guard = 0);
      Async.validate_request after;
      check_replay label before)
    expressions;
  List.iter
    (fun (label, coefficient) ->
      let offset =
        Binary
          ( N_binary.Plus Signedness.Signed,
            mul (Num 4) (sub (n "N") (Num 1)),
            mul coefficient (n "g") )
      in
      let before = request offset in
      Async.validate_request before;
      Async.validate_request (Async.parse (Async.request_to_json before));
      check_replay label before)
    [
      ("negative literal coefficient", Num (-4));
      ("negated negative literal coefficient", Unary (N_unary.Negate, Num (-4)));
    ];
  let safe = request (snd (List.hd expressions)) in
  let verdict j = Yojson.Basic.Util.(j |> member "verdict" |> to_string) in
  Alcotest.(check string)
    "typed nested product proves" "verified"
    (verdict (Async.verify_request safe));
  Alcotest.(check string)
    "nested product report replays" "verified"
    (verdict (Async.verify_json (Async.request_to_json safe)));
  let rejected = request (Exp.NCall ("unsupported", [ n "g" ])) in
  Alcotest.(check string)
    "rejected typed input keeps Unknown report" "unknown"
    (verdict (Async.verify_request rejected));
  Alcotest.(check string)
    "rejected input can still be serialized safely" "unknown"
    (verdict (Async.verify_json (Async.request_to_json rejected)))

let () =
  Alcotest.run "shared async integration"
    [
      ( "core",
        [
          Alcotest.test_case "shared pair and byte overlap" `Quick shared_pair;
          Alcotest.test_case "existing subgroup route" `Quick legacy_subgroup;
          Alcotest.test_case "shared quantified solver" `Quick quantified_solver;
          Alcotest.test_case "typed entry admission and replay" `Quick
            typed_validation;
          Alcotest.test_case "structural arithmetic replay" `Quick
            serialized_arithmetic;
        ] );
    ]
