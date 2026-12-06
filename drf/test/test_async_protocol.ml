module A = Drf.Async_protocol
module U = Yojson.Basic.Util

let replace key value = function
  | `Assoc xs -> `Assoc ((key, value) :: List.remove_assoc key xs)
  | _ -> assert false

let fixture max_iterations =
  Yojson.Basic.from_string
    {|{
    "schema_version":1,"contract":"faial.async-copy.v1",
    "parameters":{"N":{"min":0,"max":3}},"actors":2,
    "resources":[{"name":"input","space":"global","bytes":"8*N"},
                 {"name":"tile","space":"shared","bytes":"16"}],
    "events":[
      {"id":"copy","kind":"issue","iterations":"N","guard":"true",
       "time":"g == 0 ? 0 : 6*g-5",
       "source":{"resource":"input","offset":"4*(2*g+t)","bytes":4},
       "destination":{"resource":"tile","offset":"4*(2*(g%2)+t)","bytes":4}},
      {"id":"wait","kind":"await","iterations":"N","guard":"true","time":"6*g+2","issue":"copy","through":"g"},
      {"id":"ready","kind":"barrier","iterations":"N","guard":"true","time":"6*g+3"},
      {"id":"consume","kind":"read","iterations":"N","guard":"true","time":"6*g+4",
       "access":{"resource":"tile","offset":"4*(2*(g%2)+1-t)","bytes":4}},
      {"id":"reuse","kind":"barrier","iterations":"N","guard":"true","time":"6*g+5"}],
    "exit":"6*N+10","timeout_ms":3000
  }|}
  |> replace "parameters"
       (`Assoc
          [ ("N", `Assoc [ ("min", `Int 0); ("max", `Int max_iterations) ]) ])

let event id f j =
  let events = U.member "events" j |> U.to_list in
  replace "events"
    (`List
       (List.map
          (fun x -> if U.member "id" x = `String id then f x else x)
          events))
    j

let remove id j =
  replace "events"
    (`List
       (U.member "events" j |> U.to_list
       |> List.filter (fun x -> U.member "id" x <> `String id)))
    j

let verdict j = U.member "verdict" j |> U.to_string

let property name j =
  U.member "properties" j |> U.to_list
  |> List.find (fun p -> U.member "name" p = `String name)
  |> verdict

let check label expected actual = Alcotest.(check string) label expected actual
let run j = A.verify_json j
let category j = U.member "diagnostic_category" j |> U.to_string

let safe () =
  List.iter
    (fun n ->
      check
        ("safe up to " ^ string_of_int n)
        "verified"
        (run (fixture n) |> verdict))
    [ 0; 1; 3; 1_000_000_000 ]

let no_wait () =
  let r =
    fixture 3
    |> event "wait" (replace "guard" (`String "N < 2 || g != 0"))
    |> run
  in
  check "unpublished read" "violation" (property "memory_ordering" r);
  check "later prefix closes first copy" "verified" (property "finalization" r)

let reuse () =
  check "no reuse before generation two" "verified"
    (fixture 2 |> remove "reuse" |> run |> verdict);
  check "cross-lane early reuse" "violation"
    (fixture 3 |> remove "reuse" |> run |> property "memory_ordering")

let generation () =
  let r =
    fixture 3
    |> event "wait" (replace "through" (`String "g >= 2 ? g-2 : g"))
    |> run
  in
  check "same parity is not generation" "violation"
    (property "memory_ordering" r);
  check "last generation uncompleted" "violation" (property "finalization" r)

let participation () =
  let r =
    fixture 1 |> event "ready" (replace "guard" (`String "t == 0")) |> run
  in
  check "missing peer" "violation" (property "participation" r);
  check "no invalid barrier order" "unknown" (property "memory_ordering" r)

let tail ~wait j =
  let resources = U.member "resources" j |> U.to_list in
  let resources =
    resources
    @ [
        `Assoc
          [
            ("name", `String "tail_input");
            ("space", `String "global");
            ("bytes", `String "4");
          ];
        `Assoc
          [
            ("name", `String "tail");
            ("space", `String "shared");
            ("bytes", `String "4");
          ];
      ]
  in
  let copy =
    Yojson.Basic.from_string
      {|{"id":"tailcopy","kind":"issue","iterations":"1","guard":"t == 0","time":"6*N+8","source":{"resource":"tail_input","offset":"0","bytes":4},"destination":{"resource":"tail","offset":"0","bytes":4}}|}
  in
  let finish =
    Yojson.Basic.from_string
      {|{"id":"tailwait","kind":"await","iterations":"1","guard":"t == 0","time":"6*N+9","issue":"tailcopy","through":"0"}|}
  in
  let events =
    (U.member "events" j |> U.to_list)
    @ [ copy ]
    @ if wait then [ finish ] else []
  in
  j |> replace "resources" (`List resources) |> replace "events" (`List events)

let finalization () =
  let bad = fixture 3 |> tail ~wait:false |> run in
  check "disjoint tail is memory safe" "verified"
    (property "memory_ordering" bad);
  check "disjoint tail is not finalized" "violation"
    (property "finalization" bad);
  check "genuine final wait repairs" "verified"
    (fixture 3 |> tail ~wait:true |> run |> verdict)

let same_issuer () =
  let j =
    fixture 1
    |> replace "actors" (`Int 1)
    |> event "consume" (fun e ->
        let f = U.member "access" e |> replace "offset" (`String "8*(g%2)") in
        replace "access" f e)
    |> remove "wait"
  in
  check "issuing actor still conflicts" "violation"
    (run j |> property "memory_ordering")

let bounds () =
  let j =
    fixture 1
    |> event "consume" (fun e ->
        replace "access"
          (U.member "access" e |> replace "offset" (`String "16"))
          e)
  in
  check "ordinary bounds checked" "violation" (run j |> property "access_bounds")

let admission () =
  let bads =
    [
      fixture 1 |> replace "contract" (`String "unreviewed");
      fixture 1 |> replace "unexpected" (`Bool true);
      fixture 1 |> event "wait" (replace "issue" (`String "missing"));
      fixture 1 |> event "wait" (replace "time" (`String "6*N+11"));
      fixture 1 |> event "consume" (replace "time" (`String "6*g+3"));
      fixture 1 |> event "wait" (replace "through" (`String "mystery(g)"));
      fixture 1
      |> replace "parameters"
           (`Assoc [ ("N", `Assoc [ ("min", `Int 2); ("max", `Int 1) ]) ]);
    ]
  in
  List.iter
    (fun j -> check "unsupported is unknown" "unknown" (run j |> verdict))
    bads

let compact () =
  let a = run (fixture 3) and b = run (fixture 1_000_000_000) in
  let metrics x k = U.member "metrics" x |> U.member k |> U.to_int in
  Alcotest.(check int)
    "family query count independent of iteration bound" (metrics a "queries")
    (metrics b "queries");
  Alcotest.(check bool)
    "formula size does not expand generations" true
    (metrics b "formula_bytes" < 2 * metrics a "formula_bytes")

let diagnostics () =
  check "successful model has no diagnostic" "none"
    (fixture 1 |> run |> category);
  let failed = fixture 1 |> remove "wait" |> run in
  check "missing wait is a modeled violation" "modeled_violation"
    (category failed);
  let memory =
    U.member "properties" failed
    |> U.to_list
    |> List.find (fun p -> U.member "name" p = `String "memory_ordering")
  in
  check "property diagnostic retains the failing boundary" "modeled_violation"
    (category memory);
  Alcotest.(check bool)
    "violation keeps witness" true
    (U.member "witness" memory <> `Null);
  check "unsupported supplied model is not a request for new semantics"
    "invalid_model"
    (fixture 1 |> replace "unexpected" (`Bool true) |> run |> category);
  let r = A.parse (fixture 1) in
  let ctx = Drf.Subgroup_solver.create_context (A.solver_config r) in
  let engine : A.engine =
    {
      r;
      granted = Drf.Async_guarantee.defaults;
      ctx;
      multiples = [];
      queries = A.max_queries;
      formula_bytes = 0;
      evidence = [];
      fresh = 0;
    }
  in
  let result =
    A.check_all engine "memory_ordering"
      [ ("exhausted budget", Z3.Boolean.mk_true ctx) ]
    |> A.property_json
  in
  check "solver budget cannot become a missing-semantics diagnostic"
    "solver_limit" (category result);
  check "budget exhaustion is Unknown" "unknown" (verdict result);
  Alcotest.(check bool)
    "unproved domain is a solver limitation" true
    (try
       A.prove_admission engine "domain" (Z3.Boolean.mk_true ctx);
       false
     with A.Solver_inconclusive _ -> true)

let () =
  Alcotest.run "async complete candidate"
    [
      ( "protocol",
        List.map
          (fun (n, f) -> Alcotest.test_case n `Quick f)
          [
            ("safe and empty", safe);
            ("missing wait", no_wait);
            ("cross-iteration reuse", reuse);
            ("logical generation", generation);
            ("participation", participation);
            ("finalization only", finalization);
            ("same issuer", same_issuer);
            ("bounds", bounds);
            ("strict admission", admission);
            ("compact domain", compact);
            ("structured diagnostic boundaries", diagnostics);
          ] );
    ]
