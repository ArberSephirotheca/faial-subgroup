module A = Drf.Async_contract
module U = Yojson.Basic.Util

let replace key value = function
  | `Assoc fields -> `Assoc ((key, value) :: List.remove_assoc key fields)
  | _ -> assert false

let remove key = function
  | `Assoc fields -> `Assoc (List.remove_assoc key fields)
  | _ -> assert false

let duplicate key value = function
  | `Assoc fields -> `Assoc ((key, value) :: fields)
  | _ -> assert false

let inside key f j = replace key (f (U.member key j)) j

let contract () =
  Yojson.Basic.from_string
    {|{
      "schema_version":1,"id":"ptx_cp_async_groups_v1",
      "issue":{"name":"cp_async","source_space":"global",
        "destination_space":"shared","effects":[
          {"operand":"source","mode":"read","lifetime":"completion"},
          {"operand":"destination","mode":"write","lifetime":"completion"}]},
      "commit":{"name":"commit_group"},
      "wait":{"name":"wait_group","retain":"operand"}
    }|}

let model () =
  Yojson.Basic.from_string
    {|{
      "schema_version":1,"contract":"ptx_cp_async_groups_v1",
      "parameters":{},"actors":1,
      "resources":[{"name":"input","space":"global","bytes":"4"},
                   {"name":"tile","space":"shared","bytes":"4"}],
      "events":[
        {"id":"copy","kind":"cp_async","iterations":"1","guard":"true",
         "time":"0","source":{"resource":"input","offset":"0","bytes":4},
         "destination":{"resource":"tile","offset":"0","bytes":4}},
        {"id":"commit","kind":"commit_group","iterations":"1","guard":"true","time":"1"},
        {"id":"wait","kind":"wait_group","iterations":"1","guard":"true","time":"3","pending":0},
        {"id":"consume","kind":"read","iterations":"1","guard":"true","time":"4",
         "access":{"resource":"tile","offset":"0","bytes":4}}],
      "exit":"5","timeout_ms":3000
    }|}

let event id f j =
  let events = U.member "events" j |> U.to_list in
  replace "events"
    (`List
       (List.map
          (fun e -> if U.member "id" e = `String id then f e else e)
          events))
    j

let verdict j = U.member "verdict" j |> U.to_string
let candidate j = U.member "candidate" j
let result j = candidate j |> U.member "result"
let check label expected actual = Alcotest.(check string) label expected actual
let category j = U.member "diagnostic_category" j |> U.to_string

let property name j =
  U.member "properties" j |> U.to_list
  |> List.find (fun p -> U.member "name" p = `String name)
  |> verdict

let outer_unknown label report =
  check (label ^ ": target result") "unknown" (verdict report);
  let properties = U.member "properties" report |> U.to_list in
  Alcotest.(check (list string))
    (label ^ ": all required properties")
    [ "access_bounds"; "finalization"; "memory_ordering"; "participation" ]
    (List.map (fun p -> U.member "name" p |> U.to_string) properties
    |> List.sort String.compare);
  List.iter
    (fun p -> check (label ^ ": unadmitted property") "unknown" (verdict p))
    properties

let invalid_contract label c =
  let report = A.verify_json ~contract:c (model ()) in
  outer_unknown label report;
  check
    (label ^ ": invalid declaration diagnostic")
    "invalid_model" (category report);
  check
    (label ^ ": invalid contract")
    "invalid"
    (candidate report |> U.member "status" |> U.to_string);
  Alcotest.(check bool)
    (label ^ ": no semantic result for an invalid contract")
    true
    (result report = `Null)

let unadmitted_success () =
  let report = A.verify_json ~contract:(contract ()) (model ()) in
  outer_unknown "well-formed candidate" report;
  check "candidate gate cannot promote a provisional proof"
    "unadmitted_contract" (category report);
  check "provisional success has its own diagnosis" "none"
    (result report |> category);
  check "not admitted by passing a model" "unadmitted"
    (candidate report |> U.member "status" |> U.to_string);
  check "candidate diagnostic really ran" "verified" (result report |> verdict);
  let provenance = result report |> U.member "provenance" in
  check "shared memory construction" "Memory_event.Access_pair"
    (U.member "memory_core" provenance |> U.to_string);
  check "shared symbolic solver" "Subgroup_solver.solve_query"
    (U.member "query_solver" provenance |> U.to_string);
  check "grouped solver logic is recorded" "LIA"
    (U.member "solver_logic" provenance |> U.to_string);
  let queries = result report |> U.member "queries" |> U.to_list in
  Alcotest.(check bool) "actual query evidence is present" true (queries <> []);
  List.iter
    (fun query ->
      Alcotest.(check bool)
        "retained query uses the recorded solver logic" true
        (U.member "smt" query |> U.to_string
        |> String.starts_with ~prefix:"(set-logic LIA)\n"))
    queries

let closed_schema () =
  let c = contract () in
  List.iter
    (fun (label, bad) -> invalid_contract label bad)
    [
      ("unexpected root field", replace "extra" (`Bool true) c);
      ("unexpected issue field", inside "issue" (replace "extra" (`Int 1)) c);
      ("unexpected commit field", inside "commit" (replace "extra" (`Int 1)) c);
      ("unexpected wait field", inside "wait" (replace "extra" (`Int 1)) c);
      ("duplicate schema", duplicate "schema_version" (`Int 1) c);
      ( "duplicate nested name",
        inside "issue" (duplicate "name" (`String "cp_async")) c );
      ("missing instruction", remove "commit" c);
      ("missing identity", remove "id" c);
      ("schema is not an integer", replace "schema_version" (`Bool true) c);
    ]

let no_authority_or_code () =
  List.iter
    (fun (key, value) -> invalid_contract key (replace key value (contract ())))
    [
      ("smt", `String "(assert false)");
      ("callback", `String "accept_every_kernel");
      ("axioms", `List [ `String "all accesses ordered" ]);
      ("assertions", `List [ `Bool true ]);
      ("admission", `String "proved");
      ("admitted", `Bool true);
      ("verdict", `String "verified");
    ];
  invalid_contract "instruction cannot inject constraints"
    (contract () |> inside "issue" (replace "smt" (`String "(assert false)")))

let instruction_names () =
  List.iter
    (fun key ->
      List.iter
        (fun name ->
          invalid_contract
            (key ^ " cannot shadow " ^ name)
            (contract () |> inside key (replace "name" (`String name))))
        [ "read"; "write"; "barrier"; "issue"; "await" ])
    [ "issue"; "commit"; "wait" ];
  invalid_contract "commit and issue must differ"
    (contract () |> inside "commit" (replace "name" (`String "cp_async")));
  invalid_contract "wait and commit must differ"
    (contract () |> inside "wait" (replace "name" (`String "commit_group")))

let effect_vocabulary () =
  let c = contract () in
  let effects = U.member "issue" c |> U.member "effects" |> U.to_list in
  let source = List.hd effects in
  let with_effects xs = inside "issue" (replace "effects" (`List xs)) c in
  List.iter
    (fun (label, bad) -> invalid_contract label bad)
    [
      ("no effects", with_effects []);
      ("duplicate operands", with_effects [ source; source ]);
      ( "unsupported operand",
        with_effects [ replace "operand" (`String "hidden") source ] );
      ( "unsupported mode",
        with_effects [ replace "mode" (`String "atomic") source ] );
      ( "unsupported lifetime",
        with_effects [ replace "lifetime" (`String "arbitrary") source ] );
      ( "extra effect field",
        with_effects [ replace "assertion" (`Bool true) source ] );
      ( "duplicate effect field",
        with_effects [ duplicate "mode" (`String "read") source ] );
      ( "unsupported memory space",
        inside "issue" (replace "source_space" (`String "register")) c );
      ( "shared to shared requires unsupported intra-operation reasoning",
        inside "issue" (replace "source_space" (`String "shared")) c );
      ( "global to global requires unsupported intra-operation reasoning",
        inside "issue" (replace "destination_space" (`String "global")) c );
      ("unsupported retained count", inside "wait" (replace "retain" (`Int 2)) c);
      ( "unsupported retained expression",
        inside "wait" (replace "retain" (`String "g-1")) c );
    ]

let model_boundary () =
  let c = contract () in
  let m = model () in
  let reject label c m =
    let report = A.verify_json ~contract:c m in
    outer_unknown label report;
    check
      (label ^ ": model rejection does not change contract status")
      "unadmitted"
      (candidate report |> U.member "status" |> U.to_string);
    outer_unknown (label ^ ": model result") (result report)
  in
  List.iter
    (fun (label, bad) -> reject label c bad)
    [
      ( "different contract identity",
        replace "contract" (`String "another_contract") m );
      ( "legacy profile cannot enter candidate route",
        replace "contract" (`String "faial.async-copy.v1") m );
      ( "legacy await cannot bypass commit groups",
        event "wait" (replace "kind" (`String "await")) m );
      ("unknown instruction", event "copy" (replace "kind" (`String "tma")) m);
      ( "commit has no completion overrides",
        event "commit" (replace "through" (`String "g")) m );
      ("caller cannot set result", replace "verdict" (`String "verified") m);
      ("duplicate model field", duplicate "actors" (`Int 1) m);
      ( "duplicate instruction field",
        event "wait" (duplicate "pending" (`Int 0)) m );
    ];
  List.iter
    (fun retain ->
      let c = inside "wait" (replace "retain" retain) c in
      reject "missing pending even under constant retention" c
        (event "wait" (remove "pending") m);
      List.iter
        (fun pending ->
          reject "invalid pending even under constant retention" c
            (event "wait" (replace "pending" pending) m))
        [ `Int (-1); `Int 2; `Bool false; `String "0" ])
    [ `String "operand"; `Int 0; `Int 1 ]

let source_omission_changes_only_candidate_diagnostic () =
  let m = model () in
  let clobber =
    Yojson.Basic.from_string
      {|{"id":"clobber","kind":"write","iterations":"1","guard":"true","time":"2",
          "access":{"resource":"input","offset":"0","bytes":4}}|}
  in
  let m =
    replace "events"
      (`List ((U.member "events" m |> U.to_list) @ [ clobber ]))
      m
  in
  let c = contract () in
  let full = A.verify_json ~contract:c m in
  let destination_only =
    inside "issue"
      (inside "effects" (fun xs ->
           `List
             (U.to_list xs
             |> List.filter (fun e ->
                 U.member "operand" e = `String "destination"))))
      c
  in
  let omitted = A.verify_json ~contract:destination_only m in
  List.iter
    (fun (label, report) ->
      outer_unknown label report;
      check
        (label ^ ": still a candidate")
        "unadmitted"
        (candidate report |> U.member "status" |> U.to_string))
    [ ("complete footprint", full); ("omitted source", omitted) ];
  check "outstanding source read exposes overwrite" "violation"
    (result full |> property "memory_ordering");
  check "omitted source hides overwrite in the hypothetical model" "verified"
    (result omitted |> verdict)

let finalization_survives_effect_weakening () =
  let m = model () in
  let events =
    U.member "events" m |> U.to_list
    |> List.filter (fun e ->
        List.mem (U.member "id" e) [ `String "copy"; `String "commit" ])
  in
  let m = replace "events" (`List events) m in
  let c = contract () in
  let source_only =
    inside "issue"
      (inside "effects" (fun xs ->
           `List
             (U.to_list xs
             |> List.filter (fun e -> U.member "operand" e = `String "source"))))
      c
  in
  let both_instant =
    inside "issue"
      (inside "effects" (fun xs ->
           `List
             (U.to_list xs |> List.map (replace "lifetime" (`String "issue")))))
      c
  in
  List.iter
    (fun (label, c) ->
      let report = A.verify_json ~contract:c m in
      outer_unknown label report;
      check
        (label ^ ": well-formed candidate")
        "unadmitted"
        (candidate report |> U.member "status" |> U.to_string);
      check
        (label ^ ": no unrelated memory conflict")
        "verified"
        (result report |> property "memory_ordering");
      check
        (label ^ ": issued operation still requires a drain")
        "violation"
        (result report |> property "finalization"))
    [
      ("source effect only", source_only); ("instant effects only", both_instant);
    ]

let () =
  Alcotest.run "unadmitted async contract candidates"
    [
      ( "contract boundary",
        List.map
          (fun (name, f) -> Alcotest.test_case name `Quick f)
          [
            ("model success does not admit contract", unadmitted_success);
            ("closed schema and duplicate keys", closed_schema);
            ("no authority or executable rules", no_authority_or_code);
            ("instruction names cannot override core", instruction_names);
            ("restricted effect vocabulary", effect_vocabulary);
            ("model errors remain unknown", model_boundary);
            ( "omitted source changes diagnostic only",
              source_omission_changes_only_candidate_diagnostic );
            ( "effect declarations cannot remove finalization",
              finalization_survives_effect_weakening );
          ] );
    ]
