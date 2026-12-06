(* Opt-in nonlinear arithmetic and parameter assumptions in supplied models.
   One CTA of 128 actors reads row [cta] of a symbolic buffer: element offset
   cta * stride + 8t, 16-byte accesses. Every CTA is in bounds exactly when
   x_dim0 >= (M - 1) * stride + 8192 and the rows are 16-byte aligned. *)
module P = Drf.Async_protocol
module U = Yojson.Basic.Util

let check label expected actual = Alcotest.(check string) label expected actual

let property name j =
  U.member "properties" j |> U.to_list
  |> List.find (fun p -> U.member "name" p = `String name)
  |> U.member "verdict" |> U.to_string

let reason name j =
  U.member "properties" j |> U.to_list
  |> List.find (fun p -> U.member "name" p = `String name)
  |> U.member "reason" |> U.to_string

let model ?(arithmetic = {|"arithmetic":"nonlinear",|}) ?(assumptions = "")
    ?(stride_min = 8192) ?(offset = "((((cta * stride) + (t * 8)) * 2) + (2048 * g))")
    ?(guard = "((cta < M) && (((t * 8) + (1024 * g)) < 8192))") () =
  Yojson.Basic.from_string
    (Printf.sprintf
       {|{"schema_version":1,"contract":"faial.async-copy.v1",%s%s
          "parameters":{"cta":{"min":0,"max":1048576},"M":{"min":1,"max":1048576},
                        "stride":{"min":%d,"max":1048576},
                        "x_dim0":{"min":0,"max":2147483647}},
          "actors":128,
          "resources":[{"name":"x","space":"global","bytes":"(x_dim0 * 2)"}],
          "events":[{"id":"row","kind":"read","iterations":"8","guard":"%s",
                     "time":"g","access":{"resource":"x","offset":"%s","bytes":16}}],
          "exit":"9","timeout_ms":10000}|}
       arithmetic assumptions stride_min guard offset)

let contract = {|"assumptions":["(x_dim0 >= (((M - 1) * stride) + 8192))","((stride % 8) == 0)"],|}

(* The same row read through cp.async groups: 32 actors copy row [cta] into a
   shared tile, commit, wait and read the tile. Grouped requests leave the LIA
   logic once they are nonlinear, so this checks that their nested ordering
   queries still solve. *)
let declaration =
  Yojson.Basic.from_string
    {|{"schema_version":1,"id":"ptx_cp_async_groups_v1",
       "issue":{"name":"cp_async","source_space":"global","destination_space":"shared",
                "effects":[{"operand":"source","mode":"read","lifetime":"completion"},
                           {"operand":"destination","mode":"write","lifetime":"completion"}]},
       "commit":{"name":"commit_group"},"wait":{"name":"wait_group","retain":"operand"}}|}

let grouped assumptions =
  Yojson.Basic.from_string
    (Printf.sprintf
       {|{"schema_version":1,"contract":"ptx_cp_async_groups_v1","arithmetic":"nonlinear",
          "assumptions":[%s],
          "parameters":{"cta":{"min":0,"max":1048576},"M":{"min":1,"max":1048576},
                        "stride":{"min":256,"max":1048576},
                        "x_dim0":{"min":0,"max":2147483647}},
          "actors":32,
          "resources":[{"name":"x","space":"global","bytes":"(x_dim0 * 2)"},
                       {"name":"tile","space":"shared","bytes":"512"}],
          "events":[
            {"id":"copy","kind":"cp_async","iterations":"1","guard":"(cta < M)","time":"0",
             "source":{"resource":"x","offset":"(((cta * stride) + (t * 8)) * 2)","bytes":16},
             "destination":{"resource":"tile","offset":"((t * 8) * 2)","bytes":16}},
            {"id":"commit","kind":"commit_group","iterations":"1","guard":"true","time":"1"},
            {"id":"wait","kind":"wait_group","iterations":"1","guard":"true","time":"2","pending":0},
            {"id":"consume","kind":"read","iterations":"1","guard":"true","time":"3",
             "access":{"resource":"tile","offset":"((t * 8) * 2)","bytes":16}}],
          "exit":"4","timeout_ms":10000}|}
       (String.concat "," (List.map (Printf.sprintf "%S") assumptions)))

let grouped_requests_still_solve () =
  let bound = "(x_dim0 >= (((M - 1) * stride) + 256))" in
  let result a =
    Drf.Async_contract.verify_json ~contract:declaration (grouped a)
    |> U.member "candidate" |> U.member "result"
  in
  let r = result [ bound; "((stride % 8) == 0)" ] in
  List.iter
    (fun p -> check ("grouped contract " ^ p) "verified" (property p r))
    P.property_names;
  let r = result [ bound ] in
  check "grouped misalignment" "violation" (property "access_bounds" r)

let linear_models_reject_products () =
  let r = P.verify_json (model ~arithmetic:"" ()) in
  check "linear verdict" "unknown" (property "access_bounds" r);
  check "linear reason" "Unsupported integer expression in async profile"
    (reason "access_bounds" r)

let contract_verifies_every_cta () =
  let r = P.verify_json (model ~assumptions:contract ()) in
  List.iter
    (fun p -> check ("contract " ^ p) "verified" (property p r))
    P.property_names

let off_by_one_is_a_violation () =
  let r =
    P.verify_json
      (model
         ~assumptions:
           {|"assumptions":["(x_dim0 >= (((M - 1) * stride) + 8191))","((stride % 8) == 0)"],|}
         ())
  in
  check "off by one" "violation" (property "access_bounds" r)

let alignment_needs_the_divisibility_assumption () =
  let r =
    P.verify_json
      (model
         ~assumptions:{|"assumptions":["(x_dim0 >= (((M - 1) * stride) + 8192))"],|}
         ())
  in
  check "no divisibility" "violation" (property "access_bounds" r);
  (* The witness names the original parameter, not the substituted one. *)
  let r =
    P.verify_json
      (model
         ~assumptions:
           {|"assumptions":["(x_dim0 >= (((M - 1) * stride) + 8192))","((stride % 4) == 0)"],|}
         ())
  in
  check "too weak" "violation" (property "access_bounds" r);
  let witness =
    U.member "properties" r |> U.to_list
    |> List.find (fun p -> U.member "name" p = `String "access_bounds")
    |> U.member "witness" |> U.member "values"
  in
  let stride = U.member "stride" witness |> U.to_string |> int_of_string in
  Alcotest.(check int) "witness stride is a multiple of 4" 0 (stride mod 4);
  Alcotest.(check bool) "witness stride is misaligned" true (stride mod 8 <> 0);
  Alcotest.(check bool)
    "substituted name is not reported" true
    (U.member "stride__div4" witness = `Null)

let divisors_must_be_positive_parameters () =
  let offset = "(((x_dim0 / stride) * 0) + ((t * 8) * 2))" in
  let r = P.verify_json (model ~offset ~assumptions:contract ()) in
  check "positive divisor admitted" "verified" (property "access_bounds" r);
  let r =
    P.verify_json (model ~offset ~stride_min:0 ~assumptions:contract ())
  in
  check "possibly-zero divisor" "unknown" (property "access_bounds" r);
  check "possibly-zero divisor reason"
    "Unsupported integer expression in async profile"
    (reason "access_bounds" r)

let guards_stay_linear () =
  let r =
    P.verify_json
      (model ~guard:"(((cta * stride) < M) && (t < 128))" ~assumptions:contract ())
  in
  check "nonlinear guard" "unknown" (property "access_bounds" r)

let assumptions_mention_parameters_only () =
  let r =
    P.verify_json (model ~assumptions:{|"assumptions":["(t < 4)"],|} ())
  in
  check "actor in assumption" "unknown" (property "access_bounds" r);
  check "actor in assumption reason" "Unbound variable t"
    (reason "access_bounds" r)

let vacuous_assumptions_are_rejected () =
  let r =
    P.verify_json (model ~assumptions:{|"assumptions":["(M < 1)"],|} ())
  in
  check "vacuous" "unknown" (property "access_bounds" r);
  check "vacuous reason" "Vacuous parameter domain" (reason "access_bounds" r)

(* Profile limits: at each limit the model is accepted, one above it is not. *)
let with_field key f = function
  | `Assoc fields -> `Assoc ((key, f (List.assoc key fields)) :: List.remove_assoc key fields)
  | _ -> assert false

let extra_parameters n =
  with_field "parameters" (function
    | `Assoc ps ->
        `Assoc
          (ps
          @ List.init n (fun k ->
                ( Printf.sprintf "unused%d" k,
                  `Assoc [ ("min", `Int 0); ("max", `Int 1) ] )))
    | _ -> assert false)

let extra_assumptions n =
  with_field "assumptions" (function
    | `List xs -> `List (xs @ List.init n (fun _ -> `String "(M >= 1)"))
    | _ -> assert false)

let reads n =
  Yojson.Basic.from_string
    (Printf.sprintf
       {|{"schema_version":1,"contract":"faial.async-copy.v1","parameters":{},"actors":4,
          "resources":[{"name":"x","space":"global","bytes":"16"}],
          "events":[%s],"exit":"%d","timeout_ms":10000}|}
       (String.concat ","
          (List.init n (fun k ->
               Printf.sprintf
                 {|{"id":"read%d","kind":"read","iterations":"1","guard":"true","time":"%d","access":{"resource":"x","offset":"(t * 4)","bytes":4}}|}
                 k k)))
       (n + 1))

(* n resources, each read by one event: a whole kernel touches one per tensor. *)
let resources n =
  Yojson.Basic.from_string
    (Printf.sprintf
       {|{"schema_version":1,"contract":"faial.async-copy.v1","parameters":{},"actors":4,
          "resources":[%s],"events":[%s],"exit":"%d","timeout_ms":10000}|}
       (String.concat ","
          (List.init n (fun k ->
               Printf.sprintf {|{"name":"x%d","space":"global","bytes":"16"}|} k)))
       (String.concat ","
          (List.init n (fun k ->
               Printf.sprintf
                 {|{"id":"read%d","kind":"read","iterations":"1","guard":"true","time":"%d","access":{"resource":"x%d","offset":"(t * 4)","bytes":4}}|}
                 k k k)))
       (n + 1))

let profile_limits () =
  let base = model ~assumptions:contract () in
  let fixed = 4 and stated = 2 in
  let r = P.verify_json (extra_parameters (P.max_parameters - fixed) base) in
  check "parameters at the limit" "verified" (property "access_bounds" r);
  let r = P.verify_json (extra_parameters (P.max_parameters - fixed + 1) base) in
  check "parameters above the limit" "Parameter limit" (reason "access_bounds" r);
  let r = P.verify_json (extra_assumptions (P.max_assumptions - stated) base) in
  check "assumptions at the limit" "verified" (property "access_bounds" r);
  let r = P.verify_json (extra_assumptions (P.max_assumptions - stated + 1) base) in
  check "assumptions above the limit" "Assumption limit" (reason "access_bounds" r);
  let r = P.verify_json (reads P.max_events) in
  check "events at the limit" "verified" (property "access_bounds" r);
  let r = P.verify_json (reads (P.max_events + 1)) in
  check "events above the limit"
    (Printf.sprintf "Event family count must be 1..%d" P.max_events)
    (reason "access_bounds" r);
  let r = P.verify_json (resources P.max_resources) in
  check "resources at the limit" "verified" (property "access_bounds" r);
  let r = P.verify_json (resources (P.max_resources + 1)) in
  check "resources above the limit"
    (Printf.sprintf "Resource count must be 1..%d" P.max_resources)
    (reason "access_bounds" r)

(* Grid disjointness: two CTAs must not access overlapping global bytes when one
   writes. Each CTA writes row [cta] of x; rows are disjoint only when the stride
   covers a row. *)
let grid_model ?(grid = {|"grid":{"index":["cta"],"instance":["cta"]},|}) ?(stride_min = 8192)
    ?(assumptions = contract) ?(kind = "write") ?(offset = "((((cta * stride) + (t * 8)) * 2) + (2048 * g))") () =
  Yojson.Basic.from_string
    (Printf.sprintf
       {|{"schema_version":1,"contract":"faial.async-copy.v1","arithmetic":"nonlinear",%s%s
          "parameters":{"cta":{"min":0,"max":1048576},"M":{"min":1,"max":1048576},
                        "stride":{"min":%d,"max":1048576},
                        "x_dim0":{"min":0,"max":2147483647}},
          "actors":128,
          "resources":[{"name":"x","space":"global","bytes":"(x_dim0 * 2)"}],
          "events":[{"id":"row","kind":"%s","iterations":"8","guard":"((cta < M) && (((t * 8) + (1024 * g)) < 8192))",
                     "time":"g","access":{"resource":"x","offset":"%s","bytes":16}}],
          "exit":"9","timeout_ms":10000}|}
       grid assumptions stride_min kind offset)

let grid_rows_must_not_overlap () =
  let r = P.verify_json (grid_model ()) in
  check "disjoint rows" "verified" (property P.grid_property r);
  let r = P.verify_json (grid_model ~stride_min:1 ()) in
  check "overlapping rows" "violation" (property P.grid_property r);
  let witness =
    U.member "properties" r |> U.to_list
    |> List.find (fun p -> U.member "name" p = `String P.grid_property)
    |> U.member "witness" |> U.member "values"
  in
  let v k = U.member k witness |> U.to_string in
  Alcotest.(check bool) "the two CTAs differ" true (v "cta" <> v "cta__cta2");
  (* The base properties are unchanged by the grid check. *)
  check "bounds" "verified" (property "access_bounds" r);
  check "within a CTA" "verified" (property "memory_ordering" r)

let grid_reads_do_not_conflict () =
  let r = P.verify_json (grid_model ~stride_min:1 ~kind:"read" ()) in
  check "reads" "verified" (property P.grid_property r)

let grid_needs_bounds () =
  let r =
    P.verify_json
      (grid_model ~assumptions:{|"assumptions":["(x_dim0 >= 1)"],|} ())
  in
  check "bounds first" "unknown" (property P.grid_property r);
  check "bounds first reason"
    "Unproved allocation bounds prevent a grid-disjointness proof"
    (reason P.grid_property r)

(* A per-CTA loaded start: each CTA writes 8192 elements from [start]. Only a
   pair assumption can keep two CTAs apart. *)
let grid_pair_assumptions () =
  let model pairs =
    Yojson.Basic.from_string
      (Printf.sprintf
         {|{"schema_version":1,"contract":"faial.async-copy.v1","arithmetic":"nonlinear",
            "grid":{"index":["cta"],"instance":["cta","start"]%s},
            "assumptions":["(x_dim0 >= (start + 8192))","((start %% 8) == 0)"],
            "parameters":{"cta":{"min":0,"max":1048576},"start":{"min":0,"max":1048576},
                          "x_dim0":{"min":0,"max":2147483647}},
            "actors":128,
            "resources":[{"name":"x","space":"global","bytes":"(x_dim0 * 2)"}],
            "events":[{"id":"row","kind":"write","iterations":"8","guard":"(((t * 8) + (1024 * g)) < 8192)",
                       "time":"g","access":{"resource":"x","offset":"(((start + (t * 8)) * 2) + (2048 * g))","bytes":16}}],
            "exit":"9","timeout_ms":10000}|}
         pairs)
  in
  let r = P.verify_json (model "") in
  check "no pair assumption" "violation" (property P.grid_property r);
  let r =
    P.verify_json
      (model
         {|,"pair_assumptions":["(((cta < cta__cta2) && ((start + 8192) <= start__cta2)) || ((cta__cta2 < cta) && ((start__cta2 + 8192) <= start)))"]|})
  in
  check "pair assumption" "verified" (property P.grid_property r);
  let premises =
    U.member "premises" r |> U.to_list |> List.map U.to_string
  in
  Alcotest.(check bool) "grid premise" true
    (List.exists
       (fun p -> String.length p >= 17 && String.sub p 0 17 = "Grid disjointness")
       premises)

let grid_declarations_are_checked () =
  let r =
    P.verify_json (grid_model ~grid:{|"grid":{"index":["cta"],"instance":["M"]},|} ())
  in
  check "index not an instance parameter" "Grid index must be an instance parameter"
    (reason "access_bounds" r);
  let r =
    P.verify_json (grid_model ~grid:{|"grid":{"index":["cta"],"instance":["cta","nope"]},|} ())
  in
  check "unknown instance parameter"
    "Grid instance parameters must be declared parameters"
    (reason "access_bounds" r);
  let r = P.verify_json (model ~assumptions:contract ()) in
  Alcotest.(check int) "no grid, four properties" 4
    (U.member "properties" r |> U.to_list |> List.length)

let earlier_models_keep_their_report () =
  (* A linear model without the new fields gets no new premise or key. *)
  let r =
    P.verify_json
      (model ~arithmetic:"" ~offset:"(((t * 8) * 2) + (2048 * g))"
         ~guard:"(((t * 8) + (1024 * g)) < 8192)" ())
  in
  let premises =
    U.member "premises" r |> U.to_list |> List.map U.to_string
  in
  Alcotest.(check bool)
    "no nonlinear premise" false
    (List.exists
       (fun p -> String.length p >= 9 && String.sub p 0 9 = "Nonlinear")
       premises);
  Alcotest.(check bool)
    "no assumption premise" false
    (List.exists
       (fun p -> String.length p >= 7 && String.sub p 0 7 = "Assumed")
       premises)

let () =
  Alcotest.run "async_nonlinear"
    [
      ( "nonlinear",
        [
          Alcotest.test_case "linear models reject products" `Quick
            linear_models_reject_products;
          Alcotest.test_case "the row contract verifies every CTA" `Quick
            contract_verifies_every_cta;
          Alcotest.test_case "an off-by-one contract is a violation" `Quick
            off_by_one_is_a_violation;
          Alcotest.test_case "alignment needs the divisibility assumption" `Quick
            alignment_needs_the_divisibility_assumption;
          Alcotest.test_case "divisors must be positive parameters" `Quick
            divisors_must_be_positive_parameters;
          Alcotest.test_case "grouped requests still solve" `Quick
            grouped_requests_still_solve;
          Alcotest.test_case "guards stay linear" `Quick guards_stay_linear;
          Alcotest.test_case "assumptions mention parameters only" `Quick
            assumptions_mention_parameters_only;
          Alcotest.test_case "vacuous assumptions are rejected" `Quick
            vacuous_assumptions_are_rejected;
          Alcotest.test_case "profile limits" `Quick profile_limits;
          Alcotest.test_case "grid: rows must not overlap" `Quick
            grid_rows_must_not_overlap;
          Alcotest.test_case "grid: reads do not conflict" `Quick
            grid_reads_do_not_conflict;
          Alcotest.test_case "grid: bounds first" `Quick grid_needs_bounds;
          Alcotest.test_case "grid: pair assumptions" `Quick
            grid_pair_assumptions;
          Alcotest.test_case "grid: declarations are checked" `Quick
            grid_declarations_are_checked;
          Alcotest.test_case "earlier models keep their report" `Quick
            earlier_models_keep_their_report;
        ] );
    ]
