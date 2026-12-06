module A = Drf.Async_contract
module U = Yojson.Basic.Util

let replace key value = function
  | `Assoc fields -> `Assoc ((key, value) :: List.remove_assoc key fields)
  | _ -> assert false

let inside key f j = replace key (f (U.member key j)) j

let map_list f = function
  | `List xs -> `List (List.map f xs)
  | _ -> assert false

let check label expected actual = Alcotest.(check string) label expected actual
let verdict j = U.member "verdict" j |> U.to_string
let candidate j = U.member "candidate" j
let result j = candidate j |> U.member "result"

let contract () =
  Yojson.Basic.from_string
    {|{"schema_version":2,"id":"bulk_milestones",
       "milestones":["source_read"],
       "issue":{"name":"bulk_copy","source_space":"shared",
         "destination_space":"global","proxy":"async","effects":[
         {"operand":"source","mode":"read","lifetime":"source_read"},
         {"operand":"destination","mode":"write","lifetime":"completion"}]},
       "commit":{"name":"bulk_commit"},
       "waits":[{"name":"wait_read","retain":"operand","completes":"source_read"},
                {"name":"wait_full","retain":"operand","completes":"completion"}]}|}

let footprint ?(width = 16) resource offset =
  `Assoc
    [
      ("resource", `String resource);
      ("offset", `String offset);
      ("bytes", `Int width);
    ]

let op kind fields =
  `Assoc (("kind", `String kind) :: ("guard", `String "true") :: fields)

let copy ?(source = "0") ?(destination = "0") ?(width = 16) () =
  op "bulk_copy"
    [
      ("source", footprint ~width "tile" source);
      ("destination", footprint ~width "output" destination);
    ]

let access mode ?(resource = "tile") ?(offset = "0") () =
  op mode [ ("access", footprint resource offset) ]

let commit () = op "bulk_commit" []
let wait kind pending = op kind [ ("pending", `Int pending) ]
let read_wait ?(pending = 0) () = wait "wait_read" pending
let full_wait ?(pending = 0) () = wait "wait_full" pending
let fence () = op "proxy_fence" []
let off = replace "guard" (`String "false")

let model ?(drain = true) ops =
  let ops = ops @ if drain then [ commit (); full_wait () ] else [] in
  let events =
    List.mapi
      (fun i event ->
        event
        |> replace "id" (`String ("event_" ^ string_of_int i))
        |> replace "iterations" (`String "1")
        |> replace "time" (`String (string_of_int i)))
      ops
  in
  `Assoc
    [
      ("schema_version", `Int 1);
      ("contract", `String "bulk_milestones");
      ("parameters", `Assoc []);
      ("actors", `Int 1);
      ( "resources",
        `List
          [
            `Assoc
              [
                ("name", `String "tile");
                ("space", `String "shared");
                ("bytes", `String "256");
              ];
            `Assoc
              [
                ("name", `String "output");
                ("space", `String "global");
                ("bytes", `String "256");
              ];
          ] );
      ("events", `List events);
      ("exit", `String (string_of_int (List.length events + 1)));
      ("timeout_ms", `Int 3000);
    ]

let property name j =
  U.member "properties" j |> U.to_list
  |> List.find (fun p -> U.member "name" p = `String name)
  |> verdict

let outer_unknown label report =
  check (label ^ ": public verdict") "unknown" (verdict report);
  List.iter
    (fun name ->
      check (label ^ ": public " ^ name) "unknown" (property name report))
    [ "access_bounds"; "participation"; "memory_ordering"; "finalization" ]

let run ?declaration request =
  let declaration = Option.value declaration ~default:(contract ()) in
  let report = A.verify_json ~contract:declaration request in
  outer_unknown "unadmitted milestones" report;
  check "well-formed contract remains unadmitted" "unadmitted"
    (candidate report |> U.member "status" |> U.to_string);
  result report

let expect ?declaration ?(memory = "verified") ?(finalization = "verified")
    request =
  let report = run ?declaration request in
  check "bounds" "verified" (property "access_bounds" report);
  check "participation" "verified" (property "participation" report);
  check "memory ordering" memory (property "memory_ordering" report);
  check "operation finalization" finalization (property "finalization" report)

let split_completion () =
  expect (model [ copy (); commit (); read_wait (); access "write" () ]);
  List.iter
    (fun mode ->
      expect ~memory:"violation"
        (model
           [
             copy (); commit (); read_wait (); access mode ~resource:"output" ();
           ]);
      expect
        (model
           [
             copy (); commit (); full_wait (); access mode ~resource:"output" ();
           ]))
    [ "read"; "write" ];
  expect (model [ copy (); commit (); full_wait (); access "write" () ]);
  expect ~finalization:"violation"
    (model ~drain:false [ copy (); commit (); read_wait () ])

let proxy_direction () =
  List.iter
    (fun ordinary ->
      expect ~memory:"violation" (model [ ordinary; copy () ]);
      expect (model [ ordinary; fence (); copy () ]);
      expect ~memory:"violation" (model [ fence (); ordinary; copy () ]))
    [
      access "write" ();
      access "read" ~resource:"output" ();
      access "write" ~resource:"output" ();
    ];
  expect (model [ access "read" (); copy () ]);
  expect ~memory:"violation"
    (model
       [ copy (); commit (); fence (); access "read" ~resource:"output" () ]);
  expect ~memory:"violation"
    (model [ access "write" (); full_wait (); copy () ]);
  expect ~memory:"violation"
    (model [ access "write" (); op "barrier" []; copy () ])

let source_reuse_requires_new_fence () =
  let before =
    [
      access "write" ();
      fence ();
      copy ();
      commit ();
      read_wait ();
      access "write" ();
    ]
  in
  expect (model (before @ [ fence (); copy ~destination:"16" () ]));
  expect ~memory:"violation" (model (before @ [ copy ~destination:"16" () ]))

let group_selection () =
  let before =
    [ copy (); commit (); copy ~source:"16" ~destination:"16" (); commit () ]
  in
  expect (model (before @ [ read_wait ~pending:1 (); access "write" () ]));
  expect ~memory:"violation"
    (model
       (before @ [ read_wait ~pending:1 (); access "write" ~offset:"16" () ]));
  expect ~memory:"violation"
    (model
       (before
       @ [ read_wait ~pending:1 (); access "read" ~resource:"output" () ]));
  expect
    (model
       (before
       @ [ full_wait ~pending:1 (); access "read" ~resource:"output" () ]));
  expect
    (model
       [
         copy ();
         commit ();
         commit ();
         read_wait ~pending:1 ();
         access "write" ();
       ]);
  expect ~memory:"violation"
    (model [ copy (); read_wait (); access "write" () ])

let guards () =
  expect ~memory:"violation"
    (model [ access "write" (); off (fence ()); copy () ]);
  expect ~memory:"violation"
    (model [ copy (); commit (); off (read_wait ()); access "write" () ]);
  expect ~memory:"violation"
    (model [ copy (); off (commit ()); read_wait (); access "write" () ]);
  expect (model [ off (copy ()); access "write" () ])

let protected_finalization () =
  let request = model ~drain:false [ copy (); commit (); read_wait () ] in
  let source_only =
    contract ()
    |> inside "issue"
         (inside "effects" (function
           | `List (source :: _) -> `List [ source ]
           | _ -> assert false))
  in
  let instant =
    contract ()
    |> inside "issue"
         (inside "effects" (map_list (replace "lifetime" (`String "issue"))))
  in
  List.iter
    (fun declaration -> expect ~declaration ~finalization:"violation" request)
    [ contract (); source_only; instant ]

let instant_lifetime_preserves_proxy_obligation () =
  let declaration =
    contract ()
    |> inside "issue"
         (inside "effects"
            (map_list (fun memory ->
                 if U.member "operand" memory = `String "source" then
                   replace "lifetime" (`String "issue") memory
                 else memory)))
  in
  expect ~declaration ~memory:"violation" (model [ access "write" (); copy () ]);
  expect ~declaration (model [ access "write" (); fence (); copy () ])

let milestone_names_are_declarative () =
  let declaration =
    contract ()
    |> replace "milestones" (`List [ `String "input_released" ])
    |> inside "issue"
         (inside "effects"
            (map_list (fun memory ->
                 if U.member "operand" memory = `String "source" then
                   replace "lifetime" (`String "input_released") memory
                 else memory)))
    |> inside "waits"
         (map_list (fun wait ->
              if U.member "completes" wait = `String "source_read" then
                replace "completes" (`String "input_released") wait
              else wait))
  in
  expect ~declaration
    (model [ copy (); commit (); read_wait (); access "write" () ]);
  expect ~declaration ~memory:"violation"
    (model
       [ copy (); commit (); read_wait (); access "read" ~resource:"output" () ])

let milestones_are_independent () =
  let declaration =
    contract ()
    |> replace "milestones"
         (`List [ `String "source_read"; `String "destination_written" ])
    |> inside "issue"
         (inside "effects"
            (map_list (fun memory ->
                 if U.member "operand" memory = `String "destination" then
                   replace "lifetime" (`String "destination_written") memory
                 else memory)))
    |> inside "waits" (fun waits ->
        `List
          (U.to_list waits
          @ [
              `Assoc
                [
                  ("name", `String "wait_destination");
                  ("retain", `String "operand");
                  ("completes", `String "destination_written");
                ];
            ]))
  in
  expect ~declaration ~memory:"violation"
    (model [ copy (); commit (); wait "wait_destination" 0; access "write" () ]);
  expect ~declaration ~finalization:"violation"
    (model ~drain:false
       [
         copy ();
         commit ();
         read_wait ();
         wait "wait_destination" 0;
         access "write" ();
         access "read" ~resource:"output" ();
       ]);
  expect ~declaration
    (model
       [
         copy ();
         commit ();
         full_wait ();
         access "write" ();
         access "read" ~resource:"output" ();
       ])

let incorrect_contract_remains_unadmitted () =
  let request =
    model
      [ copy (); commit (); read_wait (); access "read" ~resource:"output" () ]
  in
  expect ~memory:"violation" request;
  let wrong =
    contract ()
    |> inside "issue"
         (inside "effects"
            (map_list (fun memory ->
                 if U.member "operand" memory = `String "destination" then
                   replace "lifetime" (`String "source_read") memory
                 else memory)))
  in
  expect ~declaration:wrong request;
  let wrong =
    contract ()
    |> inside "waits" (map_list (replace "completes" (`String "completion")))
  in
  expect ~declaration:wrong
    (model ~drain:false [ copy (); commit (); read_wait () ])

let closed_schema () =
  let invalid label declaration =
    let report = A.verify_json ~contract:declaration (model [ copy () ]) in
    outer_unknown label report;
    check (label ^ ": invalid") "invalid"
      (candidate report |> U.member "status" |> U.to_string);
    Alcotest.(check bool)
      (label ^ ": no provisional result")
      true
      (result report = `Null)
  in
  List.iter
    (fun (label, declaration) -> invalid label declaration)
    [
      ( "reserved milestone",
        contract () |> replace "milestones" (`List [ `String "completion" ]) );
      ( "duplicate milestone",
        contract ()
        |> replace "milestones"
             (`List [ `String "source_read"; `String "source_read" ]) );
      ( "too many milestones",
        contract ()
        |> replace "milestones"
             (`List [ `String "a"; `String "b"; `String "c" ]) );
      ( "undeclared lifetime",
        contract ()
        |> inside "issue"
             (inside "effects"
                (map_list (replace "lifetime" (`String "missing")))) );
      ( "undeclared wait",
        contract ()
        |> inside "waits" (map_list (replace "completes" (`String "missing")))
      );
      ( "missing full wait",
        contract ()
        |> inside "waits" (function
          | `List (first :: _) -> `List [ first ]
          | _ -> assert false) );
      ( "shadow core fence",
        contract () |> inside "commit" (replace "name" (`String "proxy_fence"))
      );
      ( "unknown proxy",
        contract () |> inside "issue" (replace "proxy" (`String "invented")) );
      ( "code field",
        contract () |> replace "callback" (`String "return_verified") );
    ]

let unsupported_models () =
  List.iter
    (fun request ->
      let report = run request in
      check "unsupported model remains unknown" "unknown" (verdict report);
      List.iter
        (fun name -> check ("unknown " ^ name) "unknown" (property name report))
        [ "access_bounds"; "participation"; "memory_ordering"; "finalization" ])
    [
      model [ copy () ] |> replace "actors" (`Int 2);
      model [ copy ~width:8 () ];
      model [ copy (); wait "wait_missing" 0 ];
      model [ copy (); replace "completes" (`String "completion") (fence ()) ];
      model [ copy (); commit (); read_wait ~pending:2 () ];
    ]

let () =
  Alcotest.run "unadmitted completion milestones"
    [
      ( "milestone and proxy boundary",
        List.map
          (fun (name, f) -> Alcotest.test_case name `Quick f)
          [
            ("source milestone is not full completion", split_completion);
            ("proxy fence orders but does not complete", proxy_direction);
            ("reuse needs a fresh fence", source_reuse_requires_new_fence);
            ("milestone waits respect committed prefixes", group_selection);
            ("guards participate in ordering", guards);
            ( "effects cannot remove operation finalization",
              protected_finalization );
            ( "instant lifetime preserves proxy obligation",
              instant_lifetime_preserves_proxy_obligation );
            ( "milestone names are not hardcoded",
              milestone_names_are_declarative );
            ("milestones do not imply one another", milestones_are_independent);
            ( "wrong declaration cannot admit itself",
              incorrect_contract_remains_unadmitted );
            ("closed restricted language", closed_schema);
            ("unsupported domains stay unknown", unsupported_models);
          ] );
    ]
