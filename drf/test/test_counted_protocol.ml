module C = Drf.Counted_protocol
module A = Drf.Async_protocol
module E = Protocols.Exp

let resource name shared extent : A.resource =
  { name; shared; extent = E.Num extent }

let footprint resource offset bytes : A.footprint =
  { resource; offset = E.Num offset; bytes }

let source = footprint "src" 0 16
let destination = footprint "dst" 0 16
let read = C.Read (footprint "dst" 0 4)

let arrive ?(object_id = "b") ?(count = 1) ?(expect = 0) token =
  C.Arrive { object_id; count; expect; token }

let await ?(object_id = "b") token =
  C.Observe
    { object_id; selector = C.Token token; blocking = true; acquire = true }

let issue ?(id = "copy") ?(destination = destination) ?(units = 16)
    ?(instant = false) () =
  C.Issue
    {
      id;
      object_id = "b";
      units;
      async_proxy = true;
      effects =
        [
          { A.footprint = source; write = false; lifetime = A.Until A.Complete };
          {
            A.footprint = destination;
            write = true;
            lifetime = (if instant then A.Instant else A.Until A.Complete);
          };
        ];
    }

let prefix ?(units = 16) ?(instant = false) () =
  [
    C.Initialize ("b", 1);
    C.Expect ("b", 16);
    C.Fence;
    issue ~units ~instant ();
    arrive "t";
  ]

let run ?(max_copies_per_phase = 1) events =
  C.verify_request ~contract:"test_counted"
    ~protocol_premise:"Declared test effects"
    {
      C.resources =
        [
          resource "src" false 16;
          resource "dst" true 16;
          resource "dst2" true 16;
          resource "b" true 8;
          resource "other" true 8;
        ];
      events;
      timeout_ms = 10_000;
      count_limit = 1_048_575;
      max_copies_per_phase;
    }

let string key report = Yojson.Basic.Util.(member key report |> to_string)

let property key report =
  Yojson.Basic.Util.(member "properties" report |> to_list)
  |> List.find (fun p -> string "name" p = key)
  |> string "verdict"

let equal label expected actual = Alcotest.(check string) label expected actual

let safe () =
  let report = run (prefix () @ [ await "t"; read; C.Exit ]) in
  equal "all completion timings safe" "verified" (string "verdict" report)

let missing_wait () =
  let report = run (prefix () @ [ read; await "t"; C.Exit ]) in
  equal "race" "violation" (property "memory_ordering" report);
  equal "valid protocol" "valid" (string "protocol_validity" report)

let signed_completion () =
  let report =
    run
      [
        C.Initialize ("b", 1);
        C.Fence;
        issue ();
        arrive ~expect:16 "t";
        await "t";
        read;
        C.Exit;
      ]
  in
  equal "negative transient transaction balance allowed" "verified"
    (string "verdict" report)

let accounting () =
  let report =
    run
      [
        C.Initialize ("b", 1);
        C.Expect ("b", 8);
        issue ();
        arrive "t";
        await "t";
        read;
        C.Exit;
      ]
  in
  equal "closed-program imbalance" "violation"
    (string "protocol_validity" report);
  equal "blocked accounting" "blocked_by_transaction_balance"
    (string "progress" report);
  equal "unreachable read not reported as race" "unknown"
    (property "memory_ordering" report)

let blocked_prefix () =
  let report =
    run
      (prefix ()
      @ [
          C.Initialize ("other", 1);
          read;
          C.Observe
            {
              object_id = "other";
              selector = C.Parity 0;
              blocking = true;
              acquire = true;
            };
          C.Exit;
        ])
  in
  equal "earlier race survives blocked suffix" "violation"
    (property "memory_ordering" report);
  equal "blocking remains explicit" "blocked_by_arrivals"
    (string "progress" report)

let old_lifetime () =
  let report =
    run
      [
        C.Initialize ("b", 1);
        arrive "old";
        await "old";
        C.Invalidate "b";
        C.Initialize ("b", 1);
        await "old";
        C.Exit;
      ]
  in
  equal "old lifetime token rejected" "violation"
    (string "protocol_validity" report)

let declaration_lifetime () =
  let report = run (prefix ~instant:true () @ [ read; await "t"; C.Exit ]) in
  equal "declared instantaneous destination changes judgment" "verified"
    (string "verdict" report)

let declaration_units () =
  let report = run (prefix ~units:1 () @ [ await "t"; read; C.Exit ]) in
  equal "declared completion units affect accounting" "transaction_accounting"
    (string "diagnostic_class" report)

let successful_ignored_poll () =
  let report =
    run
      [
        C.Initialize ("b", 1);
        arrive "first";
        C.Observe
          {
            object_id = "b";
            selector = C.Token "first";
            blocking = false;
            acquire = true;
          };
        arrive "second";
        await "second";
        C.Exit;
      ]
  in
  equal "actual poll success observes phase" "verified"
    (string "verdict" report)

let nonexistent_previous_phase () =
  let report =
    run
      [
        C.Initialize ("b", 1);
        C.Observe
          {
            object_id = "b";
            selector = C.Parity 1;
            blocking = false;
            acquire = true;
          };
        C.Exit;
      ]
  in
  equal "initial lifetime has no previous phase" "violation"
    (string "protocol_validity" report)

let declared_phase_limit () =
  let prefix =
    [
      C.Initialize ("b", 1);
      C.Expect ("b", 32);
      issue ();
      issue ~id:"second" ~destination:(footprint "dst2" 0 16) ();
      arrive "both";
    ]
  in
  let events = prefix @ [ await "both"; read; C.Exit ] in
  let limited = run events in
  equal "two disjoint copies exceed declared one-copy profile" "unknown"
    (string "verdict" limited);
  equal "profile excess is not a protocol violation" "unsupported"
    (string "diagnostic_class" limited);
  let supported = run ~max_copies_per_phase:2 events in
  equal "same safe program within two-copy profile" "verified"
    (string "verdict" supported);
  let blocked =
    run
      (prefix
      @ [
          C.Initialize ("other", 1);
          C.Observe
            {
              object_id = "other";
              selector = C.Parity 0;
              blocking = true;
              acquire = true;
            };
          C.Exit;
        ])
  in
  equal "blocked suffix cannot erase unsupported prefix" "unsupported"
    (string "diagnostic_class" blocked)

let () =
  Alcotest.run "counted completion primitives"
    [
      ( "symbolic timings",
        List.map
          (fun (name, test) -> Alcotest.test_case name `Quick test)
          [
            ("safe", safe);
            ("missing wait", missing_wait);
            ("signed count", signed_completion);
            ("accounting", accounting);
            ("prefix reachability", blocked_prefix);
            ("object lifetime", old_lifetime);
            ("declared lifetime", declaration_lifetime);
            ("declared units", declaration_units);
            ("successful ignored poll", successful_ignored_poll);
            ("nonexistent previous phase", nonexistent_previous_phase);
            ("declared copies per phase", declared_phase_limit);
          ] );
    ]
