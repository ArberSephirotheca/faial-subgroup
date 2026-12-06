(* Named target guarantees. Each default guarantee must matter for at least one
   legal model (withdrawing it alone breaks the proof), and each withheld
   guarantee must be what at least one fault model relies on (granting it alone
   hides the fault). Defaults must leave existing verdicts unchanged. *)
module G = Drf.Async_guarantee
module P = Drf.Async_protocol
module K = Drf.Async_contract
module C = Drf.Counted_protocol
module E = Protocols.Exp
module U = Yojson.Basic.Util

let check label expected actual = Alcotest.(check string) label expected actual
let verdict j = U.member "verdict" j |> U.to_string

let property name j =
  U.member "properties" j |> U.to_list
  |> List.find (fun p -> U.member "name" p = `String name)
  |> verdict

let without g = List.filter (( <> ) g) G.defaults
let with_ g = G.normalize (g :: G.defaults)

let names j key =
  U.member "guarantees" j |> U.member key |> U.to_list |> List.map U.to_string

(* Schema 1: two actors copy into a shared tile, wait, barrier, then read the
   other actor's slot. Legal; also reused with global generic accesses. *)
let supplied
    ?(resources =
      {|{"name":"input","space":"global","bytes":"16"},
                 {"name":"tile","space":"shared","bytes":"16"}|})
    events =
  Yojson.Basic.from_string
    (Printf.sprintf
       {|{"schema_version":1,"contract":"faial.async-copy.v1",
          "parameters":{},"actors":2,"resources":[%s],"events":[%s],
          "exit":"10","timeout_ms":3000}|}
       resources events)

let handoff =
  supplied
    {|{"id":"copy","kind":"issue","iterations":"1","guard":"true","time":"0",
        "source":{"resource":"input","offset":"4*t","bytes":4},
        "destination":{"resource":"tile","offset":"4*t","bytes":4}},
      {"id":"wait","kind":"await","iterations":"1","guard":"true","time":"1",
        "issue":"copy","through":"0"},
      {"id":"ready","kind":"barrier","iterations":"1","guard":"true","time":"2"},
      {"id":"consume","kind":"read","iterations":"1","guard":"true","time":"3",
        "access":{"resource":"tile","offset":"4*(1-t)","bytes":4}}|}

(* Generic global write, CTA barrier, then the other actor's read. The core
   withholds barrier ordering for global memory. *)
let global_handoff =
  supplied ~resources:{|{"name":"input","space":"global","bytes":"16"}|}
    {|{"id":"produce","kind":"write","iterations":"1","guard":"true","time":"0",
        "access":{"resource":"input","offset":"4*t","bytes":4}},
      {"id":"ready","kind":"barrier","iterations":"1","guard":"true","time":"1"},
      {"id":"consume","kind":"read","iterations":"1","guard":"true","time":"2",
        "access":{"resource":"input","offset":"4*(1-t)","bytes":4}}|}

let supplied_memory guarantees model =
  P.verify_json ~guarantees model |> property "memory_ordering"

(* Schema 2: an async-proxy bulk copy reads a shared tile (released at the
   source_read milestone) and writes global output (released at completion). *)
let bulk_contract =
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

let bulk ops =
  let ops = ops @ [ "bulk_commit"; "wait_full" ] in
  let event i kind =
    let kind, extra =
      match kind with
      | "bulk_copy" ->
          ( kind,
            {|,"source":{"resource":"tile","offset":"0","bytes":16},
               "destination":{"resource":"output","offset":"0","bytes":16}|}
          )
      | "wait_read" | "wait_full" -> (kind, {|,"pending":0|})
      | "write_tile" ->
          ("write", {|,"access":{"resource":"tile","offset":"0","bytes":16}|})
      | _ -> (kind, "")
    in
    Printf.sprintf
      {|{"id":"event_%d","kind":"%s","iterations":"1","guard":"true","time":"%d"%s}|}
      i kind i extra
  in
  Yojson.Basic.from_string
    (Printf.sprintf
       {|{"schema_version":1,"contract":"bulk_milestones","parameters":{},
          "actors":1,"resources":[
            {"name":"tile","space":"shared","bytes":"256"},
            {"name":"output","space":"global","bytes":"256"}],
          "events":[%s],"exit":"%d","timeout_ms":3000}|}
       (String.concat "," (List.mapi event ops))
       (List.length ops + 1))

let bulk_memory guarantees ops =
  K.verify_json ~guarantees ~contract:bulk_contract (bulk ops)
  |> U.member "candidate" |> U.member "result" |> property "memory_ordering"

(* Schema 3: one mbarrier phase guards an async-proxy copy into shared dst. *)
let counted ?(acquire = true) ?(before = []) () =
  let footprint resource bytes : P.footprint =
    { resource; offset = E.Num 0; bytes }
  in
  let resource name shared extent : P.resource =
    { name; shared; extent = E.Num extent }
  in
  C.
    {
      resources =
        [ resource "src" false 16; resource "dst" true 16; resource "b" true 8 ];
      events =
        [ Initialize ("b", 1); Expect ("b", 16) ]
        @ before
        @ [
            Issue
              {
                id = "copy";
                object_id = "b";
                units = 16;
                async_proxy = true;
                effects =
                  [
                    {
                      P.footprint = footprint "src" 16;
                      write = false;
                      lifetime = P.Until P.Complete;
                    };
                    {
                      P.footprint = footprint "dst" 16;
                      write = true;
                      lifetime = P.Until P.Complete;
                    };
                  ];
              };
            Arrive { object_id = "b"; count = 1; expect = 0; token = "t" };
            Observe
              {
                object_id = "b";
                selector = Token "t";
                blocking = true;
                acquire;
              };
            Read (footprint "dst" 4);
            Exit;
          ];
      timeout_ms = 10_000;
      count_limit = 1_048_575;
      max_copies_per_phase = 1;
    }

let counted_memory guarantees request =
  C.verify_request ~guarantees ~contract:"test_counted"
    ~protocol_premise:"Declared test effects" request
  |> property "memory_ordering"

let write_dst : C.operation =
  Write { resource = "dst"; offset = E.Num 0; bytes = 4 }

(* A default guarantee is switched off, a withheld one is switched on; either
   way the memory verdict must change from [default] to [changed]. *)
let flips name ~default ~changed run =
  let g = Option.get (G.of_name name) in
  let switched = if List.mem g G.withheld then with_ g else without g in
  check (name ^ " under defaults") default (run G.defaults);
  check (name ^ " when switched") changed (run switched)

let needed () =
  let each name run = flips name ~default:"verified" ~changed:"violation" run in
  each "barrier.orders_shared" (fun g -> supplied_memory g handoff);
  each "await.completes_token" (fun g -> supplied_memory g handoff);
  each "group.wait_completes_older" (fun g ->
      bulk_memory g [ "bulk_copy"; "bulk_commit"; "wait_read"; "write_tile" ]);
  each "completion.implies_milestones" (fun g ->
      bulk_memory g [ "bulk_copy"; "bulk_commit"; "wait_full"; "write_tile" ]);
  each "proxy.fence_generic_to_async" (fun g ->
      bulk_memory g [ "write_tile"; "proxy_fence"; "bulk_copy" ]);
  each "proxy.completion_async_to_generic" (fun g ->
      bulk_memory g [ "bulk_copy"; "bulk_commit"; "wait_read"; "write_tile" ]);
  each "mbarrier.acquire_wait_publishes" (fun g ->
      counted_memory g (counted ()));
  (* The two proxy rules apply to the counted core too. *)
  check "counted fence rule" "violation"
    (counted_memory
       (without G.Proxy_fence_generic_to_async)
       (counted ~before:[ write_dst; Fence ] ()));
  check "counted fence rule default" "verified"
    (counted_memory G.defaults (counted ~before:[ write_dst; Fence ] ()));
  check "counted completion visibility" "violation"
    (counted_memory (without G.Proxy_completion_async_to_generic) (counted ()))

let withheld () =
  let each name run = flips name ~default:"violation" ~changed:"verified" run in
  each "barrier.orders_global" (fun g -> supplied_memory g global_handoff);
  each "proxy.po_generic_to_async" (fun g ->
      bulk_memory g [ "proxy_fence"; "write_tile"; "bulk_copy" ]);
  each "mbarrier.relaxed_wait_publishes" (fun g ->
      counted_memory g (counted ~acquire:false ()));
  check "counted po rule" "verified"
    (counted_memory
       (with_ G.Proxy_po_generic_to_async)
       (counted ~before:[ Fence; write_dst ] ()));
  check "counted po rule default" "violation"
    (counted_memory G.defaults (counted ~before:[ Fence; write_dst ] ()))

(* Every guarantee has a case above, so a new guarantee needs a new case. *)
let covered () =
  List.iter
    (fun g ->
      Alcotest.(check bool)
        (G.name g ^ " round-trips")
        true
        (G.of_name (G.name g) = Some g))
    G.all;
  Alcotest.(check int) "guarantee count" 10 (List.length G.all)

let parse () =
  let ok s = G.of_json (Yojson.Basic.from_string s) in
  let fails label s =
    Alcotest.(check bool) label true (Result.is_error (ok s))
  in
  Alcotest.(check bool) "empty object is default" true (ok "{}" = Ok G.defaults);
  Alcotest.(check bool)
    "disable one" true
    (ok {|{"disable":["barrier.orders_shared"]}|}
    = Ok (without G.Barrier_orders_shared));
  Alcotest.(check bool)
    "enable one" true
    (ok {|{"enable":["barrier.orders_global"]}|}
    = Ok (with_ G.Barrier_orders_global));
  fails "unknown name" {|{"disable":["barrier.orders_everything"]}|};
  fails "disable withheld" {|{"disable":["barrier.orders_global"]}|};
  fails "enable default" {|{"enable":["barrier.orders_shared"]}|};
  fails "duplicate name"
    {|{"disable":["barrier.orders_shared","barrier.orders_shared"]}|};
  fails "unexpected key" {|{"grant":[]}|};
  fails "not an object" {|[]|};
  Alcotest.(check bool)
    "defaults have no premise" true
    (G.premise G.defaults = None)

let report () =
  let default = P.verify_json handoff in
  Alcotest.(check (list string))
    "default report grants defaults"
    (List.map G.name G.defaults)
    (names default "granted");
  Alcotest.(check (list string))
    "nothing disabled" [] (names default "disabled");
  let changed =
    P.verify_json ~guarantees:(without G.Await_completes_token) handoff
  in
  Alcotest.(check (list string))
    "disabled is reported"
    [ "await.completes_token" ]
    (names changed "disabled");
  Alcotest.(check bool)
    "premise names the withdrawn rule" true
    (U.member "premises" changed
    |> U.to_list |> List.map U.to_string
    |> List.exists (fun s ->
        String.starts_with ~prefix:"Non-default target guarantees" s))

(* Non-vacuity evidence. Without the option, reports carry no reachability
   field, so default outputs are unchanged. With it, an access that no
   execution reaches is reported as unreachable, and withdrawing or adding
   guarantees never changes reachability: guarantees decide which pairs are
   ordered, not which executions exist. *)
let reach_of j =
  U.member "reachability" j |> U.member "events" |> U.to_list
  |> List.map (fun e ->
      (U.member "event" e |> U.to_string, U.member "status" e |> U.to_string))

let reach_list = Alcotest.(list (pair string string))

(* The counted fixture without its arrival, observed by parity: the phase
   never completes, so the wait never returns and the read is never reached. *)
let blocked () =
  let r = counted () in
  {
    r with
    C.events =
      List.filter_map
        (function
          | C.Arrive _ -> None
          | C.Observe o -> Some (C.Observe { o with selector = C.Parity 0 })
          | op -> Some op)
        r.C.events;
  }

let counted_report ?reachability guarantees request =
  C.verify_request ~guarantees ?reachability ~contract:"test_counted"
    ~protocol_premise:"Declared test effects" request

let reachability () =
  Alcotest.(check bool)
    "no reachability field unless requested" true
    (U.member "reachability" (P.verify_json handoff) = `Null);
  let guarded =
    supplied
      {|{"id":"copy","kind":"issue","iterations":"1","guard":"true","time":"0",
          "source":{"resource":"input","offset":"4*t","bytes":4},
          "destination":{"resource":"tile","offset":"4*t","bytes":4}},
        {"id":"wait","kind":"await","iterations":"1","guard":"true","time":"1",
          "issue":"copy","through":"0"},
        {"id":"ready","kind":"barrier","iterations":"1","guard":"true","time":"2"},
        {"id":"consume","kind":"read","iterations":"1","guard":"true","time":"3",
          "access":{"resource":"tile","offset":"4*(1-t)","bytes":4}},
        {"id":"never","kind":"read","iterations":"1","guard":"false","time":"4",
          "access":{"resource":"tile","offset":"0","bytes":4}}|}
  in
  List.iter
    (fun g ->
      Alcotest.check reach_list "async reachability"
        [
          ("copy", "reachable");
          ("consume", "reachable");
          ("never", "unreachable");
        ]
        (reach_of (P.verify_json ~guarantees:g ~reachability:true guarded)))
    [ G.defaults; []; G.all ];
  let stuck = counted_report ~reachability:true G.defaults (blocked ()) in
  check "wait never returns" "blocked_by_arrivals"
    (U.member "progress" stuck |> U.to_string);
  Alcotest.check reach_list "read after a blocked wait"
    [ ("copy", "reachable"); ("event_4", "unreachable") ]
    (reach_of stuck);
  List.iter
    (fun request ->
      let base =
        reach_of (counted_report ~reachability:true G.defaults request)
      in
      List.iter
        (fun g ->
          Alcotest.check reach_list "counted reachability ignores guarantees"
            base
            (reach_of (counted_report ~reachability:true g request)))
        [ []; G.all ])
    [ counted (); blocked () ]

let () =
  Alcotest.run "async guarantees"
    [
      ( "guarantees",
        [
          Alcotest.test_case "names" `Quick covered;
          Alcotest.test_case "parse" `Quick parse;
          Alcotest.test_case "report" `Quick report;
          Alcotest.test_case "each default is needed somewhere" `Quick needed;
          Alcotest.test_case "each withheld hides a fault" `Quick withheld;
          Alcotest.test_case "reachability" `Quick reachability;
        ] );
    ]
