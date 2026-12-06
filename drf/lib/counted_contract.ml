(* Restricted declarations for the counted-completion core. Instruction names,
   operand effects and completion units are data. The core owns object lifetime,
   generation, accounting, reachability, conflicts and finalization rules. *)
module A = Async_protocol
module C = Counted_protocol

type operand_effect = { source : bool; write : bool; lifetime : A.lifetime }

type t = {
  id : string;
  issue : string;
  source_shared : bool;
  destination_shared : bool;
  async_proxy : bool;
  byte_units : bool;
  count_limit : int;
  effects : operand_effect list;
  initialize : string;
  invalidate : string;
  expect : string;
  arrive : string;
  arrive_expect : string;
  poll : string;
  await : string;
}

let space = function
  | `String "global" -> false
  | `String "shared::cta" -> true
  | _ -> A.reject "Counted profile supports global and shared::cta storage"

let choose value pairs reason =
  match List.assoc_opt (A.string value) pairs with
  | Some value -> value
  | None -> A.reject reason

let parse declaration =
  let fields =
    A.keys [ "schema_version"; "id"; "issue"; "object"; "observe" ] declaration
  in
  if A.integer (A.field "schema_version" fields) <> 3 then
    A.reject "Expected contract schema3";
  let issue =
    A.keys
      [
        "name";
        "source_space";
        "destination_space";
        "proxy";
        "completion_units";
        "effects";
      ]
      (A.field "issue" fields)
  in
  let object_ =
    A.keys
      [
        "initialize";
        "invalidate";
        "expect";
        "arrive";
        "arrive_expect";
        "count_limit";
      ]
      (A.field "object" fields)
  in
  let observe = A.keys [ "poll"; "await" ] (A.field "observe" fields) in
  let effects =
    A.list (A.field "effects" issue)
    |> List.map (fun value ->
        let f = A.keys [ "operand"; "mode"; "lifetime" ] value in
        {
          source =
            choose (A.field "operand" f)
              [ ("source", true); ("destination", false) ]
              "Effect must select source or destination";
          write =
            choose (A.field "mode" f)
              [ ("read", false); ("write", true) ]
              "Unsupported effect mode";
          lifetime =
            choose (A.field "lifetime" f)
              [ ("issue", A.Instant); ("completion", A.Until A.Complete) ]
              "Unsupported counted effect lifetime";
        })
  in
  if
    effects = []
    || List.length effects > 2
    || List.length effects
       <> List.length
            (List.sort_uniq Bool.compare (List.map (fun e -> e.source) effects))
  then A.reject "Declare one or two distinct operand effects";
  let name k fs = A.name (A.field k fs) in
  let result =
    {
      id = name "id" fields;
      issue = name "name" issue;
      source_shared = space (A.field "source_space" issue);
      destination_shared = space (A.field "destination_space" issue);
      async_proxy =
        choose (A.field "proxy" issue)
          [ ("async", true); ("generic", false) ]
          "Unsupported proxy";
      byte_units =
        choose
          (A.field "completion_units" issue)
          [ ("bytes", true); ("operations", false) ]
          "Completion units must be bytes or operations";
      count_limit = A.integer (A.field "count_limit" object_);
      effects;
      initialize = name "initialize" object_;
      invalidate = name "invalidate" object_;
      expect = name "expect" object_;
      arrive = name "arrive" object_;
      arrive_expect = name "arrive_expect" object_;
      poll = name "poll" observe;
      await = name "await" observe;
    }
  in
  if result.source_shared || not result.destination_shared then
    A.reject "Counted input profile requires global-to-shared copies";
  if result.count_limit < 1 || result.count_limit > 1_048_575 then
    A.reject "Count limit outside development profile";
  let names =
    [
      result.issue;
      result.initialize;
      result.invalidate;
      result.expect;
      result.arrive;
      result.arrive_expect;
      result.poll;
      result.await;
    ]
  in
  if
    List.length names <> List.length (List.sort_uniq String.compare names)
    || List.exists
         (fun n ->
           List.mem n
             [ "generic_read"; "generic_write"; "fence_proxy_async"; "exit" ])
         names
  then
    A.reject
      "Contract names must be distinct and cannot replace core instructions";
  result

let bounded_integer value =
  let n = A.integer value in
  if n < 0 || n > 1_048_575 then
    A.reject "Integer outside counted development profile";
  n

let premise =
  "Development counted-completion declarations; one actor, explicit loop-free \
   event skeleton, fixed integer footprints and counts. Completion timing is \
   symbolic. Named allocations are live, physically disjoint and aligned as \
   supplied; effects cover the entire relevant execution. Global sources are \
   initialized before launch and immutable. A completion signal publishes its \
   completed effects to a matching successful acquire observation; the \
   instruction-to-primitive mapping must justify this release/acquire premise. \
   No native-source extraction, hardware correspondence, numerical \
   correctness, universal progress or contract-relative soundness theorem is \
   established."

let lower contract model =
  let m =
    A.keys [ "schema_version"; "contract"; "program"; "timeout_ms" ] model
  in
  if
    A.integer (A.field "schema_version" m) <> 1
    || A.string (A.field "contract" m) <> contract.id
  then A.reject "Counted model identity mismatch";
  let timeout_ms = A.integer (A.field "timeout_ms" m) in
  if timeout_ms < 1 || timeout_ms > 30_000 then
    A.reject "Timeout must be 1..30000ms";
  let p =
    A.keys [ "schema"; "domain"; "resources"; "events" ] (A.field "program" m)
  in
  if A.string (A.field "schema" p) <> "warpdrf.mbarrier-neutral.v1" then
    A.reject "Unsupported input schema";
  let domain =
    A.keys
      [
        "ctas";
        "actors_per_cta";
        "issuer";
        "copy_bytes";
        "barrier_layout";
        "phase_type";
        "report_mechanism";
        "max_copies_per_barrier_phase";
      ]
      (A.field "domain" p)
  in
  List.iter
    (fun (k, v) ->
      if A.field k domain <> v then A.reject ("Unsupported counted domain: " ^ k))
    [
      ("ctas", `Int 1);
      ("actors_per_cta", `Int 1);
      ("issuer", `Int 0);
      ("copy_bytes", `Int 16);
      ("barrier_layout", `String "v0");
      ("phase_type", `String "primary");
      ("report_mechanism", `String "disabled");
      ("max_copies_per_barrier_phase", `Int 1);
    ];
  let raw_resources = A.list (A.field "resources" p) in
  if raw_resources = [] || List.length raw_resources > 16 then
    A.reject "Resource limit";
  let resources, objects =
    List.split
      (List.map
         (fun value ->
           let fields = A.assoc value in
           let is_object =
             List.assoc_opt "role" fields = Some (`String "mbarrier_storage")
           in
           let shared = space (A.field "space" fields) in
           let fields =
             A.keys
               ([ "id"; "space"; "bytes"; "alignment" ]
               @
               if is_object then [ "role"; "initial_state" ]
               else if shared then []
               else [ "initialized_before_launch"; "immutable_during_kernel" ])
               value
           in
           if
             is_object
             && ((not shared)
                || A.field "initial_state" fields <> `String "uninitialized")
           then
             A.reject "Objects must start uninitialized in local shared storage";
           if
             (not shared)
             && (A.field "initialized_before_launch" fields <> `Bool true
                || A.field "immutable_during_kernel" fields <> `Bool true)
           then
             A.reject
               "Global source initialization/immutability premises required";
           let bytes = bounded_integer (A.field "bytes" fields) in
           let alignment = bounded_integer (A.field "alignment" fields) in
           if
             (alignment < if is_object then 8 else 16)
             || alignment land (alignment - 1) <> 0
             || (is_object && bytes <> 8)
           then A.reject "Unsupported allocation alignment/object storage";
           let name = A.name (A.field "id" fields) in
           ( ({ name; shared; extent = Protocols.Exp.Num bytes } : A.resource),
             if is_object then Some name else None ))
         raw_resources)
  in
  let objects = List.filter_map Fun.id objects in
  if List.length objects > 2 then
    A.reject "At most two objects in development profile";
  let names = List.map (fun (r : A.resource) -> r.name) resources in
  if List.length names <> List.length (List.sort_uniq String.compare names) then
    A.reject "Duplicate resource";
  let resource n =
    match List.find_opt (fun (r : A.resource) -> r.name = n) resources with
    | Some r -> r
    | None -> A.reject "Unknown resource"
  in
  let object_id fields =
    let n = A.name (A.field "barrier" fields) in
    if not (List.mem n objects) then
      A.reject "Object identity must name object storage";
    n
  in
  let footprint name offset bytes =
    let n = A.name name in
    ignore (resource n);
    if List.mem n objects then
      A.reject "Ordinary/copy alias of object storage is outside profile";
    let bytes = A.integer bytes in
    if not (List.mem bytes [ 4; 8; 16 ]) then
      A.reject "Unsupported footprint width";
    ({
       resource = n;
       offset = Protocols.Exp.Num (bounded_integer offset);
       bytes;
     }
      : A.footprint)
  in
  let names_seen = ref [] in
  let unique_operation fields =
    let n = A.name (A.field "operation" fields) in
    if List.mem n !names_seen then A.reject "Duplicate operation identity";
    names_seen := n :: !names_seen;
    n
  in
  let events = A.list (A.field "events" p) in
  if events = [] || List.length events > 64 then
    A.reject "Expected 1..64 explicit events";
  let events =
    List.map
      (fun value ->
        let kind = A.string (A.field "kind" (A.assoc value)) in
        let fields extra = A.keys ("kind" :: extra) value in
        if kind = contract.initialize then (
          let f = fields [ "barrier"; "arrivals"; "layout" ] in
          if A.field "layout" f <> `String "v0" then
            A.reject "Unsupported object layout";
          C.Initialize (object_id f, bounded_integer (A.field "arrivals" f)))
        else if kind = contract.invalidate then
          C.Invalidate (object_id (fields [ "barrier" ]))
        else if kind = contract.expect then
          let f = fields [ "barrier"; "bytes" ] in
          C.Expect (object_id f, bounded_integer (A.field "bytes" f))
        else if kind = contract.arrive || kind = contract.arrive_expect then (
          let combined = kind = contract.arrive_expect in
          let f =
            fields
              [
                "barrier";
                (if combined then "bytes" else "count");
                "token";
                "semantics";
                "scope";
              ]
          in
          if
            A.field "semantics" f <> `String "release"
            || A.field "scope" f <> `String "cta"
          then A.reject "Only local release arrivals in counted profile";
          C.Arrive
            {
              object_id = object_id f;
              count =
                (if combined then 1 else bounded_integer (A.field "count" f));
              expect =
                (if combined then bounded_integer (A.field "bytes" f) else 0);
              token = A.name (A.field "token" f);
            })
        else if kind = contract.issue then (
          let f =
            fields
              [
                "operation";
                "barrier";
                "source";
                "destination";
                "source_offset";
                "destination_offset";
                "bytes";
              ]
          in
          let source =
            footprint (A.field "source" f)
              (A.field "source_offset" f)
              (A.field "bytes" f)
          in
          let destination =
            footprint (A.field "destination" f)
              (A.field "destination_offset" f)
              (A.field "bytes" f)
          in
          if
            source.bytes <> 16
            || (resource source.resource).shared <> contract.source_shared
            || (resource destination.resource).shared
               <> contract.destination_shared
          then A.reject "Copy operand profile mismatch";
          C.Issue
            {
              id = unique_operation f;
              object_id = object_id f;
              units = (if contract.byte_units then source.bytes else 1);
              async_proxy = contract.async_proxy;
              effects =
                List.map
                  (fun eff ->
                    ({
                       A.footprint =
                         (if eff.source then source else destination);
                       write = eff.write;
                       lifetime = eff.lifetime;
                     }
                      : A.memory_effect))
                  contract.effects;
            })
        else if kind = contract.poll || kind = contract.await then (
          let blocking = kind = contract.await in
          let f =
            fields
              ([ "barrier"; "selector"; "semantics"; "scope" ]
              @ if blocking then [] else [ "predicate"; "predicate_use" ])
          in
          if
            A.field "semantics" f <> `String "acquire"
            || A.field "scope" f <> `String "cta"
          then A.reject "Only local acquire observations in counted profile";
          if not blocking then (
            ignore (A.name (A.field "predicate" f));
            if A.field "predicate_use" f <> `String "ignored" then
              A.reject "Poll predicate control must be explicit await_success");
          let selector =
            match A.assoc (A.field "selector" f) with
            | [ ("token", token) ] -> C.Token (A.name token)
            | [ ("parity", value) ] ->
                let v = A.integer value in
                if v <> 0 && v <> 1 then A.reject "Parity must be0/1";
                C.Parity v
            | _ -> A.reject "Selector must be exactly a token or parity"
          in
          C.Observe
            { object_id = object_id f; selector; blocking; acquire = true })
        else
          match kind with
          | "generic_read" | "generic_write" ->
              let f = fields [ "resource"; "offset"; "bytes" ] in
              let access =
                footprint (A.field "resource" f) (A.field "offset" f)
                  (A.field "bytes" f)
              in
              if kind = "generic_write" then (
                if not (resource access.resource).shared then
                  A.reject "Write contradicts immutable global-source premise";
                C.Write access)
              else C.Read access
          | "fence_proxy_async" ->
              let f = fields [ "space" ] in
              if A.field "space" f <> `String "shared::cta" then
                A.reject "Only local shared proxy fence supported";
              C.Fence
          | "exit" ->
              ignore (fields []);
              C.Exit
          | _ -> A.reject "Instruction outside counted declaration")
      events
  in
  (match List.rev events with
  | C.Exit :: rest when not (List.mem C.Exit rest) -> ()
  | _ -> A.reject "Program requires one final exit");
  ({
     C.resources;
     events;
     timeout_ms;
     count_limit = contract.count_limit;
     max_copies_per_phase = 1;
   }
    : C.request)

let verify_json ?guarantees ?reachability ~contract:declaration model =
  let wrap id status result category reason =
    match
      A.unknown ?guarantees ~contract:id ~protocol_premise:premise ~category
        reason
    with
    | `Assoc fields ->
        `Assoc
          (fields
          @ [
              ( "candidate",
                `Assoc
                  ([ ("status", `String status); ("contract", declaration) ]
                  @
                  match result with
                  | None -> []
                  | Some result -> [ ("result", result) ]) );
            ])
    | _ -> assert false
  in
  try
    let contract = parse declaration in
    let result =
      try
        C.verify_request ?guarantees ?reachability ~contract:contract.id
          ~protocol_premise:premise (lower contract model)
      with A.Admission reason ->
        C.unknown ?guarantees ~contract:contract.id ~protocol_premise:premise
          reason
    in
    wrap contract.id "unadmitted" (Some result) A.Unadmitted_contract
      "Candidate counted semantics require independent admission; nested \
       judgments are provisional"
  with A.Admission reason ->
    wrap "invalid_candidate" "invalid" None A.Invalid_model reason
