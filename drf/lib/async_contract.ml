(* Development contract language: operand effects plus a single issuer-local
   commit stream. No callbacks, formulas, verdicts or replacement core rules.
   A well-formed declaration is a hypothesis, not an admitted ISA semantics. *)
module A = Async_protocol

type operand = Source | Destination
type operand_effect = { operand : operand; write : bool; lifetime : A.lifetime }
type wait = { name : string; retain : int option; completes : A.completion }

type t = {
  id : string;
  issue : string;
  source_shared : bool;
  destination_shared : bool;
  async_proxy : bool;
  effects : operand_effect list;
  commit : string;
  waits : wait list;
}

let space = function
  | `String "global" -> false
  | `String "shared" -> true
  | _ -> A.reject "Contract spaces must be global or shared"

let parse declaration =
  let version = A.integer (A.field "schema_version" (A.assoc declaration)) in
  if version <> 1 && version <> 2 then
    A.reject "Unsupported contract language version";
  let fields =
    A.keys
      ([ "schema_version"; "id"; "issue"; "commit" ]
      @ if version = 1 then [ "wait" ] else [ "milestones"; "waits" ])
      declaration
  in
  let milestones =
    if version = 1 then []
    else A.list (A.field "milestones" fields) |> List.map A.name
  in
  if List.length milestones > 2 then A.reject "At most two named milestones";
  if
    List.length milestones
    <> List.length (List.sort_uniq String.compare milestones)
  then A.reject "Duplicate milestone";
  if List.exists (fun n -> List.mem n [ "issue"; "completion" ]) milestones then
    A.reject "Milestone cannot replace issue or full completion";
  let completion value =
    match A.string value with
    | "completion" -> A.Complete
    | n when List.mem n milestones -> A.Milestone n
    | _ -> A.reject "Completion must be full completion or a declared milestone"
  in
  let issue =
    A.keys
      ([ "name"; "source_space"; "destination_space"; "effects" ]
      @ if version = 1 then [] else [ "proxy" ])
      (A.field "issue" fields)
  in
  let effects =
    A.list (A.field "effects" issue)
    |> List.map (fun value ->
        let e = A.keys [ "operand"; "mode"; "lifetime" ] value in
        let operand =
          match A.string (A.field "operand" e) with
          | "source" -> Source
          | "destination" -> Destination
          | _ -> A.reject "Effect must select source or destination"
        in
        let write =
          match A.string (A.field "mode" e) with
          | "read" -> false
          | "write" -> true
          | _ -> A.reject "Effect mode must be read or write"
        in
        let lifetime =
          match A.field "lifetime" e with
          | `String "issue" -> A.Instant
          | value -> A.Until (completion value)
        in
        { operand; write; lifetime })
  in
  if effects = [] || List.length effects > 2 then
    A.reject "Declare one or two operand effects";
  if
    List.length effects
    <> List.length
         (List.sort_uniq compare (List.map (fun e -> e.operand) effects))
  then A.reject "Duplicate effect operand";
  let commit = A.keys [ "name" ] (A.field "commit" fields) in
  let waits =
    (if version = 1 then [ A.field "wait" fields ]
     else A.list (A.field "waits" fields))
    |> List.map (fun value ->
        let fields =
          A.keys
            ([ "name"; "retain" ] @ if version = 1 then [] else [ "completes" ])
            value
        in
        let retain =
          match A.field "retain" fields with
          | `String "operand" -> None
          | `Int ((0 | 1) as n) -> Some n
          | _ -> A.reject "Wait retention must be operand, 0 or 1"
        in
        {
          name = A.name (A.field "name" fields);
          retain;
          completes =
            (if version = 1 then A.Complete
             else completion (A.field "completes" fields));
        })
  in
  if waits = [] || List.length waits > 4 then
    A.reject "Declare one to four waits";
  if not (List.exists (fun w -> w.completes = A.Complete) waits) then
    A.reject "A full-completion wait is required for operation finalization";
  let async_proxy =
    if version = 1 then false
    else
      match A.string (A.field "proxy" issue) with
      | "generic" -> false
      | "async" -> true
      | _ -> A.reject "Issue proxy must be generic or async"
  in
  let result =
    {
      id = A.name (A.field "id" fields);
      issue = A.name (A.field "name" issue);
      source_shared = space (A.field "source_space" issue);
      destination_shared = space (A.field "destination_space" issue);
      async_proxy;
      effects;
      commit = A.name (A.field "name" commit);
      waits;
    }
  in
  if result.source_shared = result.destination_shared then
    A.reject "Bootstrap copy operands must occupy different memory spaces";
  let names =
    [ result.issue; result.commit ] @ List.map (fun w -> w.name) waits
  in
  if List.length (List.sort_uniq String.compare names) <> List.length names then
    A.reject "Contract instruction names must be distinct";
  if
    List.exists
      (fun n ->
        List.mem n
          [ "read"; "write"; "barrier"; "proxy_fence"; "issue"; "await" ])
      names
  then A.reject "A contract cannot override a builtin or legacy instruction";
  result

let lower contract model =
  let fields = A.assoc model in
  let declared = A.assoc (A.field "parameters" fields) in
  let parameters = List.map fst declared in
  (* Operands follow the model's declared arithmetic, as in A.validate_request. *)
  let nonlinear = A.parse_arithmetic fields in
  let positive =
    List.filter_map
      (fun (n, j) ->
        match List.assoc_opt "min" (A.assoc j) with
        | Some (`Int lo) when lo >= 1 -> Some n
        | _ -> None)
      declared
  in
  let resources = A.list (A.field "resources" fields) in
  let operand expected value =
    let f = A.footprint value in
    A.validate_expression ~nonlinear ~positive ("t" :: "g" :: parameters)
      f.offset;
    let allocation =
      List.find_opt
        (fun r -> A.field "name" (A.assoc r) = `String f.resource)
        resources
    in
    (match allocation with
    | None -> A.reject "Unknown operand allocation"
    | Some r ->
        if space (A.field "space" (A.assoc r)) <> expected then
          A.reject "Operand memory space does not match the contract");
    f
  in
  let operation value =
    let kind = A.string (A.field "kind" (A.assoc value)) in
    let fields extra =
      A.keys ([ "id"; "kind"; "iterations"; "guard"; "time" ] @ extra) value
    in
    if kind = contract.issue then (
      let e = fields [ "source"; "destination" ] in
      let source = operand contract.source_shared (A.field "source" e) in
      let destination =
        operand contract.destination_shared (A.field "destination" e)
      in
      if source.bytes <> destination.bytes then
        A.reject "Copy operands must have equal widths";
      A.Grouped_issue
        {
          async_proxy = contract.async_proxy;
          effects =
            List.map
              (fun memory ->
                let f =
                  match memory.operand with
                  | Source -> source
                  | Destination -> destination
                in
                ({
                   footprint = f;
                   write = memory.write;
                   lifetime = memory.lifetime;
                 }
                  : A.memory_effect))
              contract.effects;
        })
    else if kind = contract.commit then (
      ignore (fields []);
      A.Commit_group)
    else if List.exists (fun w -> w.name = kind) contract.waits then (
      let wait = List.find (fun w -> w.name = kind) contract.waits in
      let e = fields [ "pending" ] in
      let pending = A.integer (A.field "pending" e) in
      if pending <> 0 && pending <> 1 then
        A.reject "Bootstrap supports pending counts 0 and 1 only";
      A.Wait_group (Option.value wait.retain ~default:pending, wait.completes))
    else
      match kind with
      | "read" -> A.Read (A.footprint (A.field "access" (fields [ "access" ])))
      | "write" ->
          A.Write (A.footprint (A.field "access" (fields [ "access" ])))
      | "barrier" ->
          ignore (fields []);
          A.Barrier
      | "proxy_fence" when contract.async_proxy ->
          ignore (fields []);
          A.Proxy_fence
      | _ -> A.reject "Instruction not covered by this candidate contract"
  in
  A.parse ~contract:contract.id ~operation model

let premise =
  "Candidate-declared operand effects; one issuer-local commit stream; waits \
   select the committed prefix older than the retained groups. Full completion \
   implies every declared milestone; a named milestone implies only itself. \
   Only proved full-CTA barriers publish completed shared accesses. \
   Finalization requests no outstanding issued operation at the supplied \
   checkpoint."

let verify_legacy_json ?guarantees ?reachability ~contract:declaration model =
  let wrap ?(protocol_premise = premise) ~category id status result reason =
    match
      A.unknown ?guarantees ~contract:id ~protocol_premise ~category reason
    with
    | `Assoc fields ->
        `Assoc
          (fields
          @ [
              ( "candidate",
                `Assoc
                  ([ ("status", `String status); ("contract", declaration) ]
                  @ match result with None -> [] | Some r -> [ ("result", r) ])
              );
            ])
    | _ -> assert false
  in
  try
    let contract = parse declaration in
    let protocol_premise =
      premise
      ^
      if contract.async_proxy then
        " Async-proxy subset: one actor and 16-byte copies. A proxy_fence \
         represents an unqualified, issuer-local generic/async proxy fence \
         covering global and shared accesses; it does not complete operations. \
         Observed effect completion provides implicit async-to-generic \
         visibility."
      else " Generic-proxy operations; no mixed proxy or mixed queue model."
    in
    let result =
      try
        let request = lower contract model in
        A.verify_request ?guarantees ?reachability ~contract:contract.id
          ~protocol_premise request
      with
      | A.Admission reason ->
          A.unknown ?guarantees ~contract:contract.id ~protocol_premise reason
      | Failure reason | Invalid_argument reason ->
          A.unknown ?guarantees ~contract:contract.id ~protocol_premise
            ("Unsupported candidate model: " ^ reason)
    in
    wrap ~protocol_premise ~category:A.Unadmitted_contract contract.id
      "unadmitted" (Some result)
      "Candidate semantics have not passed independent admission; the nested \
       result is provisional and relative to this exact declaration"
  with
  | A.Admission reason ->
      wrap ~category:A.Invalid_model "invalid_candidate" "invalid" None reason
  | Failure reason | Invalid_argument reason ->
      wrap ~category:A.Invalid_model "invalid_candidate" "invalid" None
        ("Invalid contract: " ^ reason)

let verify_json ?guarantees ?reachability ~contract:declaration model =
  (* Dispatch only on a validated object shape; each language parser checks all
     fields. Existing schemas keep their original typed lowering unchanged. *)
  match
    try List.assoc_opt "schema_version" (A.assoc declaration)
    with A.Admission _ -> None
  with
  | Some (`Int 3) ->
      Counted_contract.verify_json ?guarantees ?reachability
        ~contract:declaration model
  | _ ->
      verify_legacy_json ?guarantees ?reachability ~contract:declaration model
