(* Named target guarantees for the async and counted cores. Each guarantee is a
   rule a core may use to conclude that an effect is ordered before, released
   to or visible to a later access. Withdrawing one checks the same kernel
   against a weaker target with more executions, so it can only turn a verified
   property into a violation or Unknown. Defaults reproduce the cores' fixed
   rules; withheld guarantees are rules the cores deliberately do not grant.

   Guarantees change only which pairs are ordered, never which executions
   exist. Progress rules (an mbarrier phase completes when its counts reach
   zero; a copy's completion decrements its transaction count) change which
   waits can return, so they stay fixed here. Obligations such as bounds,
   participation, finalization and mbarrier accounting are properties of the
   kernel, not guarantees of the target. *)

type t =
  | Barrier_orders_shared
  | Barrier_orders_global
  | Group_wait_completes_older
  | Await_completes_token
  | Completion_implies_milestones
  | Proxy_fence_generic_to_async
  | Proxy_po_generic_to_async
  | Proxy_completion_async_to_generic
  | Mbarrier_acquire_wait_publishes
  | Mbarrier_relaxed_wait_publishes

let all =
  [
    Barrier_orders_shared;
    Barrier_orders_global;
    Group_wait_completes_older;
    Await_completes_token;
    Completion_implies_milestones;
    Proxy_fence_generic_to_async;
    Proxy_po_generic_to_async;
    Proxy_completion_async_to_generic;
    Mbarrier_acquire_wait_publishes;
    Mbarrier_relaxed_wait_publishes;
  ]

let name = function
  | Barrier_orders_shared -> "barrier.orders_shared"
  | Barrier_orders_global -> "barrier.orders_global"
  | Group_wait_completes_older -> "group.wait_completes_older"
  | Await_completes_token -> "await.completes_token"
  | Completion_implies_milestones -> "completion.implies_milestones"
  | Proxy_fence_generic_to_async -> "proxy.fence_generic_to_async"
  | Proxy_po_generic_to_async -> "proxy.po_generic_to_async"
  | Proxy_completion_async_to_generic -> "proxy.completion_async_to_generic"
  | Mbarrier_acquire_wait_publishes -> "mbarrier.acquire_wait_publishes"
  | Mbarrier_relaxed_wait_publishes -> "mbarrier.relaxed_wait_publishes"

let withheld =
  [
    Barrier_orders_global;
    Proxy_po_generic_to_async;
    Mbarrier_relaxed_wait_publishes;
  ]

(* A set is the list of granted guarantees in [all] order. *)
type set = t list

let normalize granted = List.filter (fun g -> List.mem g granted) all
let defaults = List.filter (fun g -> not (List.mem g withheld)) all
let granted (set : set) g = List.mem g set
let is_default (set : set) = normalize set = defaults
let of_name s = List.find_opt (fun g -> name g = s) all

(* Only {"disable": [...], "enable": [...]}, both optional. Disabling a
   withheld guarantee or enabling a default one is rejected rather than
   ignored, so a misspelled or misplaced name cannot silently leave the
   default semantics in place. *)
let of_json (j : Yojson.Basic.t) : (set, string) result =
  let ( let* ) = Result.bind in
  let names key fields =
    match List.assoc_opt key fields with
    | None -> Ok []
    | Some (`List xs) ->
        List.fold_left
          (fun acc x ->
            let* acc = acc in
            match x with
            | `String s -> (
                match of_name s with
                | Some g when List.mem g acc ->
                    Error ("Duplicate guarantee " ^ s)
                | Some g -> Ok (acc @ [ g ])
                | None -> Error ("Unknown guarantee " ^ s))
            | _ -> Error "Guarantee names must be strings")
          (Ok []) xs
    | Some _ -> Error ("Expected a list of guarantee names for " ^ key)
  in
  match j with
  | `Assoc fields ->
      let* () =
        match
          List.find_opt
            (fun (k, _) -> not (List.mem k [ "disable"; "enable" ]))
            fields
        with
        | Some (k, _) -> Error ("Unexpected guarantee key " ^ k)
        | None ->
            let keys = List.map fst fields in
            if
              List.length keys
              <> List.length (List.sort_uniq String.compare keys)
            then Error "Duplicate guarantee key"
            else Ok ()
      in
      let* disable = names "disable" fields in
      let* enable = names "enable" fields in
      let* () =
        match List.find_opt (fun g -> List.mem g withheld) disable with
        | Some g ->
            Error (name g ^ " is withheld by default; nothing to disable")
        | None -> Ok ()
      in
      let* () =
        match List.find_opt (fun g -> not (List.mem g withheld)) enable with
        | Some g -> Error (name g ^ " is granted by default; nothing to enable")
        | None -> Ok ()
      in
      Ok
        (normalize
           (List.filter (fun g -> not (List.mem g disable)) defaults @ enable))
  | _ -> Error "Guarantees must be an object"

let to_json (set : set) : Yojson.Basic.t =
  let set = normalize set in
  let strings xs = `List (List.map (fun g -> `String (name g)) xs) in
  `Assoc
    [
      ("granted", strings set);
      ("disabled", strings (List.filter (fun g -> not (granted set g)) defaults));
      ("enabled", strings (List.filter (granted set) withheld));
    ]

(* Appended to a report's protocol premise when the set is not the default,
   so the premise text never claims a rule the check did not use. *)
let premise (set : set) =
  if is_default set then None
  else
    let set = normalize set in
    let names xs = String.concat ", " (List.map name xs) in
    let disabled = List.filter (fun g -> not (granted set g)) defaults
    and enabled = List.filter (granted set) withheld in
    Some
      ("Non-default target guarantees; this premise overrides the rules above: "
      ^ (if disabled = [] then "" else "withdrawn " ^ names disabled)
      ^ (if disabled <> [] && enabled <> [] then "; " else "")
      ^ if enabled = [] then "" else "added " ^ names enabled)
