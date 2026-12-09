open Stage0

module Mode = struct
  type t = Arrive | Wait | ArriveAndWait | ArriveAndDrop

  let to_string : t -> string = function
    | Arrive -> "arrive"
    | Wait -> "wait"
    | ArriveAndWait -> "arrive_and_wait"
    | ArriveAndDrop -> "arrive_and_drop"
end

(* A barrier is identified by a numeric expression [id] — the slot
   threads synchronise on — plus a [mode] and an optional [participants]
   count. All barriers live in one numeric id space; PTX named slots
   are concrete integers 0..15, [__syncthreads] is slot 0, and
   user-declared [cuda::barrier] objects are symbolic variables that
   the analysis can constrain to be disjoint from those slots.
   - [__syncthreads]: [id = Num 0], [participants = None].
   - PTX [bar.sync N[, M]]: [id = Num N] (or the resolved placeholder),
     [participants = M].
   - [cuda::barrier foo]: [id = Var foo].
   - [cuda::barrier foo[i]]: [id = Var foo + i]. *)
type t = {
  mode : Mode.t;
  id : Exp.nexp;
  participants : Exp.nexp option;
  loc : Location.t option;
  (* What the statement is for the participation check, when it is one of
     its points: see [warp_site] and [warp_escape]. *)
  site : point option;
}

and point = Site of site | Escape of escape | Rejoin of int

(* A warp site: a point that every thread of a warp must reach together,
   [__syncwarp] or a warp collective ([__shfl_sync], [__ballot_sync], a WMMA
   operation). [full_mask] says whether its participation mask is known to
   name the whole warp (a collective without a mask argument has one). *)
and site = { operation : string; full_mask : bool }

(* A point where a thread leaves the code that follows it: [Return] leaves
   the kernel, [Break] the innermost loop, [Continue] the iteration of the
   innermost loop. [Leave n] is a [return] in a helper function: the thread
   leaves the code of that call, up to the point [Rejoin n] at its end. A
   thread that leaves is absent from the warp sites that it does not run,
   so the participation check must know where threads can leave. [Goto] is
   a [goto]: the protocol does not have the jump, so the check cannot say
   which code a thread runs after it. *)
and escape = Return | Break | Continue | Leave of int | Goto

let escape_to_string : escape -> string = function
  | Return -> "return"
  | Break -> "break"
  | Continue -> "continue"
  | Leave _ -> "helper return"
  | Goto -> "goto"

let syncthreads_id : Exp.nexp = Exp.Num 0

let map (f : Exp.nexp -> Exp.nexp) (s : t) : t =
  { s with id = f s.id; participants = Option.map f s.participants }

let syncthreads ?loc () : t =
  {
    mode = Mode.ArriveAndWait;
    id = syncthreads_id;
    participants = None;
    loc;
    site = None;
  }

let is_syncthreads (s : t) : bool =
  s.mode = Mode.ArriveAndWait
  && s.id = syncthreads_id
  && s.participants = None

(* A full-mask [__syncwarp] orders the threads of one warp only, so it is
   not a block barrier. It appears only in the loop protocol of a subgroup
   kernel, on the reserved slot -1, and that analysis checks same-warp
   pairs with it and the other pairs without it. *)
let syncwarp_id : Exp.nexp = Exp.Num (-1)

let syncwarp ?loc () : t =
  {
    mode = Mode.ArriveAndWait;
    id = syncwarp_id;
    participants = None;
    loc;
    site = Some (Site { operation = "__syncwarp"; full_mask = true });
  }

let is_syncwarp (s : t) : bool =
  s.mode = Mode.ArriveAndWait && s.id = syncwarp_id && s.participants = None

(* A warp site that orders nothing: a collective, or a [__syncwarp] whose
   mask is not known to be full. It is on the reserved slot -2 and exists
   only in the protocol that the participation check reads; no memory
   analysis sees it. *)
let warp_site_id : Exp.nexp = Exp.Num (-2)

let warp_site ?loc ~(operation : string) ~(full_mask : bool) () : t =
  {
    mode = Mode.Arrive;
    id = warp_site_id;
    participants = None;
    loc;
    site = Some (Site { operation; full_mask });
  }

(* The mark of an escape. Like [warp_site], it orders nothing and exists
   only in the protocol that the participation check reads. *)
let warp_escape ?loc (escape : escape) : t =
  {
    mode = Mode.Arrive;
    id = warp_site_id;
    participants = None;
    loc;
    site = Some (Escape escape);
  }

(* The end of the code of a call to the helper function [n]: the threads
   that left it with [Leave n] are back. *)
let warp_rejoin ?loc (n : int) : t =
  {
    mode = Mode.Arrive;
    id = warp_site_id;
    participants = None;
    loc;
    site = Some (Rejoin n);
  }

(* The warp site a statement stands for: a marked collective, or a
   full-mask [__syncwarp] barrier. *)
let site_opt (s : t) : site option =
  match s.site with Some (Site site) -> Some site | _ -> None

let escape_opt (s : t) : escape option =
  match s.site with Some (Escape e) -> Some e | _ -> None

let to_string (s : t) : string =
  if is_syncthreads s then "__syncthreads"
  else if is_syncwarp s then "__syncwarp"
  else
    let args_s =
      match s.participants with
      | None -> "()"
      | Some c -> "(" ^ Exp.n_to_string c ^ ")"
    in
    Printf.sprintf "%s.%s%s"
      (Exp.n_to_string s.id) (Mode.to_string s.mode) args_s
