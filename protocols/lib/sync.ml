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
  (* The warp operation that the statement stands for, when it is a warp
     site: see [warp_site]. *)
  site : site option;
}

(* A warp site: a point that every thread of a warp must reach together,
   [__syncwarp] or a warp collective ([__shfl_sync], [__ballot_sync], a WMMA
   operation). [full_mask] says whether its participation mask is known to
   name the whole warp (a collective without a mask argument has one). *)
and site = { operation : string; full_mask : bool }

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
    site = Some { operation = "__syncwarp"; full_mask = true };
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
    site = Some { operation; full_mask };
  }

(* The warp site a statement stands for: a marked collective, or a
   full-mask [__syncwarp] barrier. *)
let site_opt (s : t) : site option = s.site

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
