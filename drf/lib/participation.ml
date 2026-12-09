open Stage0
open Protocols
open Exp

(* The participation check on the protocol.

   A warp site ([Sync.site_opt]) is a point that the threads of a warp must
   reach together: a [__syncwarp] or a warp collective. The protocol gives
   the condition to reach a site: the conditions of the [If]s around it,
   the ranges of the [Loop]s around it, and what the [Decl]s around it say
   about their variables. A site is uniform when no two distinct threads of
   one warp exist, in the same iteration of every loop around the site,
   such that one reaches the site and the other does not.

   The two threads have a copy each of every thread-local variable; they
   share the variables of the loops around the site, which is what "the
   same iteration" means. A value the protocol does not know is free for
   each thread, so a condition on one makes the site not uniform.

   The rule is that of the complete warp: a thread that left the kernel
   with [return] is absent from every later site, as is a thread that left
   a loop with [break] from the sites of the later iterations. The
   conditions around a site do not always say so (the protocol runs the
   later iterations of a loop for a thread that left it, and the code after
   a branch for a thread that returned in it). The protocol that this check
   reads marks each such point ([Sync.escape_opt]), and a site is uniform
   only if every escape that can take a thread away from it is uniform too:
   the threads of a warp then leave together or not at all. *)

type verdict = Uniform | Not_uniform

type site = {
  operation : string;
  full_mask : bool;
  location : Location.t option;
  (* The number of conditions and loops around the site. *)
  depth : int;
  verdict : verdict;
  (* For a site that the threads reach together, but that a thread can be
     absent from: the escape that takes it away. *)
  escape : Sync.escape option;
}

let verdict_to_string : verdict -> string = function
  | Uniform -> "uniform"
  | Not_uniform -> "not_uniform"

(* One step of the way to a site, from the outside in. *)
type step =
  | Guard of bexp
  | Iteration of Cond_range.t
  | Local of Variable.t * bexp

(* An escape, with the way to it. *)
type leave = { kind : Sync.escape; way : step list }

(* A warp site, with the way to it and the escapes in scope at it: the
   ones that can take a thread away from it. *)
type found = {
  sync : Sync.t;
  point : Sync.site;
  path : step list;
  leaves : leave list;
}

(* The sites of [code], and the escapes in scope after it. [scope] has the
   escapes in scope at its start.

   A [return] is in scope for all the code after it, and for the body of
   each loop around it (a later iteration runs the code before it). A
   [return] in a helper function ([Sync.Leave]) is the same, up to the end
   of the code of the call ([Sync.Rejoin]). A [break] is in scope for the
   body of its loop: the innermost loop around it. A [continue] is in scope
   for the rest of that body. A [break] or a [continue] outside every loop
   of the protocol (in the first copy of a [do] body, for example) stays in
   scope to the end, which is more than its true scope. *)
let rec collect (path : step list) (scope : leave list) (code : Code.t) :
    found list * leave list =
  (* The escapes that [code] added to [scope]. *)
  let added (after : leave list) : leave list =
    List.filter (fun l -> not (List.memq l scope)) after
  in
  match code with
  | Sync s -> (
      match s.site with
      | Some (Site point) ->
          ([ { sync = s; point; path = List.rev path; leaves = scope } ], scope)
      | Some (Escape kind) -> ([], { kind; way = List.rev path } :: scope)
      | Some (Rejoin n) ->
          ([], List.filter (fun l -> l.kind <> Sync.Leave n) scope)
      | None -> ([], scope))
  | Access _ | Skip -> ([], scope)
  | Seq (p, q) ->
      let sites_p, scope = collect path scope p in
      let sites_q, scope = collect path scope q in
      (sites_p @ sites_q, scope)
  | If (b, p, q) ->
      let sites_p, after_p = collect (Guard b :: path) scope p in
      let sites_q, after_q = collect (Guard (b_not b) :: path) scope q in
      (sites_p @ sites_q, added after_p @ added after_q @ scope)
  | Loop { cond_range; body } ->
      let path = Iteration cond_range :: path in
      (* An earlier iteration ran the whole body. *)
      let _, earlier = collect path [] body in
      let earlier =
        List.filter (fun l -> l.kind <> Sync.Continue) earlier
      in
      let sites, after = collect path (earlier @ scope) body in
      let stays (l : leave) : bool =
        match l.kind with
        | Return | Leave _ | Goto -> true
        | Break | Continue -> false
      in
      ( sites,
        List.filter
          (fun l -> stays l && not (List.memq l earlier))
          (added after)
        @ scope )
  | Decl { var; cond; body; _ } -> collect (Local (var, cond) :: path) scope body

let depth (path : step list) : int =
  List.length
    (List.filter (function Guard _ | Iteration _ -> true | Local _ -> false) path)

(* Whether the solver proves that the two threads agree on reaching a site
   with the given [path]. *)
let is_uniform ?timeout ?logic ?(block_dim : Dim3.t option) ~(warp_size : int)
    ~(thread_locals : Variable.Set.t) ~(pre : bexp) (path : step list) : bool =
  (* The variables of the loops around the site are shared; every other
     thread-local variable, and every variable the path declares, has a
     copy for each thread. *)
  let iteration_vars =
    List.filter_map
      (function Iteration r -> Some (Cond_range.var r) | _ -> None)
      path
    |> Variable.Set.of_list
  in
  let locals =
    List.fold_left
      (fun locals -> function
        | Local (x, _) -> Variable.Set.add x locals
        | Guard _ | Iteration _ -> locals)
      thread_locals path
    |> Fun.flip Variable.Set.diff iteration_vars
  in
  let project (t : Task.t) (b : bexp) : bexp =
    Symbexp.project_b locals t (Predicates.b_inline b)
  in
  let condition (t : Task.t) : step -> bexp = function
    | Guard b -> project t b
    | Iteration r -> project t (Cond_range.to_bexp r)
    | Local (_, cond) -> project t cond
  in
  let reaches (t : Task.t) : bexp =
    b_and_ex (List.map (condition t) path)
  in
  (* The thread stops at the first condition or range that fails. What a
     declaration says about its variable holds on the way. *)
  let rec stops (t : Task.t) : step list -> bexp = function
    | [] -> Bool false
    | (Local _ as s) :: rest -> b_and (condition t s) (stops t rest)
    | ((Guard _ | Iteration _) as s) :: rest ->
        let c = condition t s in
        b_or (b_not c) (b_and c (stops t rest))
  in
  let tid (t : Task.t) (x : Variable.t) : nexp = Var (Symbexp.Gen.project t x) in
  let distinct =
    b_or_ex
      (List.map
         (fun x -> n_neq (tid Task1 x) (tid Task2 x))
         Variable.tid_list)
  in
  let goal =
    b_and_ex
      [
        Symbexp.project_pre locals pre;
        Symbexp.MemoryModelAxioms.same_warp ?block_dim ~warp_size ();
        distinct;
        reaches Task1;
        stops Task2 path;
      ]
  in
  Gen_z3.is_unsat ~timeout ~logic (Formula.make goal)

(* The warp sites of a kernel, in source order, each with its verdict.
   [kernel] is the protocol that keeps the sites and the escapes, with the
   launch applied and no two variables under one name. [block_dim] is the
   block size of the launch when all of it is known: the kernel has its
   numbers in place of the names then, and the warp relation needs the
   same numbers. *)
let check ?timeout ?logic ?block_dim ~(warp_size : int) (kernel : Kernel.t) :
    site list =
  let thread_locals =
    Variable.Set.union Variable.tid_set (Kernel.local_set kernel)
  in
  let uniform : step list -> bool =
    (* One escape is in scope at many sites. *)
    let known : (step list, bool) Hashtbl.t = Hashtbl.create 16 in
    fun path ->
      match Hashtbl.find_opt known path with
      | Some u -> u
      | None ->
          let u =
            is_uniform ?timeout ?logic ?block_dim ~warp_size ~thread_locals
              ~pre:kernel.pre path
          in
          Hashtbl.add known path u;
          u
  in
  (* The protocol does not have the jump of a [goto]: the code that a
     thread runs after one is not known, before the [goto] (a jump back)
     or after it. No site of such a kernel is uniform. *)
  let has_goto =
    Code.exists
      (function
        | Code.Sync s -> Sync.escape_opt s = Some Sync.Goto | _ -> false)
      kernel.code
  in
  collect [] [] kernel.code |> fst
  |> List.map (fun (f : found) ->
         let escape =
           if has_goto then Some Sync.Goto
           else if uniform f.path then
             List.find_opt (fun (l : leave) -> not (uniform l.way)) f.leaves
             |> Option.map (fun (l : leave) -> l.kind)
           else None
         in
         {
           operation = f.point.operation;
           full_mask = f.point.full_mask;
           location = f.sync.loc;
           depth = depth f.path;
           verdict =
             (if Option.is_none escape && uniform f.path then Uniform
              else Not_uniform);
           escape;
         })
