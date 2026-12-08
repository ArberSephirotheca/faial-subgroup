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
   each thread, so a condition on one makes the site not uniform. *)

type verdict = Uniform | Not_uniform

type site = {
  operation : string;
  full_mask : bool;
  location : Location.t option;
  (* The number of conditions and loops around the site. *)
  depth : int;
  verdict : verdict;
}

let verdict_to_string : verdict -> string = function
  | Uniform -> "uniform"
  | Not_uniform -> "not_uniform"

(* One step of the way to a site, from the outside in. *)
type step =
  | Guard of bexp
  | Iteration of Cond_range.t
  | Local of Variable.t * bexp

let rec collect (path : step list) (code : Code.t) :
    (Sync.t * Sync.site * step list) list =
  match code with
  | Sync s -> (
      match Sync.site_opt s with
      | Some site -> [ (s, site, List.rev path) ]
      | None -> [])
  | Access _ | Skip -> []
  | Seq (p, q) -> collect path p @ collect path q
  | If (b, p, q) ->
      collect (Guard b :: path) p @ collect (Guard (b_not b) :: path) q
  | Loop { cond_range; body } -> collect (Iteration cond_range :: path) body
  | Decl { var; cond; body; _ } -> collect (Local (var, cond) :: path) body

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
   [kernel] is the protocol that keeps the sites, with the launch applied
   and no two variables under one name. *)
let check ?timeout ?logic ?block_dim ~(warp_size : int) (kernel : Kernel.t) :
    site list =
  let thread_locals =
    Variable.Set.union Variable.tid_set (Kernel.local_set kernel)
  in
  collect [] kernel.code
  |> List.map (fun ((s : Sync.t), (site : Sync.site), path) ->
         {
           operation = site.operation;
           full_mask = site.full_mask;
           location = s.loc;
           depth = depth path;
           verdict =
             (if
                is_uniform ?timeout ?logic ?block_dim ~warp_size ~thread_locals
                  ~pre:kernel.pre path
              then Uniform
              else Not_uniform);
         })
