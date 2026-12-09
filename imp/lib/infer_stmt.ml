(** This module is responsible for simplifying control flow and extracting
    numeric/boolean expressions, which may generate new variable declarations.
*)

open Stage0
open Protocols
open State.Syntax

type t =
  | Skip
  | Seq of t * t
  | Sync of Sync.t
  | SyncOp of {
      mode : Sync.Mode.t;
      array : Variable.t;
      index : Infer_exp.t list;
      loc : Location.t option;
    }
  | Assert of Infer_exp.t
  | Read of {
      target : (Ty.t * Variable.t) option;
      path : Infer_exp.t Field_path.t;
      index : Infer_exp.t list;
      guard : Infer_exp.t option;
    }
  | Atomic of {
      target : Variable.t;
      ty : Ty.t;
      atomic : Infer_exp.t Atomic.t;
      path : Infer_exp.t Field_path.t;
      index : Infer_exp.t list;
      guard : Infer_exp.t option;
    }
  | Write of {
      path : Infer_exp.t Field_path.t;
      index : Infer_exp.t list;
      payload : int option;
      guard : Infer_exp.t option;
    }
  | Foreach of { var : Variable.t; last : Infer_exp.t; body : t }
  | LocationAlias of { target : Variable.t; pointer : Infer_pointer.t }
  | Decl of { var : Variable.t; ty : Ty.t; init : Infer_exp.t option }
  | Assign of { var : Variable.t; data : Infer_exp.t; ty : Ty.t }
  | If of (Infer_exp.t * t * t)
  | Call of {
      result : (Variable.t * Ty.t) option;
      id : Function_id.t;
      args : Infer_exp.t list;
    }
  | Break
  | Continue
  | Return of Infer_exp.t option
  | While of (Infer_exp.t * t)
  | DoWhile of (Infer_exp.t * t)
  | For of { init : t; cond : Infer_exp.t; inc : t; body : t }

let decl_set ?(ty = Ty.int) (var : Variable.t) (init : Infer_exp.t) : t =
  Decl { init = Some init; ty; var }

let decl_unset ?(ty = Ty.int) (var : Variable.t) : t =
  Decl { init = None; ty; var }

let for_ ~init ~cond ~inc ~body : t = For { init; cond; inc; body }

let seq (s1 : t) (s2 : t) : t =
  match (s1, s2) with Skip, s | s, Skip -> s | _, _ -> Seq (s1, s2)

let rec last : t -> t = function Seq (_, s) -> last s | s -> s

let rec skip_last : t -> t = function
  | Seq (s1, s2) -> seq s1 (skip_last s2)
  | _ -> Skip

let from_list : t list -> t = List.fold_left seq Skip

let ret_assert (b : Infer_exp.t) (v : Assert.Visibility.t) : Stmt.t =
  match Infer_exp.(no_unknowns (to_bexp b)) with
  | Some b -> Assert (Assert.make b v)
  | None -> Skip

(* Whether the body of a loop leaves an iteration early: a [break] or a
   [continue] of that loop, not of a loop nested in it. *)
let rec exits (s : t) : bool * bool =
  match s with
  | Break -> (true, false)
  | Continue -> (false, true)
  | Seq (p, q) | If (_, p, q) ->
      let b1, c1 = exits p and b2, c2 = exits q in
      (b1 || b2, c1 || c2)
  | _ -> (false, false)

(* With [~escapes:true], for the protocol that the participation check
   reads, each [return], [break] and [continue] that stays in the code
   leaves a mark ([Sync.warp_escape]) where it runs. The code after one is
   not always under its condition here (a [break] does not stop the later
   iterations, a [return] in a branch does not stop the code after the
   branch), so the check cannot tell from the conditions alone which
   threads are gone. [leave] is the mark of a [return]: it leaves the
   kernel, or the helper function that the code is the body of. *)
let rec to_stmt ?(escapes = false) ?(leave = Sync.Return) (s : t) : Stmt.t =
  let open Infer_exp in
  let to_stmt = to_stmt ~escapes ~leave in
  let mark (e : Sync.escape) : Stmt.t =
    if escapes then Sync (Sync.warp_escape e) else Skip
  in
  match s with
  | Skip -> Skip
  | Seq (p, q) -> Seq (to_stmt p, to_stmt q)
  | Sync s -> Sync s
  | SyncOp { mode; array; index; loc } ->
      Infer_exp.unknowns
        (let* index = State.list_map to_nexp index in
         let id = List.fold_left Exp.n_plus (Exp.Var array) index in
         return (Stmt.Sync { mode; id; participants = None; loc; site = None }))
  | Assert e -> ret_assert e Global
  | Read { path; target; index; guard } ->
      Infer_exp.unknowns
        (let* path = Field_path.map_state to_nexp path in
         let* index = State.list_map to_nexp index in
         let* guard = State.option_map to_bexp guard in
         return (Stmt.Read { target; path; index; guard }))
  | Atomic { target; ty; atomic; path; index; guard } ->
      Infer_exp.unknowns
        (let* path = Field_path.map_state to_nexp path in
         let* index = State.list_map to_nexp index in
         let* atomic = Atomic.map_state to_nexp atomic in
         let* guard = State.option_map to_bexp guard in
         return (Stmt.Atomic { target; atomic; path; index; ty; guard }))
  | Write { path; index; payload; guard } ->
      Infer_exp.unknowns
        (let* path = Field_path.map_state to_nexp path in
         let* index = State.list_map to_nexp index in
         let* guard = State.option_map to_bexp guard in
         return (Stmt.Write { path; index; payload; guard }))
  | Foreach { var; last; body } ->
      Infer_exp.unknowns
        (let* last = to_nexp last in
         return (Stmt.For (Range.make var last, to_stmt body)))
  | LocationAlias { target; pointer } ->
      Infer_exp.unknowns
        (let* pointer = Infer_pointer.to_pointer pointer in
         return (Stmt.LocationAlias { target; pointer }))
  | Decl { var; ty; init } ->
      Infer_exp.unknowns
        (let* init = State.option_map Infer_exp.to_nexp init in
         return (Stmt.Decl { var; ty; init }))
  | Assign { var; data; ty } ->
      Infer_exp.unknowns
        (let* data = to_nexp data in
         return (Stmt.assign ty var data))
  | If (e, ((Break | Return None | Continue) as jump), Skip) ->
      let guard = ret_assert (Infer_exp.BExp (Infer_exp.not_ e)) Local in
      if escapes then
        Stmt.seq
          (Infer_exp.unknowns
             (let* e = to_bexp e in
              return (Stmt.if_ e (to_stmt jump) Skip)))
          guard
      else guard
  | If (e, p, q) ->
      Infer_exp.unknowns
        (let* e = to_bexp e in
         let p = to_stmt p in
         let q = to_stmt q in
         return (Stmt.if_ e p q))
  | While (e, s) ->
      let has_break, has_continue = exits s in
      Infer_exp.unknowns
        (let* e = to_bexp e in
         return (For.infer_while ~has_break ~has_continue e (to_stmt s)))
  | DoWhile (e, s) -> Seq (to_stmt s, to_stmt (While (e, s)))
  | For { init; cond; inc; body } ->
      let has_break, has_continue = exits body in
      Infer_exp.unknowns
        (let* cond = to_bexp cond in
         return
           (For.to_stmt ~has_break ~has_continue
              { init = to_stmt init; cond; inc = to_stmt inc }
              (to_stmt body)))
  | Call { result; id; args } ->
      Infer_exp.unknowns
        (let* args = State.list_map Infer_exp.to_nexp args in
         return (Stmt.Call { result; id; args }))
  | Break -> mark Break
  | Continue -> mark Continue
  | Return _ -> mark leave

(** If-conversion of conditional assignments: a scalar reassigned inside a
    straight-line [If] branch is lifted to a single [NIf]-valued assignment after
    the branch, so its value is preserved on both paths. Memory effects stay
    guarded in place; only [If] whose arms have no nested control flow are
    converted, everything else is left untouched. *)
module Convert_assigns = struct
  module IE = Infer_exp

  type arm = {
    residual : t;
    env : IE.t Variable.Map.t;
    local : Variable.Set.t;
    reads : Ty.t Variable.Map.t;
    assigned : Ty.t Variable.Map.t;
  }

  let empty : arm =
    {
      residual = Skip;
      env = Variable.Map.empty;
      local = Variable.Set.empty;
      reads = Variable.Map.empty;
      assigned = Variable.Map.empty;
    }

  let subst (env : IE.t Variable.Map.t) (e : IE.t) : IE.t =
    if Variable.Map.is_empty env then e
    else IE.subst (fun x -> Variable.Map.find_opt x env) e

  let keep (a : arm) (s : t) : arm = { a with residual = seq a.residual s }

  let bind_target (a : arm) : (Ty.t * Variable.t) option -> arm = function
    | Some (ty, x) ->
        { a with
          reads = Variable.Map.add x ty a.reads;
          env = Variable.Map.remove x a.env }
    | None -> a

  (* A substituted value shares its subterms, but its tree, which later
     passes walk, can double at each assignment (a hash's mixing steps).
     An arm whose value passes this many nodes, the budget of
     [Encode_assigns], is not converted. The count stops at the budget. *)
  let max_nodes = 512

  let too_large (e : IE.t) : bool =
    let count = ref 0 in
    let exception Stop in
    let rec go (e : IE.t) : unit =
      incr count;
      if !count > max_nodes then raise Stop;
      match e with
      | NExp n -> go_n n
      | BExp b -> go_b b
      | Unknown _ -> ()
    and go_n : IE.n -> unit = function
      | Var _ | Num _ -> ()
      | Unary (_, e) | Convert { arg = e; _ } -> go e
      | Binary (_, e1, e2) -> go e1; go e2
      | NCall (_, es) -> List.iter go es
      | NIf (e1, e2, e3) -> go e1; go e2; go e3
    and go_b : IE.b -> unit = function
      | Bool _ -> ()
      | NRel (_, e1, e2) | BRel (_, e1, e2) -> go e1; go e2
      | BNot e | IsThreadUnif e -> go e
      | Pred (_, es) -> List.iter go es
    in
    match go e with () -> false | exception Stop -> true

  let rec fold (a : arm) (s : t) : arm option =
    let ( let* ) = Option.bind in
    match s with
    | Skip -> Some a
    | Seq (p, q) ->
        let* a = fold a p in
        fold a q
    | Assign { var; data; ty } ->
        let data = subst a.env data in
        if too_large data then None
        else
          let assigned =
            if Variable.Set.mem var a.local then a.assigned
            else Variable.Map.add var ty a.assigned
          in
          Some { a with env = Variable.Map.add var data a.env; assigned }
    | Decl { var; ty = _; init = Some e } ->
        let e = subst a.env e in
        if too_large e then None
        else
          Some
            { a with
              env = Variable.Map.add var e a.env;
              local = Variable.Set.add var a.local }
    | Decl { var; ty; init = None } ->
        Some
          (keep
             { a with
               local = Variable.Set.add var a.local;
               env = Variable.Map.remove var a.env }
             (Decl { var; ty; init = None }))
    | Assert e -> Some (keep a (Assert (subst a.env e)))
    | Sync _ -> Some (keep a s)
    | SyncOp { mode; array; index; loc } ->
        Some
          (keep a
             (SyncOp { mode; array; index = List.map (subst a.env) index; loc }))
    | LocationAlias { target; pointer } ->
        Some
          (keep a
             (LocationAlias
                { target; pointer = Infer_pointer.map (subst a.env) pointer }))
    | Read { target; path; index; guard } ->
        let path = Field_path.map (subst a.env) path in
        let index = List.map (subst a.env) index in
        let guard = Option.map (subst a.env) guard in
        Some
          (keep (bind_target a target) (Read { target; path; index; guard }))
    | Write { path; index; payload; guard } ->
        let path = Field_path.map (subst a.env) path in
        let index = List.map (subst a.env) index in
        let guard = Option.map (subst a.env) guard in
        Some (keep a (Write { path; index; payload; guard }))
    | Atomic { target; ty; atomic; path; index; guard } ->
        let path = Field_path.map (subst a.env) path in
        let index = List.map (subst a.env) index in
        let guard = Option.map (subst a.env) guard in
        let atomic = Atomic.map (subst a.env) atomic in
        Some
          (keep
             (bind_target a (Some (ty, target)))
             (Atomic { target; ty; atomic; path; index; guard }))
    | Call { result; id; args } ->
        let args = List.map (subst a.env) args in
        let a = bind_target a (Option.map (fun (x, ty) -> (ty, x)) result) in
        Some (keep a (Call { result; id; args }))
    | If _ | While _ | DoWhile _ | For _ | Foreach _ | Break | Continue
    | Return _ ->
        None

  let convert (cond : IE.t) (p : t) (q : t) : t =
    match (fold empty p, fold empty q) with
    | Some ap, Some aq ->
        let merge_vars =
          Variable.Map.union (fun _ ty _ -> Some ty) ap.assigned aq.assigned
        in
        if Variable.Map.is_empty merge_vars then If (cond, p, q)
        else
          let value (a : arm) (v : Variable.t) : IE.t =
            match Variable.Map.find_opt v a.env with
            | Some e -> e
            | None -> IE.NExp (IE.Var v)
          in
          (* The merges read the values from before the branch: [cond] and
             each arm's value can name a merged variable. A variable is
             assigned after every merge that reads it; a cycle ([x = y;
             y = x]) goes through fresh temporaries. Assigned in name
             order, [if (t < n) { n = n >> 2; c = 1; }] set c only where
             t < n >> 2. *)
          let data v = IE.NExp (IE.NIf (cond, value ap v, value aq v)) in
          let merge_reads = Variable.Map.mapi (fun v _ -> IE.free_names (data v) Variable.Set.empty) merge_vars in
          let readers v = Variable.Map.filter (fun u fns -> (not (Variable.equal u v)) && Variable.Set.mem v fns) merge_reads in
          let rec order (todo : Ty.t Variable.Map.t) (acc : (Variable.t * Ty.t) list) =
            if Variable.Map.is_empty todo then Some (List.rev acc)
            else
              match
                Variable.Map.bindings todo
                |> List.find_opt (fun (v, _) ->
                       Variable.Map.for_all (fun u _ -> not (Variable.Map.mem u todo)) (readers v))
              with
              | Some (v, ty) -> order (Variable.Map.remove v todo) ((v, ty) :: acc)
              | None -> None
          in
          let merges =
            match order merge_vars [] with
            | Some vs -> List.map (fun (v, ty) -> Assign { var = v; ty; data = data v }) vs
            | None ->
                let tmp v = Variable.update_name (fun n -> "@merge_" ^ n) v in
                let vs = Variable.Map.bindings merge_vars in
                List.map (fun (v, ty) -> Decl { var = tmp v; ty; init = Some (data v) }) vs
                @ List.map (fun (v, ty) -> Assign { var = v; ty; data = IE.NExp (IE.Var (tmp v)) }) vs
          in
          let merge_free =
            Variable.Map.fold (fun _ fns acc -> Variable.Set.union fns acc) merge_reads Variable.Set.empty
          in
          let reads =
            Variable.Map.union (fun _ ty _ -> Some ty) ap.reads aq.reads
          in
          let hoisted =
            Variable.Map.fold
              (fun x ty acc ->
                if Variable.Set.mem x merge_free then
                  Decl { var = x; ty; init = None } :: acc
                else acc)
              reads []
          in
          (* Arms left with nothing to run keep no [If]: one would stop the
             conversion of an enclosing [If], so a chain [if (a) x = 0;
             else if (b) x = 1; else x = 2;] would convert one level only. *)
          let rec empty : t -> bool = function Skip -> true | Seq (p, q) -> empty p && empty q | _ -> false in
          let branch =
            if empty ap.residual && empty aq.residual then [] else [ If (cond, ap.residual, aq.residual) ]
          in
          from_list (hoisted @ branch @ merges)
    | _ -> If (cond, p, q)

  let rec rewrite (s : t) : t =
    match s with
    | Seq (a, b) -> seq (rewrite a) (rewrite b)
    | If (c, p, q) -> convert c (rewrite p) (rewrite q)
    | While (c, s) -> While (c, rewrite s)
    | DoWhile (c, s) -> DoWhile (c, rewrite s)
    | For { init; cond; inc; body } ->
        For { init = rewrite init; cond; inc = rewrite inc; body = rewrite body }
    | Foreach f -> Foreach { f with body = rewrite f.body }
    | Skip | Sync _ | SyncOp _ | Assert _ | Read _ | Atomic _ | Write _
    | LocationAlias _ | Decl _ | Assign _ | Call _ | Break | Continue | Return _
      ->
        s
end

(* Whether [s] returns a value somewhere. *)
let rec returns_value : t -> bool = function
  | Return (Some _) -> true
  | Seq (p, q) | If (_, p, q) -> returns_value p || returns_value q
  | While (_, p) | DoWhile (_, p) | Foreach { body = p; _ } -> returns_value p
  | For { init; inc; body; _ } -> returns_value init || returns_value inc || returns_value body
  | Skip | Sync _ | SyncOp _ | Assert _ | Read _ | Atomic _ | Write _ | LocationAlias _ | Decl _
  | Assign _ | Call _ | Break | Continue | Return None ->
      false

(* Returns written in branches, as one result variable. A return ends the
   function on its path, so what follows the branch holding it runs only on
   the other paths: it is copied into them. [if (i == 0) return x; return
   y;] becomes [if (i == 0) r = x; else r = y;], which if-conversion makes
   [r = (i == 0) ? x : y]. A return in a loop, a return with no value, or
   copies that grow the body too much are not handled. *)
module Return_elim = struct
  exception Unsupported

  let rec flatten : t -> t list = function
    | Seq (a, b) -> flatten a @ flatten b
    | Skip -> []
    | s -> [ s ]

  let rec has_return : t -> bool = function
    | Return _ -> true
    | Seq (p, q) | If (_, p, q) -> has_return p || has_return q
    | While (_, p) | DoWhile (_, p) | Foreach { body = p; _ } -> has_return p
    | For { init; inc; body; _ } -> has_return init || has_return inc || has_return body
    | Skip | Sync _ | SyncOp _ | Assert _ | Read _ | Atomic _ | Write _ | LocationAlias _
    | Decl _ | Assign _ | Call _ | Break | Continue ->
        false

  let rec size : t -> int = function
    | Seq (p, q) | If (_, p, q) -> size p + size q
    | While (_, p) | DoWhile (_, p) | Foreach { body = p; _ } -> 1 + size p
    | For { init; inc; body; _ } -> 1 + size init + size inc + size body
    | _ -> 1

  let rewrite (result : Variable.t) (s : t) : t =
    let rec go : t list -> t = function
      | [] -> Skip
      | Return (Some e) :: _ -> Assign { var = result; data = e; ty = Ty.unknown }
      | Return None :: _ -> Skip
      | If (c, p, q) :: rest when has_return p || has_return q ->
          If (c, go (flatten p @ rest), go (flatten q @ rest))
      | s :: _ when has_return s -> raise Unsupported
      | s :: rest -> seq s (go rest)
    in
    let s' = go (flatten s) in
    if size s' > 4 * size s + 16 then raise Unsupported else s'
end

(* The helper functions lowered with escape marks, counted: each has its
   own number for [Sync.Leave]. *)
let helper_count : int ref = ref 0

(** The infer function generates the Stmt.t code as well the value being
    returned if any. The value is the final [return e] when no earlier
    statement returns one. Returns in branches become one result variable
    ([Return_elim]); after any other early [return e], in a loop for
    example, which return runs is not known, so the value is unknown.
    Taking the final one made [if (n > 3) return 0; return 1;] always 1. *)
(* A loop with no init whose variable is set just before it (every GLSL
   loop, and CUDA's [int i = 0; for (; i < n; i++)]) takes that value as
   its init, so its range starts at a known value. The statement stays,
   as the variable lives on after the loop. *)
let rec attach_init (s : t) : t =
  let mentions var cond = Variable.Set.mem var (Infer_exp.free_names cond Variable.Set.empty) in
  let rec go : t list -> t list = function
    (* The statement stays before the loop, so its init must not read the
       variable: [i = i - 2; for (; i < 4; i++)] ran [i - 2] twice. *)
    | ((Decl { var; ty; init = Some data } | Assign { var; ty; data }) as d) :: For f :: rest
      when f.init = Skip && mentions var f.cond && not (mentions var data) ->
        d :: For { f with init = Assign { var; data; ty }; body = attach_init f.body } :: go rest
    | s :: rest -> attach_init_one s :: go rest
    | [] -> []
  and attach_init_one : t -> t = function
    | If (c, p, q) -> If (c, attach_init p, attach_init q)
    | While (c, b) -> While (c, attach_init b)
    | DoWhile (c, b) -> DoWhile (c, attach_init b)
    | For f -> For { f with body = attach_init f.body }
    | Foreach f -> Foreach { f with body = attach_init f.body }
    | s -> s
  in
  match s with
  | Seq _ -> from_list (go (Return_elim.flatten s))
  | s -> attach_init_one s

(* A [return] with no value in a helper. [to_stmt] makes
   [if (c) return;] a local assertion, which guards the rest of the
   sequence; the inliner splices a helper's body into its caller, so it
   also guarded the caller's code after the call
   ([void f(t) { if (t > 0) return; }] hid the caller's race). A helper's
   returns in branches become branches over the code after them, as for a
   value ([Return_elim]); a return that this cannot rewrite, in a loop, is
   dropped, which only adds behaviors. A kernel keeps the assertion:
   nothing follows its body. With [~mark] a dropped return leaves that
   mark ([to_stmt]), except the last statement of the helper, which ends
   it for every thread. *)
let drop_returns ?(mark : Sync.escape option) (s : t) : t =
  (* [last] says that the statement is the last one of the helper. *)
  let rec drop (last : bool) : t -> t = function
    | Return None -> (
        match mark with
        | Some e when not last -> Sync (Sync.warp_escape e)
        | _ -> Skip)
    | Seq (p, q) -> Seq (drop false p, drop last q)
    | If (c, p, q) -> If (c, drop false p, drop false q)
    | While (c, p) -> While (c, drop false p)
    | DoWhile (c, p) -> DoWhile (c, drop false p)
    | For f -> For { f with body = drop false f.body }
    | Foreach f -> Foreach { f with body = drop false f.body }
    | s -> s
  in
  drop true s

let rec has_void_return : t -> bool = function
  | Return None -> true
  | Seq (p, q) | If (_, p, q) -> has_void_return p || has_void_return q
  | While (_, p) | DoWhile (_, p) | Foreach { body = p; _ } -> has_void_return p
  | For { body; _ } -> has_void_return body
  | _ -> false

let infer ?(helper = false) ?(escapes = false) (s : t) :
    Stmt.t * Exp.nexp option =
  (* A [return] that stays in the code of a helper takes the thread to the
     end of that code, where [Sync.warp_rejoin] says that it is back. *)
  let leave : Sync.escape =
    if helper && escapes then (
      incr helper_count;
      Leave !helper_count)
    else Return
  in
  let to_stmt = to_stmt ~escapes ~leave in
  let s = attach_init s in
  let s =
    if helper && (not (returns_value s)) && has_void_return s then
      match Return_elim.rewrite (Variable.from_name "@unused") s with
      | s' -> s'
      | exception Return_elim.Unsupported ->
          drop_returns ?mark:(if escapes then Some leave else None) s
    else s
  in
  let only_final =
    match last s with Return (Some _) -> not (returns_value (skip_last s)) | _ -> false
  in
  let s =
    if returns_value s && not only_final then
      let result = Variable.from_name "@result" in
      match Return_elim.rewrite result s with
      | s' ->
          from_list
            [ Decl { var = result; ty = Ty.unknown; init = None }; s';
              Return (Some (NExp (Var result))) ]
      | exception Return_elim.Unsupported -> s
    else s
  in
  let s = Convert_assigns.rewrite s in
  let code = skip_last s in
  let post, ret =
    match last s with
    | Return (Some e) when not (returns_value code) ->
        let decls, e = Infer_exp.decls (Infer_exp.to_nexp e) in
        (decls, Some e)
    | Return (Some e) ->
        let decls, _ = Infer_exp.decls (Infer_exp.to_nexp e) in
        (decls, None)
    (* The last statement ends the code for every thread that is there:
       it is not an escape. *)
    | Return None -> (Skip, None)
    | s -> (to_stmt s, None)
  in
  let code = Stmt.seq (to_stmt code) post in
  let rec leaves : Stmt.t -> bool = function
    | Sync s -> Sync.escape_opt s = Some leave
    | Seq (p, q) | If (_, p, q) -> leaves p || leaves q
    | For (_, p) | Star p -> leaves p
    | _ -> false
  in
  match leave with
  | Leave n when leaves code -> (Stmt.seq code (Sync (Sync.warp_rejoin n)), ret)
  | _ -> (code, ret)

let path_to_string (p : Infer_exp.t Field_path.t) : string =
  Field_path.to_name
    (fun (e : Infer_exp.t) -> Some ("[" ^ Infer_exp.to_string e ^ "]"))
    p

(*
let to_s: t -> Indent.t list =
  let rec stmt_to_s : t -> Indent.t list =
    function
    | Call c -> [Line (Call.to_string c)]
    | Sync _ -> [Line "sync;"]
    | Assert b -> [Line (Assert.to_string b ^ ";")]
    | Atomic r -> [Line (Ty.to_string r.ty ^ " " ^ Variable.name r.target ^ " = atomic " ^ path_to_string r.path ^ Access.index_to_string r.index ^ ";")]
    | Read r ->
      let a = path_to_string r.path in
      let idx = Access.index_to_string r.index in
      let prefix =
        match r.target with
        | Some (ty, target) ->
          let x = Variable.name target in
          let ty = Ty.to_string ty in
          ty ^ " " ^ x ^ " = "
        | None ->
          ""
      in
      [
        Line (prefix ^ "rd " ^ a ^ idx ^ ";")
      ]
    | Write w ->
      let payload :string = match w.payload with
        | None -> ""
        | Some x -> " = " ^ string_of_int x
      in
      [Line ("wr " ^ path_to_string w.path ^ Access.index_to_string w.index ^ payload ^ ";")]
    | Skip -> [Line "skip;"]
    | Assign a -> [Line (Variable.name a.var ^ " = " ^ Exp.n_to_string a.data ^ ";")]
    | LocationAlias l ->
      [Line ("alias " ^ Variable.name l.target ^ " = "
             ^ Infer_pointer.to_string l.pointer ^ ";")]
    | Decl [] -> []
    | Decl l ->
      let entries = String.concat ", " (List.map Decl.to_string l) in
      [Line ("decl " ^ entries ^ ";")]

    | If (b, s1, Skip) -> [
        Line ("if (" ^ Exp.b_to_string b ^ ") {");
        Block (stmt_to_s s1);
        Line "}";
      ]

    | Seq (s1, s2) ->
      stmt_to_s s1 @ stmt_to_s s2

    | If (b, s1, s2) -> [
        Line ("if (" ^ Exp.b_to_string b ^ ") {");
        Block (stmt_to_s s1);
        Line "} else {";
        Block (stmt_to_s s2);
        Line "}"
      ]
    | Star s -> [
        Line ("foreach (?) {");
        Block (stmt_to_s s);
        Line ("}")
      ]
    | For (r, s) ->
        [
          Line ("foreach (" ^ Range.to_string r ^ ") {");
          Block (stmt_to_s s);
          Line ("}");
        ]
  in
  stmt_to_s

let to_string (s: t) : string =
  Indent.to_string (to_s s)
*)
