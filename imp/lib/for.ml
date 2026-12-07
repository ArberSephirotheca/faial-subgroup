open Protocols

let ( let* ) = Option.bind

type t = { init : Stmt.t; cond : Exp.bexp; inc : Stmt.t }

let to_string : t -> string = function
  | { init; cond; inc } ->
      let stmt (s : Stmt.t) : string =
        s |> Stmt.to_string
        |> Stage0.Common.replace ~substring:"\n" ~by:" "
        |> String.trim
      in
      Printf.sprintf "(%s; %s; %s)" (stmt init) (Exp.b_to_string cond)
        (stmt inc)

module Increment = struct
  (* A right shift keeps its signedness: of a negative value it rounds
     down, where a division rounds toward zero. *)
  type t = Plus | LeftShift | Mult | Minus | RightShift of Signedness.t | Div

  let parse : N_binary.t -> t option = function
    | Minus _ -> Some Minus
    | Div _ -> Some Div
    | RightShift s -> Some (RightShift s)
    | Plus _ -> Some Plus
    | LeftShift -> Some LeftShift
    | Mult _ -> Some Mult
    | _ -> None
end

module Comparator = struct
  type t = Lt | Le | Gt | Ge | Neq

  let parse : N_rel.t -> t option = function
    | Lt _ -> Some Lt
    | Gt _ -> Some Gt
    | Le _ -> Some Le
    | Ge _ -> Some Ge
    | Neq -> Some Neq
    | Eq -> None
end

module Infer = struct
  type 'a unop = { var : Variable.t; op : 'a; arg : Exp.nexp }
  type for_ = t

  type t = {
    name : Variable.t;
    init : Exp.nexp option;
    pre_loop : Stmt.t;
    loop_guard : Exp.bexp;
    cond : Comparator.t unop;
    inc : Increment.t unop;
    (* Additive increments of other variables harvested out of the
       [inc] slot or from the body's top level. [extract_incs]
       prepends a [Decl i.var = i_inc * iters + i.var] shadow at
       the top of the body for each entry, so the body sees the
       iteration-start value while body-origin [Assign]s continue
       to mutate the shadow within the iteration. Body-origin
       entries are NOT stripped — the same trick already used for
       same-variable body increments via [needs_shadow]. *)
    other_incs : Increment.t unop list;
    (* Same-variable increments beyond the primary [inc]. These come from
       the body's top level (or from a multi-increment [inc] slot) and
       contribute to the loop's step. They are NOT extracted: body-origin
       ones stay where they are, inc-origin ones were already removed
       from the [inc] slot. *)
    extra_step : Increment.t unop list;
    (* True when at least one increment of [name] was harvested from the
       body's top level. The body is then prepended with [Decl name = name]
       so the body's writes target an iteration-local shadow rather than
       the For-loop's binding. *)
    needs_shadow : bool;
    post_body : Stmt.t;
    (* Increments under a guard that stays false once false
       ([guarded_incs]): exact where the guard holds, unknown after the
       loop. *)
    guarded : Increment.t unop list;
  }

  (* [base^k], or None when it passes [max_int]. *)
  let power (base : int) (k : int) : int option =
    let rec go acc k =
      if k = 0 then Some acc
      else if base <= 0 || acc > max_int / base then None
      else go (acc * base) (k - 1)
    in
    go 1 k

  (* Whether the value of [i.var] after [k] iterations has a closed form:
     an addition of an argument the loop does not change, or a product,
     quotient, or shift by a literal. *)
  let closed_form_op (i : Increment.t unop) : bool =
    match (i.op, i.arg) with
    | (Plus | Minus), _ -> true
    | (Mult | Div), Num m -> m >= 2
    | (LeftShift | RightShift _), Num s -> 0 <= s && s <= 30
    | _ -> false

  (* The value of [i.var] after [k] iterations, from [x0]. *)
  let after_k (i : Increment.t unop) (x0 : Exp.nexp) (k : int) : Exp.nexp option =
    let open Increment in
    match (i.op, i.arg) with
    | Plus, a -> Some (Exp.n_plus x0 (Exp.n_mult a (Num k)))
    | Minus, a -> Some (Exp.n_minus x0 (Exp.n_mult a (Num k)))
    | Mult, Num m -> Option.map (fun p -> Exp.n_mult x0 (Num p)) (power m k)
    | LeftShift, Num b -> Option.map (fun p -> Exp.n_mult x0 (Num p)) (power 2 (b * k))
    | Div, Num m -> Option.map (fun p -> Exp.n_div x0 (Num p)) (power m k)
    | RightShift Unsigned, Num b -> Option.map (fun p -> Exp.n_div x0 (Num p)) (power 2 (b * k))
    | RightShift Signed, Num b -> Some (Exp.n_right_shift Signed x0 (Num (b * k)))
    | _ -> None

  (* Iterations past [max_iters] have no listed value. *)
  let max_iters = 64

  (* The iteration an additive range is at, from 0. *)
  let iter_index (r : Range.t) : Exp.nexp option =
    match r.step with
    | Plus s -> (
        match r.dir with
        | Increase -> Some (Exp.n_div (Exp.n_minus (Var r.var) r.lower_bound) s)
        | Decrease -> Some (Exp.n_div (Exp.n_minus r.upper_bound (Var r.var)) s))
    | Mult _ -> None

  (* The value a multiplicative range takes at iteration k: start * b^k
     upwards, start / b^k downwards. *)
  let chain (r : Range.t) (k : int) : Exp.nexp option =
    match r.step with
    | Mult (Num b) when b >= 2 ->
        Option.map
          (fun p ->
            match r.dir with
            | Increase -> Exp.n_mult r.lower_bound (Num p)
            | Decrease -> Exp.n_div r.upper_bound (Num p))
          (power b k)
    | _ -> None

  let start (r : Range.t) : Exp.nexp =
    match r.dir with Increase -> r.lower_bound | Decrease -> r.upper_bound

  (* The number of iterations; [None] when it has no closed form. *)
  let trip_count (r : Range.t) : Exp.nexp option =
    match (r.step, Range.last r) with
    | Plus s, Some last ->
        let span =
          match r.dir with
          | Increase -> Exp.n_minus last r.lower_bound
          | Decrease -> Exp.n_minus r.upper_bound last
        in
        Some (Exp.n_if (Range.has_next r) (Exp.n_plus (Exp.n_div span s) (Num 1)) (Num 0))
    | _ -> None

  (* A value with no closed form is an application of a fresh
     uninterpreted function [f], defined by a conjunction over the
     iterations k: [at k = Some (c, args)] gives [c ==> f(args) == value k].
     At most one [c] holds for each [args], so some [f] satisfies the
     conjunction whatever the arguments are, and copies of it cannot
     contradict each other (the aligned pass copies the code before a
     barrier in a loop). A listed value inlined instead passes the size
     budget of [Encode_assigns], which then havocs it; and a fresh local
     with an assertion fails at a barrier: the copies for two iterations
     constrain the one hoisted local. *)
  let define (f : string) (at : int -> (Exp.bexp * Exp.nexp list) option)
      (value : int -> Exp.nexp option) : Exp.bexp =
    let rec go k =
      if k > max_iters then []
      else
        match (at k, value k) with
        | Some (c, args), Some v ->
            Exp.b_impl c (Exp.n_eq (NCall (f, args)) v) :: go (k + 1)
        | _ -> []
    in
    Exp.b_and_ex (go 0)

  (* The value of [i.var] at the start of an iteration, from its value
     [x0] on entry, with the definition of the function [f] it uses
     ([Bool true] for a closed form). From a positive start the chain of
     a multiplicative range is strictly monotone while it stays positive,
     so the value of the range variable names its iteration. *)
  (* [f(k, x0)], the value after k steps, listed up to [max_iters]. A
     division or right shift of a value below 2^32 in magnitude reaches
     its limit (0, or -1 for a negative signed shift) by step 32, so past
     the list it is not unknown. *)
  let at_step (f : string) (i : Increment.t unop) (x0 : Exp.nexp) (k : Exp.nexp) : Exp.nexp =
    let limit =
      match (i.op, i.arg) with
      | Div, Num m when m >= 2 -> Some (Exp.Num 0)
      | RightShift Unsigned, Num b when b >= 1 -> Some (Num 0)
      | RightShift Signed, Num b when b >= 1 -> Some (Exp.n_if (Exp.n_lt x0 (Num 0)) (Num (-1)) (Num 0))
      | _ -> None
    in
    match limit with
    | Some v ->
        let small = Exp.b_and (Exp.n_gt x0 (Num (-(1 lsl 32)))) (Exp.n_lt x0 (Num (1 lsl 32))) in
        Exp.n_if (Exp.b_and (Exp.n_ge k (Num 32)) small) v (NCall (f, [ k; x0 ]))
    | None -> NCall (f, [ k; x0 ])

  let value_in_loop (f : string) (r : Range.t) (i : Increment.t unop) :
      Exp.nexp * Exp.bexp =
    let x0 = Exp.Var i.var in
    match (iter_index r, i.op) with
    | Some k, Plus -> (Exp.n_plus x0 (Exp.n_mult i.arg k), Bool true)
    | Some k, Minus -> (Exp.n_minus x0 (Exp.n_mult i.arg k), Bool true)
    | Some k, _ ->
        ( at_step f i x0 k,
          define f (fun k -> Some (Bool true, [ Num k; x0 ])) (after_k i x0) )
    | None, _ ->
        let s = start r in
        let at k =
          Option.map
            (fun c ->
              let positive = Exp.b_and (Exp.n_ge s (Num 1)) (Exp.n_ge c (Num 1)) in
              (positive, [ c; s; x0 ]))
            (chain r k)
        in
        (NCall (f, [ Var r.var; s; x0 ]), define f at (after_k i x0))

  (* The value of [i.var] after the loop, with the definition of the
     function [g] it uses; the in-loop [f] of an additive range serves at
     the trip count. A multiplicative range runs k times when its chain
     is in the range before k and leaves it at k: from a positive start
     the chain is monotone and starts at a bound, so this holds for one k
     at most. *)
  let value_after (f : string) (g : string) (r : Range.t) (i : Increment.t unop) :
      (Exp.nexp * Exp.bexp) option =
    let x0 = Exp.Var i.var in
    match r.step with
    | Plus _ -> (
        match (trip_count r, i.op) with
        | Some n, Plus -> Some (Exp.n_plus x0 (Exp.n_mult i.arg n), Bool true)
        | Some n, Minus -> Some (Exp.n_minus x0 (Exp.n_mult i.arg n), Bool true)
        | Some n, _ -> Some (at_step f i x0 n, Bool true)
        | None, _ -> None)
    | Mult _ ->
        let args = [ r.lower_bound; r.upper_bound; x0 ] in
        let inside c = Exp.b_and (Exp.n_ge c r.lower_bound) (Exp.n_le c r.upper_bound) in
        let at k =
          if k = 0 then Option.map (fun c -> (Exp.b_not (inside c), args)) (chain r 0)
          else
            match (chain r (k - 1), chain r k) with
            | Some p, Some c ->
                Some
                  ( Exp.b_and_ex
                      [ Exp.n_ge (start r) (Num 1); inside p; Exp.b_not (inside c) ],
                    args )
            | _ -> None
        in
        Some (NCall (g, args), define g at (after_k i x0))

  let fresh_function : Variable.t -> string =
    let count = ref 0 in
    fun x ->
      incr count;
      "@" ^ Variable.name x ^ "_" ^ string_of_int !count

  (* For each harvested increment: the definitions of the functions its
     values use (an assertion before the loop), a [Decl] of its
     iteration-start value at the top of the body, and its value after
     the loop. The value after the loop is exact only when every
     iteration runs to the end of the body ([exact]: no break, no
     condition besides the range); otherwise it is unknown. A [Decl] in
     the body hides the body's assignments from
     [Scoped.Code.fix_assigns], so the value after the loop has to be
     given here in every case: left out, the code after the loop saw the
     value from before it. *)
  let closed_forms ~(exact : bool) (r : Range.t) (l : Increment.t unop list) :
      Stmt.t * Stmt.t * Stmt.t =
    let parts =
      List.map
        (fun (i : Increment.t unop) ->
          let f = fresh_function i.var in
          let v, def = value_in_loop f r i in
          let def_after, after =
            match if exact then value_after f (fresh_function i.var) r i else None with
            | Some (v, d) -> (d, Stmt.assign Ty.int i.var v)
            | None -> (Exp.Bool true, Stmt.decl (Decl.unset i.var))
          in
          (Exp.b_and def def_after, Stmt.decl (Decl.set i.var v), after))
        l
    in
    let defs =
      match Exp.b_and_ex (List.map (fun (d, _, _) -> d) parts) with
      | Bool true -> Stmt.Skip
      | d -> Stmt.Assert (Assert.make d Global)
    in
    ( defs,
      Stmt.from_list (List.map (fun (_, s, _) -> s) parts),
      Stmt.from_list (List.map (fun (_, _, s) -> s) parts) )

  (** Find the first init and return an alterated statement without the init
      found. *)
  let rec parse_init (x : Variable.t) : Stmt.t -> Exp.nexp option * Stmt.t =
    (* Search for a decl that is initialized; remove decl
       if found *)
    function
    | Decl { var; init; _ } when Variable.equal x var -> (init, Skip)
    | Assign { var; data; _ } when Variable.equal x var -> (Some data, Skip)
    | Seq (s1, s2) ->
        let d, s1 = parse_init x s1 in
        if Option.is_some d then
          (* Don't recurse to s2 *)
          (d, Stmt.seq s1 s2)
        else
          (* Not in s1, so recurse to s2 *)
          let d, s2 = parse_init x s2 in
          (d, Stmt.seq s1 s2)
    | s -> (None, s)

  let peel_shape (n : Exp.nexp) : Exp.nexp =
    match Exp.strip_convert n with
    | Binary (o, a, b) -> Binary (o, Exp.strip_convert a, Exp.strip_convert b)
    | n -> n

  let parse_cond (x : Variable.t) :
      Exp.bexp -> (Comparator.t unop * Exp.bexp) option =
    let ( let* ) = Option.bind in
    let rec parse ~accum : Exp.bexp -> (Comparator.t unop * Exp.bexp) option =
      function
      (* Not-equal is symmetric, so the loop variable may sit on either
         side: [i != n] and [n != i] are the same condition. *)
      | NRel (N_rel.Neq, lhs, rhs) -> (
          match parse_rel ~accum N_rel.Neq (peel_shape lhs) rhs with
          | Some _ as o -> o
          | None -> parse_rel ~accum N_rel.Neq (peel_shape rhs) lhs)
      | NRel (o, lhs, arg) -> parse_rel ~accum o (peel_shape lhs) arg
      | BRel (BAnd, e1, e2) -> (
          match parse ~accum:(Exp.b_and e2 accum) e1 with
          | Some x -> Some x
          | None -> parse ~accum:(Exp.b_and e1 accum) e2)
      | CastBool e -> parse_rel ~accum N_rel.Neq (peel_shape e) (Num 0)
      | _ -> None
    and parse_rel ~accum (o : N_rel.t) (lhs : Exp.nexp) (arg : Exp.nexp) :
        (Comparator.t unop * Exp.bexp) option =
      match lhs with
      (* x - e R arg ~~~> x R arg + e *)
      | Binary (Minus _, Var var, e) when Variable.equal var x ->
          let* op = Comparator.parse o in
          Some ({ var; op; arg = Exp.n_plus e arg }, accum)
      (* e + x R arg ~~~> x R arg - e *)
      | Binary (Plus _, e, Var var) when Variable.equal var x ->
          let* op = Comparator.parse o in
          Some ({ var; op; arg = Exp.n_minus arg e }, accum)
      (* x + e R arg ~~~> x R arg - e *)
      | Binary (Plus _, Var var, e) when Variable.equal var x ->
          let* op = Comparator.parse o in
          Some ({ var; op; arg = Exp.n_minus arg e }, accum)
      (* Default upper bound: x R o ~~~> x R o *)
      | Var var when Variable.equal var x ->
          let* op = Comparator.parse o in
          Some ({ var; op; arg }, accum)
      | _ -> None
    in
    parse ~accum:(Bool true)

  (* Match an Assign that has the shape of an increment, without modifying
     state. Used by both [parse_inc] (which removes them from the inc slot)
     and [parse_body_top_incs] (which leaves them in place). *)
  let match_inc (s : Stmt.t) : Increment.t unop option =
    let parse (var : Variable.t) (o : N_binary.t) (arg : Exp.nexp) :
        Increment.t unop option =
      o |> Increment.parse |> Option.map (fun op -> { var; op; arg })
    in
    (* [x = e - x] is not a step of [x]: only an operator that commutes
       may have the variable on its right. *)
    let commutes : N_binary.t -> bool = function Plus _ | Mult _ -> true | _ -> false in
    match s with
    | Assign a -> (
        match peel_shape a.data with
        | Binary (o, Var l1, Var l2) ->
            if Variable.equal a.var l1 then parse a.var o (Var l2)
            else if Variable.equal a.var l2 && commutes o then parse a.var o (Var l1)
            else None
        | Binary (o, Var l', r) when Variable.equal a.var l' -> parse a.var o r
        | Binary (o, r, Var l') when Variable.equal a.var l' && commutes o -> parse a.var o r
        | _ -> None)
    | _ -> None

  (** Find every increment that is possible to find. The remainding statements
      should be kept in order. *)
  let parse_inc : Stmt.t -> Increment.t unop list * Stmt.t =
    let rec loop (accum : Increment.t unop list) (s : Stmt.t) :
        Stmt.t list -> Increment.t unop list * Stmt.t = function
      | [] -> (accum, s)
      | s1 :: l ->
          let s, accum =
            match match_inc s1 with
            | Some o -> (s, o :: accum)
            | None -> (Stmt.seq s1 s, accum)
          in
          loop accum s l
    in
    fun s -> loop [] Skip (Stmt.to_list s)

  (** Harvest increment-shaped assignments from the top level of the body.
      Does NOT modify the body — only collects matches. Nested statements
      (inside If, For, Star, etc.) are not visited; the scoped analysis
      handles them. *)
  let parse_body_top_incs (s : Stmt.t) : Increment.t unop list =
    Stmt.to_list s |> List.filter_map match_inc

  (* A loop whose chosen variable is not initialised in the init slot
     starts from whatever value that variable holds on entry. Naming
     the entry value [Var name] is unusable, because [extract_incs] and
     [post_for_assigns] read the lower bound back inside the loop body,
     where [name] denotes the range variable rather than the value on
     entry. Binding the entry value to a separate variable ahead of the
     loop keeps the two apart. *)
  let capture_entry_value (x : t) : t =
    match x.init with
    | Some _ -> x
    | None ->
        let entry = Variable.update_name (fun n -> "@" ^ n ^ "_init") x.name in
        {
          x with
          init = Some (Exp.Var entry);
          pre_loop = Stmt.seq x.pre_loop (Stmt.decl_set entry (Var x.name));
        }

  (* How many statements of [body] write or declare each name. *)
  let writes (body : Stmt.t) (acc : int Variable.Map.t) : int Variable.Map.t =
    let add x = Variable.Map.update x (fun n -> Some (1 + Option.value ~default:0 n)) in
    Stmt.fold
      (fun s acc ->
        match s with
        | Assign { var; _ } -> add var acc
        | Decl d -> add d.var acc
        | Read { target = Some (_, x); _ } -> add x acc
        | Atomic a -> add a.target acc
        | Call { result = Some (x, _); _ } -> add x acc
        | LocationAlias { target; _ } -> add target acc
        | _ -> acc)
      body acc

  (* Increments under one guard, [x = g ? x op a : x], that run in every
     iteration where [g] holds. When [g] is [e < x] (or [<=], or the
     mirror) with [x] one of them, unsigned and only divided or shifted
     right, and [e] invariant, [g] stays false once false: [x] only
     shrinks, and only under [g]. So where [g] holds every earlier
     iteration ran the increments, and their closed forms are exact. The
     loop may use them only under [g] (an [If (g, _, Skip)]) and in the
     increments themselves; any other statement that is not a [Sync], or
     an [Assign] or [Decl] that does not name them, gives none
     (dwtHaar1D's [if (tid < num_threads) { ...; num_threads >>= 1; }]). *)
  let guarded_incs ~(name : Variable.t) ~(written : Variable.t -> bool)
      ~(count : Variable.t -> int) (body : Stmt.t) : Increment.t unop list =
    let stmts = Stmt.to_list body in
    let guarded : Stmt.t -> (Exp.bexp * Ty.t * Increment.t unop) option = function
      | Assign { var; data = NIf (g, e, Var y); ty } when Variable.equal var y ->
          Option.map (fun i -> (g, ty, i)) (match_inc (Assign { var; data = e; ty }))
      | _ -> None
    in
    match List.filter_map guarded stmts with
    | [] -> []
    | (g, _, _) :: _ as cands ->
        let cands = List.filter (fun (g', _, _) -> g' = g) cands in
        let vs = Variable.Set.of_list (List.map (fun (_, _, (i : Increment.t unop)) -> i.var) cands) in
        let names e = Exp.n_exists (fun y -> Variable.Set.mem y vs) e in
        let invariant e =
          not (Exp.n_exists (fun y -> Variable.equal y name || written y) e)
        in
        let shrinks x =
          List.exists
            (fun (_, ty, (i : Increment.t unop)) ->
              Variable.equal i.var x && Ty.is_unsigned ty
              && (match (i.op, i.arg) with
                 | Div, Num m -> m >= 2
                 | RightShift _, Num b -> b >= 1
                 | _ -> false))
            cands
        in
        let sticky =
          match g with
          | NRel ((Lt _ | Le _), e, Var x) | NRel ((Gt _ | Ge _), Var x, e) ->
              shrinks x && invariant e
          | _ -> false
        in
        let allowed : Stmt.t -> bool = function
          | Skip | Sync _ -> true
          | Assign { var; data = NIf (g', _, _); _ } when Variable.Set.mem var vs -> g' = g
          | If (g', _, Skip) when g' = g -> true
          | Assign { var; data; _ } -> not (Variable.Set.mem var vs || names data)
          | Decl d -> not (Variable.Set.mem d.var vs || Option.fold ~none:false ~some:names d.init)
          | _ -> false
        in
        if
          sticky && List.for_all allowed stmts
          && List.for_all
               (fun (_, _, (i : Increment.t unop)) ->
                 count i.var = 1 && closed_form_op i && invariant i.arg)
               cands
        then List.map (fun (_, _, i) -> i) cands
        else []

  (* An increment of the body is taken to run once in every iteration: a
     [continue] could skip it, so a body that has one gives none. *)
  let parse ?(has_continue = false) ~(body : Stmt.t) (loop : for_) : t option =
    let inc_incs, inc_stmt = parse_inc loop.inc in
    let body_incs = if has_continue then [] else parse_body_top_incs body in
    let body_writes = writes body Variable.Map.empty in
    let writes = writes body (writes loop.inc Variable.Map.empty) in
    let written x = Variable.Map.mem x writes in
    let tagged : (Increment.t unop * bool) list =
      (* bool = from_body *)
      List.map (fun i -> (i, false)) inc_incs
      @ List.map (fun i -> (i, true)) body_incs
    in
    let rec iter (skipped : (Increment.t unop * bool) list) :
        (Increment.t unop * bool) list -> t option = function
      | (inc, b) :: todo -> (
          let name = inc.var in
          (* Try to find a range from this increment: *)
          match
            let* cond, loop_guard = parse_cond name loop.cond in
            (* The range is the steps of [name]: a body that also writes it
               otherwise ([if (i == 2) i = 20;], [if (c) i = n;]) skips or
               repeats values. *)
            let* () =
              let in_body =
                Variable.Map.find_opt name body_writes |> Option.value ~default:0
              in
              let stepped =
                body_incs
                |> List.filter (fun (i : Increment.t unop) -> Variable.equal i.var name)
                |> List.length
              in
              if in_body > stepped then None else Some ()
            in
            (* The bound is read in every iteration: one that the loop
               changes ([for (i = 0; i < m; i++) m -= 1;]) gives no range. *)
            let* () =
              if Exp.n_exists (fun y -> written y) cond.arg then None else Some ()
            in
            let init, pre_loop = parse_init name loop.init in
            let rest = skipped @ todo in
            (* Same-variable increments beyond the primary contribute to step. *)
            let extra_step =
              rest
              |> List.filter (fun (i, _) -> Variable.equal i.var name)
              |> List.map fst
            in
            (* Increments of other variables: inc-slot entries plus
               body-origin additive ones. Body-origin entries stay in
               place; [extract_incs] prepends a [Decl i.var = ...]
               shadow at the top of the body that takes the
               iteration-start value, and the body's [Assign]s
               continue to mutate the shadow within the iteration. *)
            (* The increment must be the variable's one write in the
               loop ([c += 1; if (i == 0) c = 0;] is not [c0 + k]), and
               its argument must not change in the loop ([c += i] is not
               [c0 + i * k]). *)
            let invariant (i : Increment.t unop) =
              let fns = Exp.n_free_names i.arg Variable.Set.empty in
              not (Variable.Set.mem name fns || Variable.Set.exists written fns)
            in
            let only_write (i : Increment.t unop) =
              Variable.Map.find_opt i.var writes = Some 1
            in
            let other_incs =
              rest
              |> List.filter (fun (i, _) ->
                     (not (Variable.equal i.var name))
                     && closed_form_op i && invariant i && only_write i)
              |> List.map fst
            in
            let needs_shadow =
              b
              || List.exists
                   (fun (i, from_body) ->
                     from_body && Variable.equal i.var name)
                   rest
            in
            Some
              {
                other_incs;
                extra_step;
                needs_shadow;
                guarded =
                  (if has_continue then []
                   else
                     guarded_incs ~name ~written
                       ~count:(fun x -> Option.value ~default:0 (Variable.Map.find_opt x writes))
                       body);
                post_body = Stmt.Skip;
                loop_guard;
                init;
                pre_loop;
                name;
                cond;
                inc;
              }
          with
          | Some _ as o ->
              (* This increment worked, return it *)
              o
          | None ->
              (* This increment didn't work, try again *)
              iter ((inc, b) :: skipped) todo)
      | [] -> None (* Failed inference *)
    in
    tagged
    (* Infer a range *)
    |> iter []
    (* And if we find it, add the non-increments to post_body *)
    |> Option.map (fun x ->
        { x with post_body = Stmt.seq x.post_body inc_stmt })
    |> Option.map capture_entry_value

  (* Signed contribution of an additive increment. [Plus k] contributes
     +k, [Minus k] contributes -k. Returns None for non-additive ops. *)
  let signed_arg (i : Increment.t unop) : Exp.nexp option =
    match i.op with
    | Plus -> Some i.arg
    | Minus -> (
        match i.arg with Num n -> Some (Num (-n)) | a -> Some (Exp.n_uminus a))
    | _ -> None

  (* A relational condition fixes the direction on its own, but a not-equal
     one only names the value that stops the loop, never the side it is
     approached from, so there the direction has to be read off the total
     step. A step whose sign is not settled leaves the direction unknown and
     the loop is declined rather than guessed at. *)
  let direction (r : t) : Range.direction option =
    match r.cond.op with
    | Lt | Le -> Some Range.Increase
    | Ge | Gt -> Some Decrease
    | Neq -> (
        let total =
          List.fold_left
            (fun acc i ->
              let* acc = acc in
              let* s = signed_arg i in
              Some (Exp.n_plus acc s))
            (Some (Exp.Num 0))
            (r.inc :: r.extra_step)
        in
        match total with
        | Some (Num k) when k > 0 -> Some Increase
        | Some (Num k) when k < 0 -> Some Decrease
        | _ -> None)

  let infer_bounds (l : t) :
      (Exp.nexp * Exp.nexp * Range.direction) option =
    let init = Option.value ~default:(Exp.Var l.name) l.init in
    match l.cond with
    (* (int i = 0; i < 4; i++) *)
    | { op = Lt; arg = ub; _ } ->
        Some
          (init, Binary (Minus Signedness.Signed, ub, Num 1), Range.Increase)
    (* (int i = 0; i <= 4; i++) *)
    | { op = Le; arg = ub; _ } -> Some (init, ub, Increase)
    (* (int i = 4; i >= 0; i--) *)
    | { op = Ge; arg = lb; _ } -> Some (lb, init, Decrease)
    (* (int i = 4; i > 0; i--) *)
    | { op = Gt; arg = lb; _ } ->
        Some (Binary (Plus Signedness.Signed, Num 1, lb), init, Decrease)
    (* (int i = 0; i != n; i++), (int i = n; i != 0; i--) and the same
       three spellings written as a subtraction, (int i = 4; i - k; i++).
       The loop stops on reaching [bound], so [bound] itself is the first
       value the body does not see and the endpoint is the step before it. *)
    | { op = Neq; arg = bound; _ } -> (
        match direction l with
        | Some Increase -> Some (init, Exp.n_dec bound, Range.Increase)
        | Some Decrease -> Some (Exp.n_inc bound, init, Decrease)
        | None -> None)

  let infer_step (r : t) : Range.Step.t option =
    if r.extra_step = [] then
      (* No extras — original behavior. The arg is taken as-is and the
         direction is derived from the comparator by [infer_bounds]. *)
      match r.inc with
      | { op = Plus; arg = a; _ } | { op = Minus; arg = a; _ } ->
          Some (Range.Step.Plus a)
      | { op = Mult; arg = a; _ } | { op = Div; arg = a; _ } ->
          Some (Range.Step.Mult a)
      | { op = LeftShift; arg = Num a; _ }
      | { op = RightShift _; arg = Num a; _ } ->
          Some (Range.Step.Mult (Num (Stage0.Common.pow ~base:2 a)))
      | _ -> None
    else
      (* Extras present: only additive ops compose. Sum signed args. *)
      let extras_additive =
        List.for_all
          (fun i ->
            match i.op with Increment.Plus | Minus -> true | _ -> false)
          r.extra_step
      in
      match r.inc with
      | { op = Plus | Minus; _ } when extras_additive -> (
          let* primary = signed_arg r.inc in
          let total =
            List.fold_left
              (fun acc i ->
                match signed_arg i with
                | Some s -> Exp.n_plus acc s
                | None -> acc)
              primary r.extra_step
          in
          match (total, direction r) with
          | Num 0, _ -> None
          | Num n, Some Range.Increase when n > 0 ->
              Some (Range.Step.Plus (Num n))
          | Num n, Some Decrease when n < 0 ->
              Some (Range.Step.Plus (Num (-n)))
          | Num _, _ -> None (* sign mismatch with the loop's direction *)
          | _, Some Increase -> Some (Range.Step.Plus total)
          (* refuse symbolic step with decreasing or unknown direction *)
          | _, (Some Decrease | None) -> None)
      | _ -> None

  let to_range (r : t) : Range.t option =
    let* lower_bound, upper_bound, dir = infer_bounds r in
    let* step = infer_step r in
    Some (Range.make ~lower_bound ~step ~dir r.name upper_bound)
end

(* A loop that runs a few literal iterations and assigns a variable that
   has no closed form, such as an increment under a condition
   ([if (c) t[i++] = v;]), is unrolled: each copy declares the loop
   variable at its value, so the copies run the exact assignments in
   order, where the loop would make the variable unknown. *)
module Unroll = struct
  let max_iters = 16
  let max_statements = 512

  (* The values of a range whose bounds and step are literals. *)
  let values (r : Range.t) : int list option =
    let lit (n : Exp.nexp) = match Constfold.n_opt n with Num k -> Some k | _ -> None in
    let ( let* ) = Option.bind in
    let* lb = lit r.lower_bound in
    let* ub = lit r.upper_bound in
    let* next =
      match (r.step, r.dir) with
      | Plus s, Increase -> Option.bind (lit s) (fun s -> if s > 0 then Some (fun v -> v + s) else None)
      | Plus s, Decrease -> Option.bind (lit s) (fun s -> if s > 0 then Some (fun v -> v - s) else None)
      | Mult b, Increase ->
          Option.bind (lit b) (fun b -> if b >= 2 && lb >= 1 then Some (fun v -> v * b) else None)
      | Mult b, Decrease ->
          Option.bind (lit b) (fun b -> if b >= 2 && lb >= 1 then Some (fun v -> v / b) else None)
    in
    let rec go v n acc =
      if v < lb || v > ub then Some (List.rev acc)
      else if n >= max_iters then None
      else go (next v) (n + 1) (v :: acc)
    in
    go (match r.dir with Increase -> lb | Decrease -> ub) 0 []

  (* The names in a statement itself, without the statements in it. *)
  let node_names (s : Stmt.t) : Variable.Set.t =
    let acc = ref Variable.Set.empty in
    let add x = acc := Variable.Set.add x !acc in
    let n e = acc := Exp.n_free_names e !acc; e in
    let b e = acc := Exp.b_free_names e !acc in
    let access path index guard =
      ignore (Field_path.map n path);
      List.iter (fun e -> ignore (n e)) index;
      Option.iter b guard
    in
    (match s with
    | Skip | Seq _ | Star _ -> ()
    | Sync y -> ignore (Sync.map n y)
    | Assert a -> b a.cond
    | Read r ->
        access r.path r.index r.guard;
        Option.iter (fun (_, x) -> add x) r.target
    | Write w -> access w.path w.index w.guard
    | Atomic a ->
        ignore (Atomic.map n a.atomic);
        access a.path a.index a.guard;
        add a.target
    | LocationAlias l ->
        add l.target;
        acc := Pointer.free_names l.pointer !acc
    | Decl d ->
        add d.var;
        Option.iter (fun e -> ignore (n e)) d.init
    | Assign a ->
        add a.var;
        ignore (n a.data)
    | If (c, _, _) -> b c
    | For (r, _) -> acc := Range.free_names r !acc
    | Call c ->
        List.iter (fun e -> ignore (n e)) c.args;
        Option.iter (fun (x, _) -> add x) c.result);
    !acc

  (* The names that a statement and the statements in it read or write. *)
  let names (s : Stmt.t) : Variable.Set.t =
    Stmt.fold (fun s acc -> Variable.Set.union (node_names s) acc) s Variable.Set.empty

  (* Whether [body] can read the value of [x] from the iteration before:
     not when every path sets [x] from other names before it names [x]
     ([n4 = 0] before an inner loop, a [const int base = ...] in each
     iteration of an inner loop). A branch sets [x] when both arms do, a
     loop never (it can run no iteration); a statement that names [x]
     otherwise reads it. *)
  let carries (body : Stmt.t) (x : Variable.t) : bool =
    let rec go : Stmt.t list -> [ `Reads | `Sets | `Neither ] = function
      | [] -> `Neither
      | (Assign { var; data; _ } | Decl { var; init = Some data; _ }) :: _
        when Variable.equal var x && not (Exp.n_mem x data) ->
          `Sets
      | If (c, p, q) :: rest when not (Exp.b_mem x c) -> (
          match (go (Stmt.to_list p), go (Stmt.to_list q)) with
          | `Reads, _ | _, `Reads -> `Reads
          | `Sets, `Sets -> `Sets
          | _ -> go rest)
      | For (r, b) :: rest when not (Variable.Set.mem x (Range.free_names r Variable.Set.empty)) -> (
          match go (Stmt.to_list b) with `Reads -> `Reads | _ -> go rest)
      | s :: rest -> if Variable.Set.mem x (names s) then `Reads else go rest
    in
    (* A value that only flows into [x] itself ([base = c ? e : base]) is
       never seen. *)
    let used =
      Stmt.fold
        (fun s acc ->
          acc
          ||
          match s with
          | Assign { var; _ } when Variable.equal var x -> false
          | s -> Variable.Set.mem x (node_names s))
        body false
    in
    used && go (Stmt.to_list body) = `Reads

  (* Whether [body] carries a variable that it does not declare, other
     than the ones in [closed] (whose values have a closed form). *)
  let assigns_other (closed : Variable.Set.t) (body : Stmt.t) : bool =
    let declared =
      Stmt.fold
        (fun s acc -> match s with Decl d -> Variable.Set.add d.var acc | _ -> acc)
        body Variable.Set.empty
    in
    let assigned =
      Stmt.fold
        (fun s acc ->
          match s with
          | Assign a when not (Variable.Set.mem a.var declared || Variable.Set.mem a.var closed) ->
              Variable.Set.add a.var acc
          | _ -> acc)
        body Variable.Set.empty
    in
    Variable.Set.exists (carries body) assigned

  let size (body : Stmt.t) : int = Stmt.fold (fun _ n -> n + 1) body 0
end

(* Whether [init] declares [x], so that it is out of scope after the
   loop. *)
let rec declares (x : Variable.t) : Stmt.t -> bool = function
  | Decl d -> Variable.equal d.var x
  | Seq (p, q) -> declares x p || declares x q
  | _ -> false

(* The value of an additive loop's variable after the loop: the first
   value past the range, or its start when the range is empty. *)
let exit_value (r : Range.t) : Exp.nexp option =
  match (r.step, Range.last r) with
  | Plus s, Some last ->
      let start, next =
        match r.dir with
        | Increase -> (r.lower_bound, Exp.n_plus last s)
        | Decrease -> (r.upper_bound, Exp.n_minus last s)
      in
      Some (Exp.n_if (Range.has_next r) next start)
  | _ -> None

let to_stmt ?(has_break = false) ?(has_continue = false) (l : t) (body : Stmt.t) : Stmt.t =
  (* An empty body still runs the init and the increments: the loop
     variable and the stepped variables have their values after it. *)
  begin
    (* A loop variable declared before the loop has its exit value after
       it; left out, the code after the loop saw its value from before. *)
    let exit (inf : Infer.t) (r : Range.t) : Stmt.t =
      if declares r.var l.init then Skip
      else
        let exact =
          (not has_break) && inf.loop_guard = Exp.Bool true && (not inf.needs_shadow)
          && inf.extra_step = []
        in
        match if exact then exit_value r else None with
        | Some v -> Stmt.assign Ty.int r.var v
        | None -> Stmt.decl (Decl.unset r.var)
    in
    match
      let* inf = Infer.parse ~has_continue ~body l in
      let* r = Infer.to_range inf in
      Some (inf, r)
    with
    | Some (inf, r)
      when (not has_break) && (not has_continue) && (not inf.needs_shadow)
           && inf.extra_step = [] && inf.loop_guard = Exp.Bool true
           && not (Variable.Map.mem r.var (Infer.writes (Stmt.seq body inf.post_body) Variable.Map.empty))
           && Unroll.assigns_other
                (Variable.Set.of_list (List.map (fun (i : Increment.t Infer.unop) -> i.var) inf.other_incs))
                (Stmt.seq body inf.post_body)
           && (match Unroll.values r with
              | Some vs -> List.length vs * Unroll.size (Stmt.seq body inf.post_body) <= Unroll.max_statements
              | None -> false) ->
        let copy v =
          Stmt.from_list [ Stmt.decl (Decl.set r.var (Num v)); body; inf.post_body ]
        in
        (* A branch scopes the copies' declarations of the loop variable,
           and the variables the copies assign are unknown after it, as
           after a loop. *)
        let copies = Stmt.from_list (List.map copy (Option.get (Unroll.values r))) in
        Stmt.from_list [ inf.pre_loop; If (Exp.Bool true, copies, Skip); exit inf r ]
    | Some (inf, r) ->
        (* When the loop variable is mutated inside the body, shadow it
           with [Decl x = x] so the body's writes target an iteration-local
           binding rather than the For-loop's range variable. *)
        let body =
          if inf.needs_shadow then
            Stmt.seq (Stmt.decl_set inf.name (Var inf.name)) body
          else body
        in
        (* Prepend the closed-form [Decl] shadows of the other
           variables' increments inside the [If] branch, so
           [Scoped.Code.fix_assigns] sees the shadow as defining the
           variable before it processes the branch's [Assign]s (which
           mutate the shadow); [post_for] gives each one's value after
           the loop, exact or unknown, and [defs] defines the functions
           the values use ([Infer.closed_forms]). *)
        let exact = (not has_break) && inf.loop_guard = Exp.Bool true in
        let defs, in_loop, post_for = Infer.closed_forms ~exact r inf.other_incs in
        let gdefs, gin_loop, gpost_for = Infer.closed_forms ~exact:false r inf.guarded in
        let defs = Stmt.seq defs gdefs and in_loop = Stmt.seq in_loop gin_loop
        and post_for = Stmt.seq post_for gpost_for in
        let body = Stmt.seq in_loop body in
        let body =
          Stmt.from_list
            [ Stmt.if_ inf.loop_guard body Skip; inf.post_body ]
        in
        Stmt.from_list [ inf.pre_loop; defs; For (r, body); post_for; exit inf r ]
    | None ->
        let body = Stmt.If (l.cond, Stmt.seq body l.inc, Skip) in
        Stmt.seq l.init (Star body)

  end

let infer_while ?(has_break = false) ?(has_continue = false) (cond : Exp.bexp) (body : Stmt.t) : Stmt.t =
  let f = { init = Skip; inc = Stmt.last body; cond } in
  to_stmt ~has_break ~has_continue f (Stmt.skip_last body)
