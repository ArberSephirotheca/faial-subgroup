(* A fixed, loop-free event skeleton with symbolic completion interleavings.
   Instruction names and operand effects are supplied by declarations; this
   module owns object lifetime, phases, accounting and observation rules. *)
module A = Async_protocol
module E = Protocols.Exp
module J = Yojson.Basic
open Protocols

type selector = Token of string | Parity of int

type operation =
  | Initialize of string * int
  | Invalidate of string
  | Expect of string * int
  | Arrive of { object_id : string; count : int; expect : int; token : string }
  | Issue of {
      id : string;
      object_id : string;
      units : int;
      effects : A.memory_effect list;
      async_proxy : bool;
    }
  | Observe of {
      object_id : string;
      selector : selector;
      blocking : bool;
      acquire : bool;
    }
  | Read of A.footprint
  | Write of A.footprint
  | Fence
  | Exit

type request = {
  resources : A.resource list;
  events : operation list;
  timeout_ms : int;
  count_limit : int;
  max_copies_per_phase : int;
}

let extend fields = function
  | `Assoc xs ->
      `Assoc
        (List.filter (fun (key, _) -> not (List.mem_assoc key fields)) xs
        @ fields)
  | _ -> assert false

let unknown ?guarantees ~contract ~protocol_premise reason =
  A.unknown ?guarantees ~contract ~protocol_premise
    ~category:A.Missing_semantics reason
  |> extend
       [
         ("protocol_validity", `String "unknown");
         ("progress", `String "unknown");
         ("diagnostic_class", `String "unsupported");
       ]

type object_state = {
  live : Z3.Expr.expr;
  life : Z3.Expr.expr;
  phase : Z3.Expr.expr;
  expected : Z3.Expr.expr;
  arrivals : Z3.Expr.expr;
  tx : Z3.Expr.expr;
  seen : Z3.Expr.expr;
}

type issue_state = {
  issued : Z3.Expr.expr;
  done_ : Z3.Expr.expr;
  released : Z3.Expr.expr;
  issue_life : Z3.Expr.expr;
  issue_phase : Z3.Expr.expr;
}

type token_state = {
  valid : Z3.Expr.expr;
  token_object : Z3.Expr.expr;
  token_life : Z3.Expr.expr;
  token_phase : Z3.Expr.expr;
}

type state = {
  pc : Z3.Expr.expr;
  invalid : Z3.Expr.expr;
  invalid_at : Z3.Expr.expr;
  bounds_bad : Z3.Expr.expr;
  memory_bad : Z3.Expr.expr;
  final_bad : Z3.Expr.expr;
  objects : object_state array;
  issues : issue_state array;
  tokens : token_state array;
}

let verify_request ?(guarantees = Async_guarantee.defaults)
    ?(reachability = false) ~contract ~protocol_premise (r : request) =
  let failed reason = unknown ~guarantees ~contract ~protocol_premise reason in
  try
    let events = Array.of_list r.events in
    let n = Array.length events in
    if
      n = 0 || n > 64 || r.count_limit < 1 || r.count_limit > 1_048_575
      || r.max_copies_per_phase < 1 || r.max_copies_per_phase > 8
      || r.timeout_ms < 1 || r.timeout_ms > 30_000
    then A.reject "Counted core event/count/timeout limit";
    if
      events.(n - 1) <> Exit
      || Array.exists
           (fun (op : operation) -> op = Exit)
           (Array.sub events 0 (n - 1))
    then A.reject "Counted core requires one final exit";
    let object_name = function
      | Initialize (o, _) | Invalidate o | Expect (o, _) -> Some o
      | Arrive x -> Some x.object_id
      | Issue x -> Some x.object_id
      | Observe x -> Some x.object_id
      | _ -> None
    in
    let objects =
      List.filter_map object_name r.events
      |> List.sort_uniq String.compare
      |> Array.of_list
    in
    let issue_defs =
      Array.to_list events
      |> List.mapi (fun i op ->
          match op with
          | Issue x ->
              Some (i, x.id, x.object_id, x.units, x.effects, x.async_proxy)
          | _ -> None)
      |> List.filter_map Fun.id |> Array.of_list
    in
    let token_names =
      List.filter_map (function Arrive x -> Some x.token | _ -> None) r.events
      |> List.sort_uniq String.compare
      |> Array.of_list
    in
    let m = Array.length issue_defs in
    if Array.length objects > 2 || m > 8 then
      A.reject "Counted core object/issue limit";
    let find array value =
      let rec loop i =
        if i = Array.length array then A.reject "Unknown counted identity"
        else if array.(i) = value then i
        else loop (i + 1)
      in
      loop 0
    in
    let resource name =
      match
        List.find_opt (fun (x : A.resource) -> x.name = name) r.resources
      with
      | Some x -> x
      | None -> A.reject "Unknown counted allocation"
    in
    let literal = function
      | E.Num n -> n
      | _ -> A.reject "Counted core requires literal integer footprints"
    in
    let validate_footprint (f : A.footprint) =
      ignore (literal f.offset);
      ignore (literal (resource f.resource).extent);
      if f.bytes < 1 || f.bytes > 4096 then
        A.reject "Counted core footprint width limit"
    in
    Array.iter
      (fun name ->
        if not (resource name).shared then
          A.reject "Object requires shared storage")
      objects;
    Array.iter
      (function
        | Read f | Write f -> validate_footprint f
        | Issue x ->
            if
              x.units < 1 || x.units > r.count_limit || x.effects = []
              || List.length x.effects > 4
            then A.reject "Counted core issue declaration limit";
            List.iter
              (fun (eff : A.memory_effect) ->
                validate_footprint eff.footprint;
                match eff.lifetime with
                | A.Instant | A.Until A.Complete -> ()
                | _ ->
                    A.reject
                      "Counted core supports one physical completion milestone")
              x.effects
        | _ -> ())
      events;
    let names =
      Array.to_list issue_defs |> List.map (fun (_, id, _, _, _, _) -> id)
    in
    if List.length names <> List.length (List.sort_uniq String.compare names)
    then A.reject "Duplicate issue identity";
    let ar : A.request =
      {
        parameters = [];
        assumptions = [];
        nonlinear = false;
    grid = None;
        actors = 1;
        resources = r.resources;
        events = [];
        exit_time = E.Num n;
        timeout_ms = r.timeout_ms;
      }
    in
    let e : A.engine =
      {
        r = ar;
        granted = Async_guarantee.normalize guarantees;
        ctx = Subgroup_solver.create_context (A.solver_config ar);
        multiples = [];
        queries = 0;
        formula_bytes = 0;
        evidence = [];
        fresh = 0;
      }
    in
    let int = A.const e
    and eq = A.eq e
    and and_ = A.and_ e
    and or_ = A.or_ e
    and not_ = A.not_ e
    and le = A.le e
    and lt = A.lt e
    and add = A.add e in
    let yes = Z3.Boolean.mk_true e.ctx and no = Z3.Boolean.mk_false e.ctx in
    let ite = Z3.Boolean.mk_ite e.ctx in
    let sub a b = Z3.Arithmetic.mk_sub e.ctx [ a; b ] in
    let modulo a b = Z3.Arithmetic.Integer.mk_mod e.ctx a b in
    let neq a b = not_ (eq a b) in
    let bool b = if b then yes else no in
    let in_count x =
      and_ [ le (int (-r.count_limit)) x; le x (int r.count_limit) ]
    in
    let index_object name = find objects name in
    let update array i value =
      Array.mapi (fun j old -> if i = j then value else old) array
    in
    let map_state f s =
      let object_ o =
        {
          live = f o.live;
          life = f o.life;
          phase = f o.phase;
          expected = f o.expected;
          arrivals = f o.arrivals;
          tx = f o.tx;
          seen = f o.seen;
        }
      in
      let issue o =
        {
          issued = f o.issued;
          done_ = f o.done_;
          released = f o.released;
          issue_life = f o.issue_life;
          issue_phase = f o.issue_phase;
        }
      in
      let token o =
        {
          valid = f o.valid;
          token_object = f o.token_object;
          token_life = f o.token_life;
          token_phase = f o.token_phase;
        }
      in
      {
        pc = f s.pc;
        invalid = f s.invalid;
        invalid_at = f s.invalid_at;
        bounds_bad = f s.bounds_bad;
        memory_bad = f s.memory_bad;
        final_bad = f s.final_bad;
        objects = Array.map object_ s.objects;
        issues = Array.map issue s.issues;
        tokens = Array.map token s.tokens;
      }
    in
    let flatten s =
      [ s.pc; s.invalid; s.invalid_at; s.bounds_bad; s.memory_bad; s.final_bad ]
      @ (Array.to_list s.objects
        |> List.concat_map (fun o ->
            [ o.live; o.life; o.phase; o.expected; o.arrivals; o.tx; o.seen ]))
      @ (Array.to_list s.issues
        |> List.concat_map (fun o ->
            [ o.issued; o.done_; o.released; o.issue_life; o.issue_phase ]))
      @ (Array.to_list s.tokens
        |> List.concat_map (fun o ->
            [ o.valid; o.token_object; o.token_life; o.token_phase ]))
    in
    let initial =
      {
        pc = int 0;
        invalid = no;
        invalid_at = int (-1);
        bounds_bad = no;
        memory_bad = no;
        final_bad = no;
        objects =
          Array.map
            (fun _ ->
              {
                live = no;
                life = int 0;
                phase = int 0;
                expected = int 0;
                arrivals = int 0;
                tx = int 0;
                seen = int (-1);
              })
            objects;
        issues =
          Array.map
            (fun _ ->
              {
                issued = no;
                done_ = no;
                released = no;
                issue_life = int 0;
                issue_phase = int 0;
              })
            issue_defs;
        tokens =
          Array.map
            (fun _ ->
              {
                valid = no;
                token_object = int (-1);
                token_life = int 0;
                token_phase = int 0;
              })
            token_names;
      }
    in
    let named step template =
      let count = ref 0 in
      map_state
        (fun x ->
          incr count;
          Z3.Expr.mk_const_s e.ctx
            (Printf.sprintf "counted_%d_%d" step !count)
            (Z3.Expr.get_sort x))
        template
    in
    let normalize o =
      let complete = and_ [ eq o.arrivals (int 0); eq o.tx (int 0) ] in
      {
        o with
        phase = ite complete (add o.phase (int 1)) o.phase;
        arrivals = ite complete o.expected o.arrivals;
      }
    in
    let protocol_failure s i bad =
      {
        s with
        invalid = or_ [ s.invalid; bad ];
        invalid_at = ite bad (int i) s.invalid_at;
      }
    in
    let bound_bad (f : A.footprint) =
      let offset = literal f.offset
      and extent = literal (resource f.resource).extent in
      bool (offset < 0 || offset > extent - f.bytes || offset mod f.bytes <> 0)
    in
    (* Delegate byte coincidence and conflict-mode checks to the same pair core
       used by ordinary Faial memory obligations. The fresh byte witnesses are
       existential in counterexample queries, not schedule enumeration. *)
    let pair_cache = Hashtbl.create 32 in
    let conflict (left : A.memory_effect) (right : A.memory_effect) =
      let key = (left, right) in
      match Hashtbl.find_opt pair_cache key with
      | Some formula -> formula
      | None ->
          let instance site (eff : A.memory_effect) =
            let byte =
              Protocols.Variable.from_name
                ("counted_byte_" ^ string_of_int e.fresh)
            in
            e.fresh <- e.fresh + 1;
            let mode =
              if eff.write then Protocols.Access.Mode.Write None
              else Protocols.Access.Mode.Read
            in
            let access, condition =
              Memory_event.Access_pair.byte_access ~mode eff.footprint ~byte
            in
            ({
               Memory_event.Access_pair.access;
               condition;
               actor = [ E.Num 0 ];
               generation = [];
               site;
               lifetime = Memory_event.Access_pair.Outstanding site;
             }
              : Memory_event.Access_pair.instance)
          in
          let formula =
            Memory_event.Access_pair.conflict (instance "left" left)
              (instance "right" right)
            |> Protocols.Formula.make
            |> Gen_z3.IntGen.b_to_expr e.ctx
          in
          Hashtbl.add pair_cache key formula;
          formula
    in
    let ordinary write footprint : A.memory_effect =
      { footprint; write; lifetime = A.Instant }
    in
    (* A released async-proxy issue stays outstanding for a later generic
       access unless completion makes async writes visible to the generic
       proxy. Release still orders it before later async issues. *)
    let outstanding ~generic s effects =
      Array.to_list
        (Array.mapi
           (fun j (_, _, _, _, prior, async_proxy) ->
             let visible =
               if
                 generic && async_proxy
                 && not
                      (A.granted e
                         Async_guarantee.Proxy_completion_async_to_generic)
               then no
               else s.issues.(j).released
             in
             and_
               [
                 s.issues.(j).issued;
                 not_ visible;
                 or_
                   (List.concat_map
                      (fun (a : A.memory_effect) ->
                        match a.lifetime with
                        | A.Instant -> []
                        | _ -> List.map (conflict a) effects)
                      prior);
               ])
           issue_defs)
      |> or_
    in
    let has_fence lo hi =
      let rec loop i = i < hi && (events.(i) = Fence || loop (i + 1)) in
      loop (lo + 1)
    in
    let fence_orders = A.granted e Async_guarantee.Proxy_fence_generic_to_async
    and po_orders = A.granted e Async_guarantee.Proxy_po_generic_to_async in
    let proxy_conflicts i effects =
      Array.to_list events
      |> List.mapi (fun j op ->
          if j >= i || po_orders || (fence_orders && has_fence j i) then no
          else
            match op with
            | (Read f | Write f) when (resource f.resource).shared ->
                let eff =
                  ordinary (match op with Write _ -> true | _ -> false) f
                in
                List.map (conflict eff) effects |> or_
            | _ -> no)
      |> or_
    in
    let selector s oi = function
      | Token name -> (
          match Array.to_list token_names |> List.find_index (( = ) name) with
          | None -> (no, no, int (-1))
          | Some ti ->
              let token = s.tokens.(ti) and object_ = s.objects.(oi) in
              ( and_
                  [
                    token.valid;
                    eq token.token_object (int oi);
                    eq token.token_life object_.life;
                    le token.token_phase object_.phase;
                    le (sub object_.phase (int 1)) token.token_phase;
                  ],
                lt token.token_phase object_.phase,
                token.token_phase ))
      | Parity parity ->
          let o = s.objects.(oi) in
          let same = eq (modulo o.phase (int 2)) (int parity) in
          ( and_
              [
                bool (parity = 0 || parity = 1);
                or_ [ same; lt (int 0) o.phase ];
              ],
            and_ [ not_ same; lt (int 0) o.phase ],
            ite same o.phase (sub o.phase (int 1)) )
    in
    let actor s i op =
      let next = { s with pc = int (i + 1) } in
      let object_update oi o bad =
        protocol_failure { next with objects = update s.objects oi o } i bad
      in
      match op with
      | Initialize (name, count) ->
          let oi = index_object name in
          let o = s.objects.(oi) in
          let bad = or_ [ o.live; bool (count < 1 || count > r.count_limit) ] in
          ( yes,
            object_update oi
              {
                live = yes;
                life = add o.life (int 1);
                phase = int 0;
                expected = int count;
                arrivals = int count;
                tx = int 0;
                seen = int (-1);
              }
              bad )
      | Invalidate name ->
          let oi = index_object name in
          let o = s.objects.(oi) in
          let pending =
            Array.to_list
              (Array.mapi
                 (fun j (_, _, ob, _, _, _) ->
                   and_
                     [
                       bool (ob = name);
                       s.issues.(j).issued;
                       not_ s.issues.(j).done_;
                     ])
                 issue_defs)
            |> or_
          in
          ( yes,
            object_update oi { o with live = no } (or_ [ not_ o.live; pending ])
          )
      | Expect (name, units) ->
          let oi = index_object name in
          let o = s.objects.(oi) in
          let tx = add o.tx (int units) in
          ( yes,
            object_update oi
              (normalize { o with tx })
              (or_ [ not_ o.live; bool (units < 0); not_ (in_count tx) ]) )
      | Arrive x ->
          let oi = index_object x.object_id and ti = find token_names x.token in
          let o = s.objects.(oi) in
          let tx = add o.tx (int x.expect) in
          let bad =
            or_
              [
                not_ o.live;
                bool (x.count < 1 || x.expect < 0);
                lt o.arrivals (int x.count);
                not_ (in_count tx);
                and_ [ lt (int 0) o.phase; lt o.seen (sub o.phase (int 1)) ];
              ]
          in
          let updated =
            object_update oi
              (normalize { o with tx; arrivals = sub o.arrivals (int x.count) })
              bad
          in
          ( yes,
            {
              updated with
              tokens =
                update s.tokens ti
                  {
                    valid = yes;
                    token_object = int oi;
                    token_life = o.life;
                    token_phase = o.phase;
                  };
            } )
      | Issue x ->
          let oi = index_object x.object_id in
          let o = s.objects.(oi) in
          let j =
            Array.to_list issue_defs
            |> List.find_index (fun (site, _, _, _, _, _) -> site = i)
            |> Option.get
          in
          let bounds =
            List.map
              (fun (ef : A.memory_effect) -> bound_bad ef.footprint)
              x.effects
            |> or_
          in
          let bad_memory =
            or_
              [
                outstanding ~generic:(not x.async_proxy) s x.effects;
                (if x.async_proxy then proxy_conflicts i x.effects else no);
              ]
          in
          let next =
            {
              next with
              issues =
                update s.issues j
                  {
                    issued = yes;
                    done_ = no;
                    released = no;
                    issue_life = o.life;
                    issue_phase = o.phase;
                  };
              bounds_bad = or_ [ s.bounds_bad; bounds ];
              memory_bad = or_ [ s.memory_bad; bad_memory ];
            }
          in
          (yes, protocol_failure next i (not_ o.live))
      | Observe x ->
          let oi = index_object x.object_id in
          let o = s.objects.(oi) in
          let valid, success, phase = selector s oi x.selector in
          let bad = or_ [ not_ o.live; not_ valid ] in
          let enabled = if x.blocking then or_ [ bad; success ] else yes in
          let success = and_ [ not_ bad; success ] in
          let o =
            {
              o with
              seen = ite (and_ [ success; lt o.seen phase ]) phase o.seen;
            }
          in
          let issues =
            Array.mapi
              (fun j op ->
                let _, _, name, _, _, _ = issue_defs.(j) in
                {
                  op with
                  released =
                    or_
                      [
                        op.released;
                        and_
                          [
                            success;
                            bool
                              (A.granted e
                                 (if x.acquire then
                                    Async_guarantee
                                    .Mbarrier_acquire_wait_publishes
                                  else
                                    Async_guarantee
                                    .Mbarrier_relaxed_wait_publishes));
                            bool (name = x.object_id);
                            op.issued;
                            op.done_;
                            eq op.issue_life o.life;
                            eq op.issue_phase phase;
                          ];
                      ];
                })
              s.issues
          in
          ( enabled,
            protocol_failure
              { next with objects = update s.objects oi o; issues }
              i bad )
      | Read f | Write f ->
          let eff = ordinary (match op with Write _ -> true | _ -> false) f in
          ( yes,
            {
              next with
              bounds_bad = or_ [ s.bounds_bad; bound_bad f ];
              memory_bad =
                or_ [ s.memory_bad; outstanding ~generic:true s [ eff ] ];
            } )
      | Fence -> (yes, next)
      | Exit ->
          let pending =
            Array.to_list s.issues
            |> List.map (fun op -> and_ [ op.issued; not_ op.done_ ])
            |> or_
          in
          (yes, { next with final_bad = or_ [ s.final_bad; pending ] })
    in
    let complete s j =
      let _, _, name, units, _, _ = issue_defs.(j) in
      let oi = index_object name in
      let op = s.issues.(j) and o = s.objects.(oi) in
      let tx = sub o.tx (int units) in
      let bad =
        or_
          [
            not_ o.live;
            neq op.issue_life o.life;
            neq op.issue_phase o.phase;
            not_ (in_count tx);
          ]
      in
      let updated =
        {
          s with
          objects = update s.objects oi (normalize { o with tx });
          issues = update s.issues j { op with done_ = yes };
        }
      in
      (and_ [ op.issued; not_ op.done_ ], protocol_failure updated (n + j) bad)
    in
    let constraints = ref [] in
    let unsupported_prefixes = ref [] in
    let current = ref (named 0 initial) in
    constraints := List.map2 eq (flatten !current) (flatten initial);
    for step = 0 to n + m - 1 do
      let s = !current in
      let choice = A.var e (Printf.sprintf "counted_action_%d" step) in
      let active = and_ [ not_ s.invalid; lt s.pc (int n) ] in
      let actors =
        Array.to_list
          (Array.mapi
             (fun i op ->
               let enabled, next = actor s i op in
               (* The declared profile limits all issues in one logical
                  object phase, including operations that already completed.
                  Query reachable prefixes rather than assuming the limit. *)
               (match op with
               | Issue x ->
                   let o = s.objects.(index_object x.object_id) in
                   let prior =
                     Array.to_list
                       (Array.mapi
                          (fun j (site, _, object_id, _, _, _) ->
                            if site >= i || object_id <> x.object_id then int 0
                            else
                              let issued = s.issues.(j) in
                              ite
                                (and_
                                   [
                                     issued.issued;
                                     eq issued.issue_life o.life;
                                     eq issued.issue_phase o.phase;
                                   ])
                                (int 1) (int 0))
                          issue_defs)
                     |> List.fold_left add (int 0)
                   in
                   unsupported_prefixes :=
                     and_
                       [
                         active;
                         eq choice (int 0);
                         eq s.pc (int i);
                         enabled;
                         le (int r.max_copies_per_phase) prior;
                       ]
                     :: !unsupported_prefixes
               | _ -> ());
               (and_ [ eq s.pc (int i); enabled ], next))
             events)
      in
      let completions =
        Array.to_list (Array.mapi (fun j _ -> complete s j) issue_defs)
      in
      let enabled = List.map fst actors @ List.map fst completions |> or_ in
      let branches =
        List.map
          (fun (guard, next) ->
            (and_ [ active; eq choice (int 0); guard ], next))
          actors
        @ List.mapi
            (fun j (guard, next) ->
              (and_ [ active; eq choice (int (j + 1)); guard ], next))
            completions
      in
      let stutter =
        and_ [ eq choice (int (m + 1)); or_ [ not_ active; not_ enabled ] ]
      in
      constraints := or_ (stutter :: List.map fst branches) :: !constraints;
      let next = named (step + 1) initial in
      let base = Array.of_list (flatten s) and next_fields = flatten next in
      let alternatives =
        List.map (fun (g, s) -> (g, Array.of_list (flatten s))) branches
      in
      List.iteri
        (fun i target ->
          let expr =
            List.fold_left
              (fun rest (guard, values) ->
                if Z3.Expr.equal values.(i) base.(i) then rest
                else ite guard values.(i) rest)
              base.(i) alternatives
          in
          constraints := eq target expr :: !constraints)
        next_fields;
      current := next
    done;
    let last = !current in
    let trace = and_ !constraints in
    (* Each query uses the same transition relation. Store that relation once,
       with independently replayable query suffixes, rather than duplicating a
       large solver transcript for every property in the bounded JSON report. *)
    let replay = Z3.Solver.mk_simple_solver e.ctx in
    Z3.Solver.add replay [ trace ];
    (* This encoding emits only generated identifier names, integer literals,
       and solver operators: no quoted symbols, strings, or comments whose
       whitespace would carry meaning. *)
    let compact_smt text =
      text
      |> String.map (function '\n' | '\r' | '\t' -> ' ' | c -> c)
      |> String.split_on_char ' '
      |> List.filter (( <> ) "")
      |> String.concat " "
    in
    let shared_smt = compact_smt (Z3.Solver.to_string replay) ^ "\n" in
    let query property condition =
      let result =
        A.check_all e property [ (property, and_ [ trace; condition ]) ]
      in
      (match e.evidence with
      | `Assoc fields :: rest ->
          e.evidence <-
            `Assoc
              (List.remove_assoc "smt" fields
              @ [
                  ( "smt_suffix",
                    `String
                      ("(assert "
                      ^ compact_smt (Z3.Expr.to_string condition)
                      ^ ")\n(check-sat)\n") );
                ])
            :: rest
      | _ -> ());
      result
    in
    let precondition = query "protocol_precondition" last.invalid in
    let profile_limit =
      query "max_copies_per_phase" (or_ !unsupported_prefixes)
    in
    let blocked =
      Array.to_list
        (Array.mapi
           (fun i op ->
             match op with
             | Observe x when x.blocking ->
                 let oi = index_object x.object_id in
                 Some (and_ [ eq last.pc (int i); not_ last.invalid ], oi)
             | _ -> None)
           events)
      |> List.filter_map Fun.id
    in
    let imbalance =
      List.map
        (fun (guard, oi) -> and_ [ guard; neq last.objects.(oi).tx (int 0) ])
        blocked
      |> or_
    in
    let accounting = query "transaction_accounting" imbalance in
    let blocked_arrival =
      List.map
        (fun (guard, oi) ->
          and_ [ guard; lt (int 0) last.objects.(oi).arrivals ])
        blocked
      |> or_
    in
    let progress = query "blocked_by_arrivals" blocked_arrival in
    let reaches_exit = query "exit_reachable" (eq last.pc (int n)) in
    let is_bad (p : A.property) =
      match p.status with A.Violation _ -> true | _ -> false
    in
    let is_unknown (p : A.property) =
      match p.status with A.Unknown _ -> true | _ -> false
    in
    let all_unknown category reason =
      List.map
        (fun property ->
          { A.property; status = A.Unknown (category, reason); reason })
        A.property_names
    in
    (* Optional non-vacuity evidence; see Async_protocol.reachability_json.
       The program counter advances exactly when an actor executes its event,
       so event i ran in an execution whose final counter exceeds i. These
       queries run after every other query, leaving other evidence unchanged. *)
    let reachability_field () =
      if not reachability then []
      else
        [
          ( "reachability",
            Array.to_list events
            |> List.mapi (fun i op -> (i, op))
            |> List.filter_map (fun (i, (op : operation)) ->
                (match op with
                  | Issue x -> Some (x.id, "issue")
                  | Read _ -> Some (Printf.sprintf "event_%d" i, "read")
                  | Write _ -> Some (Printf.sprintf "event_%d" i, "write")
                  | _ -> None)
                |> Option.map (fun (id, kind) ->
                    (id, kind, query ("reachable " ^ id) (lt (int i) last.pc))))
            |> A.reachability_json );
        ]
    in
    let finish properties validity progress diagnostic extra =
      let reach = reachability_field () in
      A.report ~engine:e ~contract ~protocol_premise ~guarantees
        ~timeout_ms:r.timeout_ms properties
      |> extend
           ([
              ("protocol_validity", `String validity);
              ("progress", `String progress);
              ("diagnostic_class", `String diagnostic);
              ( "symbolic_encoding",
                `Assoc
                  [
                    ("format", `String "smt-lib2-shared-prefix-v1");
                    ("smt_prefix", `String shared_smt);
                    ("steps", `Int (n + m));
                    ("actor_events", `Int n);
                    ("completion_events", `Int m);
                    ("max_copies_per_phase", `Int r.max_copies_per_phase);
                    ( "replay",
                      `String
                        "For each query, concatenate smt_prefix and its \
                         smt_suffix in a fresh solver process" );
                  ] );
            ]
           @ reach @ extra)
    in
    if is_bad profile_limit then
      finish
        (all_unknown A.Missing_semantics
           "A reachable issue exceeds the declared maximum copies per object \
            phase")
        "unknown" "unknown" "unsupported" []
    else if is_unknown profile_limit then
      finish
        (all_unknown A.Solver_limit
           "The declared maximum copies per phase could not be established")
        "unknown" "unknown" "unsupported" []
    else if is_bad precondition || is_bad accounting then
      let cause = if is_bad precondition then precondition else accounting in
      let witness =
        match cause.status with A.Violation w -> w | _ -> assert false
      in
      finish
        (all_unknown A.Modeled_violation
           "A reachable protocol precondition/accounting failure invalidates \
            safety judgments")
        "violation"
        (if is_bad accounting && not (is_bad precondition) then
           "blocked_by_transaction_balance"
         else "not_claimed")
        (if is_bad precondition then "protocol_precondition"
         else "transaction_accounting")
        [ ("verdict", `String "violation"); ("protocol_witness", witness) ]
    else if
      List.exists is_unknown
        [ precondition; accounting; progress; reaches_exit ]
    then
      finish
        (all_unknown A.Solver_limit
           "Counted protocol reachability query was inconclusive")
        "unknown" "unknown" "unsupported" []
    else
      let bounds = query "access_bounds" last.bounds_bad in
      let memory = query "memory_ordering" last.memory_bad in
      let finalization = query "finalization" last.final_bad in
      let participation =
        {
          A.property = "participation";
          status = A.Verified;
          reason = "One actor; no collective participation obligation";
        }
      in
      let properties =
        [
          bounds;
          participation;
          (if is_bad bounds then
             {
               memory with
               status = A.Unknown (A.Invalid_model, "Invalid access bounds");
               reason = "Memory ordering requires valid bounds";
             }
           else memory);
          finalization;
        ]
      in
      let violation = List.exists is_bad properties in
      let blocked_progress = is_bad progress && not (is_bad reaches_exit) in
      if List.exists is_unknown properties && not violation then
        finish
          (all_unknown A.Solver_limit "Counted safety query was inconclusive")
          "unknown" "unknown" "unsupported" []
      else if blocked_progress && not violation then
        finish
          (all_unknown A.Invalid_model
             "Blocking observation cannot complete because declared arrivals \
              are missing")
          "valid" "blocked_by_arrivals" "unmet_arrivals" []
      else
        let diagnostic =
          if is_bad bounds then "access_bounds"
          else if is_bad memory then "unordered_access"
          else if is_bad finalization then "pending_at_exit"
          else "none"
        in
        finish properties "valid"
          (if blocked_progress then "blocked_by_arrivals" else "not_claimed")
          diagnostic []
  with
  | A.Admission reason -> failed reason
  | Invalid_argument reason -> failed ("Counted model: " ^ reason)
  | A.Solver_inconclusive reason ->
      let result = failed reason in
      extend
        [
          ("diagnostic_category", `String "solver_limit");
          ("diagnostic_class", `String "unsupported");
        ]
        result
