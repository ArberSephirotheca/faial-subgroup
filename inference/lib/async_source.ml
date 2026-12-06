(* A narrow typed CUDA admission boundary, before D_to_imp can erase asm.
   This module emits the shared effect representation; it has no race solver. *)
open Stage0
open Protocols
module A = Async_effect
module E = Exp
module D = D_lang

exception Unsupported of string

let fail s = raise (Unsupported s)

let obj = function
  | `Assoc xs ->
      if
        List.length xs
        <> List.length (List.sort_uniq String.compare (List.map fst xs))
      then fail "Duplicate configuration key";
      xs
  | _ -> fail "Expected configuration object"

let exact names j =
  let xs = obj j in
  if
    List.sort String.compare names <> List.sort String.compare (List.map fst xs)
  then fail "Unexpected configuration fields";
  xs

let get k xs =
  match List.assoc_opt k xs with Some x -> x | None -> fail ("Missing " ^ k)

let str = function `String x -> x | _ -> fail "Expected string"
let int = function `Int x -> x | _ -> fail "Expected integer"
let var s = E.Var (Variable.from_name s)
let plus a b = E.Binary (N_binary.Plus Signedness.Signed, a, b)
let mult a b = E.Binary (N_binary.Mult Signedness.Signed, a, b)
let conj a b = E.BRel (B_rel.BAnd, a, b)
let vname = Variable.name

let nonvolatile ty =
  if Qualifier.Set.mem Qualifier.Volatile ty.Ty.qualifiers then
    fail "Volatile native type unsupported"

let scalar32 ty =
  nonvolatile ty;
  match ty.Ty.inner with
  | Ty.Scalar s when Scalar.is_int s && Scalar.sizeof s = 4 -> s
  | _ -> fail ("Expected native int/unsigned int, got " ^ Ty.to_string ty)

type number = { exp : E.nexp; lo : int; hi : int }

type value =
  | Num of number
  | Ptr of string * E.nexp
  | Shared_address of string * E.nexp
  | Opaque

let checked ty n =
  let s = scalar32 ty in
  if n.lo < 0 || not (Scalar.contains n.lo s && Scalar.contains n.hi s) then
    fail "Native arithmetic/conversion may overflow or become negative";
  Num n

type config = {
  kernel : string;
  actors : int;
  parameters : (string * int * int) list;
  allocations : (string * E.nexp) list;
  timeout_ms : int;
}

let config j =
  let xs =
    exact
      [
        "schema_version";
        "kernel";
        "block_dim";
        "grid_dim";
        "parameters";
        "allocations";
        "timeout_ms";
      ]
      j
  in
  if int (get "schema_version" xs) <> 1 then
    fail "Unsupported native config version";
  let actors =
    match (get "block_dim" xs, get "grid_dim" xs) with
    | `List [ `Int x; `Int 1; `Int 1 ], `List [ `Int 1; `Int 1; `Int 1 ]
      when x >= 1 && x <= 1024 ->
        x
    | _ -> fail "Native pilot requires one CTA and a one-dimensional block"
  in
  let parameters =
    obj (get "parameters" xs)
    |> List.map (fun (n, j) ->
        let b = exact [ "min"; "max" ] j in
        let lo = int (get "min" b) and hi = int (get "max" b) in
        if lo < 0 || hi < lo || hi > 1_000_000 then
          fail "Native parameter domain must lie within 0..1000000";
        (n, lo, hi))
  in
  let substitutions =
    Subst.SubstAssoc.make
      (List.map (fun (n, _, _) -> (n, var ("p_" ^ n))) parameters)
  in
  let allocations =
    obj (get "allocations" xs)
    |> List.map (fun (n, j) ->
        let a = exact [ "bytes" ] j in
        let e =
          match
            Protocols_parsing.Parsers.NExpParser.of_string (str (get "bytes" a))
          with
          | Ok e -> e
          | Error e -> fail e
        in
        (n, Subst.ReplaceAssoc.n_subst substitutions e))
  in
  {
    kernel = str (get "kernel" xs);
    actors;
    parameters;
    allocations;
    timeout_ms = int (get "timeout_ms" xs);
  }

type state = {
  cfg : config;
  program : D.Program.t;
  mutable env : (string * value) list;
  mutable resources : A.resource list;
  mutable events : A.event list;
  mutable position : int;
  mutable loop : E.nexp option;
  mutable in_loop : bool;
  mutable copy : string option;
  mutable committed : bool;
  mutable commits : int;
  mutable waits : int;
  mutable used_params : string list;
  mutable used_allocs : string list;
}

let bind st n v =
  if List.mem_assoc n st.env then
    fail ("Shadowing/reassignment unsupported: " ^ n);
  st.env <- (n, v) :: st.env

let lookup st n =
  match List.assoc_opt n st.env with
  | Some x -> x
  | None -> fail ("Unresolved native value: " ^ n)

let number = function
  | Num n -> n
  | _ -> fail "Memory-derived or pointer value in numeric address/control"

let is_pointer4 ty =
  match ty.Ty.inner with
  | Ty.Pointer base ->
      ignore (scalar32 base);
      true
  | _ -> false

let native_callee st (v : Decl_expr.t) expected =
  if
    v.kind <> Decl_expr.Kind.Function
    || v.qualifier <> []
    || vname v.name <> expected
  then fail "Unexpected native callee identity";
  if
    List.exists
      (function D.Def.Kernel k -> D.Kernel.name k = expected | _ -> false)
      st.program
  then fail ("Defined helper shadows native API: " ^ expected);
  if
    not
      (List.exists
         (function
           | D.Def.Prototype k ->
               D.Kernel.name k = expected
               && v.decl_id <> None && k.decl_id = v.decl_id
           | _ -> false)
         st.program)
  then fail ("Unresolved native API declaration: " ^ expected)

let builtin_thread_index st (v : Decl_expr.t) =
  if v.kind <> Decl_expr.Kind.Var || v.qualifier <> [] then
    fail "Invalid threadIdx declaration identity";
  let declarations =
    List.filter_map
      (function
        | D.Def.Declaration d when vname d.var = "threadIdx" -> Some d
        | _ -> None)
      st.program
  in
  match declarations with
  | [ d ]
    when d.init = None
         && List.mem C_lang.c_attr_device d.attrs
         && Qualifier.Set.mem Qualifier.Const d.ty.qualifiers
         && Ty.to_string d.ty = "const uint3"
         && d.ty = v.ty ->
      ()
  | _ -> fail "threadIdx must resolve to the CUDA ABI const uint3 declaration"

let rec eval st (e : D.Expr.t) : value =
  let open D.Expr in
  match e with
  | IntegerLiteral n -> checked (to_type e) { exp = E.Num n; lo = n; hi = n }
  | Ident v when Decl_expr.is_runtime_value v -> lookup st (vname v.name)
  | MemberExpr { name = "x"; base = Ident v; _ }
    when vname v.name = "threadIdx" && not (List.mem_assoc "threadIdx" st.env)
    ->
      builtin_thread_index st v;
      checked (to_type e) { exp = var "t"; lo = 0; hi = st.cfg.actors - 1 }
  | Convert { arg; ty } -> (
      match eval st arg with
      | Num n -> checked ty n
      | Ptr _ as p -> (
          match ty.inner with
          | Ty.Pointer base when base.inner = Ty.Void -> p
          | Ty.Pointer _ when is_pointer4 ty -> p
          | _ -> fail "Unsupported pointer conversion")
      | Shared_address _ as p -> (
          match ty.inner with
          | Ty.Scalar s
            when s.kind = Scalar.Uint && List.mem (Scalar.sizeof s) [ 4; 8 ] ->
              p
          | _ -> fail "Unsupported shared-address conversion")
      | Opaque ->
          ignore (scalar32 ty);
          Opaque)
  | BinaryOperator { opcode = "+"; lhs; rhs; ty } when Ty.is_pointer ty ->
      let base, off =
        match eval st lhs with
        | Ptr (r, o) -> (r, o)
        | _ -> fail "Expected typed pointer base"
      in
      ignore (is_pointer4 ty);
      let n = number (eval st rhs) in
      Ptr (base, plus off (mult (E.Num 4) n.exp))
  | BinaryOperator { opcode; lhs; rhs; ty } ->
      let a = number (eval st lhs) and b = number (eval st rhs) in
      let op, lo, hi =
        match opcode with
        | "+" -> (N_binary.Plus Signedness.Signed, a.lo + b.lo, a.hi + b.hi)
        | "-" -> (N_binary.Minus Signedness.Signed, a.lo - b.hi, a.hi - b.lo)
        | "*" when a.lo = a.hi || b.lo = b.hi ->
            if a.hi > 0 && b.hi > 2_147_483_647 / a.hi then
              fail "Product exceeds native pilot range";
            (N_binary.Mult Signedness.Signed, a.lo * b.lo, a.hi * b.hi)
        | "/" when b.lo = b.hi && b.lo > 0 ->
            (N_binary.Div Signedness.Signed, a.lo / b.lo, a.hi / b.lo)
        | "%" when b.lo = b.hi && b.lo > 0 ->
            (N_binary.Mod Signedness.Signed, 0, min a.hi (b.lo - 1))
        | _ -> fail ("Unsupported native numeric operator: " ^ opcode)
      in
      checked ty { exp = E.Binary (op, a.exp, b.exp); lo; hi }
  | CallExpr { func = Ident f; args = [ arg ]; ty }
    when vname f.name = "__cvta_generic_to_shared" -> (
      native_callee st f "__cvta_generic_to_shared";
      (match ty.inner with
      | Ty.Scalar s when s.kind = Scalar.Uint && Scalar.sizeof s = 8 -> ()
      | _ -> fail "Invalid cvta return type");
      match eval st arg with
      | Ptr (r, o)
        when List.exists
               (fun (x : A.resource) -> x.name = r && x.shared)
               st.resources ->
          Shared_address (r, o)
      | _ -> fail "cvta requires an identified shared allocation")
  | _ -> fail ("Unsupported native expression: " ^ D.Expr.to_string e)

let rec predicate st = function
  | D.Expr.CXXBoolLiteralExpr b -> E.Bool b
  | D.Expr.BinaryOperator
      { opcode = ("==" | "!=" | "<" | "<=" | ">" | ">=") as op; lhs; rhs; _ } ->
      let a = number (eval st lhs) and b = number (eval st rhs) in
      let rel =
        match op with
        | "==" -> N_rel.Eq
        | "!=" -> N_rel.Neq
        | "<" -> N_rel.Lt Signedness.Signed
        | "<=" -> N_rel.Le Signedness.Signed
        | ">" -> N_rel.Gt Signedness.Signed
        | _ -> N_rel.Ge Signedness.Signed
      in
      E.NRel (rel, a.exp, b.exp)
  | D.Expr.UnaryOperator { opcode = "!"; child; _ } ->
      E.BNot (predicate st child)
  | D.Expr.BinaryOperator { opcode = ("&&" | "||") as op; lhs; rhs; _ } ->
      E.BRel
        ( (if op = "&&" then B_rel.BAnd else B_rel.BOr),
          predicate st lhs,
          predicate st rhs )
  | _ -> fail "Unsupported native guard"

let emit st guard kind operation =
  if not st.in_loop then fail "Native effect outside the admitted loop";
  let iterations =
    match st.loop with
    | Some x -> x
    | None -> fail "Native memory/asm outside the admitted loop"
  in
  st.position <- st.position + 1;
  let id = kind ^ string_of_int st.position in
  st.events <-
    st.events
    @ [ A.{ id; iterations; guard; time = E.Num st.position; operation } ];
  id

let footprint st (s : D.d_subscript) =
  nonvolatile s.ty;
  if not (Field_path.is_root s.path) then
    fail "Native memory member paths unsupported";
  let element =
    match s.ty.inner with
    | Ty.Array { base; _ } | Ty.Pointer base -> base
    | _ -> fail "Native array access requires an allocation container type"
  in
  ignore (scalar32 element);
  let base = vname (D.subscript_name s) in
  let r, o =
    match lookup st base with
    | Ptr (r, o) -> (r, o)
    | _ -> fail "Ordinary access has no allocation identity"
  in
  let index =
    match D.subscript_index s with
    | [ i ] -> number (eval st i)
    | _ -> fail "Only flat array indexing is admitted"
  in
  A.{ resource = r; offset = plus o (mult (E.Num 4) index.exp); bytes = 4 }

let automatic_storage attrs =
  if
    (not (List.mem "faial_storage_automatic" attrs))
    || List.mem "faial_storage_nonautomatic" attrs
  then fail "Native locals require explicit automatic storage duration metadata"

(* Audit original C declarations before normalization can turn an initialized
   declaration into a bare ReadAccessStmt. Generated D temporaries carry an
   explicit Variable.Kind and do not represent source storage. *)
let rec validate_source_storage = function
  | C_lang.Stmt.DeclStmt ds ->
      List.iter
        (fun (d : C_lang.Decl.t) ->
          if not (List.mem C_lang.c_attr_shared d.attrs) then
            automatic_storage d.attrs)
        ds
  | C_lang.Stmt.ForStmt f ->
      (match f.init with
      | Some (C_lang.ForInit.Decls ds) ->
          List.iter (fun (d : C_lang.Decl.t) -> automatic_storage d.attrs) ds
      | _ -> ());
      validate_source_storage f.inc;
      validate_source_storage f.body
  | C_lang.Stmt.Seq (a, b) ->
      validate_source_storage a;
      validate_source_storage b
  | C_lang.Stmt.IfStmt f ->
      validate_source_storage f.then_stmt;
      validate_source_storage f.else_stmt
  | C_lang.Stmt.WhileStmt f | C_lang.Stmt.DoStmt f | C_lang.Stmt.SwitchStmt f ->
      validate_source_storage f.body
  | C_lang.Stmt.CaseStmt f -> validate_source_storage f.body
  | C_lang.Stmt.DefaultStmt s -> validate_source_storage s
  | _ -> ()

let rec stmt st guard = function
  | D.Stmt.Skip -> ()
  | D.Stmt.Seq (a, b) ->
      stmt st guard a;
      stmt st guard b
  | D.Stmt.DeclStmt ds ->
      List.iter
        (fun (d : D.Decl.t) ->
          let n = vname d.var in
          if List.mem n [ "threadIdx"; "blockDim"; "blockIdx" ] then
            fail "Shadowed CUDA execution builtin";
          if List.mem C_lang.c_attr_shared d.attrs then (
            if st.loop <> None then
              fail "Shared declaration inside loop unsupported";
            match (d.ty.inner, d.init) with
            | Ty.Array { base; size = Some count }, None
              when count > 0 && count <= 65536 ->
                ignore (scalar32 base);
                st.resources <-
                  st.resources
                  @ [
                      A.{ name = n; shared = true; extent = E.Num (4 * count) };
                    ];
                bind st n (Ptr (n, E.Num 0))
            | _ -> fail "Expected uninitialized fixed scalar shared array")
          else (
            (match Variable.kind d.var with
            | Variable.Kind.Synthesized | Variable.Kind.FunctionResult -> ()
            | _ -> automatic_storage d.attrs);
            match d.init with
            | Some (D.Init.IExpr e) ->
                let v = eval st e in
                let v = match v with Num n -> checked d.ty n | _ -> v in
                bind st n v
            | _ -> fail "Unsupported native local declaration"))
        ds
  | D.Stmt.ReadAccessStmt r ->
      let guard =
        match r.guard with
        | None -> guard
        | Some g -> conj guard (predicate st g)
      in
      let f = footprint st r.source in
      ignore (emit st guard "read" (A.Read f));
      ignore (scalar32 r.ty);
      bind st (vname r.target) Opaque
  | D.Stmt.WriteAccessStmt w ->
      let guard =
        match w.guard with
        | None -> guard
        | Some g -> conj guard (predicate st g)
      in
      ignore (eval st w.source);
      ignore (emit st guard "write" (A.Write (footprint st w.target)))
  | D.Stmt.IfStmt { cond; then_stmt; else_stmt } ->
      let p = predicate st cond and saved = st.env in
      stmt st (conj guard p) then_stmt;
      st.env <- saved;
      stmt st (conj guard (E.BNot p)) else_stmt;
      st.env <- saved
  | D.Stmt.SExpr (D.Expr.CallExpr { func = Ident f; args = []; ty })
    when vname f.name = "__syncthreads" ->
      native_callee st f "__syncthreads";
      if ty.inner <> Ty.Void then fail "Invalid barrier return type";
      ignore (emit st guard "barrier" A.Barrier)
  | D.Stmt.SExpr (D.Expr.Ident v) when Decl_expr.is_runtime_value v ->
      ignore (lookup st (vname v.name))
  | D.Stmt.AsmStmt asm -> (
      if not st.in_loop then fail "Native asm outside the admitted loop";
      if guard <> E.Bool true then fail "Conditional async protocol unsupported";
      if
        (not asm.is_volatile) || asm.outputs <> []
        || asm.clobbers <> [ "memory" ]
      then fail "Async asm requires volatile, memory clobber and no outputs";
      match (Ptx.classic_async asm.asm_string, asm.inputs) with
      | Some Ptx.Copy4, [ dst; src ] when dst.constr = "r" && src.constr = "l"
        ->
          if st.copy <> None then fail "Only one copy site per loop is admitted";
          let d =
            match eval st dst.expr with
            | Shared_address (r, o) -> A.{ resource = r; offset = o; bytes = 4 }
            | _ -> fail "Copy destination is not a validated shared address"
          in
          let s =
            match eval st src.expr with
            | Ptr (r, o)
              when List.exists
                     (fun (x : A.resource) -> x.name = r && not x.shared)
                     st.resources ->
                A.{ resource = r; offset = o; bytes = 4 }
            | _ -> fail "Copy source is not a global pointer"
          in
          let id = emit st guard "copy" (A.Issue (s, d)) in
          st.copy <- Some id
      | Some Ptx.Commit, [] ->
          if st.copy = None || st.commits <> 0 || st.waits <> 0 then
            fail "Unsupported commit structure";
          st.commits <- 1;
          st.committed <- true;
          st.position <- st.position + 1
      | Some Ptx.Wait0, [] ->
          if st.copy = None || st.waits <> 0 then
            fail "Unsupported wait structure";
          st.waits <- 1;
          if st.committed then
            ignore
              (emit st guard "wait" (A.Await (Option.get st.copy, var "g")))
          else st.position <- st.position + 1
      | _ ->
          fail
            ("Unsupported full inline PTX template/constraints: "
           ^ asm.asm_string))
  | D.Stmt.ForStmt f ->
      if st.loop <> None then fail "Nested/multiple native loops unsupported";
      let induction, ity =
        match f.init with
        | Some
            (D.ForInit.Decls
               [ { var; ty; init = Some (D.Init.IExpr init); attrs } ]) ->
            automatic_storage attrs;
            let n = number (eval st init) in
            if n.lo <> 0 || n.hi <> 0 then
              fail "Loop initial value must be zero";
            (vname var, ty)
        | _ -> fail "Loop must initialize one scalar induction variable to zero"
      in
      ignore (scalar32 ity);
      let trip =
        match f.cond with
        | Some (D.Expr.BinaryOperator { opcode = "<"; lhs; rhs; _ }) ->
            let bound = number (eval st rhs) in
            let rec index = function
              | D.Expr.Ident v ->
                  Decl_expr.is_runtime_value v
                  && vname v.name = induction
                  && v.ty = ity
              | D.Expr.Convert { arg; ty } ->
                  ignore (checked ty { exp = var "g"; lo = 0; hi = bound.hi });
                  index arg
              | _ -> false
            in
            if not (index lhs) then
              fail "Loop condition does not use its typed induction variable";
            bound
        | _ -> fail "Loop requires induction < uniform bound"
      in
      if trip.hi > 1_000_000 then fail "Native loop domain exceeds pilot limit";
      ignore (checked ity { exp = trip.exp; lo = 0; hi = trip.hi });
      let is_induction (v : Decl_expr.t) =
        Decl_expr.is_runtime_value v && vname v.name = induction && v.ty = ity
      in
      let rec increment = function
        | D.Stmt.Seq (prefix, D.Stmt.SExpr (D.Expr.Ident v)) when is_induction v
          ->
            increment prefix
        | D.Stmt.SExpr
            (D.Expr.UnaryOperator { opcode = "++"; child = Ident v; _ }) ->
            is_induction v
        | D.Stmt.SExpr
            (D.Expr.BinaryOperator
               {
                 opcode = "=";
                 lhs = Ident v;
                 rhs =
                   BinaryOperator
                     { opcode = "+"; lhs = Ident w; rhs = IntegerLiteral 1; _ };
                 _;
               }) ->
            is_induction v && is_induction w
        | _ -> false
      in
      if not (increment f.inc) then fail "Loop step must be exactly +1";
      st.loop <- Some trip.exp;
      bind st induction
        (checked ity { exp = var "g"; lo = 0; hi = max 0 (trip.hi - 1) });
      st.in_loop <- true;
      stmt st guard f.body;
      st.in_loop <- false
  | s -> fail ("Unsupported native statement: " ^ D.Stmt.to_string s)

let lower_program ~config:json program =
  try
    let cfg = config json in
    let kernels =
      List.filter_map
        (function
          | D.Def.Kernel k
            when D.Kernel.is_global k && D.Kernel.label k = cfg.kernel ->
              Some k
          | _ -> None)
        program
    in
    let kernel =
      match kernels with
      | [ k ] -> k
      | _ -> fail "Selected native kernel is missing or ambiguous"
    in
    if kernel.type_params <> [] || kernel.template_args <> [] then
      fail "Native templates outside first subset";
    let st =
      {
        cfg;
        program;
        env = [];
        resources = [];
        events = [];
        position = 0;
        loop = None;
        in_loop = false;
        copy = None;
        committed = false;
        commits = 0;
        waits = 0;
        used_params = [];
        used_allocs = [];
      }
    in
    List.iter
      (fun p ->
        let tv = D.Param.ty_var p in
        let n = vname tv.name in
        if List.mem n [ "threadIdx"; "blockIdx"; "blockDim" ] then
          fail "Shadowed launch builtin";
        if Ty.is_pointer tv.ty then (
          ignore (is_pointer4 tv.ty);
          let extent =
            match List.assoc_opt n cfg.allocations with
            | Some e -> e
            | None -> fail ("Missing allocation: " ^ n)
          in
          st.resources <-
            st.resources @ [ A.{ name = n; shared = false; extent } ];
          st.used_allocs <- n :: st.used_allocs;
          bind st n (Ptr (n, E.Num 0)))
        else
          let lo, hi =
            match List.find_opt (fun (k, _, _) -> k = n) cfg.parameters with
            | Some (_, lo, hi) -> (lo, hi)
            | None -> fail ("Missing scalar domain: " ^ n)
          in
          st.used_params <- n :: st.used_params;
          bind st n (checked tv.ty { exp = var ("p_" ^ n); lo; hi }))
      kernel.params;
    let same xs ys =
      List.sort String.compare xs = List.sort String.compare ys
    in
    if
      (not (same st.used_params (List.map (fun (n, _, _) -> n) cfg.parameters)))
      || not (same st.used_allocs (List.map fst cfg.allocations))
    then fail "Config must exactly cover selected kernel parameters";
    stmt st (E.Bool true) kernel.code;
    let iterations =
      match (st.loop, st.copy) with
      | Some n, Some _ -> n
      | _ -> fail "Expected one loop containing a real async copy"
    in
    let stride = st.position + 1 in
    let events =
      List.map
        (fun (e : A.event) ->
          { e with time = plus (mult (E.Num stride) (var "g")) e.time })
        st.events
    in
    let request =
      A.
        {
          parameters =
            List.map (fun (n, lo, hi) -> ("p_" ^ n, lo, hi)) cfg.parameters;
          assumptions = [];
          nonlinear = false;
    grid = None;
          actors = cfg.actors;
          resources = st.resources;
          events;
          exit_time = plus (mult (E.Num stride) iterations) (E.Num 1);
          timeout_ms = cfg.timeout_ms;
        }
    in
    let metadata =
      `Assoc
        [
          ("kernel", `String cfg.kernel);
          ( "lowering",
            `String "typed D_lang classic cp.async single counted loop" );
          ("source_effects", `Int (List.length events));
          ("native_commits", `Int st.commits);
          ("native_waits", `Int st.waits);
          ( "premises",
            `List
              (List.map
                 (fun x -> `String x)
                 [
                   "One CTA with the configured one-dimensional block; \
                    external allocations have 4-byte aligned bases, are \
                    disjoint, live and large enough for their configured byte \
                    extents; copied input bytes are initialized and readable";
                   "CUDA builtin ABI for threadIdx, __syncthreads and declared \
                    __cvta_generic_to_shared; shared address fits 32 bits; \
                    SM80+";
                   "Exporter/type/asm fidelity and compiler correspondence \
                    remain trusted; no numerical correctness, initialization \
                    or machine-code theorem";
                 ]) );
        ]
    in
    Ok (request, metadata)
  with
  | Unsupported s -> Error s
  | Failure s | Invalid_argument s -> Error ("Native source admission: " ^ s)

let lower_json ~config ~source =
  match C_lang.Program.parse source with
  | Error e -> Error (Rjson.error_to_string e)
  | Ok program -> (
      try
        let selected = config |> obj |> get "kernel" |> str in
        List.iter
          (function
            | C_lang.Def.Kernel k
              when Imp.Function_id.label (C_lang.Kernel.id k) = selected ->
                validate_source_storage k.code
            | _ -> ())
          program;
        lower_program ~config (D.rewrite_program program)
      with
      | Unsupported s -> Error s
      | Failure s | Invalid_argument s -> Error ("Native normalization: " ^ s))
