(* Complete-candidate async analysis. Timestamps order one actor; only proved
   full-CTA barriers create cross-actor edges. Supplied models alone establish
   no native correspondence. *)
open Protocols
module E = Exp
module J = Yojson.Basic

let contract = "faial.async-copy.v1"

let property_names =
  [ "access_bounds"; "participation"; "memory_ordering"; "finalization" ]

(* Reported only for a model that declares a grid. *)
let grid_property = "grid_disjointness"
let copy_suffix = "__cta2"
let copy_name n = n ^ copy_suffix

exception Admission of string

let reject s = raise (Admission s)

include Protocols.Async_effect

let assoc = function
  | `Assoc xs ->
      if
        List.length xs
        <> List.length (List.sort_uniq String.compare (List.map fst xs))
      then reject "Duplicate object key";
      xs
  | _ -> reject "Expected object"

let keys expected j =
  let xs = assoc j in
  if
    List.sort String.compare (List.map fst xs)
    <> List.sort String.compare expected
  then reject ("Expected exactly these keys: " ^ String.concat "," expected);
  xs

let field k xs =
  match List.assoc_opt k xs with Some x -> x | None -> reject ("Missing " ^ k)

let string = function
  | `String s when String.length s <= 2048 -> s
  | _ -> reject "Expected bounded string"

let integer = function `Int n -> n | _ -> reject "Expected integer"
let list = function `List xs -> xs | _ -> reject "Expected list"

let name j =
  let s = string j in
  if
    s = ""
    || String.length s > 64
    || (not
          (String.for_all
             (function
               | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false)
             s))
    || match s.[0] with 'a' .. 'z' | 'A' .. 'Z' -> false | _ -> true
  then reject "Names must be bounded ASCII identifiers";
  s

let numeric j =
  match Protocols_parsing.Parsers.NExpParser.of_string (string j) with
  | Ok x -> x
  | Error s -> reject s

let boolean j =
  match Protocols_parsing.Parsers.BExpParser.of_string (string j) with
  | Ok x -> x
  | Error s -> reject s

(* Replay syntax preserves the admitted expression tree instead of the display
   printer's precedence-only grouping. Fallbacks retain diagnostic output for
   rejected models; shared admission still rejects those constructs. *)
let rec numeric_text = function
  | E.Num n -> string_of_int n
  | E.Var v -> Variable.name v
  | E.Unary (op, a) -> "(" ^ N_unary.to_string op ^ numeric_text a ^ ")"
  | E.Binary (op, a, b) ->
      "(" ^ numeric_text a ^ " " ^ N_binary.to_string op ^ " " ^ numeric_text b
      ^ ")"
  | E.NIf (guard, yes, no) ->
      "(" ^ predicate_text guard ^ " ? " ^ numeric_text yes ^ " : "
      ^ numeric_text no ^ ")"
  | other -> E.n_to_string other

and predicate_text = function
  | E.Bool b -> string_of_bool b
  | E.NRel (op, a, b) ->
      "(" ^ numeric_text a ^ " " ^ N_rel.to_string op ^ " " ^ numeric_text b
      ^ ")"
  | E.BRel (op, a, b) ->
      "(" ^ predicate_text a ^ " " ^ B_rel.to_string op ^ " " ^ predicate_text b
      ^ ")"
  | E.BNot p -> "(!" ^ predicate_text p ^ ")"
  | other -> E.b_to_string other

let rec signed_literal = function
  | E.Num _ -> true
  | E.Unary (N_unary.Negate, value) -> signed_literal value
  | _ -> false

(* Keep integer semantics explicit: no width-erasing casts, uninterpreted calls
   or bit-vector fallback. Products need a literal factor and divisors must be
   positive literals, unless the caller admits nonlinear arithmetic for this
   expression: then any product is allowed, and a divisor may also be a
   variable in [positive] (a parameter whose declared minimum is at least 1),
   so integer division and remainder never see a zero divisor. *)
let validate_expression ?(nonlinear = false) ?(positive = []) allowed n =
  let fuel = ref 256 in
  let tick () =
    decr fuel;
    if !fuel < 0 then reject "Expression node limit"
  in
  let rec num = function
    | E.Num n ->
        tick ();
        (* Text parsers represent a negative literal as unary-minus + literal. *)
        if n < 0 then tick ();
        if n < -1_000_000_000_000 || n > 1_000_000_000_000 then
          reject "Literal limit"
    | E.Var v ->
        tick ();
        if not (List.mem (Variable.name v) allowed) then
          reject ("Unbound variable " ^ Variable.name v)
    | E.Unary (N_unary.Negate, a) ->
        tick ();
        num a
    | E.Binary
        ( (N_binary.Plus Signedness.Signed | N_binary.Minus Signedness.Signed),
          a,
          b ) ->
        tick ();
        num a;
        num b
    | E.Binary (N_binary.Mult Signedness.Signed, a, b)
      when nonlinear || signed_literal a || signed_literal b ->
        tick ();
        num a;
        num b
    | E.Binary
        ( (N_binary.Div Signedness.Signed | N_binary.Mod Signedness.Signed),
          a,
          E.Num d )
      when d > 0 ->
        tick ();
        num a;
        num (E.Num d)
    | E.Binary
        ( (N_binary.Div Signedness.Signed | N_binary.Mod Signedness.Signed),
          a,
          (E.Var v as d) )
      when nonlinear && List.mem (Variable.name v) positive ->
        tick ();
        num a;
        num d
    | E.NIf (b, a, c) ->
        tick ();
        bool b;
        num a;
        num c
    | _ -> reject "Unsupported integer expression in async profile"
  and bool = function
    | E.Bool _ -> tick ()
    | E.NRel
        ( ( N_rel.Eq | N_rel.Neq
          | N_rel.Lt Signedness.Signed
          | N_rel.Le Signedness.Signed
          | N_rel.Gt Signedness.Signed
          | N_rel.Ge Signedness.Signed ),
          a,
          b ) ->
        tick ();
        num a;
        num b
    | E.BRel (_, a, b) ->
        tick ();
        bool a;
        bool b
    | E.BNot b ->
        tick ();
        bool b
    | _ -> reject "Unsupported predicate in async profile"
  in
  num n;
  if String.length (numeric_text n) > 2048 then
    reject "Canonical expression exceeds replay string limit"

let validate_predicate ?nonlinear ?positive allowed b =
  validate_expression ?nonlinear ?positive allowed (E.NIf (b, E.Num 1, E.Num 0))

let footprint j =
  let xs = keys [ "resource"; "offset"; "bytes" ] j in
  let bytes = integer (field "bytes" xs) in
  if not (List.mem bytes [ 4; 8; 16 ]) then
    reject "Access widths are 4, 8 or 16 bytes";
  {
    resource = name (field "resource" xs);
    offset = numeric (field "offset" xs);
    bytes;
  }

let parse_operation j =
  let raw = assoc j in
  let kind = string (field "kind" raw) in
  let extra =
    match kind with
    | "issue" -> [ "source"; "destination" ]
    | "await" -> [ "issue"; "through" ]
    | "read" | "write" -> [ "access" ]
    | "barrier" -> []
    | _ -> reject "Unsupported event kind"
  in
  let e = keys ([ "id"; "kind"; "iterations"; "guard"; "time" ] @ extra) j in
  match kind with
  | "issue" ->
      Issue (footprint (field "source" e), footprint (field "destination" e))
  | "await" -> Await (string (field "issue" e), numeric (field "through" e))
  | "read" -> Read (footprint (field "access" e))
  | "write" -> Write (footprint (field "access" e))
  | _ -> Barrier

(* A restricted-language decoder supplies only operation lowering and must
   validate its exact event keys; common domains/timestamps remain shared. *)
(* "arithmetic" and "assumptions" are optional; absent, a model means exactly
   what it meant before they existed. *)
let parse_arithmetic xs =
  match List.assoc_opt "arithmetic" xs with
  | None -> false
  | Some j -> (
      match string j with
      | "linear" -> false
      | "nonlinear" -> true
      | _ -> reject "Arithmetic must be linear or nonlinear")

let parse_grid xs =
  match List.assoc_opt "grid" xs with
  | None -> None
  | Some j ->
      let optional =
        List.filter (fun k -> List.mem_assoc k (assoc j)) [ "pair_assumptions" ]
      in
      let g = keys ([ "index"; "instance" ] @ optional) j in
      Some
        Async_effect.
          {
            index = List.map name (list (field "index" g));
            instance = List.map name (list (field "instance" g));
            pair_assumptions =
              (match List.assoc_opt "pair_assumptions" g with
              | None -> []
              | Some j -> List.map boolean (list j));
          }

let parse ?(contract = contract) ?(operation = parse_operation) j =
  let optional =
    List.filter
      (fun k -> List.mem_assoc k (assoc j))
      [ "arithmetic"; "assumptions"; "grid" ]
  in
  let xs =
    keys
      ([
         "schema_version";
         "contract";
         "parameters";
         "actors";
         "resources";
         "events";
         "exit";
         "timeout_ms";
       ]
      @ optional)
      j
  in
  if integer (field "schema_version" xs) <> 1 then
    reject "Unsupported schema version";
  if string (field "contract" xs) <> contract then
    reject "Unsupported instruction contract";
  let parameters =
    assoc (field "parameters" xs)
    |> List.map (fun (n, j) ->
        let b = keys [ "min"; "max" ] j in
        (n, integer (field "min" b), integer (field "max" b)))
  in
  let resources =
    list (field "resources" xs)
    |> List.map (fun j ->
        let r = keys [ "name"; "space"; "bytes" ] j in
        let shared =
          match string (field "space" r) with
          | "shared" -> true
          | "global" -> false
          | _ -> reject "Unsupported memory space"
        in
        {
          name = string (field "name" r);
          shared;
          extent = numeric (field "bytes" r);
        })
  in
  let events =
    list (field "events" xs)
    |> List.map (fun j ->
        let lowered = operation j in
        let e = assoc j in
        {
          id = string (field "id" e);
          iterations = numeric (field "iterations" e);
          guard = boolean (field "guard" e);
          time = numeric (field "time" e);
          operation = lowered;
        })
  in
  {
    parameters;
    assumptions =
      (match List.assoc_opt "assumptions" xs with
      | None -> []
      | Some j -> List.map boolean (list j));
    nonlinear = parse_arithmetic xs;
    grid = parse_grid xs;
    resources;
    events;
    actors = integer (field "actors" xs);
    exit_time = numeric (field "exit" xs);
    timeout_ms = integer (field "timeout_ms" xs);
  }

(* Native extraction and JSON decoding converge before any semantic admission.
   Neither typed callers nor parser metadata can bypass this validation. *)
(* Profile limits on a supplied model. A kernel whose every CTA is modeled
   needs more sizes than one CTA does (CTA index, row counts, two strides and an
   extent per buffer), and a shape contract adds relations among them. A model
   of a whole CUDA kernel adds a parameter per runtime loop, per loaded value
   and per nonlinear guard term. A derived contract adds an extent parameter per
   tensor and bounds per loaded index: the fused Triton KDA verify kernel
   (fifteen tensors, four optional paths) needs 35 to 46 parameters and 23 to 47
   event families. *)
let max_parameters = 64
let max_assumptions = 16
let max_events = 64

(* A whole kernel accesses one resource per tensor argument; a fused Triton
   kernel (convolution, gating, state cache) touches more than a dozen. *)
let max_resources = 32

(* Pairwise admission and conflict queries grow with the square of the event
   count; past this budget a query reports a solver limit. *)
let max_queries = 2 * max_events * max_events

let validate_request (r : request) =
  let unique what xs =
    if List.length xs <> List.length (List.sort_uniq String.compare xs) then
      reject ("Duplicate " ^ what)
  in
  let valid_name s = ignore (name (`String s)) in
  let globals = List.map (fun (n, _, _) -> n) r.parameters in
  let nonlinear = r.nonlinear in
  let positive =
    List.filter_map
      (fun (n, lo, _) -> if lo >= 1 then Some n else None)
      r.parameters
  in
  unique "parameter" globals;
  if List.length r.parameters > max_parameters then reject "Parameter limit";
  List.iter
    (fun (n, lo, hi) ->
      valid_name n;
      if List.mem n [ "t"; "g" ] then reject "Reserved parameter name";
      if lo > hi || lo < -1_000_000_000_000 || hi > 1_000_000_000_000 then
        reject "Empty or excessive parameter range")
    r.parameters;
  if r.actors < 1 || r.actors > 1024 then reject "Actor count must be 1..1024";
  (* A bounds query over a whole CUDA kernel (nested loops, ceiling divisions)
     can need a minute of Z3; the budget is the model's, up to two minutes. *)
  if r.timeout_ms < 1 || r.timeout_ms > 120000 then
    reject "Solver timeout must be 1..120000 milliseconds";
  if r.resources = [] || List.length r.resources > max_resources then
    reject (Printf.sprintf "Resource count must be 1..%d" max_resources);
  unique "resource" (List.map (fun x -> x.name) r.resources);
  List.iter
    (fun x ->
      valid_name x.name;
      validate_expression ~nonlinear ~positive globals x.extent)
    r.resources;
  if List.length r.assumptions > max_assumptions then reject "Assumption limit";
  List.iter (validate_predicate ~nonlinear ~positive globals) r.assumptions;
  (match r.grid with
  | None -> ()
  | Some g ->
      if g.index = [] then reject "Grid index must name a parameter";
      unique "grid index" g.index;
      unique "grid instance parameter" g.instance;
      List.iter
        (fun n ->
          if not (List.mem n globals) then
            reject "Grid instance parameters must be declared parameters")
        g.instance;
      List.iter
        (fun n ->
          if not (List.mem n g.instance) then
            reject "Grid index must be an instance parameter")
        g.index;
      let suffix = String.length copy_suffix in
      List.iter
        (fun n ->
          let l = String.length n in
          if l > suffix && String.sub n (l - suffix) suffix = copy_suffix then
            reject "Parameter names must not end with the CTA copy suffix")
        globals;
      if List.length g.pair_assumptions > max_assumptions then
        reject "Pair assumption limit";
      let copies = List.map copy_name g.instance in
      let positive = positive @ List.map copy_name (List.filter (fun n -> List.mem n g.instance) positive) in
      List.iter
        (validate_predicate ~nonlinear ~positive (globals @ copies))
        g.pair_assumptions);
  if r.events = [] || List.length r.events > max_events then
    reject (Printf.sprintf "Event family count must be 1..%d" max_events);
  unique "event" (List.map (fun x -> x.id) r.events);
  let has_operation predicate =
    List.exists (fun e -> predicate e.operation) r.events
  in
  if
    has_operation (function Issue _ | Await _ -> true | _ -> false)
    && has_operation (function
      | Grouped_issue _ | Commit_group | Wait_group _ | Proxy_fence -> true
      | _ -> false)
  then reject "Legacy prefix and grouped protocols cannot be mixed";
  if
    has_operation (function
      | Grouped_issue { async_proxy = true; _ } -> true
      | _ -> false)
    && has_operation (function
      | Grouped_issue { async_proxy = false; _ } -> true
      | _ -> false)
  then reject "Generic and async-proxy group queues cannot be mixed";
  if
    r.actors <> 1
    && has_operation (function
      | Grouped_issue { async_proxy = true; _ } | Proxy_fence -> true
      | _ -> false)
  then reject "Async-proxy effects are restricted to one issuer";
  let check_completion = function
    | Complete -> ()
    | Milestone milestone ->
        valid_name milestone;
        if List.mem milestone [ "issue"; "completion" ] then
          reject "Reserved completion milestone"
  in
  let check_foot f =
    valid_name f.resource;
    if not (List.mem f.bytes [ 4; 8; 16 ]) then
      reject "Access widths are 4, 8 or 16 bytes";
    if not (List.exists (fun x -> x.name = f.resource) r.resources) then
      reject "Unknown resource";
    validate_expression ~nonlinear ~positive ("t" :: "g" :: globals) f.offset
  in
  List.iter
    (fun e ->
      valid_name e.id;
      validate_expression globals e.iterations;
      validate_expression ("g" :: globals) e.time;
      validate_predicate ("t" :: "g" :: globals) e.guard;
      match e.operation with
      | Issue (a, b) ->
          check_foot a;
          check_foot b;
          let shared f =
            (List.find (fun x -> x.name = f.resource) r.resources).shared
          in
          if shared a || (not (shared b)) || a.bytes <> b.bytes then
            reject
              "Async copy requires equal-width global source and shared \
               destination"
      | Await (id, through) ->
          validate_expression ("t" :: "g" :: globals) through;
          if
            not
              (List.exists
                 (fun x ->
                   x.id = id
                   && match x.operation with Issue _ -> true | _ -> false)
                 r.events)
          then reject "Await must reference an issue family"
      | Grouped_issue { effects; async_proxy } ->
          if effects = [] || List.length effects > 2 then
            reject "Grouped issue requires one or two declared memory effects";
          List.iter
            (fun (memory : memory_effect) ->
              check_foot memory.footprint;
              if async_proxy && memory.footprint.bytes <> 16 then
                reject "Async-proxy issues require 16-byte footprints";
              match memory.lifetime with
              | Instant -> ()
              | Until completion -> check_completion completion)
            effects
      | Wait_group (n, completion) ->
          check_completion completion;
          if n <> 0 && n <> 1 then
            reject "Grouped wait retains only zero or one group"
      | Read f | Write f -> check_foot f
      | Barrier | Commit_group | Proxy_fence -> ())
    r.events;
  validate_expression globals r.exit_time

let request_to_json (r : request) =
  let n e = `String (numeric_text e) in
  let f p =
    `Assoc
      [
        ("resource", `String p.resource);
        ("offset", n p.offset);
        ("bytes", `Int p.bytes);
      ]
  in
  let event e =
    let kind, fields =
      match e.operation with
      | Issue (a, b) -> ("issue", [ ("source", f a); ("destination", f b) ])
      | Await (id, through) ->
          ("await", [ ("issue", `String id); ("through", n through) ])
      | Read p -> ("read", [ ("access", f p) ])
      | Write p -> ("write", [ ("access", f p) ])
      | Barrier -> ("barrier", [])
      | Grouped_issue _ | Commit_group | Wait_group _ | Proxy_fence ->
          reject "Grouped effects cannot be serialized as a v1 request"
    in
    `Assoc
      ([
         ("id", `String e.id);
         ("kind", `String kind);
         ("iterations", n e.iterations);
         ("guard", `String (predicate_text e.guard));
         ("time", n e.time);
       ]
      @ fields)
  in
  `Assoc
    ([
       ("schema_version", `Int 1);
       ("contract", `String contract);
       ( "parameters",
         `Assoc
           (List.map
              (fun (k, lo, hi) ->
                (k, `Assoc [ ("min", `Int lo); ("max", `Int hi) ]))
              r.parameters) );
       ("actors", `Int r.actors);
     ]
    @ (if r.nonlinear then [ ("arithmetic", `String "nonlinear") ] else [])
  @ (match r.grid with
    | None -> []
    | Some g ->
        [
          ( "grid",
            `Assoc
              ([
                 ("index", `List (List.map (fun n -> `String n) g.index));
                 ("instance", `List (List.map (fun n -> `String n) g.instance));
               ]
              @
              if g.pair_assumptions = [] then []
              else
                [
                  ( "pair_assumptions",
                    `List
                      (List.map
                         (fun b -> `String (predicate_text b))
                         g.pair_assumptions) );
                ]) );
        ])
  @ (if r.assumptions = [] then []
     else
       [
         ( "assumptions",
           `List (List.map (fun b -> `String (predicate_text b)) r.assumptions)
         );
       ])
  @ [
      ( "resources",
        `List
          (List.map
             (fun x ->
               `Assoc
                 [
                   ("name", `String x.name);
                   ("space", `String (if x.shared then "shared" else "global"));
                   ("bytes", n x.extent);
                 ])
             r.resources) );
      ("events", `List (List.map event r.events));
      ("exit", n r.exit_time);
      ("timeout_ms", `Int r.timeout_ms);
    ])

(* Categories identify the failing boundary, not guesses from reason text. *)
type diagnostic_category =
  | No_diagnostic
  | Modeled_violation
  | Extraction_gap
  | Missing_semantics
  | Solver_limit
  | Invalid_model
  | Unadmitted_contract

let diagnostic_string = function
  | No_diagnostic -> "none"
  | Modeled_violation -> "modeled_violation"
  | Extraction_gap -> "extraction_gap"
  | Missing_semantics -> "missing_semantics"
  | Solver_limit -> "solver_limit"
  | Invalid_model -> "invalid_model"
  | Unadmitted_contract -> "unadmitted_contract"

exception Solver_inconclusive of string

type status =
  | Verified
  | Violation of J.t
  | Unknown of diagnostic_category * string

type property = { property : string; status : status; reason : string }

let status_string = function
  | Verified -> "verified"
  | Violation _ -> "violation"
  | Unknown _ -> "unknown"

let diagnostic = function
  | Verified -> No_diagnostic
  | Violation _ -> Modeled_violation
  | Unknown (category, _) -> category

let property_json p =
  `Assoc
    ([
       ("name", `String p.property);
       ("verdict", `String (status_string p.status));
       ("diagnostic_category", `String (diagnostic_string (diagnostic p.status)));
       ("reason", `String p.reason);
     ]
    @ match p.status with Violation w -> [ ("witness", w) ] | _ -> [])

type engine = {
  r : request;
  granted : Async_guarantee.set;
  ctx : Z3.context;
  (* Divisibility assumptions (p % c) == 0 become p := c * p' in every query;
     see [divisibility]. Empty unless a model assumes one. *)
  multiples : (string * int * string) list;
  mutable queries : int;
  mutable formula_bytes : int;
  mutable evidence : J.t list;
  mutable fresh : int;
}

let const e n = Z3.Arithmetic.Integer.mk_numeral_i e.ctx n
let var e s = Z3.Arithmetic.Integer.mk_const_s e.ctx s
let and_ e xs = Z3.Boolean.mk_and e.ctx xs
let or_ e xs = Z3.Boolean.mk_or e.ctx xs
let not_ e x = Z3.Boolean.mk_not e.ctx x
let eq e a b = Z3.Boolean.mk_eq e.ctx a b
let lt e a b = Z3.Arithmetic.mk_lt e.ctx a b
let le e a b = Z3.Arithmetic.mk_le e.ctx a b
let add e a b = Z3.Arithmetic.mk_add e.ctx [ a; b ]

let fresh e label =
  e.fresh <- e.fresh + 1;
  var e (Printf.sprintf "$async_%s_%d" label e.fresh)

let number e actor generation n =
  let args =
    [
      Gen_z3.IntGen.n_to_expr e.ctx (E.Var (Variable.from_name "t"));
      Gen_z3.IntGen.n_to_expr e.ctx (E.Var (Variable.from_name "g"));
    ]
  in
  Z3.Expr.substitute
    (Gen_z3.IntGen.n_to_expr e.ctx n)
    args [ actor; generation ]

let predicate e actor generation p =
  Z3.Expr.substitute
    (Gen_z3.IntGen.b_to_expr e.ctx (Formula.make p))
    [ var e "t"; var e "g" ]
    [ actor; generation ]

let globals e n = number e (const e 0) (const e 0) n

let domain e event actor generation =
  and_ e
    [
      le e (const e 0) actor;
      lt e actor (const e e.r.actors);
      le e (const e 0) generation;
      lt e generation (globals e event.iterations);
      predicate e actor generation event.guard;
    ]

let time e event generation = number e (const e 0) generation event.time

let exists e vars body =
  Z3.Quantifier.expr_of_quantifier
    (Z3.Quantifier.mk_exists_const e.ctx vars body None [] [] None None)

let parameter_domain e =
  and_ e
    (List.concat_map
       (fun (n, lo, hi) ->
         [ le e (const e lo) (var e n); le e (var e n) (const e hi) ])
       e.r.parameters
    @ List.map
        (fun p -> Gen_z3.IntGen.b_to_expr e.ctx (Formula.make p))
        e.r.assumptions)

let solver_config (r : request) =
  (* Group-prefix obligations add nested quantifiers to the already admitted
     Presburger fragment. Select its solver; legacy requests keep the default. *)
  let logic =
    (* Nonlinear products leave Presburger arithmetic; let Z3 choose. Its
       answer may then be unknown, which is reported as a solver limit. *)
    if r.nonlinear then None
    else if
      List.exists
        (fun event ->
          match event.operation with
          | Grouped_issue _ | Commit_group | Wait_group _ | Proxy_fence -> true
          | _ -> false)
        r.events
    then Some "LIA"
    else None
  in
  Subgroup_solver.solver_config ?logic ~timeout_ms:r.timeout_ms ()

(* Z3 cannot reason about the remainder of a product from (p % c) == 0, but
   it can once p is written as c * p'. For every parameter p and literal
   c >= 2 that an assumption states this way, queries substitute p := c * p'
   for a fresh p'. Each satisfying value of p corresponds to exactly one p',
   so the substitution is equisatisfiable; witnesses report p again. *)
let divisibility (r : request) =
  let parameter v = List.exists (fun (n, _, _) -> n = v) r.parameters in
  let multiple = function
    | E.NRel
        ( N_rel.Eq,
          E.Binary (N_binary.Mod Signedness.Signed, E.Var v, E.Num c),
          E.Num 0 )
    | E.NRel
        ( N_rel.Eq,
          E.Num 0,
          E.Binary (N_binary.Mod Signedness.Signed, E.Var v, E.Num c) )
      when c >= 2 && parameter (Variable.name v) ->
        Some (Variable.name v, c)
    | _ -> None
  in
  let found = List.filter_map multiple r.assumptions |> List.sort_uniq compare in
  (* The other CTA's copy of an instance parameter gets the same rewrite. *)
  let copies =
    match r.grid with
    | None -> []
    | Some g ->
        List.filter_map
          (fun (v, c) ->
            if List.mem v g.instance then Some (copy_name v, c) else None)
          found
  in
  found @ copies
  |> List.map (fun (v, c) -> (v, c, Printf.sprintf "%s__div%d" v c))

let substitute_multiples e formula =
  if e.multiples = [] then formula
  else
    Z3.Expr.substitute formula
      (List.map (fun (v, _, _) -> var e v) e.multiples)
      (List.map
         (fun (_, c, q) -> Z3.Arithmetic.mk_mul e.ctx [ const e c; var e q ])
         e.multiples)

let restore_multiples e witness =
  List.fold_left
    (fun acc (v, c, q) ->
      match Option.bind (List.assoc_opt q acc) int_of_string_opt with
      | Some n -> (v, string_of_int (c * n)) :: List.remove_assoc q acc
      | None -> acc)
    witness e.multiples

let solve e label goal =
  if e.queries >= max_queries then
    Subgroup_solver.
      {
        classification = Solver_unknown "Query budget exhausted";
        witness = None;
        smt = "";
      }
  else (
    e.queries <- e.queries + 1;
    let config = solver_config e.r in
    let outcome =
      Subgroup_solver.solve_query ~config ~context:e.ctx (fun _ ->
          substitute_multiples e (and_ e [ parameter_domain e; goal ]))
    in
    let outcome =
      {
        outcome with
        witness = Option.map (restore_multiples e) outcome.witness;
      }
    in
    e.formula_bytes <- e.formula_bytes + String.length outcome.smt;
    let status =
      match outcome.classification with
      | Subgroup_solver.Solver_unsat_drf -> "unsat"
      | Solver_sat_racy -> "sat"
      | _ -> "unknown"
    in
    e.evidence <-
      `Assoc
        [
          ("obligation", `String label);
          ("status", `String status);
          ("smt", `String outcome.smt);
        ]
      :: e.evidence;
    outcome)

let prove_admission e label bad =
  match (solve e label bad).classification with
  | Subgroup_solver.Solver_unsat_drf -> ()
  | Solver_sat_racy -> reject ("Invalid admitted domain/order: " ^ label)
  | other ->
      raise
        (Solver_inconclusive
           ("Unproved admission " ^ label ^ ": "
           ^ Subgroup_solver.classification_to_string other))

let admission e =
  (match
     (solve e "parameter domain is inhabited" (Z3.Boolean.mk_true e.ctx))
       .classification
   with
  | Subgroup_solver.Solver_sat_racy -> ()
  | Solver_unsat_drf -> reject "Vacuous parameter domain"
  | other ->
      raise
        (Solver_inconclusive
           ("Unproved inhabited parameter domain: "
           ^ Subgroup_solver.classification_to_string other)));
  prove_admission e "nonnegative exit"
    (lt e (globals e e.r.exit_time) (const e 0));
  List.iter
    (fun r ->
      prove_admission e ("extent " ^ r.name)
        (lt e (globals e r.extent) (const e 0)))
    e.r.resources;
  List.iter
    (fun event ->
      prove_admission e ("iterations " ^ event.id)
        (lt e (globals e event.iterations) (const e 0));
      let a = fresh e "actor" and g = fresh e "generation" in
      prove_admission e
        ("event lifetime " ^ event.id)
        (and_ e
           [
             domain e event a g;
             or_ e
               [
                 lt e (time e event g) (const e 0);
                 not_ e (lt e (time e event g) (globals e e.r.exit_time));
               ];
           ]))
    e.r.events;
  List.iteri
    (fun i x ->
      List.iteri
        (fun j y ->
          if j >= i then
            let a = fresh e "actor"
            and g = fresh e "generation"
            and h = fresh e "generation" in
            prove_admission e
              ("distinct actor positions " ^ x.id ^ "/" ^ y.id)
              (and_ e
                 ([
                    domain e x a g;
                    domain e y a h;
                    eq e (time e x g) (time e y h);
                  ]
                 @ if i = j then [ not_ e (eq e g h) ] else [])))
        e.r.events)
    e.r.events

type access = {
  event : event;
  footprint : footprint;
  write : bool;
  lifetime : lifetime;
}

let accesses r =
  List.concat_map
    (fun event ->
      match event.operation with
      | Issue (a, b) ->
          [
            { event; footprint = a; write = false; lifetime = Until Complete };
            { event; footprint = b; write = true; lifetime = Until Complete };
          ]
      | Grouped_issue { effects; _ } ->
          List.map
            (fun (memory : memory_effect) ->
              {
                event;
                footprint = memory.footprint;
                write = memory.write;
                lifetime = memory.lifetime;
              })
            effects
      | Read f ->
          [ { event; footprint = f; write = false; lifetime = Instant } ]
      | Write f ->
          [ { event; footprint = f; write = true; lifetime = Instant } ]
      | _ -> [])
    r.events

let check_all e property obligations =
  let outcome = ref Verified
  and explanation = ref ("All admitted " ^ property ^ " obligations proved") in
  List.iter
    (fun (label, goal) ->
      match !outcome with
      | Violation _ -> ()
      | _ -> (
          let evidence = solve e label goal in
          match evidence.classification with
          | Subgroup_solver.Solver_unsat_drf -> ()
          | Solver_sat_racy ->
              let values =
                Option.value evidence.witness ~default:[]
                |> List.map (fun (k, v) -> (k, `String v))
              in
              outcome :=
                Violation
                  (`Assoc
                     [
                       ("obligation", `String label); ("values", `Assoc values);
                     ]);
              explanation := label
          | other ->
              let reason = Subgroup_solver.classification_to_string other in
              outcome := Unknown (Solver_limit, reason);
              explanation := label ^ ": " ^ reason))
    obligations;
  { property; status = !outcome; reason = !explanation }

let bounds e =
  accesses e.r
  |> List.map (fun (a : access) ->
      let actor = fresh e "actor" and g = fresh e "generation" in
      let offset = number e actor g a.footprint.offset in
      let r =
        List.find (fun r -> r.name = a.footprint.resource) e.r.resources
      in
      let finish = add e offset (const e a.footprint.bytes) in
      ( "access bounds/alignment " ^ a.event.id,
        and_ e
          [
            domain e a.event actor g;
            or_ e
              [
                lt e offset (const e 0);
                lt e (globals e r.extent) finish;
                not_ e
                  (eq e
                     (Z3.Arithmetic.Integer.mk_mod e.ctx offset
                        (const e a.footprint.bytes))
                     (const e 0));
              ];
          ] ))
  |> check_all e "access_bounds"

let participation e =
  e.r.events
  |> List.filter_map (fun event ->
      match event.operation with
      | Barrier ->
          let a = fresh e "actor"
          and b = fresh e "peer"
          and g = fresh e "generation" in
          Some
            ( "full CTA participation " ^ event.id,
              and_ e
                [
                  domain e event a g;
                  le e (const e 0) b;
                  lt e b (const e e.r.actors);
                  not_ e (domain e event b g);
                ] )
      | _ -> None)
  |> check_all e "participation"

let granted e g = Async_guarantee.granted e.granted g

(* An issue belongs to the next executed commit of its issuer. In a single FIFO
   stream, completion by wait_group N is equivalently witnessed by N+1 ordered
   commits between issue and wait. This counts actual occurrences, including
   empty groups, without trusting group labels or enumerating dynamic actors.
   Full completion entails each milestone; an individual milestone only
   releases effects explicitly tied to that milestone. *)
let with_group_release e event actor generation completion continuation =
  let rec commits_between remaining after before =
    if remaining = 0 then Z3.Boolean.mk_true e.ctx
    else
      or_ e
        (List.filter_map
           (fun commit ->
             match commit.operation with
             | Commit_group ->
                 let c = fresh e "commit_generation" in
                 let committed = time e commit c in
                 Some
                   (exists e [ c ]
                      (and_ e
                         [
                           domain e commit actor c;
                           lt e after committed;
                           lt e committed before;
                           commits_between (remaining - 1) committed before;
                         ]))
             | _ -> None)
           e.r.events)
  in
  let observes observed =
    observed = completion
    || observed = Complete
       && granted e Async_guarantee.Completion_implies_milestones
  in
  if not (granted e Async_guarantee.Group_wait_completes_older) then
    Z3.Boolean.mk_false e.ctx
  else
    or_ e
      (List.filter_map
         (fun wait ->
           match wait.operation with
           | Wait_group (n, observed) when observes observed ->
               let w = fresh e "wait_generation" in
               let waited = time e wait w in
               Some
                 (exists e [ w ]
                    (and_ e
                       [
                         domain e wait actor w;
                         commits_between (n + 1) (time e event generation)
                           waited;
                         continuation waited;
                       ]))
           | _ -> None)
         e.r.events)

(* Legacy waits select only earlier issues of their named family and own actor.
   Grouped operations have a separate completion rule, so prefix labels cannot
   bypass commit selection. Neither completion rule invents publication. *)
let with_operation_release e event actor generation completion continuation =
  match event.operation with
  | Grouped_issue _ ->
      with_group_release e event actor generation completion continuation
  | Issue _ when not (granted e Async_guarantee.Await_completes_token) ->
      Z3.Boolean.mk_false e.ctx
  | Issue _ ->
      or_ e
        (List.filter_map
           (fun wait ->
             match wait.operation with
             | Await (id, through) when id = event.id ->
                 let w = fresh e "wait_generation" in
                 Some
                   (exists e [ w ]
                      (and_ e
                         [
                           domain e wait actor w;
                           lt e (time e event generation) (time e wait w);
                           le e generation (number e actor w through);
                           continuation (time e wait w);
                         ]))
             | _ -> None)
           e.r.events)
  | _ -> Z3.Boolean.mk_false e.ctx

let with_release e (access : access) actor generation continuation =
  match access.lifetime with
  | Instant -> continuation (time e access.event generation)
  | Until completion ->
      with_operation_release e access.event actor generation completion
        continuation

let ordered e left right a b g h =
  with_release e left a g (fun released ->
      let local = and_ e [ eq e a b; lt e released (time e right.event h) ] in
      let shared =
        (List.find (fun r -> r.name = left.footprint.resource) e.r.resources)
          .shared
      in
      let barrier_orders =
        granted e
          (if shared then Async_guarantee.Barrier_orders_shared
           else Async_guarantee.Barrier_orders_global)
      in
      let ordered =
        if not barrier_orders then local
        else
          let barriers =
            e.r.events
            |> List.filter_map (fun barrier ->
                match barrier.operation with
                | Barrier ->
                    let k = fresh e "barrier_generation" in
                    Some
                      (exists e [ k ]
                         (and_ e
                            [
                              domain e barrier a k;
                              domain e barrier b k;
                              lt e released (time e barrier k);
                              lt e (time e barrier k) (time e right.event h);
                            ]))
                | _ -> None)
          in
          or_ e (local :: barriers)
      in
      (* Issuer program order alone does not order a generic-proxy access
         before an async-proxy operation. A real executed proxy fence must
         intervene; a CTA barrier cannot replace it. Completion already
         supplies the reverse async-to-generic ordering in this profile.
         Each of these three rules is a named guarantee; withdrawing one
         leaves that direction unordered. *)
      match (left.event.operation, right.event.operation) with
      | (Read _ | Write _), Grouped_issue { async_proxy = true; _ }
        when granted e Async_guarantee.Proxy_po_generic_to_async ->
          ordered
      | (Read _ | Write _), Grouped_issue { async_proxy = true; _ }
        when not (granted e Async_guarantee.Proxy_fence_generic_to_async) ->
          Z3.Boolean.mk_false e.ctx
      | Grouped_issue { async_proxy = true; _ }, (Read _ | Write _)
        when not (granted e Async_guarantee.Proxy_completion_async_to_generic)
        ->
          Z3.Boolean.mk_false e.ctx
      | (Read _ | Write _), Grouped_issue { async_proxy = true; _ } ->
          let fences =
            List.filter_map
              (fun fence ->
                match fence.operation with
                | Proxy_fence ->
                    let k = fresh e "proxy_fence_generation" in
                    Some
                      (exists e [ k ]
                         (and_ e
                            [
                              eq e a b;
                              domain e fence a k;
                              lt e released (time e fence k);
                              lt e (time e fence k) (time e right.event h);
                            ]))
                | _ -> None)
              e.r.events
          in
          and_ e [ ordered; or_ e fences ]
      | _ -> ordered)

let memory e bounds_result participation_result =
  if bounds_result.status <> Verified || participation_result.status <> Verified
  then
    {
      property = "memory_ordering";
      status =
        Unknown
          ( (if bounds_result.status <> Verified then
               diagnostic bounds_result.status
             else diagnostic participation_result.status),
            "Bounds or participation not established" );
      reason =
        "Unproved allocation bounds or collective participation prevent a \
         memory-ordering proof";
    }
  else
    let all = accesses e.r in
    let base_access (a : access) =
      Access.make
        ~array:(Variable.from_name a.footprint.resource)
        ~index:[ a.footprint.offset ]
        ~mode:(if a.write then Access.Mode.Write None else Access.Mode.Read)
    in
    let variable value =
      Variable.from_name
        (Z3.Symbol.to_string
           (Z3.FuncDecl.get_name (Z3.Expr.get_func_decl value)))
    in
    let instance access actor generation =
      let byte = variable (fresh e "byte") in
      let cell, byte_domain =
        Memory_event.Access_pair.byte_access ~mode:(base_access access).mode
          access.footprint ~byte
      in
      let actor = E.Var (variable actor)
      and generation = E.Var (variable generation) in
      let substitution =
        Subst.SubstAssoc.make [ ("t", actor); ("g", generation) ]
      in
      let condition =
        E.b_and access.event.guard byte_domain
        |> Subst.ReplaceAssoc.b_subst substitution
      in
      Memory_event.Access_pair.
        {
          access = Access.map (Subst.ReplaceAssoc.n_subst substitution) cell;
          condition;
          actor = [ actor ];
          generation = [ generation ];
          site = access.event.id;
          lifetime =
            (* Access_pair uses this field to exclude same-actor instant
               pairs. A distinct proxy must keep those pairs eligible even
               when a candidate places its effect at issue: program order
               still cannot replace a proxy fence. Actual release remains
               governed by access.lifetime in with_release above. *)
            (match (access.lifetime, access.event.operation) with
            | Until _, _ | Instant, Grouped_issue { async_proxy = true; _ } ->
                Outstanding access.event.id
            | Instant, _ -> Instant);
        }
    in
    Memory_event.Access_pair.candidate_pairs ~access:base_access all
    |> List.filter_map (fun ((left : access), (right : access)) ->
        if left.footprint.resource <> right.footprint.resource then None
        else
          let a = fresh e "actor_left" and b = fresh e "actor_right" in
          let g = fresh e "generation_left"
          and h = fresh e "generation_right" in
          let conflict =
            Memory_event.Access_pair.conflict (instance left a g)
              (instance right b h)
            |> Formula.make
            |> Gen_z3.IntGen.b_to_expr e.ctx
          in
          Some
            ( "unordered conflict " ^ left.event.id ^ "/" ^ right.event.id,
              and_ e
                [
                  domain e left.event a g;
                  domain e right.event b h;
                  conflict;
                  not_ e (ordered e left right a b g h);
                  not_ e (ordered e right left b a h g);
                ] ))
    |> check_all e "memory_ordering"

let finalization e =
  (* Final drain is an operation obligation even when an untrusted candidate
     omits a destination or incorrectly declares all effects instantaneous. *)
  e.r.events
  |> List.filter (fun event ->
      match event.operation with
      | Issue _ | Grouped_issue _ -> true
      | _ -> false)
  |> List.map (fun event ->
      let a = fresh e "actor" and g = fresh e "generation" in
      ( "outstanding operation at exit " ^ event.id,
        and_ e
          [
            domain e event a g;
            not_ e
              (with_operation_release e event a g Complete (fun released ->
                   lt e released (globals e e.r.exit_time)));
          ] ))
  |> check_all e "finalization"

(* Two different CTAs must not access overlapping global bytes when one of
   them writes. No ordering between CTAs is assumed. The other CTA is a second
   copy of the model: its instance parameters carry the copy suffix, launch-wide
   parameters are shared, and its actors are distinct from the first CTA's even
   at equal thread numbers (the CTA index is part of the actor coordinates). *)
let grid_disjointness e (bounds_result : property) =
  match e.r.grid with
  | None -> None
  | Some g when bounds_result.status <> Verified ->
      ignore g;
      Some
        {
          property = grid_property;
          status =
            Unknown (diagnostic bounds_result.status, "Bounds not established");
          reason =
            "Unproved allocation bounds prevent a grid-disjointness proof";
        }
  | Some g ->
      let rename =
        Subst.SubstAssoc.make
          (List.map
             (fun n -> (n, E.Var (Variable.from_name (copy_name n))))
             g.instance)
      in
      let renamed_n n = Subst.ReplaceAssoc.n_subst rename n in
      let renamed_b b = Subst.ReplaceAssoc.b_subst rename b in
      let variable value =
        Variable.from_name
          (Z3.Symbol.to_string
             (Z3.FuncDecl.get_name (Z3.Expr.get_func_decl value)))
      in
      let index_vars renamed =
        List.map
          (fun n -> E.Var (Variable.from_name (if renamed then copy_name n else n)))
          g.index
      in
      let instance renamed (a : access) actor generation =
        let byte = variable (fresh e "byte") in
        let footprint =
          if renamed then { a.footprint with offset = renamed_n a.footprint.offset }
          else a.footprint
        in
        let mode = if a.write then Access.Mode.Write None else Access.Mode.Read in
        let cell, byte_domain =
          Memory_event.Access_pair.byte_access ~mode footprint ~byte
        in
        let actor_e = E.Var (variable actor)
        and generation_e = E.Var (variable generation) in
        let substitution =
          Subst.SubstAssoc.make [ ("t", actor_e); ("g", generation_e) ]
        in
        let guard = if renamed then renamed_b a.event.guard else a.event.guard in
        let condition =
          E.b_and guard byte_domain |> Subst.ReplaceAssoc.b_subst substitution
        in
        Memory_event.Access_pair.
          {
            access = Access.map (Subst.ReplaceAssoc.n_subst substitution) cell;
            condition;
            actor = actor_e :: index_vars renamed;
            generation = [ generation_e ];
            site = a.event.id;
            lifetime = Instant;
          }
      in
      let domain_copy event actor generation =
        and_ e
          [
            le e (const e 0) actor;
            lt e actor (const e e.r.actors);
            le e (const e 0) generation;
            lt e generation (globals e (renamed_n event.iterations));
            predicate e actor generation (renamed_b event.guard);
          ]
      in
      let copy_domain =
        and_ e
          (List.concat_map
             (fun (n, lo, hi) ->
               if List.mem n g.instance then
                 [
                   le e (const e lo) (var e (copy_name n));
                   le e (var e (copy_name n)) (const e hi);
                 ]
               else [])
             e.r.parameters
          @ List.map
              (fun p ->
                Gen_z3.IntGen.b_to_expr e.ctx (Formula.make (renamed_b p)))
              e.r.assumptions
          @ List.map
              (fun p -> Gen_z3.IntGen.b_to_expr e.ctx (Formula.make p))
              g.pair_assumptions)
      in
      let different =
        or_ e
          (List.map
             (fun n -> not_ e (eq e (var e n) (var e (copy_name n))))
             g.index)
      in
      let global_accesses =
        accesses e.r
        |> List.filter (fun (a : access) ->
            let r =
              List.find (fun r -> r.name = a.footprint.resource) e.r.resources
            in
            not r.shared)
      in
      let indexed = List.mapi (fun i a -> (i, a)) global_accesses in
      Some
        (List.concat_map
           (fun (i, (left : access)) ->
             List.filter_map
               (fun (j, (right : access)) ->
                 if
                   j < i
                   || (not (left.write || right.write))
                   || left.footprint.resource <> right.footprint.resource
                 then None
                 else
                   let a = fresh e "actor_left" and b = fresh e "actor_right" in
                   let gl = fresh e "generation_left"
                   and h = fresh e "generation_right" in
                   let conflict =
                     Memory_event.Access_pair.conflict (instance false left a gl)
                       (instance true right b h)
                     |> Formula.make
                     |> Gen_z3.IntGen.b_to_expr e.ctx
                   in
                   Some
                     ( "cross-CTA conflict " ^ left.event.id ^ "/"
                       ^ right.event.id,
                       and_ e
                         [
                           domain e left.event a gl;
                           domain_copy right.event b h;
                           copy_domain;
                           different;
                           conflict;
                         ] ))
               indexed)
           indexed
        |> check_all e grid_property)

let protocol_premise =
  "Issue reads and writes remain outstanding until an issuer prefix await; \
   full-CTA barriers publish shared accesses only after completion"

let report ?engine ?(contract = contract) ?(protocol_premise = protocol_premise)
    ?(guarantees = Async_guarantee.defaults) ~timeout_ms properties =
  let verdict =
    if
      List.exists
        (fun p -> match p.status with Violation _ -> true | _ -> false)
        properties
    then "violation"
    else if
      List.exists
        (fun p -> match p.status with Unknown _ -> true | _ -> false)
        properties
    then "unknown"
    else "verified"
  in
  let category =
    match verdict with
    | "violation" -> Modeled_violation
    | "unknown" ->
        let p =
          List.find
            (fun p -> match p.status with Unknown _ -> true | _ -> false)
            properties
        in
        diagnostic p.status
    | _ -> No_diagnostic
  in
  let count, bytes, evidence =
    match engine with
    | None -> (0, 0, [])
    | Some e -> (e.queries, e.formula_bytes, List.rev e.evidence)
  in
  `Assoc
    [
      ("schema_version", `Int 1);
      ("contract", `String contract);
      ("verdict", `String verdict);
      ("diagnostic_category", `String (diagnostic_string category));
      ("properties", `List (List.map property_json properties));
      ( "provenance",
        `Assoc
          ([
             ("checker", `String "faial-async");
             ("revision", `String "development");
             ("solver", `String Z3.Version.to_string);
             ("timeout_ms", `Int timeout_ms);
             ("memory_core", `String "Memory_event.Access_pair");
             ("query_solver", `String "Subgroup_solver.solve_query");
           ]
          @
          match engine with
          | Some e -> (
              match (solver_config e.r).logic with
              | Some logic -> [ ("solver_logic", `String logic) ]
              | None -> [])
          | None -> []) );
      ( "metrics",
        `Assoc [ ("queries", `Int count); ("formula_bytes", `Int bytes) ] );
      ( "premises",
        `List
          ([
             "Complete supplied effects; distinct named resources are disjoint \
              live allocations";
             "Mathematical integer addresses (Euclidean division/remainder) \
              and actor-local timestamps; no native/compiler correspondence or \
              numerical correctness claim";
             protocol_premise;
             "Z3 and formula construction trusted; no mechanized soundness \
              theorem, initialization-value or progress claim";
           ]
           @ Option.to_list (Async_guarantee.premise guarantees)
           @ (match engine with
             | Some e when e.r.nonlinear ->
                 [
                   "Nonlinear integer arithmetic in footprints, extents and \
                    assumptions: products of variables and division by \
                    positive parameters; Z3 is incomplete there, so an \
                    inconclusive query is a solver limit, never a proof";
                 ]
             | _ -> [])
           @ (match engine with
             | Some e when e.r.assumptions <> [] ->
                 [
                   "Assumed parameter relations: "
                   ^ String.concat "; " (List.map predicate_text e.r.assumptions);
                 ]
             | _ -> [])
           @ (match engine with
             | Some { r = { grid = Some g; _ }; _ } ->
                 [
                   "Grid disjointness: two CTAs whose index ("
                   ^ String.concat ", " g.index
                   ^ ") differs must not access overlapping global bytes when \
                      one writes; no ordering between CTAs is assumed; the \
                      per-CTA parameters ("
                   ^ String.concat ", " g.instance
                   ^ ") take independent values in each CTA"
                   ^
                   if g.pair_assumptions = [] then ""
                   else
                     ", under the pair assumptions "
                     ^ String.concat "; "
                         (List.map predicate_text g.pair_assumptions);
                 ]
             | _ -> [])
          |> List.map (fun s -> `String s)) );
      ("guarantees", Async_guarantee.to_json guarantees);
      ("queries", `List evidence);
    ]

let unknown ?engine ?contract ?protocol_premise ?guarantees ?(timeout_ms = 1000)
    ?(category = Invalid_model) reason =
  report ?engine ?contract ?protocol_premise ?guarantees ~timeout_ms
    (List.map
       (fun property ->
         { property; status = Unknown (category, reason); reason })
       property_names)

(* Optional non-vacuity evidence: whether each access event can occur at all.
   A verdict under a guarantee set is vacuous if it holds only because an
   access the default check reaches has become unreachable. A satisfiable
   obligation means reachable, so a solver violation is reported as
   "reachable" and a proof as "unreachable". *)
let reach_status (p : property) =
  match p.status with
  | Violation _ -> "reachable"
  | Verified -> "unreachable"
  | Unknown _ -> "unknown"

let reachability_json events =
  `Assoc
    [
      ("scope", `String "access events");
      ( "events",
        `List
          (List.map
             (fun (id, kind, p) ->
               `Assoc
                 [
                   ("event", `String id);
                   ("kind", `String kind);
                   ("status", `String (reach_status p));
                 ])
             events) );
    ]

let with_field key value = function
  | `Assoc fields -> `Assoc (List.remove_assoc key fields @ [ (key, value) ])
  | j -> j

(* Event timestamps and domains do not depend on guarantees, so an access is
   reachable exactly when some actor and generation inhabit its domain. *)
let reachable_accesses e =
  e.r.events
  |> List.filter_map (fun event ->
      let kind =
        match event.operation with
        | Issue _ | Grouped_issue _ -> Some "issue"
        | Read _ -> Some "read"
        | Write _ -> Some "write"
        | _ -> None
      in
      Option.map
        (fun kind ->
          let a = fresh e "actor" and g = fresh e "generation" in
          ( event.id,
            kind,
            check_all e "reachability"
              [ ("reachable " ^ event.id, domain e event a g) ] ))
        kind)
  |> reachability_json

let verify_request ?contract ?protocol_premise
    ?(guarantees = Async_guarantee.defaults) ?(reachability = false)
    (r : request) =
  let engine = ref None in
  let failed ?category reason =
    unknown ?engine:!engine ?contract ?protocol_premise ~guarantees
      ?timeout_ms:(Option.map (fun e -> e.r.timeout_ms) !engine)
      ?category reason
  in
  try
    validate_request r;
    let ctx = Subgroup_solver.create_context (solver_config r) in
    let e =
      {
        r;
        granted = Async_guarantee.normalize guarantees;
        ctx;
        multiples = divisibility r;
        queries = 0;
        formula_bytes = 0;
        evidence = [];
        fresh = 0;
      }
    in
    engine := Some e;
    admission e;
    let b = bounds e in
    let p = participation e in
    let m = memory e b p in
    let f = finalization e in
    let gd = grid_disjointness e b in
    let reach = if reachability then Some (reachable_accesses e) else None in
    let result =
      report ~engine:e ?contract ?protocol_premise ~guarantees
        ~timeout_ms:r.timeout_ms
        ([ b; p; m; f ] @ Option.to_list gd)
    in
    Option.fold reach ~none:result ~some:(fun reach ->
        with_field "reachability" reach result)
  with
  | Admission reason -> failed reason
  | Solver_inconclusive reason -> failed ~category:Solver_limit reason
  | Z3.Error reason -> failed ~category:Solver_limit ("Z3 error: " ^ reason)
  | Failure reason | Invalid_argument reason ->
      failed ("Unsupported input: " ^ reason)

let verify_json ?guarantees ?reachability j =
  try verify_request ?guarantees ?reachability (parse j) with
  | Admission reason -> unknown ?guarantees reason
  | Failure reason | Invalid_argument reason ->
      unknown ?guarantees ("Unsupported input: " ^ reason)
