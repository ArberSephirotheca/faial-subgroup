(* A structured rendering of a kernel at the MAP stage, for tools that
   consume the protocol itself rather than a verdict about it.

   [Kernel.to_s] prints the same kernel for a person: an unsigned operator
   is a [u] suffix, a conversion is a C cast, a loop is set-builder
   notation. A program reading that back has to guess precedence, widths,
   and which words are variables. Here every node says what it is, every
   operator that has a signedness carries it, every conversion carries its
   scalar type, and every variable its kind, so nothing is left to the
   reader.

   Two things are spelled out that the printed form leaves implicit,
   because a consumer would otherwise have to re-derive them and could
   re-derive them differently:

   - the constraint a loop puts on its variable ([where] of a loop), which
     is [Cond_range.to_bexp], the formula the analysis itself assumes;
   - the constraint a parameter's type puts on it ([bound] of a variable),
     which is what [Params.to_bexp] conjoins.

   The shape is versioned. [version] goes up whenever a consumer written
   against the previous shape could misread the output; adding a field
   does not count. The fields are described in documentation/protocol-json.md. *)
open Stage0

type json = Yojson.Basic.t

let format : string = "faial-protocol"
let version : int = 1

let obj (kind : string) (fields : (string * json) list) : json =
  `Assoc (("kind", `String kind) :: fields)

let opt (f : 'a -> json) : 'a option -> json = function
  | Some x -> f x
  | None -> `Null

let int_opt : int option -> json = opt (fun n -> `Int n)

(* A location that points nowhere is how a synthesised node says it has
   none, and it is left out rather than exported as line 1 of no file. *)
let location (l : Location.t option) : json =
  match l with
  | Some l when Location.filename l <> "" -> Location.to_json l
  | _ -> `Null

let scalar (s : Scalar.t) : json =
  let kind =
    match s.kind with
    | Scalar.Sint -> "sint"
    | Scalar.Uint -> "uint"
    | Scalar.Float -> "float"
    | Scalar.Bool -> "bool"
  in
  `Assoc
    [
      ("name", `String (Scalar.to_string s));
      ("kind", `String kind);
      ("bytes", `Int (Scalar.sizeof s));
    ]

(* The spelling is what the source wrote; [scalar] is present when the
   analysis has a domain for the type, and [width] when it knows how far a
   pointer to it steps, which is more often. *)
let ty (t : Ty.t) : json =
  `Assoc
    [
      ("spelling", `String (Ty.to_string t));
      ("scalar", opt scalar (Ty.to_scalar t));
      ("width", int_opt (Ty.width t));
    ]

(* A variable where it is introduced carries where the source wrote it; a
   use of it inside an expression is the name and the kind alone, since a
   location on every occurrence is most of the size of the file and says
   nothing the binder does not. *)
let variable ?(binder = false) (x : Variable.t) : json =
  `Assoc
    ([
       ("name", `String (Variable.name x));
       ("var_kind", `String (Variable.Kind.to_string (Variable.kind x)));
     ]
    @ (match Variable.label_opt x with
      | Some l when binder -> [ ("label", `String l) ]
      | _ -> [])
    @
    match if binder then location (Variable.location_opt x) else `Null with
    | `Null -> []
    | l -> [ ("location", l) ])

let signed (s : Signedness.t) : string * json =
  ("signed", `Bool (Signedness.is_signed s))

let n_binary : N_binary.t -> (string * json) list = function
  | N_binary.BitOr -> [ ("op", `String "bit_or") ]
  | N_binary.BitXOr -> [ ("op", `String "bit_xor") ]
  | N_binary.BitAnd -> [ ("op", `String "bit_and") ]
  | N_binary.LeftShift -> [ ("op", `String "shl") ]
  | N_binary.RightShift s -> [ ("op", `String "shr"); signed s ]
  | N_binary.Plus s -> [ ("op", `String "add"); signed s ]
  | N_binary.Minus s -> [ ("op", `String "sub"); signed s ]
  | N_binary.Mult s -> [ ("op", `String "mul"); signed s ]
  | N_binary.Div s -> [ ("op", `String "div"); signed s ]
  | N_binary.Mod s -> [ ("op", `String "mod"); signed s ]

let n_rel : N_rel.t -> (string * json) list = function
  | N_rel.Eq -> [ ("op", `String "eq") ]
  | N_rel.Neq -> [ ("op", `String "ne") ]
  | N_rel.Lt s -> [ ("op", `String "lt"); signed s ]
  | N_rel.Le s -> [ ("op", `String "le"); signed s ]
  | N_rel.Gt s -> [ ("op", `String "gt"); signed s ]
  | N_rel.Ge s -> [ ("op", `String "ge"); signed s ]

let atomic_operation (f : 'a -> json) (o : 'a Atomic.Operation.t) : json =
  `Assoc
    [
      ("name", `String (Atomic.Operation.to_string o));
      ("operands", `List (Atomic.Operation.to_list o |> List.map (opt f)));
    ]

let rec nexp : Exp.nexp -> json = function
  | Exp.Var x -> obj "var" [ ("var", variable x) ]
  | Exp.Num n -> obj "num" [ ("value", `Int n) ]
  | Exp.Binary (o, l, r) ->
      obj "binary" (n_binary o @ [ ("lhs", nexp l); ("rhs", nexp r) ])
  | Exp.Unary (o, e) ->
      let op =
        match o with N_unary.BitNot -> "bit_not" | N_unary.Negate -> "neg"
      in
      obj "unary" [ ("op", `String op); ("arg", nexp e) ]
  | Exp.NCall (f, args) ->
      obj "call" [ ("name", `String f); ("args", `List (List.map nexp args)) ]
  (* The value a load yields, which the printed form writes
     [$read_ARRAY(version, args)]. Two loads with the same array, version
     and arguments are the same value. *)
  | Exp.ReadResult r ->
      obj "read"
        [
          ("array", `String (Variable.name r.array));
          ("version", `Int r.version);
          ("type", opt scalar r.ty);
          ("address", `Bool r.address);
          ("args", `List (List.map nexp r.args));
        ]
  | Exp.Convert c ->
      obj "convert" [ ("type", scalar c.ty); ("arg", nexp c.arg) ]
  | Exp.NIf (b, t, f) ->
      obj "if" [ ("cond", bexp b); ("then", nexp t); ("else", nexp f) ]
  | Exp.CastInt b -> obj "cast_int" [ ("arg", bexp b) ]

and bexp : Exp.bexp -> json = function
  | Exp.Bool b -> obj "bool" [ ("value", `Bool b) ]
  | Exp.NRel (o, l, r) ->
      obj "rel" (n_rel o @ [ ("lhs", nexp l); ("rhs", nexp r) ])
  | Exp.BRel (o, l, r) ->
      let kind = match o with B_rel.BOr -> "or" | B_rel.BAnd -> "and" in
      obj kind [ ("lhs", bexp l); ("rhs", bexp r) ]
  | Exp.BNot b -> obj "not" [ ("arg", bexp b) ]
  | Exp.Pred (p, args) ->
      obj "pred" [ ("name", `String p); ("args", `List (List.map nexp args)) ]
  | Exp.CastBool n -> obj "cast_bool" [ ("arg", nexp n) ]
  | Exp.Distinct l -> obj "distinct" [ ("args", `List (List.map nexp l)) ]
  | Exp.AtomicResult a ->
      obj "atomic_result"
        [
          ("target", variable ~binder:true a.target);
          ("array", `String (Variable.name a.array));
          ("index", `List (List.map nexp a.index));
          ("operation", atomic_operation nexp a.operation);
        ]
  | Exp.IsThreadUnif n -> obj "thread_unif" [ ("arg", nexp n) ]

let access (a : Access.t) : json =
  let mode : (string * json) list =
    match a.mode with
    | Access.Mode.Read -> [ ("mode", `String "read") ]
    (* The literal stored, when the source stored one: two stores of the
       same literal are taken not to conflict. *)
    | Access.Mode.Write payload ->
        [ ("mode", `String "write"); ("payload", int_opt payload) ]
    | Access.Mode.Atomic x ->
        [
          ("mode", `String "atomic");
          ( "atomic",
            `Assoc
              [
                ("name", `String (Atomic.to_string x));
                ("operation", atomic_operation nexp x.operation);
              ] );
        ]
  in
  obj "access"
    ([
       ( "id",
         if Access.Id.equal a.id Access.Id.unstamped then `Null
         else `Int (Access.Id.to_int a.id) );
       ("array", `String (Variable.name a.array));
       ("index", `List (List.map nexp a.index));
     ]
    @ mode
    @ [ ("location", location (Variable.location_opt a.array)) ])

let sync (s : Sync.t) : json =
  obj "sync"
    [
      ("mode", `String (Sync.Mode.to_string s.mode));
      ("id", nexp s.id);
      ("participants", opt nexp s.participants);
      ("syncthreads", `Bool (Sync.is_syncthreads s));
      ("location", location s.loc);
    ]

let range (r : Range.t) : (string * json) list =
  let step =
    match r.step with
    | Range.Step.Plus n -> `Assoc [ ("op", `String "add"); ("by", nexp n) ]
    | Range.Step.Mult n -> `Assoc [ ("op", `String "mul"); ("by", nexp n) ]
  in
  [
    ("var", variable ~binder:true r.var);
    ("type", scalar r.ty);
    ( "direction",
      `String
        (match r.dir with
        | Range.Increase -> "increase"
        | Range.Decrease -> "decrease") );
    ("lower", nexp r.lower_bound);
    ("upper", nexp r.upper_bound);
    ("step", step);
  ]

(* A sequence is a list and [skip] is its absence, so every body is a list
   of statements that do something. *)
let rec code (c : Code.t) : json list =
  match c with
  | Code.Skip -> []
  | Code.Seq (p, q) -> code p @ code q
  | Code.Access a -> [ access a ]
  | Code.Sync s -> [ sync s ]
  | Code.If (b, p, q) ->
      [
        obj "if"
          [
            ("cond", bexp b); ("then", `List (code p)); ("else", `List (code q));
          ];
      ]
  | Code.Loop { cond_range; body } ->
      [
        obj "loop"
          (range cond_range.range
          @ [
              ("cond", bexp cond_range.cond);
              (* Everything the loop says about its variable, as the
                 analysis assumes it: the bounds, the stride, the type and
                 the extra predicate. *)
              ("where", bexp (Cond_range.to_bexp cond_range));
              ("body", `List (code body));
            ]);
      ]
  | Code.Decl { var; ty = t; cond; body } ->
      [
        obj "decl"
          [
            ("var", variable ~binder:true var);
            ("type", ty t);
            ("cond", bexp cond);
            ("body", `List (code body));
          ];
      ]

let memory (x : Variable.t) (m : Memory.t) : json =
  `Assoc
    [
      ("name", `String (Variable.name x));
      ("hierarchy", `String (Mem_hierarchy.to_string m.hierarchy));
      ("element_type", `String (String.concat " " m.data_type));
      ("element_width", int_opt (Memory.step m));
      ("size", `List (List.map int_opt m.size));
    ]

(* [bound] is the constraint the analysis assumes for the parameter, which
   is its type's range unless an assumption replaced it. *)
let params (p : Params.t) : json =
  `List
    (Params.to_list p
    |> List.sort (fun a b -> Variable.compare (fst a) (fst b))
    |> List.map (fun (x, t) ->
        let bound =
          match Params.find_opt x p with
          | Some (b, _) -> b
          | None -> Exp.Bool true
        in
        `Assoc
          [
            ("var", variable ~binder:true x);
            ("type", ty t);
            ("bound", bexp bound);
          ]))

let dim3 (d : Dim3.t) : json = `List [ `Int d.x; `Int d.y; `Int d.z ]

(* [extra] carries what the caller knows and the kernel does not, such as
   the level the kernel was prepared for. *)
let kernel ?(extra : (string * json) list = []) (k : Kernel.t) : json =
  `Assoc
    ([ ("name", `String k.name) ]
    @ extra
    @ [
        ("visibility", `String (Visibility.to_string k.visibility));
        ("block_dim", opt dim3 k.block_dim);
        ("grid_dim", opt dim3 k.grid_dim);
        ( "arrays",
          `List
            (Variable.Map.bindings k.arrays
            |> List.map (fun (x, m) -> memory x m)) );
        ("globals", params k.global_variables);
        ("locals", params k.local_variables);
        ("pre", bexp k.pre);
        ("code", `List (code k.code));
      ])

let document (kernels : json list) : json =
  `Assoc
    [
      ("format", `String format);
      ("version", `Int version);
      ("kernels", `List kernels);
    ]
