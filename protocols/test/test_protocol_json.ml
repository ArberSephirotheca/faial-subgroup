open Protocols
module J = Yojson.Basic.Util

let var (name : string) : Variable.t = Variable.from_name name

let str (field : string) (j : Yojson.Basic.t) : string =
  J.member field j |> J.to_string

let kind : Yojson.Basic.t -> string = str "kind"

let check_str (msg : string) (expected : string) (given : string) : unit =
  Alcotest.(check string) msg expected given

(* An unsigned operator carries its signedness and not its width: the width
   is on the conversion below it, which is the whole reason a consumer
   cannot read the printed [*u] back. *)
let test_unsigned_operator () : unit =
  let e : Exp.nexp =
    Binary
      ( N_binary.Mult Signedness.Unsigned,
        Convert { ty = Scalar.unsigned_long; arg = Var (var "n") },
        Num 4 )
  in
  let j = Protocol_json.nexp e in
  check_str "kind" "binary" (kind j);
  check_str "op" "mul" (str "op" j);
  Alcotest.(check bool) "signed" false (J.member "signed" j |> J.to_bool);
  let lhs = J.member "lhs" j in
  check_str "lhs kind" "convert" (kind lhs);
  check_str "conversion kind" "uint" (J.member "type" lhs |> str "kind");
  Alcotest.(check int)
    "conversion width" 8
    (J.member "type" lhs |> J.member "bytes" |> J.to_int);
  check_str "operand" "n" (J.member "arg" lhs |> J.member "var" |> str "name");
  Alcotest.(check int) "rhs" 4 (J.member "rhs" j |> J.member "value" |> J.to_int)

(* An operator with no signedness has no [signed] field, rather than one
   that means nothing. *)
let test_signedness_only_where_it_exists () : unit =
  let has_signed (j : Yojson.Basic.t) : bool = J.member "signed" j <> `Null in
  let x : Exp.nexp = Var (var "x") in
  Alcotest.(check bool)
    "eq" false
    (has_signed (Protocol_json.bexp (NRel (N_rel.Eq, x, Num 0))));
  Alcotest.(check bool)
    "lt" true
    (has_signed
       (Protocol_json.bexp (NRel (N_rel.Lt Signedness.Unsigned, x, Num 0))));
  Alcotest.(check bool)
    "bit_and" false
    (has_signed (Protocol_json.nexp (Binary (N_binary.BitAnd, x, Num 3))));
  Alcotest.(check bool)
    "shr" true
    (has_signed
       (Protocol_json.nexp
          (Binary (N_binary.RightShift Signedness.Signed, x, Num 3))))

(* The value of a load, which the printed form writes [$read_A(0, i)]. *)
let test_read () : unit =
  let e : Exp.nexp =
    ReadResult
      {
        array = var "A";
        version = 0;
        ty = Some Scalar.int;
        address = false;
        args = [ Var (var "i") ];
      }
  in
  let j = Protocol_json.nexp e in
  check_str "kind" "read" (kind j);
  check_str "array" "A" (str "array" j);
  Alcotest.(check int) "version" 0 (J.member "version" j |> J.to_int);
  Alcotest.(check int) "args" 1 (J.member "args" j |> J.to_list |> List.length);
  check_str "type" "sint" (J.member "type" j |> str "kind")

(* A use of a variable is its name and kind; where it was written belongs
   to the place that introduces it. *)
let test_variable_occurrence () : unit =
  let x =
    Variable.make ~name:"x" ~label:"x in the source"
      ~kind:Variable.Kind.LoopVariable
      ~location:
        (Stage0.Location.make ~filename:"k.cu" ~interval:Stage0.Interval.zero
           ~line:Stage0.Index.zero)
      ()
  in
  let use = Protocol_json.nexp (Var x) |> J.member "var" in
  check_str "name" "x" (str "name" use);
  check_str "kind" "loop-variable" (str "var_kind" use);
  Alcotest.(check bool)
    "no location on a use" true
    (J.member "location" use = `Null);
  let binder = Protocol_json.variable ~binder:true x in
  check_str "label" "x in the source" (str "label" binder);
  check_str "file" "k.cu" (J.member "location" binder |> str "filename")

let test_access () : unit =
  let read = Access.read (var "A") [ Var (var "i") ] in
  let j = Protocol_json.access read in
  check_str "kind" "access" (kind j);
  check_str "mode" "read" (str "mode" j);
  Alcotest.(check bool)
    "an unstamped access has no id" true
    (J.member "id" j = `Null);
  let write =
    { (Access.write (var "A") [ Num 0; Num 1 ] (Some 7)) with id = 3 }
  in
  let j = Protocol_json.access write in
  check_str "mode" "write" (str "mode" j);
  Alcotest.(check int) "id" 3 (J.member "id" j |> J.to_int);
  Alcotest.(check int) "payload" 7 (J.member "payload" j |> J.to_int);
  Alcotest.(check int)
    "one index per dimension" 2
    (J.member "index" j |> J.to_list |> List.length);
  let j = Protocol_json.access (Access.write (var "A") [ Num 0 ] None) in
  Alcotest.(check bool) "no payload" true (J.member "payload" j = `Null)

(* A body is a list: [skip] is its absence and a sequence is the list. *)
let test_code_is_a_list () : unit =
  let a = Code.Access (Access.read (var "A") [ Num 0 ]) in
  let b = Code.Access (Access.write (var "A") [ Num 1 ] None) in
  let c : Code.t = Seq (Skip, Seq (a, Seq (Skip, b))) in
  Alcotest.(check int) "two statements" 2 (List.length (Protocol_json.code c));
  Alcotest.(check int) "skip" 0 (List.length (Protocol_json.code Code.Skip));
  let j =
    match Protocol_json.code (If (Bool true, a, Skip)) with
    | [ j ] -> j
    | _ -> Alcotest.fail "one statement expected"
  in
  check_str "kind" "if" (kind j);
  Alcotest.(check int) "then" 1 (J.member "then" j |> J.to_list |> List.length);
  Alcotest.(check int) "else" 0 (J.member "else" j |> J.to_list |> List.length)

(* [where] is the formula the analysis assumes for the loop variable, so
   the stride is in it and a consumer does not rebuild it from the bounds. *)
let test_loop_where () : unit =
  let i = var "i" in
  let range =
    Range.make
      ~lower_bound:(Var (var "t"))
      ~step:(Range.Step.Plus (Num 128)) i
      (Var (var "n"))
  in
  let cond_range = Cond_range.of_range range in
  let body = Code.Access (Access.read (var "A") [ Var i ]) in
  let j =
    match Protocol_json.code (Loop { cond_range; body }) with
    | [ j ] -> j
    | _ -> Alcotest.fail "one statement expected"
  in
  check_str "kind" "loop" (kind j);
  check_str "variable" "i" (J.member "var" j |> str "name");
  check_str "direction" "increase" (str "direction" j);
  check_str "step" "add" (J.member "step" j |> str "op");
  Alcotest.(check int)
    "stride" 128
    (J.member "step" j |> J.member "by" |> J.member "value" |> J.to_int);
  Alcotest.(check string)
    "where is Cond_range.to_bexp"
    (Protocol_json.bexp (Cond_range.to_bexp cond_range)
    |> Yojson.Basic.to_string)
    (J.member "where" j |> Yojson.Basic.to_string);
  Alcotest.(check int) "body" 1 (J.member "body" j |> J.to_list |> List.length)

let test_kernel () : unit =
  let a = var "A" in
  let k : Kernel.t =
    {
      name = "k";
      global_variables = Params.from_list [ (var "n", Ty.int) ];
      local_variables = Params.from_list [ (Variable.tid_x, Ty.unsigned_int) ];
      arrays =
        Variable.Map.singleton a
          (Memory.from_type Mem_hierarchy.SharedMemory
             (Ty.of_c_string "int[16]"));
      pre = Bool true;
      code = Code.Access (Access.read a [ Var Variable.tid_x ]);
      visibility = Visibility.Global;
      grid_dim = None;
      block_dim = Some (Dim3.make ~x:128 ());
    }
  in
  let doc =
    Protocol_json.document
      [ Protocol_json.kernel ~extra:[ ("level", `String "block") ] k ]
  in
  check_str "format" "faial-protocol" (str "format" doc);
  Alcotest.(check int)
    "version" Protocol_json.version
    (J.member "version" doc |> J.to_int);
  let j =
    match J.member "kernels" doc |> J.to_list with
    | [ j ] -> j
    | _ -> Alcotest.fail "one kernel expected"
  in
  check_str "name" "k" (str "name" j);
  check_str "level" "block" (str "level" j);
  Alcotest.(check (list int))
    "block_dim" [ 128; 1; 1 ]
    (J.member "block_dim" j |> J.to_list |> List.map J.to_int);
  Alcotest.(check bool) "grid_dim" true (J.member "grid_dim" j = `Null);
  let array =
    match J.member "arrays" j |> J.to_list with
    | [ a ] -> a
    | _ -> Alcotest.fail "one array expected"
  in
  check_str "array" "A" (str "name" array);
  check_str "hierarchy" "shared" (str "hierarchy" array);
  Alcotest.(check int)
    "element width" 4
    (J.member "element_width" array |> J.to_int);
  Alcotest.(check (list int))
    "size" [ 16 ]
    (J.member "size" array |> J.to_list |> List.map J.to_int);
  let param =
    match J.member "globals" j |> J.to_list with
    | [ p ] -> p
    | _ -> Alcotest.fail "one global expected"
  in
  check_str "global" "n" (J.member "var" param |> str "name");
  check_str "its type" "int" (J.member "type" param |> str "spelling");
  (* the bound of an [int] is its range, which is not the trivial condition *)
  check_str "its bound" "and" (J.member "bound" param |> kind);
  Alcotest.(check int) "code" 1 (J.member "code" j |> J.to_list |> List.length)

(* ------------------------------------------------------------------------ *)
(* The format of documentation/protocol-json.md, field by field.

   Every table below is an exhaustive match over the constructors it spells,
   so a new constructor does not compile until it is given its JSON spelling
   here; give it a sample in the test that uses the table too, and a line in
   the documentation. Where the code and the documentation disagree, these
   tests pin the code. *)

type json = Yojson.Basic.t

(* Objects compare as sets of fields, so the order the exporter writes them
   in is not part of the format. *)
let json : json Alcotest.testable =
  Alcotest.testable Yojson.Basic.pp Yojson.Basic.equal

let sorted : string list -> string list = List.sort String.compare
let distinct : string list -> string list = List.sort_uniq String.compare

(* A list as the documentation writes it, one word per entry. *)
let words (s : string) : string list = distinct (String.split_on_char ' ' s)

(* The object has exactly [fields], each with its value: no field the
   format lists is missing, and none it does not list is added. *)
let check_object (msg : string) (fields : (string * json) list) (j : json) :
    unit =
  Alcotest.(check (list string))
    (msg ^ ": fields")
    (sorted (List.map fst fields))
    (sorted (J.keys j));
  List.iter
    (fun (field, expected) ->
      Alcotest.check json (msg ^ ": " ^ field) expected (J.member field j))
    fields

(* A node is an object whose [kind] says what it is. *)
let check_node (msg : string) ((k, fields) : string * (string * json) list)
    (j : json) : unit =
  check_object msg (("kind", `String k) :: fields) j

let num (n : int) : json = `Assoc [ ("kind", `String "num"); ("value", `Int n) ]

(* A use of a variable is its name and its kind, and nothing else. *)
let use (name : string) (var_kind : string) : json =
  `Assoc [ ("name", `String name); ("var_kind", `String var_kind) ]

let var_node (x : json) : json = `Assoc [ ("kind", `String "var"); ("var", x) ]

(* A binder is a use plus the label and the location, each only where the
   source gave one: a missing one is left out rather than [null]. *)
let binder ?label ?location (name : string) (var_kind : string) : json =
  `Assoc
    ([ ("name", `String name); ("var_kind", `String var_kind) ]
    @ (match label with Some l -> [ ("label", `String l) ] | None -> [])
    @ match location with Some l -> [ ("location", l) ] | None -> [])

(* Line 10, columns 5 to 8 once written 1-based: [Index] counts from 0, and
   the last column is the first one plus the length. *)
let loc : Stage0.Location.t =
  Stage0.Location.make ~filename:"k.cu"
    ~line:(Stage0.Index.from_base0 9)
    ~interval:
      (Stage0.Interval.from_range ~start:(Stage0.Index.from_base0 4) ~length:3)

let loc_json : json =
  `Assoc
    [
      ("filename", `String "k.cu");
      ("line", `Int 10);
      ("col_start", `Int 5);
      ("col_finish", `Int 8);
    ]

(* Whether some node at or below [j] satisfies [p]. *)
let rec exists_node (p : json -> bool) (j : json) : bool =
  p j
  ||
  match j with
  | `Assoc l -> List.exists (fun (_, v) -> exists_node p v) l
  | `List l -> List.exists (exists_node p) l
  | _ -> false

(* ------------------------------ the tables ------------------------------ *)

let var_kind_string : Variable.Kind.t -> string = function
  | Synthesized -> "synthesized"
  | LaunchParameter -> "launch-parameter"
  | ReadResult -> "read-result"
  | FunctionResult -> "function-result"
  | AtomicResult -> "atomic-result"
  | KernelParameter -> "kernel-parameter"
  | Decl -> "decl"
  | LoopVariable -> "loop-variable"
  | Array -> "array"
  | GpuRuntime -> "gpu-runtime"

let scalar_kind_string : Scalar.kind -> string = function
  | Sint -> "sint"
  | Uint -> "uint"
  | Float -> "float"
  | Bool -> "bool"

let hierarchy_string : Mem_hierarchy.t -> string = function
  | SharedMemory -> "shared"
  | GlobalMemory -> "global"
  | ConstantMemory -> "constant"

let visibility_string : Visibility.t -> string = function
  | Global -> "__global__"
  | Device -> "__device__"

(* [level] is written by the caller ([App.export_protocol]) with
   [Architecture.to_string]. *)
let level_string : Architecture.t -> string = function
  | Grid -> "grid"
  | Block -> "block"

let signed_field (s : Signedness.t) : string * json =
  ("signed", `Bool (match s with Signed -> true | Unsigned -> false))

let n_binary_fields : N_binary.t -> (string * json) list = function
  | BitOr -> [ ("op", `String "bit_or") ]
  | BitXOr -> [ ("op", `String "bit_xor") ]
  | BitAnd -> [ ("op", `String "bit_and") ]
  | LeftShift -> [ ("op", `String "shl") ]
  | RightShift s -> [ ("op", `String "shr"); signed_field s ]
  | Plus s -> [ ("op", `String "add"); signed_field s ]
  | Minus s -> [ ("op", `String "sub"); signed_field s ]
  | Mult s -> [ ("op", `String "mul"); signed_field s ]
  | Div s -> [ ("op", `String "div"); signed_field s ]
  | Mod s -> [ ("op", `String "mod"); signed_field s ]

let n_rel_fields : N_rel.t -> (string * json) list = function
  | Eq -> [ ("op", `String "eq") ]
  | Neq -> [ ("op", `String "ne") ]
  | Lt s -> [ ("op", `String "lt"); signed_field s ]
  | Le s -> [ ("op", `String "le"); signed_field s ]
  | Gt s -> [ ("op", `String "gt"); signed_field s ]
  | Ge s -> [ ("op", `String "ge"); signed_field s ]

let n_unary_op : N_unary.t -> string = function
  | Negate -> "neg"
  | BitNot -> "bit_not"

let atomic_operation_name : Exp.nexp Atomic.Operation.t -> string = function
  | Add _ -> "atomicAdd"
  | Sub _ -> "atomicSub"
  | Inc _ -> "atomicInc"
  | Dec _ -> "atomicDec"
  | And _ -> "atomicAnd"
  | Or _ -> "atomicOr"
  | Xor _ -> "atomicXor"
  | Min _ -> "atomicMin"
  | Max _ -> "atomicMax"
  | Exch _ -> "atomicExch"
  | CAS _ -> "atomicCAS"

let atomic_operands : Exp.nexp Atomic.Operation.t -> Exp.nexp option list =
  function
  | Add e
  | Sub e
  | Inc e
  | Dec e
  | And e
  | Or e
  | Xor e
  | Min e
  | Max e
  | Exch e ->
      [ e ]
  | CAS { expected; new_val } -> [ expected; new_val ]

let scope_suffix : Atomic.Scope.t -> string = function
  | Device -> ""
  | Block -> "_block"
  | System -> "_system"

(* An atomic operation is its unscoped CUDA name and one operand per
   argument, [null] where the front end could not lower the argument. *)
let operation_json (o : Exp.nexp Atomic.Operation.t) : json =
  `Assoc
    [
      ("name", `String (atomic_operation_name o));
      ( "operands",
        `List
          (atomic_operands o
          |> List.map (function
            | Some n -> Protocol_json.nexp n
            | None -> `Null)) );
    ]

let sync_mode_string : Sync.Mode.t -> string = function
  | Arrive -> "arrive"
  | Wait -> "wait"
  | ArriveAndWait -> "arrive_and_wait"
  | ArriveAndDrop -> "arrive_and_drop"

let direction_string : Range.direction -> string = function
  | Increase -> "increase"
  | Decrease -> "decrease"

let step_json : Range.Step.t -> json = function
  | Plus n -> `Assoc [ ("op", `String "add"); ("by", Protocol_json.nexp n) ]
  | Mult n -> `Assoc [ ("op", `String "mul"); ("by", Protocol_json.nexp n) ]

(* The mode and what comes with it: a write has its payload (the literal
   stored, or null), an atomic its [atomic] object, and a read nothing. *)
let access_mode_fields : Access.Mode.t -> (string * json) list = function
  | Read -> [ ("mode", `String "read") ]
  | Write payload ->
      [
        ("mode", `String "write");
        ("payload", match payload with Some v -> `Int v | None -> `Null);
      ]
  | Atomic a ->
      [
        ("mode", `String "atomic");
        ( "atomic",
          `Assoc
            [
              ( "name",
                `String
                  (atomic_operation_name a.operation ^ scope_suffix a.scope) );
              ("operation", operation_json a.operation);
            ] );
      ]

(* A sequence is the list itself and [skip] adds nothing; every other
   statement is one node. *)
let rec statement_kinds : Code.t -> string list = function
  | Skip -> []
  | Seq (p, q) -> statement_kinds p @ statement_kinds q
  | Access _ -> [ "access" ]
  | Sync _ -> [ "sync" ]
  | If _ -> [ "if" ]
  | Loop _ -> [ "loop" ]
  | Decl _ -> [ "decl" ]

(* The kind and the fields of each NEXP node. A sub-expression is checked
   as the export of that sub-expression, which has its own sample. *)
let nexp_node : Exp.nexp -> string * (string * json) list = function
  | Var x ->
      ( "var",
        [ ("var", use (Variable.name x) (var_kind_string (Variable.kind x))) ]
      )
  | Num n -> ("num", [ ("value", `Int n) ])
  | Binary (o, l, r) ->
      ( "binary",
        n_binary_fields o
        @ [ ("lhs", Protocol_json.nexp l); ("rhs", Protocol_json.nexp r) ] )
  | Unary (o, e) ->
      ( "unary",
        [ ("op", `String (n_unary_op o)); ("arg", Protocol_json.nexp e) ] )
  | NCall (f, args) ->
      ( "call",
        [
          ("name", `String f); ("args", `List (List.map Protocol_json.nexp args));
        ] )
  | ReadResult r ->
      ( "read",
        [
          ("array", `String (Variable.name r.array));
          ("version", `Int r.version);
          ( "type",
            match r.ty with Some s -> Protocol_json.scalar s | None -> `Null );
          ("address", `Bool r.address);
          ("args", `List (List.map Protocol_json.nexp r.args));
        ] )
  | Convert c ->
      ( "convert",
        [
          ("type", Protocol_json.scalar c.ty); ("arg", Protocol_json.nexp c.arg);
        ] )
  | NIf (b, t, f) ->
      ( "if",
        [
          ("cond", Protocol_json.bexp b);
          ("then", Protocol_json.nexp t);
          ("else", Protocol_json.nexp f);
        ] )
  | CastInt b -> ("cast_int", [ ("arg", Protocol_json.bexp b) ])

let bexp_node : Exp.bexp -> string * (string * json) list = function
  | Bool b -> ("bool", [ ("value", `Bool b) ])
  | NRel (o, l, r) ->
      ( "rel",
        n_rel_fields o
        @ [ ("lhs", Protocol_json.nexp l); ("rhs", Protocol_json.nexp r) ] )
  | BRel (o, l, r) ->
      ( (match o with BAnd -> "and" | BOr -> "or"),
        [ ("lhs", Protocol_json.bexp l); ("rhs", Protocol_json.bexp r) ] )
  | BNot b -> ("not", [ ("arg", Protocol_json.bexp b) ])
  | Pred (p, args) ->
      ( "pred",
        [
          ("name", `String p); ("args", `List (List.map Protocol_json.nexp args));
        ] )
  | CastBool n -> ("cast_bool", [ ("arg", Protocol_json.nexp n) ])
  | Distinct l ->
      ("distinct", [ ("args", `List (List.map Protocol_json.nexp l)) ])
  | AtomicResult a ->
      ( "atomic_result",
        [
          ("target", Protocol_json.variable ~binder:true a.target);
          ("array", `String (Variable.name a.array));
          ("index", `List (List.map Protocol_json.nexp a.index));
          ("operation", operation_json a.operation);
        ] )
  | IsThreadUnif n -> ("thread_unif", [ ("arg", Protocol_json.nexp n) ])

(* ------------------------------ the tests ------------------------------- *)

let test_nexp_kinds () : unit =
  let x : Exp.nexp = Var (var "x") in
  let b : Exp.bexp = NRel (N_rel.Eq, x, Num 0) in
  let samples : Exp.nexp list =
    [
      x;
      Num 7;
      Binary (N_binary.Plus Signedness.Signed, x, Num 1);
      Unary (N_unary.Negate, x);
      Convert { ty = Scalar.short; arg = x };
      (* an element type with no domain has type null *)
      ReadResult
        {
          array = var "A";
          version = 2;
          ty = None;
          address = true;
          args = [ x ];
        };
      NCall ("f", [ x; Num 2 ]);
      NIf (b, x, Num 0);
      CastInt b;
    ]
  in
  Alcotest.(check (list string))
    "every documented kind"
    (words "var num binary unary convert read call if cast_int")
    (distinct (List.map (fun e -> fst (nexp_node e)) samples));
  List.iter
    (fun e ->
      let ((k, _) as node) = nexp_node e in
      check_node k node (Protocol_json.nexp e))
    samples

let test_bexp_kinds () : unit =
  let x : Exp.nexp = Var (var "x") in
  let b : Exp.bexp = NRel (N_rel.Eq, x, Num 0) in
  let target =
    Variable.make ~name:"old" ~label:"old" ~kind:Variable.Kind.AtomicResult
      ~location:loc ()
  in
  let atomic : Exp.bexp =
    AtomicResult
      {
        target;
        array = var "A";
        index = [ x ];
        operation = Atomic.Operation.Add (Some (Exp.Num 1));
      }
  in
  let samples : Exp.bexp list =
    [
      Bool false;
      NRel (N_rel.Le Signedness.Unsigned, x, Num 3);
      BRel (B_rel.BAnd, b, Bool true);
      BRel (B_rel.BOr, b, b);
      BNot b;
      CastBool x;
      IsThreadUnif x;
      Pred ("p", [ x ]);
      Distinct [ x; Num 1 ];
      atomic;
    ]
  in
  Alcotest.(check (list string))
    "every documented kind"
    (words
       "bool rel and or not cast_bool thread_unif pred distinct atomic_result")
    (distinct (List.map (fun e -> fst (bexp_node e)) samples));
  List.iter
    (fun e ->
      let ((k, _) as node) = bexp_node e in
      check_node k node (Protocol_json.bexp e))
    samples;
  (* the target of an atomic is where its result is introduced *)
  Alcotest.check json "atomic_result target"
    (binder ~label:"old" ~location:loc_json "old" "atomic-result")
    (Protocol_json.bexp atomic |> J.member "target");
  Alcotest.check json "atomic_result operation"
    (`Assoc [ ("name", `String "atomicAdd"); ("operands", `List [ num 1 ]) ])
    (Protocol_json.bexp atomic |> J.member "operation")

let test_statement_kinds () : unit =
  let i = var "i" in
  let a : Code.t = Access (Access.read (var "A") [ Var i ]) in
  let statements : Code.t list =
    [
      a;
      Sync (Sync.syncthreads ());
      If (Bool true, a, Skip);
      Skip;
      Loop { cond_range = Cond_range.of_range (Range.make i (Num 4)); body = a };
      Decl { var = var "x"; ty = Ty.int; cond = Bool true; body = a };
    ]
  in
  let c = List.fold_right (fun p q -> Code.Seq (p, q)) statements Skip in
  let kinds = statement_kinds c in
  Alcotest.(check (list string))
    "every documented kind"
    (words "access sync if loop decl")
    (distinct kinds);
  Alcotest.(check (list string))
    "one node per statement" kinds
    (List.map kind (Protocol_json.code c))

(* [signed] is on [add], [sub], [mul], [div], [mod] and [shr], and on no
   other operator. *)
let test_binary_operators () : unit =
  let x : Exp.nexp = Var (var "x") in
  let ops : N_binary.t list =
    ([ BitOr; BitXOr; BitAnd; LeftShift ] : N_binary.t list)
    @ List.concat_map
        (fun (s : Signedness.t) : N_binary.t list ->
          [ RightShift s; Plus s; Minus s; Mult s; Div s; Mod s ])
        [ Signedness.Signed; Signedness.Unsigned ]
  in
  let signed_ops = words "add sub mul div mod shr" in
  let exported =
    List.map (fun o -> Protocol_json.nexp (Binary (o, x, Num 3))) ops
  in
  Alcotest.(check (list string))
    "every documented op"
    (words "add sub mul div mod shr shl bit_and bit_or bit_xor")
    (distinct (List.map (str "op") exported));
  List.iter2
    (fun o j ->
      let op = str "op" j in
      check_node op
        ( "binary",
          n_binary_fields o @ [ ("lhs", Protocol_json.nexp x); ("rhs", num 3) ]
        )
        j;
      Alcotest.(check bool)
        (op ^ ": signed where documented")
        (List.mem op signed_ops)
        (List.mem "signed" (J.keys j)))
    ops exported

(* [signed] is on the four orderings and not on [eq] or [ne]. *)
let test_relational_operators () : unit =
  let x : Exp.nexp = Var (var "x") in
  let ops : N_rel.t list =
    ([ Eq; Neq ] : N_rel.t list)
    @ List.concat_map
        (fun (s : Signedness.t) : N_rel.t list -> [ Lt s; Le s; Gt s; Ge s ])
        [ Signedness.Signed; Signedness.Unsigned ]
  in
  let signed_ops = words "lt le gt ge" in
  let exported =
    List.map (fun o -> Protocol_json.bexp (NRel (o, x, Num 3))) ops
  in
  Alcotest.(check (list string))
    "every documented op"
    (words "eq ne lt le gt ge")
    (distinct (List.map (str "op") exported));
  List.iter2
    (fun o j ->
      let op = str "op" j in
      check_node op
        ( "rel",
          n_rel_fields o @ [ ("lhs", Protocol_json.nexp x); ("rhs", num 3) ] )
        j;
      Alcotest.(check bool)
        (op ^ ": signed where documented")
        (List.mem op signed_ops)
        (List.mem "signed" (J.keys j)))
    ops exported

(* A unary operator has no signedness. *)
let test_unary_operators () : unit =
  let x : Exp.nexp = Var (var "x") in
  let ops : N_unary.t list = [ Negate; BitNot ] in
  Alcotest.(check (list string))
    "every documented op" (words "neg bit_not")
    (distinct (List.map n_unary_op ops));
  List.iter
    (fun o ->
      check_node (n_unary_op o)
        ( "unary",
          [ ("op", `String (n_unary_op o)); ("arg", Protocol_json.nexp x) ] )
        (Protocol_json.nexp (Unary (o, x))))
    ops

let test_var_kinds () : unit =
  let kinds : Variable.Kind.t list =
    [
      Synthesized;
      LaunchParameter;
      ReadResult;
      FunctionResult;
      AtomicResult;
      KernelParameter;
      Decl;
      LoopVariable;
      Array;
      GpuRuntime;
    ]
  in
  Alcotest.(check (list string))
    "every documented var_kind"
    (words
       "kernel-parameter gpu-runtime loop-variable decl synthesized \
        launch-parameter read-result function-result atomic-result array")
    (distinct (List.map var_kind_string kinds));
  Alcotest.(check int) "one string per kind" 10 (List.length kinds);
  List.iter
    (fun k ->
      let s = var_kind_string k in
      let x = Variable.make ~name:"x" ~kind:k () in
      Alcotest.check json (s ^ ": binder") (use "x" s)
        (Protocol_json.variable ~binder:true x);
      Alcotest.check json (s ^ ": use") (use "x" s)
        (Protocol_json.nexp (Var x) |> J.member "var"))
    kinds

(* [label] and [location] are on a binder only, and only where the source
   gave them; a missing one is left out, not [null]. *)
let test_binder_fields () : unit =
  let x =
    Variable.make ~name:"x" ~label:"x in the source" ~kind:Variable.Kind.Decl
      ~location:loc ()
  in
  Alcotest.check json "binder"
    (binder ~label:"x in the source" ~location:loc_json "x" "decl")
    (Protocol_json.variable ~binder:true x);
  Alcotest.check json "use" (use "x" "decl") (Protocol_json.variable x);
  let y = Variable.make ~name:"y" ~kind:Variable.Kind.Decl () in
  Alcotest.check json "no label, no location" (use "y" "decl")
    (Protocol_json.variable ~binder:true y);
  Alcotest.check json "a location in no file" (use "y" "decl")
    (Protocol_json.variable ~binder:true
       (Variable.set_location Stage0.Location.empty y));
  Alcotest.check json "a label, no location"
    (binder ~label:"y'" "y" "decl")
    (Protocol_json.variable ~binder:true (Variable.set_label "y'" y))

(* LOCATION is 1-based, and null for a node with no source position. *)
let test_location () : unit =
  Alcotest.check json "1-based line and columns" loc_json
    (Protocol_json.location (Some loc));
  Alcotest.check json "none" `Null (Protocol_json.location None);
  Alcotest.check json "the empty location" `Null
    (Protocol_json.location (Some Stage0.Location.empty));
  Alcotest.check json "a position in no file" `Null
    (Protocol_json.location
       (Some
          (Stage0.Location.make ~filename:""
             ~line:(Stage0.Index.from_base0 9)
             ~interval:
               (Stage0.Interval.from_range
                  ~start:(Stage0.Index.from_base0 4)
                  ~length:3))));
  (* on a statement the field stays, and is null *)
  List.iter
    (fun (msg, j) ->
      Alcotest.(check bool)
        (msg ^ ": has location") true
        (List.mem "location" (J.keys j));
      Alcotest.check json (msg ^ ": location") `Null (J.member "location" j))
    [
      ("synthesised sync", Protocol_json.sync (Sync.syncthreads ()));
      ( "access to an array with no location",
        Protocol_json.access (Access.read (var "A") [ Num 0 ]) );
    ]

let test_scalar_fields () : unit =
  let scalars : (Scalar.t * string * int) list =
    [
      (Scalar.char, "char", 1);
      (Scalar.unsigned_char, "unsigned char", 1);
      (Scalar.short, "short", 2);
      (Scalar.unsigned_short, "unsigned short", 2);
      (Scalar.int, "int", 4);
      (Scalar.unsigned_int, "unsigned int", 4);
      (Scalar.long, "long", 8);
      (Scalar.unsigned_long, "unsigned long", 8);
      (Scalar.bool, "bool", 1);
      (Scalar.make Scalar.Float Size.Bit8, "__fp8", 1);
      (Scalar.make Scalar.Float Size.Bit16, "half", 2);
      (Scalar.float, "float", 4);
      (Scalar.double, "double", 8);
    ]
  in
  Alcotest.(check (list string))
    "every documented kind"
    (words "sint uint float bool")
    (distinct
       (List.map
          (fun ((s : Scalar.t), _, _) -> scalar_kind_string s.kind)
          scalars));
  List.iter
    (fun ((s : Scalar.t), name, bytes) ->
      check_object name
        [
          ("name", `String name);
          ("kind", `String (scalar_kind_string s.kind));
          ("bytes", `Int bytes);
        ]
        (Protocol_json.scalar s))
    scalars

(* [spelling] is what the source wrote, [scalar] the domain the analysis
   has for it (or null), and [width] how far a pointer to it steps. *)
let test_type_fields () : unit =
  let opt f : _ option -> json = function Some x -> f x | None -> `Null in
  List.iter
    (fun (written, scalar, width) ->
      check_object written
        [
          ("spelling", `String written);
          ("scalar", opt Protocol_json.scalar scalar);
          ("width", opt (fun n -> `Int n) width);
        ]
        (Protocol_json.ty (Ty.of_c_string written)))
    [
      ("int", Some Scalar.int, Some 4);
      ("const int", Some Scalar.int, Some 4);
      ("size_t", Some Scalar.unsigned_long, Some 8);
      ("bool", Some Scalar.bool, Some 1);
      ("float", Some Scalar.float, Some 4);
      ("double", Some Scalar.double, Some 8);
      ("float *", None, Some 8);
      ("void", None, Some 1);
      ("float4", None, Some 16);
      ("unsigned __int128", None, Some 16);
      ("int[16]", None, None);
      ("struct S", None, None);
    ]

let test_array_fields () : unit =
  let extents (l : int option list) : json =
    `List (List.map (function Some n -> `Int n | None -> `Null) l)
  in
  let check (name : string) (m : Memory.t) (element_type : string)
      (element_width : json) (size : json) : unit =
    check_object name
      [
        ("name", `String name);
        ("hierarchy", `String (hierarchy_string m.hierarchy));
        ("element_type", `String element_type);
        ("element_width", element_width);
        ("size", size);
      ]
      (Protocol_json.memory (var name) m)
  in
  check "S"
    (Memory.from_type Mem_hierarchy.SharedMemory (Ty.of_c_string "int[4][8]"))
    "int" (`Int 4)
    (extents [ Some 4; Some 8 ]);
  (* what the front end gives a pointer parameter: one extent, not known *)
  check "G"
    {
      hierarchy = Mem_hierarchy.GlobalMemory;
      size = [ None ];
      data_type = [ "float" ];
      layout = None;
    }
    "float" (`Int 4) (extents [ None ]);
  (* an element type of several words is one string *)
  check "C"
    (Memory.from_type Mem_hierarchy.ConstantMemory
       (Ty.of_c_string "unsigned int[][8]"))
    "unsigned int" (`Int 4)
    (extents [ None; Some 8 ]);
  (* an element type that is not recorded: empty spelling, no width *)
  check "U" (Memory.make Mem_hierarchy.GlobalMemory) "" `Null (extents []);
  check "T"
    {
      hierarchy = Mem_hierarchy.SharedMemory;
      size = [ Some 2 ];
      data_type = [ "struct"; "S" ];
      layout = None;
    }
    "struct S" `Null (extents [ Some 2 ])

(* The kernel's fields as [App.export_protocol] writes them, with the
   [level] and [subgroup] it passes for each level the run checks. *)
let test_kernel_fields () : unit =
  let n = Variable.make ~name:"n" ~kind:Variable.Kind.KernelParameter () in
  let f = Variable.make ~name:"f" ~kind:Variable.Kind.KernelParameter () in
  let n_bound : Exp.bexp = NRel (N_rel.Lt Signedness.Signed, Var n, Num 1024) in
  let globals =
    Params.empty
    |> Params.add ~bound:(Some n_bound) n Ty.int
    |> Params.add f (Ty.of_c_string "float")
  in
  let locals = Params.from_list [ (Variable.tid_x, Ty.unsigned_int) ] in
  let pre : Exp.bexp = NRel (N_rel.Gt Signedness.Signed, Var n, Num 0) in
  let a = var "A" in
  let memory = Memory.make Mem_hierarchy.GlobalMemory in
  let k : Kernel.t =
    {
      name = "dev";
      global_variables = globals;
      local_variables = locals;
      arrays = Variable.Map.singleton a memory;
      pre;
      code = Sync (Sync.syncthreads ());
      visibility = Visibility.Device;
      grid_dim = Some (Dim3.make ~x:2 ());
      block_dim = None;
    }
  in
  let param (x : json) (ty : string) (bound : json) : json =
    `Assoc
      [
        ("var", x);
        ("type", Protocol_json.ty (Ty.of_c_string ty));
        ("bound", bound);
      ]
  in
  List.iter
    (fun (arch : Architecture.t) ->
      let level = level_string arch in
      check_object level
        [
          ("name", `String "dev");
          ("level", `String level);
          ("subgroup", `Bool false);
          ("visibility", `String (visibility_string k.visibility));
          ("block_dim", `Null);
          ("grid_dim", `List [ `Int 2; `Int 1; `Int 1 ]);
          ("arrays", `List [ Protocol_json.memory a memory ]);
          ( "globals",
            `List
              [
                (* a type with no range bounds nothing *)
                param
                  (use "f" "kernel-parameter")
                  "float"
                  (`Assoc [ ("kind", `String "bool"); ("value", `Bool true) ]);
                (* an assumption replaces the bound of the type *)
                param
                  (use "n" "kernel-parameter")
                  "int"
                  (Protocol_json.bexp n_bound);
              ] );
          ( "locals",
            `List
              [
                (* the bound is what [Params.to_bexp] conjoins *)
                param
                  (use "threadIdx.x" "gpu-runtime")
                  "unsigned int"
                  (Protocol_json.bexp (Params.to_bexp locals));
              ] );
          ("pre", Protocol_json.bexp pre);
          ("code", `List [ Protocol_json.sync (Sync.syncthreads ()) ]);
        ]
        (Protocol_json.kernel
           ~extra:
             [
               ("level", `String (Architecture.to_string arch));
               ("subgroup", `Bool false);
             ]
           k))
    [ Architecture.Block; Architecture.Grid ];
  Alcotest.check json "a __global__ kernel"
    (`String (visibility_string Visibility.Global))
    (Protocol_json.kernel { k with visibility = Visibility.Global }
    |> J.member "visibility")

let test_document_fields () : unit =
  let k : Kernel.t =
    {
      name = "k";
      global_variables = Params.empty;
      local_variables = Params.empty;
      arrays = Variable.Map.empty;
      pre = Bool true;
      code = Skip;
      visibility = Visibility.Global;
      grid_dim = None;
      block_dim = None;
    }
  in
  Alcotest.(check int) "version" 1 Protocol_json.version;
  check_object "document"
    [
      ("format", `String "faial-protocol");
      ("version", `Int 1);
      ( "kernels",
        `List
          [ Protocol_json.kernel k; Protocol_json.kernel { k with name = "l" } ]
      );
    ]
    (Protocol_json.document
       [ Protocol_json.kernel k; Protocol_json.kernel { k with name = "l" } ])

(* Every access mode with the fields it carries. *)
let test_access_fields () : unit =
  let a = Variable.set_location loc (var "A") in
  let index : Exp.nexp list = [ Var (var "i"); Num 2 ] in
  let modes : Access.Mode.t list =
    [
      Read;
      Write (Some 7);
      Write None;
      Atomic
        {
          operation = Add (Some (Exp.Num 1));
          scope = Atomic.Scope.Block;
          location = None;
        };
    ]
  in
  List.iter
    (fun mode ->
      check_node
        (Access.Mode.to_string mode)
        ( "access",
          [
            ("id", `Int 5);
            ("array", `String "A");
            ("index", `List (List.map Protocol_json.nexp index));
          ]
          @ access_mode_fields mode
          @ [ ("location", loc_json) ] )
        (Protocol_json.access
           { (Access.make ~array:a ~index ~mode) with id = 5 }))
    modes

(* [atomic.name] is the CUDA name with its scope; [atomic.operation] is the
   unscoped name and the operands. *)
let test_atomic_access () : unit =
  let operations : Exp.nexp Atomic.Operation.t list =
    [
      Add (Some (Exp.Num 1));
      Sub None;
      Inc (Some (Exp.Num 9));
      Dec None;
      And (Some (Exp.Num 3));
      Or None;
      Xor None;
      Min (Some (Exp.Num 0));
      Max None;
      Exch (Some (Exp.Num 4));
      CAS { expected = None; new_val = Some (Exp.Num 5) };
    ]
  in
  let scopes : Atomic.Scope.t list = [ Device; Block; System ] in
  List.iter
    (fun operation ->
      List.iter
        (fun scope ->
          let name = atomic_operation_name operation ^ scope_suffix scope in
          let j =
            Protocol_json.access
              (Access.make ~array:(var "A") ~index:[ Num 0 ]
                 ~mode:(Atomic { operation; scope; location = None }))
          in
          check_str name "atomic" (str "mode" j);
          check_object name
            [ ("name", `String name); ("operation", operation_json operation) ]
            (J.member "atomic" j))
        scopes)
    operations;
  Alcotest.check json "atomicCAS_system"
    (`Assoc
       [
         ("name", `String "atomicCAS_system");
         ( "operation",
           `Assoc
             [
               ("name", `String "atomicCAS");
               ("operands", `List [ `Null; num 5 ]);
             ] );
       ])
    (Protocol_json.access
       (Access.make ~array:(var "A") ~index:[ Num 0 ]
          ~mode:
            (Atomic
               {
                 operation = CAS { expected = None; new_val = Some (Exp.Num 5) };
                 scope = Atomic.Scope.System;
                 location = None;
               }))
    |> J.member "atomic");
  (* the access the front end builds from a call to [atomicMax_block] *)
  match
    Access.atomic ~array:(var "A") ~atomic:(var "atomicMax_block") [ Num 0 ]
  with
  | Some x ->
      let j = Protocol_json.access x in
      check_node "atomicMax_block"
        ( "access",
          [
            ("id", `Null);
            ("array", `String "A");
            ("index", `List [ num 0 ]);
            ("mode", `String "atomic");
            ( "atomic",
              `Assoc
                [
                  ("name", `String "atomicMax_block");
                  ( "operation",
                    `Assoc
                      [
                        ("name", `String "atomicMax");
                        ("operands", `List [ `Null ]);
                      ] );
                ] );
            ("location", `Null);
          ] )
        j
  | None -> Alcotest.fail "atomicMax_block is an atomic"

let test_sync_fields () : unit =
  check_node "__syncthreads"
    ( "sync",
      [
        ("mode", `String "arrive_and_wait");
        ("id", num 0);
        ("participants", `Null);
        ("syncthreads", `Bool true);
        ("location", loc_json);
      ] )
    (Protocol_json.sync (Sync.syncthreads ~loc ()));
  (* a named barrier with a participant count, in every mode *)
  let m = Variable.make ~name:"m" ~kind:Variable.Kind.KernelParameter () in
  List.iter
    (fun (mode : Sync.Mode.t) ->
      let s : Sync.t =
        { mode; id = Num 1; participants = Some (Var m); loc = None; site = None }
      in
      check_node (sync_mode_string mode)
        ( "sync",
          [
            ("mode", `String (sync_mode_string mode));
            ("id", num 1);
            ("participants", var_node (use "m" "kernel-parameter"));
            ("syncthreads", `Bool false);
            ("location", `Null);
          ] )
        (Protocol_json.sync s))
    [ Arrive; Wait; ArriveAndWait; ArriveAndDrop ];
  (* [syncthreads] is the shape of [__syncthreads()]: arrive and wait on
     slot 0 with no count. Inline PTX [bar.sync 0] has that shape and is
     read the same; any other mode or a count on slot 0 is not. *)
  let syncthreads (s : Sync.t) : bool =
    Protocol_json.sync s |> J.member "syncthreads" |> J.to_bool
  in
  let bar0 : Sync.t =
    { mode = ArriveAndWait; id = Num 0; participants = None; loc = None; site = None }
  in
  Alcotest.(check bool) "bar.sync 0" true (syncthreads bar0);
  Alcotest.(check bool)
    "bar.arrive 0" false
    (syncthreads { bar0 with mode = Sync.Mode.Arrive });
  Alcotest.(check bool)
    "bar.sync 0, 32" false
    (syncthreads { bar0 with participants = Some (Num 32) })

let test_loop_fields () : unit =
  let i =
    Variable.make ~name:"i" ~label:"i" ~kind:Variable.Kind.LoopVariable
      ~location:loc ()
  in
  let n = Variable.make ~name:"n" ~kind:Variable.Kind.KernelParameter () in
  let i_use = var_node (use "i" "loop-variable") in
  let n_use = var_node (use "n" "kernel-parameter") in
  let cond : Exp.bexp = NRel (N_rel.Neq, Var i, Num 8) in
  let body : Code.t = Sync (Sync.syncthreads ()) in
  let loop (cond_range : Cond_range.t) (body : Code.t) : json =
    match Protocol_json.code (Loop { cond_range; body }) with
    | [ j ] -> j
    | _ -> Alcotest.fail "one statement expected"
  in
  List.iter
    (fun (range : Range.t) ->
      let cond_range = Cond_range.make range cond in
      let msg = direction_string range.dir in
      let j = loop cond_range body in
      check_node msg
        ( "loop",
          [
            ("var", binder ~label:"i" ~location:loc_json "i" "loop-variable");
            ("type", Protocol_json.scalar range.ty);
            ("direction", `String (direction_string range.dir));
            ("lower", num 1);
            ("upper", n_use);
            ("step", step_json range.step);
            ("cond", Protocol_json.bexp cond);
            ("where", Protocol_json.bexp (Cond_range.to_bexp cond_range));
            ("body", `List [ Protocol_json.sync (Sync.syncthreads ()) ]);
          ] )
        j;
      (* both bounds are inclusive: [where] says lower <= i and i <= upper *)
      let le (l : json) (r : json) (node : json) : bool =
        Yojson.Basic.equal node
          (`Assoc
             [
               ("kind", `String "rel");
               ("op", `String "le");
               ("signed", `Bool true);
               ("lhs", l);
               ("rhs", r);
             ])
      in
      let where = J.member "where" j in
      Alcotest.(check bool)
        (msg ^ ": lower <= i") true
        (exists_node (le (num 1) i_use) where);
      Alcotest.(check bool)
        (msg ^ ": i <= upper") true
        (exists_node (le i_use n_use) where))
    [
      Range.make ~lower_bound:(Num 1) ~step:(Range.Step.Plus (Num 3)) i (Var n);
      Range.make ~lower_bound:(Num 1) ~step:(Range.Step.Mult (Num 2))
        ~dir:Range.Decrease ~ty:Scalar.unsigned_int i (Var n);
    ];
  (* no extra predicate is [cond: true]; an empty body is [] *)
  let j = loop (Cond_range.of_range (Range.make i (Var n))) Code.Skip in
  Alcotest.check json "no extra predicate"
    (`Assoc [ ("kind", `String "bool"); ("value", `Bool true) ])
    (J.member "cond" j);
  Alcotest.check json "empty body" (`List []) (J.member "body" j)

let test_decl_fields () : unit =
  let x =
    Variable.make ~name:"x" ~label:"x" ~kind:Variable.Kind.Decl ~location:loc ()
  in
  let cond : Exp.bexp = NRel (N_rel.Lt Signedness.Unsigned, Var x, Num 100) in
  let read = Access.read (var "A") [ Var x ] in
  match
    Protocol_json.code
      (Decl
         {
           var = x;
           ty = Ty.of_c_string "unsigned short";
           cond;
           body = Access read;
         })
  with
  | [ j ] ->
      check_node "decl"
        ( "decl",
          [
            ("var", binder ~label:"x" ~location:loc_json "x" "decl");
            ( "type",
              `Assoc
                [
                  ("spelling", `String "unsigned short");
                  ("scalar", Protocol_json.scalar Scalar.unsigned_short);
                  ("width", `Int 2);
                ] );
            ("cond", Protocol_json.bexp cond);
            ("body", `List [ Protocol_json.access read ]);
          ] )
        j
  | _ -> Alcotest.fail "one statement expected"

let tests : unit Alcotest.test_case list =
  [
    ("an unsigned operator", `Quick, test_unsigned_operator);
    ( "signedness only where it exists",
      `Quick,
      test_signedness_only_where_it_exists );
    ("the value of a load", `Quick, test_read);
    ("a variable's uses and its binder", `Quick, test_variable_occurrence);
    ("accesses", `Quick, test_access);
    ("a body is a list", `Quick, test_code_is_a_list);
    ("a loop's where", `Quick, test_loop_where);
    ("a kernel and the document", `Quick, test_kernel);
    ("the kind and fields of every NEXP", `Quick, test_nexp_kinds);
    ("the kind and fields of every BEXP", `Quick, test_bexp_kinds);
    ("the kind of every statement", `Quick, test_statement_kinds);
    ("every binary operator", `Quick, test_binary_operators);
    ("every relational operator", `Quick, test_relational_operators);
    ("every unary operator", `Quick, test_unary_operators);
    ("every var_kind", `Quick, test_var_kinds);
    ("a binder's label and location", `Quick, test_binder_fields);
    ("locations", `Quick, test_location);
    ("scalars", `Quick, test_scalar_fields);
    ("types", `Quick, test_type_fields);
    ("arrays", `Quick, test_array_fields);
    ("a kernel's fields", `Quick, test_kernel_fields);
    ("the document's fields", `Quick, test_document_fields);
    ("every access mode", `Quick, test_access_fields);
    ("atomic accesses", `Quick, test_atomic_access);
    ("barriers", `Quick, test_sync_fields);
    ("a loop's fields", `Quick, test_loop_fields);
    ("a decl's fields", `Quick, test_decl_fields);
  ]

let () = Alcotest.run "Protocol_json" [ ("protocol_json", tests) ]
