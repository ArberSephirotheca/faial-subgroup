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
  ]

let () = Alcotest.run "Protocol_json" [ ("protocol_json", tests) ]
