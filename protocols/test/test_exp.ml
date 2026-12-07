open Protocols
open Protocols.Exp

(* Helper to create variables *)
let var (name : string) : nexp = Var (Variable.from_name name)

(* Test that demonstrates the serialization issue for the round-trip problem *)
let test_precedence_serialization () =
  let mask = var "mask" in

  (* Create the problematic expression: (mask & 255) == mask *)
  let original_expr =
    NRel (N_rel.Eq, Binary (N_binary.BitAnd, mask, Num 255), mask)
  in

  let serialized = b_to_string original_expr in

  Printf.printf "Original expression serialized as: '%s'\n" serialized;

  (* The issue is that this serializes to "mask & 255 == mask" which is ambiguous.
     It should ideally serialize to "(mask & 255) == mask" to preserve precedence. *)

  (* After the fix, it should produce unambiguous output with parentheses *)
  let expected_fixed = "(mask & 255) == mask" in

  (* This test should pass after fixing b_to_string *)
  Alcotest.(check string)
    "fixed serialization with parentheses" expected_fixed serialized

(* Test simple expressions that shouldn't need parentheses *)
let test_simple_serialization () =
  let x = var "x" in
  let y = var "y" in

  (* Simple equality: x == y *)
  let simple_eq = NRel (N_rel.Eq, x, y) in
  let serialized = b_to_string simple_eq in

  (* Should be straightforward serialization *)
  Alcotest.(check string) "simple equality" "x == y" serialized

let precedence_tests =
  [
    ("precedence serialization", `Quick, test_precedence_serialization);
    ("simple serialization", `Quick, test_simple_serialization);
  ]

let kept (ty : Scalar.t) (n : int) : nexp = Convert { ty; arg = Num n }

let test_convert (name : string) (ty : Scalar.t) (n : int) (expected : nexp) =
  ( name,
    `Quick,
    fun () -> Alcotest.(check bool) name true (convert ty (Num n) = expected) )

let convert_tests =
  [
    test_convert "char lower bound is elided" Scalar.char (-128) (Num (-128));
    test_convert "char upper bound is elided" Scalar.char 127 (Num 127);
    test_convert "char below range is kept" Scalar.char (-129)
      (kept Scalar.char (-129));
    test_convert "char above range is kept" Scalar.char 128
      (kept Scalar.char 128);
    test_convert "unsigned char upper bound is elided" Scalar.unsigned_char 255
      (Num 255);
    test_convert "unsigned char rejects a negative" Scalar.unsigned_char (-1)
      (kept Scalar.unsigned_char (-1));
  ]

let test_subst_elides () =
  let x = Variable.from_name "x" in
  let e = Convert { ty = Scalar.char; arg = Var x } in
  Alcotest.(check bool) "an in-range literal loses the conversion" true
    (Subst.ReplacePair.n_subst (x, Num 5) e = Num 5)

let test_subst_keeps () =
  let x = Variable.from_name "x" in
  let e = Convert { ty = Scalar.char; arg = Var x } in
  Alcotest.(check bool) "an out-of-range literal keeps the conversion" true
    (Subst.ReplacePair.n_subst (x, Num 300) e = kept Scalar.char 300)

let subst_tests =
  [
    ("substituting an in-range literal", `Quick, test_subst_elides);
    ("substituting an out-of-range literal", `Quick, test_subst_keeps);
  ]

let test_fold (name : string) (o : N_binary.t) (l : nexp) (r : nexp)
    (expected : nexp) =
  ( name,
    `Quick,
    fun () -> Alcotest.(check bool) name true (n_bin o l r = expected) )

let test_eval (name : string) (o : N_binary.t) (l : int) (r : int)
    (expected : int) =
  ( name,
    `Quick,
    fun () -> Alcotest.(check int) name expected (N_binary.eval o l r) )

let test_declines (name : string) (o : N_binary.t) (l : int) (r : int)
    (expected : exn) =
  ( name,
    `Quick,
    fun () ->
      Alcotest.(check bool)
        name true
        (try
           let (_ : int) = N_binary.eval o l r in
           false
         with e -> e = expected) )

let x : nexp = var "x"

let shift_tests =
  let lsh = N_binary.LeftShift in
  let rsh_s = N_binary.RightShift Signedness.Signed in
  let rsh_u = N_binary.RightShift Signedness.Unsigned in
  [
    test_eval "an in-range amount is answered" lsh 1 10 1024;
    test_eval "the last in-range amount is answered" rsh_s (-8) 62 (-1);
    test_declines "an amount at the word size declines" lsh 1 63
      N_binary.Shift_amount_out_of_range;
    test_declines "a signed right shift at the word size declines" rsh_s (-8) 63
      N_binary.Shift_amount_out_of_range;
    test_declines "an unsigned right shift at the word size declines" rsh_u 8 63
      N_binary.Shift_amount_out_of_range;
    test_declines "an amount past the word size declines" lsh 1 100
      N_binary.Shift_amount_out_of_range;
    test_declines "a negative amount declines" lsh 1 (-1)
      N_binary.Shift_amount_out_of_range;
    test_declines "a negative operand still declines for want of a width" rsh_u
      (-1) 4 N_binary.Unknown_width;
    test_fold "an in-range literal shift is folded" lsh (Num 1) (Num 10)
      (Num 1024);
    test_fold "the largest representable power of two is folded" lsh x (Num 61)
      (Binary (Mult Signedness.Signed, x, Num (1 lsl 61)));
    test_fold "a multiplier past the largest is left alone" lsh x (Num 62)
      (Binary (lsh, x, Num 62));
    test_fold "a literal shift past the word size is left alone" lsh (Num 1)
      (Num 100) (Binary (lsh, Num 1, Num 100));
    test_fold "a negative amount over a symbolic operand is left alone" lsh x
      (Num (-1)) (Binary (lsh, x, Num (-1)));
    test_fold "a signed right shift past the word size is left alone" rsh_s
      (Num (-8)) (Num 100) (Binary (rsh_s, Num (-8), Num 100));
    test_fold "an unsigned right shift past the word size is left alone" rsh_u
      (Num 8) (Num 100) (Binary (rsh_u, Num 8, Num 100));
  ]

let test_exact_div (name : string) (e : nexp) (k : int) (expected : nexp option)
    =
  ( name,
    `Quick,
    fun () ->
      Alcotest.(check string)
        name
        (expected |> Option.map n_to_string |> Option.value ~default:"-")
        (exact_div e k |> Option.map n_to_string
       |> Option.value ~default:"-") )

let exact_div_tests =
  let i = var "i" in
  [
    test_exact_div "a literal multiple" (Num 20) 4 (Some (Num 5));
    test_exact_div "a literal that does not divide" (Num 21) 4 None;
    test_exact_div "the identity divisor" i 1 (Some i);
    (* [&y[i]] becomes [4*i] and recovers [i] *)
    test_exact_div "a scaled variable" (n_mult (Num 4) i) 4 (Some i);
    (* [&sram[i * 3]] becomes [12*i] and recovers [3*i] *)
    test_exact_div "a scaled multiple" (n_mult (Num 12) i) 4
      (Some (n_mult (Num 3) i));
    test_exact_div "a coefficient that does not divide" (n_mult (Num 6) i) 4
      None;
    test_exact_div "a sum of multiples"
      (n_plus (n_mult (Num 8) i) (Num 4))
      4
      (Some (n_plus (n_mult (Num 2) i) (Num 1)));
    test_exact_div "a sum with one term that does not divide"
      (n_plus (n_mult (Num 8) i) (Num 2))
      4 None;
    test_exact_div "a bare variable" i 4 None;
  ]

(* [~x] is the 32-bit complement, -x - 1, in every evaluator and in
   constant folding; it is not -x. *)
let test_bit_not () =
  let cases = [ (0, -1); (5, -6); (-1, 0); (0x7fffffff, -0x80000000) ] in
  List.iter
    (fun (x, expected) ->
      let name = Printf.sprintf "~%d" x in
      Alcotest.(check (result int string))
        (name ^ " evaluates") (Ok expected)
        (n_eval_res (Unary (N_unary.BitNot, Num x)));
      Alcotest.(check string)
        (name ^ " folds") (n_to_string (Num expected))
        (n_to_string (n_bit_not (Num x)));
      Alcotest.(check (result int32 string))
        (name ^ " evaluates over int32") (Ok (Int32.of_int expected))
        (Prob_exp.n_eval_res (Unary (N_unary.BitNot, Num x))))
    cases

let bit_not_tests = [ ("complement, not negation", `Quick, test_bit_not) ]

(* An unsigned difference wraps at 2^32, as the solver encodes it, and
   folding keeps it unsigned. *)
let unsigned_minus_tests =
  let x = Var (Variable.from_name "x") in
  [
    test_eval "0 -u 1 wraps" (Minus Unsigned) 0 1 4294967295;
    test_eval "5 -u 3" (Minus Unsigned) 5 3 2;
    test_eval "0 - 1 does not wrap" (Minus Signed) 0 1 (-1);
    test_fold "x -u 1 stays unsigned" (Minus Unsigned) x (Num 1)
      (Binary (Minus Unsigned, x, Num 1));
    test_fold "x -u 0 is x" (Minus Unsigned) x (Num 0) x;
  ]

let all_tests =
  [
    ("bit not", bit_not_tests);
    ("precedence", precedence_tests);
    ("convert elision", convert_tests);
    ("convert under substitution", subst_tests);
    ("shift folding", shift_tests);
    ("exact division", exact_div_tests);
    ("unsigned minus", unsigned_minus_tests);
  ]

(* Run the tests *)
let () = Alcotest.run "Expression" all_tests
