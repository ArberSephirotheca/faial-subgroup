open Stage0
open Exp
module Expr = Z3.Expr
module Boolean = Z3.Boolean
module Arithmetic = Z3.Arithmetic
module Integer = Z3.Arithmetic.Integer
module BitVector = Z3.BitVector

exception Preprocessing_error of string
exception Not_implemented of string

module type GEN = sig
  val n_to_expr : Z3.context -> nexp -> Expr.expr
  val b_to_expr : Z3.context -> bexp -> Expr.expr
  val parse_num : string -> int
end

type binop = Z3.context -> Expr.expr -> Expr.expr -> Expr.expr
type unop = Z3.context -> Expr.expr -> Expr.expr

let bitvector_to_hex (x : string) : string option =
  if x = "" || x.[0] <> '#' then None
  else
    Some
      (let orig_x = x in
       (* Input is: #x0000004000000000 *)
       let offset n x =
         let len = String.length x - n in
         if len < 0 then
           raise (Invalid_argument (Printf.sprintf "parse_num: %s" orig_x))
         else String.sub x n len
       in
       (* We need to remove the prefix #x; input becomes: 0000004000000000 *)
       let x = offset 2 x in
       (* Removes the prefix: #x *)
       (* Then we need to remove the prefix 0s,
        otherwise Int32.of_string doesn't like it.
      Input becomes: 4000000000 *)
       let rec trim_0 x =
         if String.length x > 0 && String.get x 0 = '0' then trim_0 (offset 1 x)
         else x
       in
       (* Prefix it with a 0x so that Int64.of_string knows it's an hex *)
       let x = "0x" ^ trim_0 x in
       (* Finally, convert it into an int64 (signed),
        and then render it back to a string, as this is for display only *)
       if x = "0x" then "0x0" else x)

(* We define an abstract module to handle numeric operations
   so that we can support arbitrary backends. *)
module type NUMERIC_OPS = sig
  val mk_var : Z3.context -> string -> Expr.expr
  val mk_num : Z3.context -> int -> Expr.expr
  val mk_bit_and : binop
  val mk_bit_or : binop
  val mk_bit_xor : binop
  val mk_left_shift : binop
  val mk_right_shift : binop
  val mk_uright_shift : binop
  val mk_plus : binop
  val mk_minus : binop
  (* Unsigned subtraction wraps: [0 -u 1] is [2^32 - 1], not [-1]. *)
  val mk_uminus : binop
  (* Unsigned addition: a plain sum, past 2^32 an overflow. *)
  val mk_uplus : binop
  (* A negative value wrapped once into [0, 2^32): an unsigned value
     computed exactly. *)
  val mk_wrap_under : Z3.context -> Expr.expr -> Expr.expr
  (* A conversion between integer types. [n_to_expr] wraps one to
     [unsigned] itself, with [mk_wrap_under]. *)
  val mk_convert : Scalar.t -> Z3.context -> Expr.expr -> Expr.expr
  val mk_mult : binop
  val mk_div : binop
  val mk_udiv : binop
  val mk_mod : binop
  val mk_umod : binop
  val mk_le : binop
  val mk_ule : binop
  val mk_ge : binop
  val mk_uge : binop
  val mk_gt : binop
  val mk_ugt : binop
  val mk_lt : binop
  val mk_ult : binop
  val mk_not : unop
  val mk_unary_minus : unop
  val parse_num : string -> string

  (* True iff the unsigned product [x * y] does not overflow the
     word size. For natural-number backends the product can't
     overflow and the constraint is trivially [true]; for
     fixed-width BV backends it dispatches to Z3's
     [bvumul_noovfl] predicate. *)
  val mk_umul_no_overflow : binop
end

module ArithmeticOps : NUMERIC_OPS = struct
  let missing (name : string) : binop =
   fun _ _ _ -> raise (Not_implemented name)

  let missing1 (name : string) : unop = fun _ _ -> raise (Not_implemented name)
  let mk_var = Integer.mk_const_s
  let mk_num = Arithmetic.Integer.mk_numeral_i
  let mk_bit_and = missing "&"
  let mk_bit_or = missing "|"
  let mk_bit_xor = missing "^"
  let mk_left_shift = missing "<<"
  let mk_right_shift = missing ">>"
  let mk_uright_shift = missing ">>u"
  let mk_plus ctx n1 n2 = Arithmetic.mk_add ctx [ n1; n2 ]
  let mk_minus ctx n1 n2 = Arithmetic.mk_sub ctx [ n1; n2 ]

  (* An unsigned operand is in [0, 2^32), so the difference wraps once at
     most. The width is taken to be 32 bits, CUDA's [unsigned]: the
     operator does not carry it. *)
  let mk_uminus ctx n1 n2 =
    let d = mk_minus ctx n1 n2 in
    Boolean.mk_ite ctx (Arithmetic.mk_ge ctx n1 n2) d
      (mk_plus ctx d (Arithmetic.Integer.mk_numeral_i ctx 4294967296))

  (* Unsigned addition: a plain sum, past 2^32 an overflow, which the
     integers leave out (the trust base): wrapping it would alias the
     indices of a huge launch, [blockIdx.x * blockDim.x + threadIdx.x]. *)
  let mk_uplus = mk_plus

  (* The exact value of an unsigned sum, wrapped once when it is negative:
     [threadIdx.x - 1 - 1 + 1] is [2^32 - 1] for thread 0, [(unsigned)(-1)]
     is [2^32 - 1]. A value past 2^32 is an overflow and stays. *)
  let mk_wrap_under ctx x =
    let num = Arithmetic.Integer.mk_numeral_i ctx in
    Boolean.mk_ite ctx (Arithmetic.mk_lt ctx x (num 0)) (mk_plus ctx x (num 4294967296)) x

  (* A conversion keeps the value: [(int)] of a value past 2^31 comes from
     a launch past 2^31 threads, an overflow. [n_to_expr] wraps a
     conversion to [unsigned] ([mk_wrap_under]) and reads an unsigned
     difference under [(int)] exactly ([additive]). *)
  let mk_convert (_ : Scalar.t) (_ : Z3.context) (n : Expr.expr) = n

  let mk_mult ctx n1 n2 = Arithmetic.mk_mul ctx [ n1; n2 ]
  let mk_div = Arithmetic.mk_div
  let mk_udiv = Arithmetic.mk_div
  let mk_mod = Arithmetic.Integer.mk_mod
  let mk_umod = Arithmetic.Integer.mk_mod
  let mk_le = Arithmetic.mk_le
  let mk_ule = Arithmetic.mk_le
  let mk_ge = Arithmetic.mk_ge
  let mk_uge = Arithmetic.mk_ge
  let mk_gt = Arithmetic.mk_gt
  let mk_ugt = Arithmetic.mk_gt
  let mk_lt = Arithmetic.mk_lt
  let mk_ult = Arithmetic.mk_lt
  let mk_unary_minus = Arithmetic.mk_unary_minus
  let mk_not = missing1 "~"
  (* Z3 renders Int-sort model values as either [N] (positive) or
     [(- N)] in S-expression syntax (negative). Downstream consumers
     ([Solve_drf.Environ.parse], the abductive witness evaluator)
     expect a parseable integer string, so normalise the negative
     form before returning. *)
  let parse_num (x : string) =
    let x = String.trim x in
    let n = String.length x in
    if n >= 4 && x.[0] = '(' && x.[1] = '-' && x.[n - 1] = ')' then
      "-" ^ String.trim (String.sub x 2 (n - 3))
    else x

  (* Natural-number multiplication can't overflow. *)
  let mk_umul_no_overflow ctx _ _ = Boolean.mk_true ctx
end

module type WordSize = sig
  val word_size : int
  val decode_hex : string -> string
end

module W32 = struct
  let word_size = 32
  let decode_hex x = Int32.of_string x |> Int32.to_string
end

module SIGNED_32 = struct
  let word_size = 32
  let max_int32 = Int32.max_int |> Int64.of_int32

  (*
    Bit-vector maximization has no notion of signedness.
    The following constrain guarantees that the goal being maximized
    is a signed-positive number.

    https://stackoverflow.com/questions/64484347/
  *)
  let decode_hex x = Int64.(sub (sub (of_string x) max_int32) one |> to_string)
end

module W64 = struct
  let word_size = 64
  let decode_hex x = Int64.of_string x |> Int64.to_string
end

module W16 = struct
  let word_size = 16
  let decode_hex x = Int32.of_string x |> Int32.to_string
end

module W8 = struct
  let word_size = 8
  let decode_hex x = Int32.of_string x |> Int32.to_string
end

module BitVectorOps (W : WordSize) = struct
  let mk_var ctx x = BitVector.mk_const_s ctx x W.word_size
  let mk_num ctx n = BitVector.mk_numeral ctx (string_of_int n) W.word_size
  let mk_bit_and = BitVector.mk_and
  let mk_bit_or = BitVector.mk_or
  let mk_bit_xor = BitVector.mk_xor
  let mk_left_shift = BitVector.mk_shl
  let mk_right_shift = BitVector.mk_ashr
  let mk_uright_shift = BitVector.mk_lshr
  let mk_minus = BitVector.mk_sub
  let mk_uminus = BitVector.mk_sub
  let mk_plus = BitVector.mk_add
  let mk_uplus = BitVector.mk_add
  let mk_wrap_under (_ : Z3.context) (n : Expr.expr) = n
  let mk_convert (_ : Scalar.t) (_ : Z3.context) (n : Expr.expr) = n
  let mk_mult = BitVector.mk_mul
  let mk_div = BitVector.mk_sdiv
  let mk_udiv = BitVector.mk_udiv
  (* C99: signed `%` is remainder with sign of dividend (bvsrem),
     not mathematical mod (bvsmod, sign of divisor). *)
  let mk_mod = BitVector.mk_srem
  let mk_umod = BitVector.mk_urem
  let mk_le = BitVector.mk_sle
  let mk_ule = BitVector.mk_ule
  let mk_ge = BitVector.mk_sge
  let mk_uge = BitVector.mk_uge
  let mk_gt = BitVector.mk_sgt
  let mk_ugt = BitVector.mk_ugt
  let mk_lt = BitVector.mk_slt
  let mk_ult = BitVector.mk_ult
  let mk_not = BitVector.mk_not
  let mk_unary_minus = BitVector.mk_neg

  let parse_num x =
    x |> bitvector_to_hex |> Option.map W.decode_hex |> Option.value ~default:x

  (* Unsigned [bvumul_noovfl] from SMT-LIB. The [signed] flag is
     [false] because the abductive pool emits this guard only on
     unsigned operand pairs. *)
  let mk_umul_no_overflow ctx x y = BitVector.mk_mul_no_overflow ctx x y false
end

(* Convert a declaration to a variable *)
let decl_to_variable (d : Z3.FuncDecl.func_decl) : Variable.t =
  d |> Z3.FuncDecl.get_name |> Z3.Symbol.get_string |> Variable.from_name

module Solver = struct
  open Z3

  type t = Sat of Model.model | Unsat

  let to_string : t -> string = function
    | Sat m -> Printf.sprintf "SAT(%s)" (Model.to_string m)
    | Unsat -> "UNSAT"

  let is_sat : t -> bool = function Sat _ -> true | Unsat -> false
  let is_unsat : t -> bool = function Sat _ -> false | Unsat -> true

  let of_status (solver : Z3.Solver.solver) :
      Z3.Solver.status -> (t, string) Result.t = function
    | SATISFIABLE -> (
        match Solver.get_model solver with
        | Some model -> Ok (Sat model)
        | None ->
            raise
              (Invalid_argument
                 "Satisfiable result but no model available - check solver \
                  configuration"))
    | UNSATISFIABLE -> Ok Unsat
    | UNKNOWN -> Error (Solver.get_reason_unknown solver)

  let run (solver : Solver.solver) : (t, string) Result.t =
    Solver.check solver [] |> of_status solver
end

module Params = struct
  module Value = struct
    type t = Bool of bool | Int of int | Float of float | String of string

    let to_string : t -> string = function
      | Bool true -> "true"
      | Bool false -> "false"
      | Int i -> string_of_int i
      | Float f -> string_of_float f
      | String s -> s

    let add_param (ctx : Z3.context) (params : Z3.Params.params) (name : string)
        : t -> unit = function
      | Bool b -> Z3.Params.add_bool params (Z3.Symbol.mk_string ctx name) b
      | Int i -> Z3.Params.add_int params (Z3.Symbol.mk_string ctx name) i
      | Float f -> Z3.Params.add_float params (Z3.Symbol.mk_string ctx name) f
      | String s ->
          Z3.Params.add_symbol params
            (Z3.Symbol.mk_string ctx name)
            (Z3.Symbol.mk_string ctx s)
  end

  type t = (string * Value.t) list

  let to_z3 (ctx : Z3.context) (param_list : t) : Z3.Params.params =
    let z3_params = Z3.Params.mk_params ctx in
    List.iter
      (fun (name, value) -> Value.add_param ctx z3_params name value)
      param_list;
    z3_params

  let to_string (param_list : t) : string =
    param_list
    |> List.map (fun (name, value) ->
        Printf.sprintf "%s=%s" name (Value.to_string value))
    |> String.concat ", " |> Printf.sprintf "{%s}"
end

module Probe = struct
  type t =
    | Probe of string
    | Const of float
    | And of { left : t; right : t }
    | Or of { left : t; right : t }
    | Not of t

  let rec to_z3 (ctx : Z3.context) : t -> Z3.Probe.probe = function
    | Const f -> Z3.Probe.const ctx f
    | Probe name -> Z3.Probe.mk_probe ctx name
    | And { left; right } ->
        Z3.Probe.and_ ctx (to_z3 ctx left) (to_z3 ctx right)
    | Or { left; right } -> Z3.Probe.or_ ctx (to_z3 ctx left) (to_z3 ctx right)
    | Not probe -> Z3.Probe.not_ ctx (to_z3 ctx probe)

  let rec to_string : t -> string = function
    | Const f -> Printf.sprintf "%f" f
    | Probe name -> Printf.sprintf "(probe \"%s\")" name
    | And { left; right } ->
        Printf.sprintf "(and %s %s)" (to_string left) (to_string right)
    | Or { left; right } ->
        Printf.sprintf "(or %s %s)" (to_string left) (to_string right)
    | Not probe -> Printf.sprintf "(not %s)" (to_string probe)
end

module Tactic = struct
  type t =
    | Tactic of string
    | AndThen of { first : t; second : t }
    | OrElse of { first : t; fallback : t }
    | TryFor of { timeout_ms : int; body : t }
    | Repeat of { body : t; max_iterations : int }
    | ParOr of t list
    | ParAndThen of { first : t; second : t }
    | Cond of { probe : Probe.t; then_tactic : t; else_tactic : t }
    | FailIfNotDecided
    | UsingParams of { params : Params.t; body : t }
    | Skip
    | Fail
    | PrintGoals
    | Print of string

  let and_then (first : t) (second : t) : t =
    match first with Skip -> second | _ -> AndThen { first; second }

  let and_then_ex (l : t list) : t = l |> List.fold_left and_then Skip

  let rec to_z3 (ctx : Z3.context) : t -> Z3.Tactic.tactic = function
    | Tactic name -> Z3.Tactic.mk_tactic ctx name
    | AndThen { first; second } ->
        Z3.Tactic.and_then ctx (to_z3 ctx first) (to_z3 ctx second) []
    | OrElse { first; fallback } ->
        Z3.Tactic.or_else ctx (to_z3 ctx first) (to_z3 ctx fallback)
    | TryFor { timeout_ms; body } ->
        Z3.Tactic.try_for ctx (to_z3 ctx body) timeout_ms
    | Repeat { body; max_iterations } ->
        Z3.Tactic.repeat ctx (to_z3 ctx body) max_iterations
    | ParOr tactics -> Z3.Tactic.par_or ctx (List.map (to_z3 ctx) tactics)
    | ParAndThen { first; second } ->
        Z3.Tactic.par_and_then ctx (to_z3 ctx first) (to_z3 ctx second)
    | Cond { probe; then_tactic; else_tactic } ->
        Z3.Tactic.cond ctx (Probe.to_z3 ctx probe) (to_z3 ctx then_tactic)
          (to_z3 ctx else_tactic)
    | FailIfNotDecided -> Z3.Tactic.fail_if_not_decided ctx
    | UsingParams { params; body } ->
        Z3.Tactic.using_params ctx (to_z3 ctx body) (Params.to_z3 ctx params)
    | Skip -> Z3.Tactic.skip ctx
    | Fail -> Z3.Tactic.fail ctx
    | PrintGoals | Print _ -> Z3.Tactic.skip ctx

  let rec to_string : t -> string = function
    | Tactic name -> Printf.sprintf "(tactic \"%s\")" name
    | AndThen { first; second } ->
        Printf.sprintf "(and-then %s %s)" (to_string first) (to_string second)
    | OrElse { first; fallback } ->
        Printf.sprintf "(or-else %s %s)" (to_string first) (to_string fallback)
    | TryFor { timeout_ms; body } ->
        Printf.sprintf "(try-for %d %s)" timeout_ms (to_string body)
    | Repeat { body; max_iterations } ->
        Printf.sprintf "(repeat %s %d)" (to_string body) max_iterations
    | ParOr tactics ->
        let tactics_str = String.concat " " (List.map to_string tactics) in
        Printf.sprintf "(par-or %s)" tactics_str
    | ParAndThen { first; second } ->
        Printf.sprintf "(par-and-then %s %s)" (to_string first)
          (to_string second)
    | Cond { probe; then_tactic; else_tactic } ->
        Printf.sprintf "(cond %s %s %s)" (Probe.to_string probe)
          (to_string then_tactic) (to_string else_tactic)
    | FailIfNotDecided -> "fail-if-not-decided"
    | UsingParams { params; body } ->
        Printf.sprintf "(using-params %s %s)" (Params.to_string params)
          (to_string body)
    | Skip -> "skip"
    | Fail -> "fail"
    | PrintGoals -> "print-goals"
    | Print s -> Printf.sprintf "(print %s)" s
end

module Debugger = struct
  type goal = Z3.Goal.goal
  type t = { work : Tactic.t list; goals : goal list }

  let to_string (st : t) : string =
    let goals =
      st.goals
      |> List.mapi (fun i g ->
          Printf.sprintf "Goal %d:\n%s" i (Z3.Goal.to_string g))
      |> String.concat "\n"
    in
    let work = st.work |> List.map Tactic.to_string |> String.concat ";" in
    goals ^ work

  let apply (tactic : Z3.Tactic.tactic) (goal : goal) : goal list =
    Z3.Tactic.apply tactic goal None
    (* Convert apply_result to list of subgoals *)
    |> Z3.Tactic.ApplyResult.get_subgoals

  let apply_all (tactic : Z3.Tactic.tactic) : goal list -> goal list =
    List.concat_map (apply tactic)

  let check (solver : Z3.Solver.solver) (goals : goal list) : Z3.Solver.status =
    goals |> List.map Z3.Goal.get_formulas |> List.iter (Z3.Solver.add solver);
    Z3.Solver.check solver []

  let step (ctx : Z3.context) (work : Tactic.t list) (goals : goal list) :
      Tactic.t -> t list = function
    | Cond { probe; then_tactic; else_tactic } ->
        let probe = Probe.to_z3 ctx probe in
        let then_goals, else_goals =
          List.partition (fun g -> Z3.Probe.apply probe g <> 0.0) goals
        in
        [
          { work = then_tactic :: work; goals = then_goals };
          { work = else_tactic :: work; goals = else_goals };
        ]
        |> List.filter (fun x -> x.goals <> [])
        (* <- filter out any empty goals *)
    | AndThen { first; second } -> [ { work = first :: second :: work; goals } ]
    | Skip -> [ { work; goals } ]
    | PrintGoals ->
        print_endline (to_string { work; goals });
        flush stdout;
        [ { work; goals } ]
    | Print s ->
        print_string s;
        flush stdout;
        [ { work; goals } ]
    | p ->
        let p = Tactic.to_z3 ctx p in
        [ { work; goals = apply_all p goals } ]

  let debug (ctx : Z3.context) (solver : Z3.Solver.solver) :
      Z3.Expr.expr -> Tactic.t -> Z3.Solver.status =
    let rec iter : t list -> Z3.Solver.status = function
      | [] -> Z3.Solver.UNSATISFIABLE
      | { work = []; goals } :: st -> (
          (*
          For satisfiability (SAT):
            - The objective is to find any goal that is satisfiable
            - If any single goal can be satisfied, the overall result is SAT
            - This represents a logical OR - you only need one branch to be
            satisfiable
            - An UNKNOWN counts as an error, so execution also "aborts" by
              not recursing.
        *)
          match check solver goals with
          | Z3.Solver.UNSATISFIABLE -> iter st
          | s -> s)
      | { work = tac :: work; goals } :: st ->
          let st' = step ctx work goals tac in
          iter (st' @ st)
    in
    fun expr tac ->
      let goal = Z3.Goal.mk_goal ctx true false false in
      Z3.Goal.add goal [ expr ];
      iter [ { goals = [ goal ]; work = [ tac ] } ]
end

module Optimizer = struct
  open Z3

  module Strategy = struct
    type t = Maximize | Minimize

    let to_string : t -> string = function
      | Maximize -> "max"
      | Minimize -> "min"
  end

  type t = Sat of { model : Model.model; optimal : Expr.expr } | Unsat

  let run (opt : Optimize.optimize) (strategy : Strategy.t) (n : Expr.expr) :
      (t, string) Result.t =
    let handle =
      match strategy with
      | Maximize -> Optimize.maximize opt n
      | Minimize -> Optimize.minimize opt n
    in
    match Optimize.check opt with
    | SATISFIABLE -> (
        match Optimize.get_model opt with
        | Some model ->
            let optimal = Optimize.get_lower handle in
            Ok (Sat { model; optimal })
        | None ->
            raise
              (Invalid_argument
                 "Satisfiable result but no model available - check optimizer \
                  configuration"))
    | UNSATISFIABLE -> Ok Unsat
    | UNKNOWN -> Error (Optimize.get_reason_unknown opt)
end

module type Z3_SOLVER = sig
  val solve : ?timeout:int -> Formula.t -> (Solver.t, string) Result.t

  val solve_with_tactic :
    ?timeout:int ->
    ?debug:bool ->
    Tactic.t ->
    Formula.t ->
    (Solver.t, string) Result.t

  val optimize_expr :
    ?timeout:int ->
    ?pre:Formula.t ->
    Optimizer.Strategy.t ->
    Exp.nexp ->
    (int option, string) Result.t

  (* SAT a boolean goal and, if satisfiable, return the integer value
     of [witness] in the model. Returns [Ok (Some k)] on SAT, [Ok None]
     on UNSAT, and [Error msg] on solver error / unknown (e.g. timeout).
     Used by callers that want the count value implied by a model rather
     than the optimum — much cheaper than the full optimizer when a
     witness is enough. *)
  val solve_with_int_witness :
    ?timeout:int -> Formula.t -> Exp.nexp -> (int option, string) Result.t

  (* Like [solve_with_int_witness], but extracts multiple witnesses from
     a single solve in one shared Z3 context. Returns [Ok (Some [v1; …])]
     on SAT (each [vi] is the value of the i-th witness in the model, or
     [None] if it can't be parsed), [Ok None] on UNSAT, and [Error msg]
     on solver error. Use this when a single goal pins several integer
     witnesses (e.g. all three [tid] components). *)
  val solve_with_int_witnesses :
    ?timeout:int ->
    Formula.t ->
    Exp.nexp list ->
    (int option list option, string) Result.t
end

module CodeGen (N : NUMERIC_OPS) = struct
  let parse_num = N.parse_num
  let preprocessing_error msg = raise (Preprocessing_error msg)

  let nbin_to_expr :
      N_binary.t -> Z3.context -> Expr.expr -> Expr.expr -> Expr.expr = function
    | BitAnd -> N.mk_bit_and
    | BitOr -> N.mk_bit_or
    | BitXOr -> N.mk_bit_xor
    | LeftShift -> N.mk_left_shift
    | RightShift Signed -> N.mk_right_shift
    | RightShift Unsigned -> N.mk_uright_shift
    | Plus Signed -> N.mk_plus
    | Plus Unsigned -> N.mk_uplus
    | Minus Signed -> N.mk_minus
    | Minus Unsigned -> N.mk_uminus
    | Mult _ -> N.mk_mult
    | Div Signed -> N.mk_div
    | Div Unsigned -> N.mk_udiv
    | Mod Signed -> N.mk_mod
    | Mod Unsigned -> N.mk_umod

  let nrel_to_expr :
      N_rel.t -> Z3.context -> Expr.expr -> Expr.expr -> Expr.expr = function
    | Eq -> Boolean.mk_eq
    | Neq -> fun ctx n1 n2 -> Boolean.mk_not ctx (Boolean.mk_eq ctx n1 n2)
    | Le Signed -> N.mk_le
    | Le Unsigned -> N.mk_ule
    | Ge Signed -> N.mk_ge
    | Ge Unsigned -> N.mk_uge
    | Lt Signed -> N.mk_lt
    | Lt Unsigned -> N.mk_ult
    | Gt Signed -> N.mk_gt
    | Gt Unsigned -> N.mk_ugt

  let brel_to_expr :
      B_rel.t -> Z3.context -> Expr.expr -> Expr.expr -> Expr.expr = function
    | BOr -> fun ctx b1 b2 -> Boolean.mk_or ctx [ b1; b2 ]
    | BAnd -> fun ctx b1 b2 -> Boolean.mk_and ctx [ b1; b2 ]

  (* [nonneg e]: the value that [n_to_expr] gives [e] cannot be negative.
     A thread, block or size name ([$T1] marks a thread's copy) and a
     natural number are not; an unsigned difference and a conversion to
     [unsigned] wrap, so they are not either; operators that keep the sign
     pass it on. [false] is always a safe answer: it only adds a wrap.

     [nonneg_exact e]: the value that [additive] gives [e] cannot be
     negative. [additive] reads a difference exactly and looks through a
     conversion between [int] and [unsigned], so under it
     [(int)(threadIdx.x -u 1)] is [-1] for thread 0: a difference is never
     taken as non-negative here. Reading it as one left
     [(unsigned)((int)(threadIdx.x -u 1)) + blockDim.x] unwrapped, at
     [2^32 - 1 + blockDim.x] for thread 0. *)
  let rec nonneg : nexp -> bool = function
    | Num n -> n >= 0
    | Var x -> (
        match String.index_opt (Variable.name x) '$' with
        | Some i -> Variable.is_runtime (Variable.from_name (String.sub (Variable.name x) 0 i))
        | None -> Variable.is_runtime x)
    | Binary (Minus Unsigned, _, _) -> true
    | Convert { ty = { kind = Uint; size = Bit32 }; _ } -> true
    | Convert { ty = { kind = Sint; size = Bit32 }; arg } -> nonneg_exact arg
    | Convert { arg; _ } -> nonneg arg
    | Binary ((Plus _ | Mult _ | Div _ | Mod _ | LeftShift | RightShift _ | BitOr), a, b) ->
        nonneg a && nonneg b
    | Binary (BitAnd, a, b) -> nonneg a || nonneg b
    | _ -> false

  and nonneg_exact : nexp -> bool = function
    | Binary (Plus _, a, b) -> nonneg_exact a && nonneg_exact b
    | Binary (Minus _, _, _) -> false
    | Convert { ty = { kind = Sint | Uint; size = Bit32 }; arg } -> nonneg_exact arg
    | e -> nonneg e

  (* A sum that can go below zero where C wraps it: an unsigned
     difference, or a value that can be negative converted to [unsigned],
     is in it. A sum of terms that cannot be negative needs no wrap, which
     keeps [blockIdx.x * blockDim.x + threadIdx.x] under a conversion
     linear for the solver. *)
  let rec has_udiff : nexp -> bool = function
    | Binary (Minus Unsigned, _, _) -> true
    | Convert { ty = { kind = Uint; size = Bit32 }; arg } -> not (nonneg_exact arg)
    | Binary ((Plus _ | Minus _), a, b) -> has_udiff a || has_udiff b
    | _ -> false

  let rec n_to_expr (ctx : Z3.context) : nexp -> Expr.expr = function
    | Var x -> Variable.name x |> N.mk_var ctx
    | CastInt b -> n_to_expr ctx (n_if b (Num 1) (Num 0))
    | Unary (BitNot, n) -> N.mk_not ctx (n_to_expr ctx n)
    | Unary (Negate, n) -> N.mk_unary_minus ctx (n_to_expr ctx n)
    | NCall (name, args) ->
        let z3_args = List.map (n_to_expr ctx) args in
        let sort = Expr.get_sort (N.mk_num ctx 0) in
        let domain = List.map (fun _ -> sort) args in
        let func_decl = Z3.FuncDecl.mk_func_decl_s ctx name domain sort in
        Z3.FuncDecl.apply func_decl z3_args
    | ReadResult r ->
        n_to_expr ctx
          (NCall (Read_symbol.name r.array, Num r.version :: r.args))
    (* An additive term with an unsigned difference or conversion in it is
       read exactly: under [(int)], [(int)(t -u 1 -u 1)] is [-2] for
       [t == 0]; as a sum ([Exp.n_plus] gives it the signed operator) or
       under [(unsigned)], it is wrapped once when negative: [(t -u 2) +u 2]
       is [t], and so is [t + (unsigned)(-1) + 1]. A difference alone
       wraps as [mk_uminus] does. *)
    | Convert { ty = { kind = Sint; size = Bit32 }; arg } when has_udiff arg ->
        additive ctx arg
    | Convert { ty = { kind = Uint; size = Bit32 }; arg } ->
        N.mk_wrap_under ctx (additive ctx arg)
    | Binary (Plus _, _, _) as e when has_udiff e -> N.mk_wrap_under ctx (additive ctx e)
    | Convert c -> N.mk_convert c.ty ctx (n_to_expr ctx c.arg)
    | Num (n : int) -> N.mk_num ctx n
    | Binary (op, n1, n2) ->
        (nbin_to_expr op) ctx (n_to_expr ctx n1) (n_to_expr ctx n2)
    | NIf (b, n1, n2) ->
        Boolean.mk_ite ctx (encode_bexp ctx b) (n_to_expr ctx n1)
          (n_to_expr ctx n2)

  (* The exact value of a sum of 32-bit terms: a conversion between [int]
     and [unsigned] in it changes no value modulo 2^32. *)
  and additive (ctx : Z3.context) : nexp -> Expr.expr = function
    | Binary (Plus _, a, b) -> N.mk_plus ctx (additive ctx a) (additive ctx b)
    | Binary (Minus _, a, b) -> N.mk_minus ctx (additive ctx a) (additive ctx b)
    | Convert { ty = { kind = Sint | Uint; size = Bit32 }; arg } -> additive ctx arg
    | e -> n_to_expr ctx e

  and encode_bexp (ctx : Z3.context) : bexp -> Expr.expr = function
    | Bool (b : bool) -> Boolean.mk_val ctx b
    | CastBool n -> encode_bexp ctx (n_neq n (Num 0))
    | NRel (op, n1, n2) ->
        (nrel_to_expr op) ctx (n_to_expr ctx n1) (n_to_expr ctx n2)
    | BRel (op, b1, b2) ->
        (brel_to_expr op) ctx (encode_bexp ctx b1) (encode_bexp ctx b2)
    | BNot (b : bexp) -> Boolean.mk_not ctx (encode_bexp ctx b)
    (* [bvumul_noovfl] is intentionally not inlined by
       [Predicates.b_inline] — its semantics live in the encoder and
       differ between the natural-number and BV backends. *)
    | Pred ("bvumul_noovfl", [ a; b ]) ->
        N.mk_umul_no_overflow ctx (n_to_expr ctx a) (n_to_expr ctx b)
    | Pred _ as c ->
        preprocessing_error
          ("encode_bexp: invoke Predicates.inline to remove predicates: "
         ^ b_to_string c)
    | Distinct exprs ->
        let z3_exprs = List.map (n_to_expr ctx) exprs in
        Boolean.mk_distinct ctx z3_exprs
    | AtomicResult _ as c ->
        preprocessing_error
          ("encode_bexp: AtomicResult must be expanded by symbexp or stripped \
            by single-thread analyses before codegen: " ^ b_to_string c)
    | IsThreadUnif _ as c ->
        preprocessing_error
          ("encode_bexp: IsThreadUnif must be expanded by symbexp's project_b or \
            stripped by single-thread analyses before codegen: "
          ^ b_to_string c)

  let ( let* ) = Option.bind

  (* The encoder's entry point. [encode_bexp] above is the recursive
     worker and is not what a caller wants: a [Formula.t] is what
     carries the hypotheses apart from the goal and instantiates the
     declarations governing the symbols in either, and there is no way
     to build one that skips either step. *)
  let b_to_expr (ctx : Z3.context) (f : Formula.t) : Expr.expr =
    encode_bexp ctx (Formula.to_bexp f)

  (* Get's the value of a symbolic (integer) expression *)
  let get_int (m : Z3.Model.model) (e : Z3.Expr.expr) : int option =
    (* Evaluate the expression in the model *)
    let* v = Z3.Model.eval m e true in
    (* Try to cast the result to an integer, returning none upon failure *)
    try Some (Expr.to_string v |> parse_num |> int_of_string)
    with Failure _ -> None

  let get_int_decl (m : Z3.Model.model) (d : Z3.FuncDecl.func_decl) : int option
      =
    (* Variables in the model are actually functions with
      0 args, so we create a function call *)
    (* We then evaluate the function call *)
    get_int m (Z3.FuncDecl.apply d [])

  (* Tries to get all variables in the set.
     Missed variable are skipped. *)
  let get_all (m : Z3.Model.model) (vars : Variable.Set.t) :
      (Variable.t * int) list =
    (* Go through all declarations of the model *)
    Z3.Model.get_const_decls m
    |> List.filter_map (fun d ->
        let x = decl_to_variable d in
        if Variable.Set.mem x vars then
          let* v = get_int_decl m d in
          Some (x, v)
        else None)

  (*
    Optimizes a numeric expression given a boolean expression.

    The [timeout] parameter is forwarded to Z3 as a context-level
    "timeout" parameter, expressed in milliseconds. It applies to a
    single optimizer call only — every invocation of [optimize] /
    [optimize_expr] / [solve] / [solve_with_tactic] starts its own
    Z3 context and gets its own independent timeout budget. Callers
    that issue multiple queries per analysis step (e.g. computing a
    max and a min, or running [equals] which does both) will see a
    total wall-clock cost of [N * timeout] in the worst case where
    every query saturates the budget. There is no global cap.
    *)
  let optimize ?(timeout = 0) (* per-Z3-call timeout in ms; 0 = unlimited *)
      (strategy : Optimizer.Strategy.t) (pre : Formula.t) (n : Exp.nexp) :
      (Optimizer.t, string) Result.t =
    let open Z3 in
    let args =
      if timeout > 0 then [ ("timeout", string_of_int timeout) ] else []
    in
    let ctx = mk_context args in
    let opt = Optimize.mk_opt ctx in
    Optimize.add opt [ b_to_expr ctx pre ];
    let n = n_to_expr ctx n in
    Optimizer.run opt strategy n

  let optimize_expr ?(timeout = 0) (* By default no timeout is given *)
      ?(pre = Formula.make (Bool true)) (strategy : Optimizer.Strategy.t)
      (n : Exp.nexp) :
      (int option, string) Result.t =
    optimize ~timeout strategy pre n
    |> Result.map (function
      | Optimizer.Sat { optimal; model } ->
          Some (get_int model optimal |> Option.get)
      | Unsat -> None)

  let solve ?(timeout = 0) (pre : Formula.t) : (Solver.t, string) Result.t =
    let args =
      if timeout > 0 then [ ("timeout", string_of_int timeout) ] else []
    in
    let ctx = Z3.mk_context args in
    let solver = Z3.Solver.mk_solver ctx None in
    Z3.Solver.add solver [ b_to_expr ctx pre ];
    Solver.run solver

  let solve_with_int_witness ?(timeout = 0) (pre : Formula.t) (witness : Exp.nexp)
      : (int option, string) Result.t =
    let args =
      if timeout > 0 then [ ("timeout", string_of_int timeout) ] else []
    in
    let ctx = Z3.mk_context args in
    let solver = Z3.Solver.mk_solver ctx None in
    Z3.Solver.add solver [ b_to_expr ctx pre ];
    let witness_expr = n_to_expr ctx witness in
    match Z3.Solver.check solver [] with
    | Z3.Solver.SATISFIABLE -> (
        match Z3.Solver.get_model solver with
        | Some m -> Ok (get_int m witness_expr)
        | None -> Ok None)
    | Z3.Solver.UNSATISFIABLE -> Ok None
    | Z3.Solver.UNKNOWN -> Error (Z3.Solver.get_reason_unknown solver)

  let solve_with_int_witnesses ?(timeout = 0) (pre : Formula.t)
      (witnesses : Exp.nexp list) : (int option list option, string) Result.t =
    let args =
      if timeout > 0 then [ ("timeout", string_of_int timeout) ] else []
    in
    let ctx = Z3.mk_context args in
    let solver = Z3.Solver.mk_solver ctx None in
    Z3.Solver.add solver [ b_to_expr ctx pre ];
    let witness_exprs = List.map (n_to_expr ctx) witnesses in
    match Z3.Solver.check solver [] with
    | Z3.Solver.SATISFIABLE -> (
        match Z3.Solver.get_model solver with
        | Some m -> Ok (Some (List.map (get_int m) witness_exprs))
        | None -> Ok None)
    | Z3.Solver.UNSATISFIABLE -> Ok None
    | Z3.Solver.UNKNOWN -> Error (Z3.Solver.get_reason_unknown solver)

  let solve_with_tactic ?(timeout = 0) ?(debug = false) (tactic : Tactic.t)
      (pre : Formula.t) : (Solver.t, string) Result.t =
    let args =
      if timeout > 0 then [ ("timeout", string_of_int timeout) ] else []
    in
    let ctx = Z3.mk_context args in
    let goal = b_to_expr ctx pre in

    if debug then
      (* Debugging mode: Manual goal/tactic application for detailed info *)
      try
        let solver = Z3.Solver.mk_solver ctx None in
        Debugger.debug ctx solver goal tactic |> Solver.of_status solver
      with Z3.Error msg ->
        (* Z3 tactic failure - convert to proper Unknown result *)
        Error ("Tactic '" ^ Tactic.to_string tactic ^ "' failed: " ^ msg)
    else
      (* Production mode: Direct tactic-to-solver conversion *)
      try
        let z3_tactic = Tactic.to_z3 ctx tactic in
        let solver = Z3.Solver.mk_solver_t ctx z3_tactic in
        Z3.Solver.add solver [ goal ];
        Solver.run solver
      with Z3.Error msg ->
        (* Z3 tactic creation/solving failure *)
        Error ("Tactic '" ^ Tactic.to_string tactic ^ "' failed: " ^ msg)
end

module SignedBitVectorOps (W : WordSize) = struct
  (*
    Bit-vector maximization has no notion of signedness.
    The following constrain guarantees that the goal being maximized
    is a signed-positive number.

    https://stackoverflow.com/questions/64484347/
  *)
  let offset = Common.pow ~base:2 (W.word_size - 1)
  let mk_var ctx x = BitVector.mk_const_s ctx x W.word_size
  let mk_sort ctx = BitVector.mk_sort ctx W.word_size

  let mk_num ctx n =
    let n = n + offset in
    BitVector.mk_numeral ctx (string_of_int n) W.word_size

  let mk_bit_and = BitVector.mk_and
  let mk_bit_or = BitVector.mk_or
  let mk_bit_xor = BitVector.mk_xor
  let mk_left_shift = BitVector.mk_shl
  let mk_right_shift = BitVector.mk_ashr
  let mk_uright_shift = BitVector.mk_ashr
  let mk_minus = BitVector.mk_sub
  let mk_uminus = BitVector.mk_sub
  let mk_plus = BitVector.mk_add
  let mk_uplus = BitVector.mk_add
  let mk_wrap_under (_ : Z3.context) (n : Expr.expr) = n
  let mk_convert (_ : Scalar.t) (_ : Z3.context) (n : Expr.expr) = n
  let mk_mult = BitVector.mk_mul
  let mk_div = BitVector.mk_sdiv
  let mk_udiv = BitVector.mk_sdiv
  let mk_mod = BitVector.mk_smod
  let mk_umod = BitVector.mk_smod
  let mk_le = BitVector.mk_sle
  let mk_ule = BitVector.mk_sle
  let mk_ge = BitVector.mk_sge
  let mk_uge = BitVector.mk_sge
  let mk_gt = BitVector.mk_sgt
  let mk_ugt = BitVector.mk_sgt
  let mk_lt = BitVector.mk_slt
  let mk_ult = BitVector.mk_slt
  let mk_not = BitVector.mk_not
  let mk_unary_minus = BitVector.mk_neg

  let parse_num x =
    x |> bitvector_to_hex |> Option.map W.decode_hex |> Option.value ~default:x

  (* Signed-BV variant. The [signed] flag is true so we forbid the
     analogous signed-multiplication overflow. *)
  let mk_umul_no_overflow ctx x y = BitVector.mk_mul_no_overflow ctx x y true
end

module IntGen = CodeGen (ArithmeticOps)

(* [IntGen] with sums that never wrap, for the cost tool's choice of the
   thread with the largest bound: a sum that wraps reaches its largest
   value, 2^32 - 1, at any thread for some value of the other names. *)
module IntGenExactSum = CodeGen (struct
  include ArithmeticOps

  let mk_wrap_under (_ : Z3.context) (n : Expr.expr) = n
end)
module Bv32Gen = CodeGen (BitVectorOps (W32))
module Bv64Gen = CodeGen (BitVectorOps (W64))
module SignedBv32Gen = CodeGen (SignedBitVectorOps (SIGNED_32))

(* Centralized satisfiability / validity checks.

   [is_possible] asks whether a formula's goal is satisfiable under its
   hypotheses ("may it hold?"); [is_always_true] whether it is valid
   ("must it?"), which negates the goal and leaves the hypotheses
   standing. Both encode with the arithmetic [IntGen] encoder, falling
   back to [Bv64Gen] only on an operator [IntGen] cannot express.
   UNKNOWN maps to [false] for both, the conservative reading.

   Predicate inlining, cross-thread stripping and the instantiation of
   every governing declaration all happen inside [Formula], so nothing
   here has to remember them. *)

let solve_with_fallback ?(timeout : int option = None)
    ?(logic : string option = None) (f : Formula.t) :
    (Solver.t, string) Result.t =
  let timeout = Option.value ~default:0 timeout in
  let prefer_bv =
    match logic with Some l -> String.ends_with ~suffix:"BV" l | None -> false
  in
  if prefer_bv then Bv64Gen.solve ~timeout f
  else
    try IntGen.solve ~timeout f
    with Not_implemented _ -> Bv64Gen.solve ~timeout f

let is_possible ?(timeout : int option = None) ?(logic : string option = None)
    (f : Formula.t) : bool =
  match solve_with_fallback ~timeout ~logic f with
  | Ok (Solver.Sat _) -> true
  | _ -> false

let is_unsat ?(timeout : int option = None) ?(logic : string option = None)
    (f : Formula.t) : bool =
  match solve_with_fallback ~timeout ~logic f with
  | Ok Solver.Unsat -> true
  | _ -> false

let is_always_true ?(timeout : int option = None) ?(logic : string option = None)
    (f : Formula.t) : bool =
  is_unsat ~timeout ~logic (Formula.negate_goal f)

(* A solver that keeps one asserted [base] across many queries: the base
   is asserted once, then each [is_possible] / [is_always_true] pushes its
   goal, checks, and pops. Same [IntGen]-first / [Bv64]-fallback policy as
   the one-shot checks; on an unencodable operator the whole
   [with_assertion] closure is replayed under [Bv64], so the push/pop
   stack is never left unbalanced and no solver handle escapes. *)
module CachedSolver = struct
  type t = {
    ctx : Z3.context;
    solver : Z3.Solver.solver;
    b_to_expr : Z3.context -> Formula.t -> Z3.Expr.expr;
  }

  let query (t : t) (delta : Formula.t) : (Solver.t, string) Result.t =
    Z3.Solver.push t.solver;
    Z3.Solver.add t.solver [ t.b_to_expr t.ctx delta ];
    let r = Solver.run t.solver in
    Z3.Solver.pop t.solver 1;
    r

  let is_possible (t : t) (f : Formula.t) : bool =
    match query t f with Ok (Solver.Sat _) -> true | _ -> false

  let is_always_true (t : t) (f : Formula.t) : bool =
    match query t (Formula.negate_goal f) with Ok Solver.Unsat -> true | _ -> false

  let with_assertion ?(timeout : int option = None)
      ?(logic : string option = None) (base : Formula.t) (f : t -> 'a) : 'a =
    let args =
      match timeout with Some t -> [ ("timeout", string_of_int t) ] | None -> []
    in
    let prefer_bv =
      match logic with Some l -> String.ends_with ~suffix:"BV" l | None -> false
    in
    let run (b_to_expr : Z3.context -> Formula.t -> Z3.Expr.expr) : 'a =
      let ctx = Z3.mk_context args in
      let solver = Z3.Solver.mk_solver ctx None in
      Z3.Solver.add solver [ b_to_expr ctx base ];
      let t = { ctx; solver; b_to_expr } in
      Fun.protect ~finally:(fun () -> Z3.Solver.reset solver) (fun () -> f t)
    in
    if prefer_bv then run Bv64Gen.b_to_expr
    else try run IntGen.b_to_expr with Not_implemented _ -> run Bv64Gen.b_to_expr
end
