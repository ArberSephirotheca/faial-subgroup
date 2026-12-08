open Stage0
open Protocols

let list_to_s (f : 'a -> string) (l : 'a list) : string =
  List.map f l |> String.concat ", "

(* The C-AST types are mutually recursive: [c_expr] needs to embed
   [c_stmt] (via [StmtExpr], the GCC statement expression), and
   [c_stmt] embeds [c_expr] in conditions, returns, etc. Defining the
   types here lets us hand them out from the [Expr], [Init], [Decl],
   [ForInit], and [Stmt] modules via the [type t = origin = | C1 ... |
   Cn ...] re-export pattern, so that [Expr.t = c_expr] etc. and
   [Expr.BinaryOperator] / [Stmt.IfStmt] / etc. remain accessible at
   their existing module paths. *)
type c_expr =
  | SizeOfExpr of Ty.t
  | Convert of { arg : c_expr; ty : Ty.t }
  | CXXNewExpr of { arg : c_expr; ty : Ty.t }
  | CXXDeleteExpr of { arg : c_expr; ty : Ty.t }
  | RecoveryExpr of Ty.t
  | CharacterLiteral of int
  | ArraySubscriptExpr of c_array_subscript
  | BinaryOperator of c_binary
  | CallExpr of { func : c_expr; args : c_expr list; ty : Ty.t }
  | ConditionalOperator of {
      cond : c_expr;
      then_expr : c_expr;
      else_expr : c_expr;
      ty : Ty.t;
    }
  | CXXConstructExpr of { args : c_expr list; ty : Ty.t }
  | CXXBoolLiteralExpr of bool
  | Ident of Decl_expr.t
  | CXXOperatorCallExpr of { func : c_expr; args : c_expr list; ty : Ty.t }
  | FloatingLiteral of float
  | IntegerLiteral of int
  | MemberExpr of { name : string; base : c_expr; ty : Ty.t }
  | UnaryOperator of { opcode : string; child : c_expr; ty : Ty.t }
  | UnresolvedLookupExpr of { name : Variable.t; lookups : Lookup.t list }
  (* GCC statement expression [({ s1; s2; ... ; e; })]. The value of
     the expression is [result] (the trailing expression of the inner
     CompoundStmt); [body] holds the prefix statements (typically
     hygiene decls from a macro like [ppcg_min]). The [rewrite_stmtexpr]
     pass hoists [body] into the enclosing statement scope and replaces
     the StmtExpr with [result], so the rest of the pipeline never sees
     this constructor. *)
  | StmtExpr of { body : c_stmt; result : c_expr; ty : Ty.t }
  (* C++ lambda expression [\[captures\](params) { body }]. C_lang
     carries this through unchanged; [D_lang.rewrite_stmt] recognises
     the [auto v = LambdaExpr {...}] singleton-DeclStmt shape and emits
     a structured [LambdaDecl] statement, which [Lift_lambdas] hoists
     into a synthetic [Auxiliary] kernel before [D_to_imp] runs. *)
  | LambdaExpr of {
      captures : (Variable.t * c_expr) list;
      params : Param.t list;
      body : c_stmt;
      ret_ty : Ty.t;
    }
  (* C++11 parameter-pack expansion [pattern...]. Wraps the pattern
     expression and marks "this expression repeats over a parameter
     pack" so downstream stages can distinguish [f(args...)] from
     [f(args)]. The wrapper is otherwise transparent: type and
     traversal delegate to the inner expression. *)
  | PackExpansion of c_expr
  (* Dependent qualified reference inside a templated context, e.g.
     [Traits<T>::value] or [is_same<T, U>::value]. Carries the unqualified
     name and the nested-name-specifier verbatim so analyses can equate
     references by syntactic identity across uses without resolving
     them semantically. *)
  | DependentScopeRef of {
      name : string;
      nested_name_specifier : string option;
      ty : Ty.t;
    }

and c_binary = { opcode : string; lhs : c_expr; rhs : c_expr; ty : Ty.t }

and c_array_subscript = {
  lhs : c_expr;
  rhs : c_expr;
  ty : Ty.t;
  location : Location.t;
}

and c_init =
  | InitListExpr of { ty : Ty.t; args : c_expr list }
  | IExpr of c_expr

and c_decl = {
  var : Variable.t;
  ty : Ty.t;
  init : c_init option;
  attrs : string list;
}

and c_for_init = Decls of c_decl list | Expr of c_expr

and 'a c_if = { cond : c_expr; then_stmt : 'a; else_stmt : 'a }
and 'a c_cond = { cond : c_expr; body : 'a }

and 'a c_for = {
  init : c_for_init option;
  cond : c_expr option;
  inc : 'a;
  body : 'a;
}

and 'a c_case = { case : c_expr; body : 'a }

and c_stmt =
  | Skip
  | BreakStmt
  | GotoStmt
  | ReturnStmt of c_expr option
  | ContinueStmt
  | IfStmt of c_stmt c_if
  | DeclStmt of c_decl list
  | WhileStmt of c_stmt c_cond
  | ForStmt of c_stmt c_for
  | DoStmt of c_stmt c_cond
  | SwitchStmt of c_stmt c_cond
  | DefaultStmt of c_stmt
  | CaseStmt of c_stmt c_case
  | SExpr of c_expr
  | AsmStmt of c_expr Asm.t
  | BarrierOp of {
      op : Barrier_op.t;
      target : c_expr;
      args : c_expr list;
      loc : Location.t option;
    }
  | Seq of c_stmt * c_stmt

(* C++ template argument: the resolved arguments of a specialisation
   like [reduce<float, 128>] (where the JSON carries [type=float] and
   [value=128]) and the explicit-template-args arrays on dependent
   scope references. Mirrors the JSON shapes emitted by clang's
   [JSONNodeDumper], with [TArgExpr] / [TArgPack] requiring mutual
   recursion through [c_expr]. *)
and c_template_argument =
  | TArgType of Ty.t
  | TArgIntegral of int
  | TArgNullArg
  | TArgNullPtr
  | TArgDecl of string
  | TArgExpr of c_expr
  | TArgPack of c_template_argument list
  | TArgTemplate of string
  | TArgTemplateExpansion of string

let c_stmt_seq (s1 : c_stmt) (s2 : c_stmt) : c_stmt =
  if s1 = Skip then s2 else if s2 = Skip then s1 else Seq (s1, s2)

let c_stmt_from_list (l : c_stmt list) : c_stmt =
  List.fold_left c_stmt_seq Skip l

let rec c_expr_to_type : c_expr -> Ty.t = function
  | SizeOfExpr _ -> J_type.int
  | Convert c -> c.ty
  | CXXNewExpr c -> c.ty
  | CXXDeleteExpr c -> c.ty
  | CXXConstructExpr c -> c.ty
  | CharacterLiteral _ -> J_type.char
  | ArraySubscriptExpr a -> a.ty
  | BinaryOperator a -> a.ty
  | ConditionalOperator c -> c.ty
  | CXXBoolLiteralExpr _ -> J_type.bool
  | FloatingLiteral _ -> J_type.float
  | Ident a -> a.ty
  | IntegerLiteral _ -> J_type.int
  | UnaryOperator a -> a.ty
  | CallExpr c -> c.ty
  | CXXOperatorCallExpr a -> a.ty
  | MemberExpr a -> a.ty
  | UnresolvedLookupExpr _ -> J_type.unknown
  | RecoveryExpr ty -> ty
  | StmtExpr e -> e.ty
  | LambdaExpr _ ->
      (* Closure type — opaque from the analyzer's POV before lifting. *)
      J_type.unknown
  | PackExpansion e -> c_expr_to_type e
  | DependentScopeRef d -> d.ty

let fits (dst : Scalar.t) : c_expr -> bool = function
  | IntegerLiteral n -> Scalar.contains n dst
  | _ -> false

let convert (ty : Ty.t) (arg : c_expr) : c_expr =
  match (Ty.to_scalar (c_expr_to_type arg), Ty.to_scalar ty) with
  | Some src, Some dst when Scalar.is_bool dst && not (Scalar.is_bool src) -> (
      match arg with
      | IntegerLiteral n | CharacterLiteral n ->
          IntegerLiteral (if n = 0 then 0 else 1)
      | _ ->
          BinaryOperator
            { opcode = "!="; lhs = arg; rhs = IntegerLiteral 0; ty })
  | Some src, Some dst
    when Scalar.is_int src && Scalar.is_int dst && not (Scalar.equal src dst)
         && not (fits dst arg) ->
      Convert { arg; ty }
  | _ -> arg

(* [convert] drops a pointer cast and keeps its operand. That is right for
   the address as a value and wrong once the address is read through:
   [*(long * )a] touches eight bytes of [a], and the operand alone says
   four. What the access reads survives as the type of the access itself,
   so when that disagrees with what the base steps over, the base is given
   the pointer type the access goes through. It is spelled as adding zero
   at that type, which is the form a cast followed by arithmetic already
   has, so the two reach the lowering as one case.

   Two things are not evidence of a cast. A type that says nothing, which
   is all an uninstantiated template may offer. And two spellings neither
   of which has a width: an elaborated or qualified name against a plain
   one is the same record far more often than it is two records, and with
   no width on either side there would be nothing to rescale by anyway. *)
let view_base ~(view : Ty.t) (base : c_expr) : c_expr =
  match Ty.element (c_expr_to_type base) with
  | Some elem
    when (not (Ty.is_vague elem || Ty.is_vague view))
         && (not (Ty.same_object elem view))
         && (Option.is_some (Ty.width elem) || Option.is_some (Ty.width view))
    ->
      BinaryOperator
        {
          opcode = "+";
          lhs = base;
          rhs = IntegerLiteral 0;
          ty = Ty.make (Ty.Pointer view);
        }
  | _ -> base

let c_expr_compound (ty : Ty.t) (lhs : c_expr) (opcode : string)
    (rhs : c_expr) : c_expr =
  BinaryOperator
    { ty; opcode = "="; lhs; rhs = BinaryOperator { ty; opcode; lhs; rhs } }

(* [i++] is [(i = i + 1) - 1] and [i--] is [(i = i - 1) + 1]: the
   assignment, then the old value. Where the value goes unused (a statement,
   a loop's increment), only the assignment remains, the shape the loop
   inference reads. *)
let rec c_expr_drop_value : c_expr -> c_expr = function
  | BinaryOperator
      { opcode = "+" | "-"; lhs = BinaryOperator { opcode = "="; _ } as a; rhs = IntegerLiteral 1; _ } ->
      a
  | BinaryOperator { opcode = ","; lhs; rhs; ty } ->
      BinaryOperator { opcode = ","; lhs = c_expr_drop_value lhs; rhs = c_expr_drop_value rhs; ty }
  | e -> e

let c_attr (k : string) : string = "__attribute__((" ^ k ^ "))"
let c_attr_shared = c_attr "shared"
let c_attr_global = c_attr "global"
let c_attr_device = c_attr "device"
let c_attr_constant = c_attr "constant"
let c_attr_managed = c_attr "managed"

(* Synthetic tag, not a source attribute: recorded when cu-to-json marks
   a file-scope variable [mutated: false], i.e. it proved the global is
   never written after initialization. The lowering folds the
   initializer of a global only when it carries this tag (or is
   [const]); absence means treat the global as mutable. *)
let c_attr_immutable = c_attr "faial_immutable"
