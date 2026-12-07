(* glslang's typed AST of a GLSL compute shader, as glsl-to-json prints it.

   The constructors mirror glslang's node classes and keep its operator names
   (EOpAdd, EOpIndexDirectStruct, ...); G_to_w gives them meaning. *)
open Stage0

module Qualifier = struct
  type t = {
    storage : string;
    builtin : string option;
    set : int option;
    binding : int option;
    push_constant : bool;
    readonly : bool;
    writeonly : bool;
    spec_constant : bool;
    spec_id : int option;
  }
end

module Type = struct
  type t = {
    basic : string;
    vector : int;
    matrix : (int * int) option;
    array : int list;  (** outermost first; 0 is unsized *)
    fields : field list;
    sampler : sampler option;
    coopmat : coopmat option;
        (** a cooperative matrix; [basic] is the component type *)
    qualifier : Qualifier.t;
  }

  (* Rows and columns; absent for an NV matrix or a size given by a
     specialization constant. *)
  and coopmat = { rows : int option; columns : int option }

  and field = { name : string; ty : t }

  and sampler = {
    dim : string;
    arrayed : bool;
    image : bool;
    texture : bool;
  }

  let is_array (t : t) : bool = t.array <> []
  let is_scalar (t : t) : bool = t.array = [] && t.vector <= 1 && t.matrix = None
  let is_block (t : t) : bool = t.basic = "block"
  let element (t : t) : t = { t with array = (match t.array with _ :: l -> l | [] -> []) }
end

type value = Int of int | Float of float | Bool of bool | Null

type node =
  | Symbol of {
      name : string;
      id : int;
      ty : Type.t;
      values : value list;
      spec_value : node option;  (* a specialization-constant expression *)
      loc : Location.t;
    }
  | Constant of { ty : Type.t; values : value list; loc : Location.t }
  | Binary of { op : string; ty : Type.t; left : node; right : node; loc : Location.t }
  | Unary of { op : string; ty : Type.t; operand : node; loc : Location.t }
  | Aggregate of {
      op : string;
      ty : Type.t;
      name : string option;
      user_defined : bool;
      args : node list;
      loc : Location.t;
    }
  | Selection of {
      ty : Type.t;
      cond : node;
      then_ : node option;
      else_ : node option;
      loc : Location.t;
    }
  | Loop of {
      test_first : bool;
      cond : node option;
      body : node option;
      incr : node option;
      loc : Location.t;
    }
  | Branch of { op : string; expr : node option; loc : Location.t }
  | Switch of { cond : node; body : node; loc : Location.t }
  | Unknown of Location.t

type t = {
  version : int;
  local_size : int list;
  local_size_spec_id : int option list;
  root : node;
}

let loc_of : node -> Location.t = function
  | Symbol { loc; _ }
  | Constant { loc; _ }
  | Binary { loc; _ }
  | Unary { loc; _ }
  | Aggregate { loc; _ }
  | Selection { loc; _ }
  | Loop { loc; _ }
  | Branch { loc; _ }
  | Switch { loc; _ }
  | Unknown loc ->
      loc

let type_of : node -> Type.t option = function
  | Symbol { ty; _ }
  | Constant { ty; _ }
  | Binary { ty; _ }
  | Unary { ty; _ }
  | Aggregate { ty; _ }
  | Selection { ty; _ } ->
      Some ty
  | Loop _ | Branch _ | Switch _ | Unknown _ -> None

exception Malformed of string

module J = Yojson.Basic.Util

let field (k : string) (j : Yojson.Basic.t) : Yojson.Basic.t =
  match j with
  | `Assoc l -> ( try List.assoc k l with Not_found -> `Null)
  | _ -> raise (Malformed ("expected an object with field " ^ k))

let int_opt (j : Yojson.Basic.t) : int option =
  match j with `Int i -> Some i | _ -> None

let bool_field (k : string) (j : Yojson.Basic.t) : bool =
  match field k j with `Bool b -> b | _ -> false

let string_field (k : string) (j : Yojson.Basic.t) : string =
  match field k j with
  | `String s -> s
  | _ -> raise (Malformed ("expected a string field " ^ k))

let parse_loc (j : Yojson.Basic.t) : Location.t =
  let l = field "loc" j in
  let line = Option.value ~default:1 (int_opt (field "line" l)) in
  let col = Option.value ~default:1 (int_opt (field "col" l)) in
  let filename = match field "file" l with `String s -> s | _ -> "" in
  Location.make ~filename
    ~line:(Index.from_base1 (max line 1))
    ~interval:(Interval.from_start (Index.from_base1 (max col 1)))

let parse_qualifier (j : Yojson.Basic.t) : Qualifier.t =
  let str k = match field k j with `String s -> Some s | _ -> None in
  {
    storage = Option.value ~default:"temp" (str "storage");
    builtin = str "builtin";
    set = int_opt (field "set" j);
    binding = int_opt (field "binding" j);
    push_constant = bool_field "push_constant" j;
    readonly = bool_field "readonly" j;
    writeonly = bool_field "writeonly" j;
    spec_constant = bool_field "spec_constant" j;
    spec_id = int_opt (field "spec_id" j);
  }

let rec parse_type (j : Yojson.Basic.t) : Type.t =
  let ints k = match field k j with `List l -> List.filter_map int_opt l | _ -> [] in
  {
    basic = string_field "basic" j;
    vector = Option.value ~default:1 (int_opt (field "vector" j));
    matrix = (match ints "matrix" with [ c; r ] -> Some (c, r) | _ -> None);
    array = ints "array";
    fields =
      (match field "fields" j with
      | `List l ->
          List.map (fun f -> { Type.name = string_field "name" f; ty = parse_type (field "type" f) }) l
      | _ -> []);
    sampler =
      (match field "sampler" j with
      | `Assoc _ as s ->
          Some
            {
              dim = string_field "dim" s;
              arrayed = bool_field "arrayed" s;
              image = bool_field "image" s;
              texture = bool_field "texture" s;
            }
      | _ -> None);
    coopmat =
      (match field "coopmat" j with
      | `Assoc _ as c -> Some { rows = int_opt (field "rows" c); columns = int_opt (field "columns" c) }
      | _ -> None);
    qualifier = parse_qualifier (field "qualifier" j);
  }

let parse_values (j : Yojson.Basic.t) : value list =
  match field "values" j with
  | `List l ->
      List.map
        (function
          | `Int i -> Int i
          | `Float f -> Float f
          | `Bool b -> Bool b
          | _ -> Null)
        l
  | _ -> []

let rec parse_node (j : Yojson.Basic.t) : node =
  let loc = parse_loc j in
  let child k = parse_node (field k j) in
  let child_opt k = match field k j with `Null -> None | c -> Some (parse_node c) in
  match string_field "node" j with
  | "symbol" ->
      Symbol
        {
          name = string_field "name" j;
          id = Option.value ~default:0 (int_opt (field "id" j));
          ty = parse_type (field "type" j);
          values = parse_values j;
          spec_value = child_opt "spec_value";
          loc;
        }
  | "constant" -> Constant { ty = parse_type (field "type" j); values = parse_values j; loc }
  | "binary" ->
      Binary
        {
          op = string_field "op" j;
          ty = parse_type (field "type" j);
          left = child "left";
          right = child "right";
          loc;
        }
  | "unary" ->
      Unary
        { op = string_field "op" j; ty = parse_type (field "type" j); operand = child "operand"; loc }
  | "aggregate" ->
      Aggregate
        {
          op = string_field "op" j;
          ty = parse_type (field "type" j);
          name = (match field "name" j with `String s -> Some s | _ -> None);
          user_defined = bool_field "user_defined" j;
          args = (match field "args" j with `List l -> List.map parse_node l | _ -> []);
          loc;
        }
  | "selection" ->
      Selection
        {
          ty = parse_type (field "type" j);
          cond = child "cond";
          then_ = child_opt "then";
          else_ = child_opt "else";
          loc;
        }
  | "loop" ->
      Loop
        {
          test_first = bool_field "test_first" j;
          cond = child_opt "cond";
          body = child_opt "body";
          incr = child_opt "incr";
          loc;
        }
  | "branch" -> Branch { op = string_field "op" j; expr = child_opt "expr"; loc }
  | "switch" -> Switch { cond = child "cond"; body = child "body"; loc }
  | _ -> Unknown loc

let parse (j : Yojson.Basic.t) : (t, string) result =
  try
    if string_field "kind" j <> "GlslTranslationUnit" then
      Error "not a glsl-to-json translation unit"
    else
      let list k f = match field k j with `List l -> List.map f l | _ -> [] in
      Ok
        {
          version = Option.value ~default:450 (int_opt (field "version" j));
          local_size = list "local_size" (fun v -> Option.value ~default:1 (int_opt v));
          local_size_spec_id = list "local_size_spec_id" int_opt;
          root = parse_node (field "root" j);
        }
  with
  | Malformed m -> Error m
  | J.Type_error (m, _) -> Error m
