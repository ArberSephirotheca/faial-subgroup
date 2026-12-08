open Inference
open Protocols
module D = D_lang
module A = Async_effect

let ty = Ty.of_c_string
let v = Variable.from_name

let ident ?(ty = J_type.int) ?(kind = Decl_expr.Kind.Var) ?decl_id n =
  D.Expr.Ident { (Decl_expr.from_name ~ty ~kind (v n)) with decl_id }

let num n = D.Expr.IntegerLiteral n

let decl ?(attrs = [ "faial_storage_automatic" ]) t n init =
  D.Decl.make ~ty:(ty t) ~var:(v n) ~init ~attrs

let config =
  `Assoc
    [
      ("schema_version", `Int 1);
      ("kernel", `String "copy");
      ("block_dim", `List [ `Int 2; `Int 1; `Int 1 ]);
      ("grid_dim", `List [ `Int 1; `Int 1; `Int 1 ]);
      ( "parameters",
        `Assoc [ ("N", `Assoc [ ("min", `Int 0); ("max", `Int 1000) ]) ] );
      ("allocations", `Assoc [ ("src", `Assoc [ ("bytes", `String "4*N") ]) ]);
      ("timeout_ms", `Int 1000);
    ]

let kernel ?(attribute = D.KernelAttr.Default) ?decl_id ?(params = []) n code =
  D.Kernel.
    {
      id = Imp.Function_id.make ~name:n ~ty:"void ()" ();
      decl_id;
      code;
      params;
      type_params = [];
      template_args = [];
      attribute;
      returns_location = false;
    }

let param t n =
  D.Param.make
    ~ty_var:(Ty_variable.make ~name:(v n) ~ty:(ty t))
    ~is_used:true ~is_shared:false

let asm text inputs =
  D.Stmt.AsmStmt
    Asm.
      {
        asm_string = text;
        inputs;
        outputs = [];
        clobbers = [ "memory" ];
        is_volatile = true;
        loc = None;
      }

let copy_program ?(commit = true) ?(wait = "cp.async.wait_group 0;")
    ?(suffix = D.Stmt.Skip) () =
  let call =
    D.Expr.CallExpr
      {
        func =
          ident ~kind:Decl_expr.Kind.Function ~decl_id:"cvta"
            "__cvta_generic_to_shared";
        args = [ ident ~ty:(ty "int *") "tile" ];
        ty = ty "unsigned long long";
      }
  in
  let body =
    D.Stmt.from_list
      [
        D.Stmt.DeclStmt
          [
            decl "unsigned int" "shared"
              (Some
                 (D.Init.IExpr
                    (D.Expr.Convert { arg = call; ty = ty "unsigned int" })));
          ];
        asm "cp.async.ca.shared.global [%0], [%1], 4;"
          [
            Asm.{ constr = "r"; expr = ident ~ty:(ty "unsigned int") "shared" };
            Asm.{ constr = "l"; expr = ident ~ty:(ty "int *") "src" };
          ];
        (if commit then asm "cp.async.commit_group;" [] else D.Stmt.Skip);
        asm wait [];
      ]
  in
  let loop =
    D.Stmt.ForStmt
      {
        init =
          Some
            (D.ForInit.Decls
               [ decl "unsigned int" "k" (Some (D.Init.IExpr (num 0))) ]);
        cond =
          Some
            (D.Expr.BinaryOperator
               {
                 opcode = "<";
                 lhs = ident ~ty:(ty "unsigned int") "k";
                 rhs = ident ~ty:(ty "unsigned int") "N";
                 ty = J_type.bool;
               });
        inc =
          D.Stmt.SExpr
            (D.Expr.UnaryOperator
               {
                 opcode = "++";
                 child = ident ~ty:(ty "unsigned int") "k";
                 ty = ty "unsigned int";
               });
        body;
      }
  in
  [
    D.Def.Prototype
      (kernel ~attribute:D.KernelAttr.Auxiliary ~decl_id:"cvta"
         "__cvta_generic_to_shared" D.Stmt.Skip);
    D.Def.Kernel
      (kernel
         ~params:[ param "int *" "src"; param "unsigned int" "N" ]
         "copy"
         (D.Stmt.from_list
            [
              D.Stmt.DeclStmt
                [ decl ~attrs:[ C_lang.c_attr_shared ] "int[4]" "tile" None ];
              loop;
              suffix;
            ]));
  ]

let lower program = Async_source.lower_program ~config program

let require_error = function
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "unsupported source admitted"

let test_ptx () =
  Alcotest.(check bool)
    "copy" true
    (Ptx.classic_async "cp.async.ca.shared.global [%0], [%1], 4;"
    = Some Ptx.Copy4);
  List.iter
    (fun text ->
      Alcotest.(check bool) text true (Ptx.classic_async text = None))
    [
      "cp.async.wait_group 1;";
      "cp.async.wait_group 0; st.global.u32 [%0], 1;";
      "cp.async.ca.shared.global [%0], [%1], 8;";
    ]

let test_lower () =
  match lower (copy_program ()) with
  | Error e -> Alcotest.fail e
  | Ok (r, _) ->
      Alcotest.(check int) "issue plus await" 2 (List.length r.events)

let test_uncommitted () =
  match lower (copy_program ~commit:false ()) with
  | Error e -> Alcotest.fail e
  | Ok (r, _) ->
      Alcotest.(check bool)
        "wait cannot complete an uncommitted issue" false
        (List.exists
           (fun (e : A.event) ->
             match e.operation with A.Await _ -> true | _ -> false)
           r.events)

let test_unsupported_wait () =
  require_error (lower (copy_program ~wait:"cp.async.wait_group 1;" ()))

let test_suffix () =
  require_error
    (lower (copy_program ~suffix:(asm "cp.async.commit_group;" []) ()))

let test_config () =
  let bad =
    match config with
    | `Assoc xs ->
        `Assoc
          (("schema_version", `Int 2) :: List.remove_assoc "schema_version" xs)
    | _ -> assert false
  in
  require_error (Async_source.lower_program ~config:bad (copy_program ()))

let test_helper () =
  let helper =
    D.Stmt.SExpr
      (D.Expr.CallExpr
         {
           func = ident ~kind:Decl_expr.Kind.Function "helper";
           args = [];
           ty = J_type.void;
         })
  in
  require_error (lower (copy_program ~suffix:helper ()))

let test_narrow_condition () =
  let rec narrow = function
    | D.Stmt.ForStmt f ->
        let cond =
          match f.cond with
          | Some (D.Expr.BinaryOperator b) ->
              Some
                (D.Expr.BinaryOperator
                   {
                     b with
                     lhs =
                       D.Expr.Convert { arg = b.lhs; ty = ty "unsigned char" };
                   })
          | _ -> assert false
        in
        D.Stmt.ForStmt { f with cond }
    | D.Stmt.Seq (a, b) -> D.Stmt.Seq (narrow a, narrow b)
    | s -> s
  in
  let program =
    List.map
      (function
        | D.Def.Kernel k -> D.Def.Kernel { k with code = narrow k.code }
        | d -> d)
      (copy_program ())
  in
  require_error (lower program)

let test_thread_index () =
  let reference =
    match
      C_lang.parse_expr
        (`Assoc
           [
             ("id", `String "cuda-thread-idx");
             ("kind", `String "VarDecl");
             ("name", `String "threadIdx");
             ("type", `Assoc [ ("qualType", `String "const uint3") ]);
           ])
    with
    | Ok (C_lang.Expr.Ident v) -> v
    | Ok _ -> Alcotest.fail "not a variable reference"
    | Error e -> Alcotest.fail (Stage0.Rjson.error_to_string e)
  in
  Alcotest.(check bool)
    "existing parser omits variable declaration ID" true
    (reference.decl_id = None);
  let member =
    D.Expr.MemberExpr
      { name = "x"; base = D.Expr.Ident reference; ty = ty "unsigned int" }
  in
  let prefix =
    D.Stmt.DeclStmt [ decl "unsigned int" "lane" (Some (D.Init.IExpr member)) ]
  in
  let body =
    List.map
      (function
        | D.Def.Kernel k ->
            D.Def.Kernel { k with code = D.Stmt.Seq (prefix, k.code) }
        | d -> d)
      (copy_program ())
  in
  let declaration typ =
    D.Def.Declaration
      (decl ~attrs:[ C_lang.c_attr_device ] typ "threadIdx" None)
  in
  (match lower (declaration "const uint3" :: body) with
  | Ok _ -> ()
  | Error e -> Alcotest.fail e);
  require_error (lower (declaration "const int" :: body));
  require_error
    (lower (declaration "const uint3" :: declaration "const uint3" :: body))

let test_normalized_increment () =
  let json =
    `Assoc
      [
        ("kind", `String "UnaryOperator");
        ("opcode", `String "++");
        ("isPostfix", `Bool true);
        ("type", `Assoc [ ("qualType", `String "unsigned int") ]);
        ( "inner",
          `List
            [
              `Assoc
                [
                  ("kind", `String "VarDecl");
                  ("name", `String "k");
                  ("type", `Assoc [ ("qualType", `String "unsigned int") ]);
                ];
            ] );
      ]
  in
  let exp =
    match C_lang.parse_expr json with
    | Ok e -> e
    | Error e -> Alcotest.fail (Stage0.Rjson.error_to_string e)
  in
  let inc = D.rewrite_stmt (C_lang.Stmt.SExpr exp) in
  let rec replace = function
    | D.Stmt.ForStmt f -> D.Stmt.ForStmt { f with inc }
    | D.Stmt.Seq (a, b) -> D.Stmt.Seq (replace a, replace b)
    | s -> s
  in
  let program =
    List.map
      (function
        | D.Def.Kernel k -> D.Def.Kernel { k with code = replace k.code }
        | d -> d)
      (copy_program ())
  in
  match lower program with
  | Ok _ -> ()
  | Error e -> Alcotest.fail (e ^ ": " ^ D.Stmt.to_string inc)

let test_normalized_memory () =
  let cell n typ =
    C_lang.Expr.ArraySubscriptExpr
      {
        lhs = C_lang.Expr.Ident (Decl_expr.from_name ~ty:(ty typ) (v n));
        rhs = C_lang.Expr.IntegerLiteral 0;
        ty = J_type.int;
        location = Stage0.Location.empty;
      }
  in
  let write =
    D.rewrite_stmt
      (C_lang.Stmt.SExpr
         (C_lang.Expr.BinaryOperator
            {
              opcode = "=";
              lhs = cell "src" "int *";
              rhs = cell "tile" "int[4]";
              ty = J_type.int;
            }))
  in
  let rec append = function
    | D.Stmt.ForStmt f ->
        D.Stmt.ForStmt { f with body = D.Stmt.Seq (f.body, write) }
    | D.Stmt.Seq (a, b) -> D.Stmt.Seq (append a, append b)
    | s -> s
  in
  let program =
    List.map
      (function
        | D.Def.Kernel k -> D.Def.Kernel { k with code = append k.code }
        | d -> d)
      (copy_program ())
  in
  match lower program with
  | Ok (r, _) ->
      Alcotest.(check int) "copy/wait/read/write" 4 (List.length r.events)
  | Error e -> Alcotest.fail e

let test_storage_metadata () =
  let parsed storage =
    let fields =
      [
        ("kind", `String "VarDecl");
        ("name", `String "x");
        ("type", `Assoc [ ("qualType", `String "int") ]);
      ]
    in
    let fields =
      match storage with
      | None -> fields
      | Some b -> ("hasLocalStorage", `Bool b) :: fields
    in
    match C_lang.Decl.parse (`Assoc fields) with
    | Ok (Some d) -> d
    | _ -> Alcotest.fail "parse storage declaration"
  in
  let yes = parsed (Some true)
  and no = parsed (Some false)
  and missing = parsed None in
  Alcotest.(check bool)
    "automatic retained" true
    (List.mem "faial_storage_automatic" yes.attrs);
  Alcotest.(check bool)
    "nonautomatic retained" true
    (List.mem "faial_storage_nonautomatic" no.attrs);
  let rejected d =
    try
      Async_source.validate_source_storage (C_lang.Stmt.DeclStmt [ d ]);
      false
    with Async_source.Unsupported _ -> true
  in
  Alcotest.(check bool) "missing rejected" true (rejected missing);
  Alcotest.(check bool) "static rejected" true (rejected no);
  Alcotest.(check bool) "automatic admitted" false (rejected yes);
  let read =
    C_lang.Expr.ArraySubscriptExpr
      {
        lhs = C_lang.Expr.Ident (Decl_expr.from_name ~ty:(ty "int *") (v "src"));
        rhs = C_lang.Expr.IntegerLiteral 0;
        ty = J_type.int;
        location = Stage0.Location.empty;
      }
  in
  let initialized = { no with init = Some (C_lang.Init.IExpr read) } in
  (match
     D.Stmt.first (D.rewrite_stmt (C_lang.Stmt.DeclStmt [ initialized ]))
   with
  | D.Stmt.ReadAccessStmt _ -> ()
  | _ -> Alcotest.fail "expected declaration-erasing read normalization");
  Alcotest.(check bool)
    "initialized static rejected before erasure" true (rejected initialized)

let test_storage_loop () =
  let rec remove = function
    | D.Stmt.ForStmt f ->
        let init =
          match f.init with
          | Some (D.ForInit.Decls ds) ->
              Some
                (D.ForInit.Decls
                   (List.map (fun (d : D.Decl.t) -> { d with attrs = [] }) ds))
          | _ -> assert false
        in
        D.Stmt.ForStmt { f with init }
    | D.Stmt.Seq (a, b) -> D.Stmt.Seq (remove a, remove b)
    | s -> s
  in
  require_error
    (lower
       (List.map
          (function
            | D.Def.Kernel k -> D.Def.Kernel { k with code = remove k.code }
            | d -> d)
          (copy_program ())))

let () =
  Alcotest.run "async native source"
    [
      ( "admission",
        List.map
          (fun (n, f) -> Alcotest.test_case n `Quick f)
          [
            ("strict PTX", test_ptx);
            ("typed source effects", test_lower);
            ("uncommitted wait", test_uncommitted);
            ("unsupported wait", test_unsupported_wait);
            ("full selected body", test_suffix);
            ("config version", test_config);
            ("trailing helper", test_helper);
            ("narrowing induction condition", test_narrow_condition);
            ("parsed CUDA thread index identity", test_thread_index);
            ("parsed and normalized increment", test_normalized_increment);
            ("normalized memory container types", test_normalized_memory);
            ("explicit native storage metadata", test_storage_metadata);
            ("loop storage metadata required", test_storage_loop);
          ] );
    ]
