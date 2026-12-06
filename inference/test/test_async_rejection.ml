open Inference
open Protocols

let kernel ?(attribute = D_lang.KernelAttr.Default) name code : D_lang.Kernel.t
    =
  {
    id = Imp.Function_id.make ~name ~ty:"void ()" ();
    decl_id = None;
    code;
    type_params = [];
    template_args = [];
    params = [];
    attribute;
    returns_location = false;
  }

let asm template : D_lang.Stmt.t =
  AsmStmt
    {
      asm_string = template;
      is_volatile = true;
      outputs = [];
      inputs = [];
      clobbers = [ "memory" ];
      loc = None;
    }

let call name args : D_lang.Stmt.t =
  let func =
    D_lang.Expr.Ident
      (Decl_expr.from_name ~ty:(Ty.of_c_string "void ()")
         ~kind:Decl_expr.Kind.Function (Variable.from_name name))
  in
  SExpr (CallExpr { func; args; ty = J_type.void })

let lower ?only_kernel program =
  Protocol_parser.Silent.d_program_to_proto ?only_kernel (Gv_parser.make ())
    program

let expect_rejected name parsed =
  Alcotest.(check bool)
    "no synchronous projection for selected kernel" false
    (List.exists
       (fun k -> Protocols.Kernel.name k = name)
       parsed.Protocol_parser.kernels);
  let rejected =
    List.find_opt
      (fun (r : Imp.Rejected_kernel.t) -> r.kernel = name)
      parsed.rejected
  in
  match rejected with
  | Some { reason = Imp.Rejected_kernel.Reason.UnsupportedAsyncAsm _; _ } -> ()
  | Some r -> Alcotest.fail (Imp.Rejected_kernel.to_string r)
  | None -> Alcotest.fail "async kernel was not explicitly rejected"

let direct () =
  List.iter
    (fun template ->
      lower [ D_lang.Def.Kernel (kernel "async_kernel" (asm template)) ]
      |> expect_rejected "async_kernel")
    [
      "cp.async.commit_group;";
      "cp.async.wait_group 0;";
      "cp.async.bulk.shared::cta.global.mbarrier::complete_tx::bytes;";
      "wgmma.mma_async.sync.aligned;";
      "mbarrier.arrive.expect_tx;";
      "tcgen05.mma;";
    ]

let helper () =
  lower
    [
      D_lang.Def.Kernel
        (kernel ~attribute:D_lang.KernelAttr.Auxiliary "async_helper"
           (asm "cp.async.commit_group;"));
      D_lang.Def.Kernel (kernel "caller" (call "async_helper" []));
    ]
  |> expect_rejected "caller"

let selected_synchronous () =
  let parsed =
    lower ~only_kernel:"ordinary"
      [
        D_lang.Def.Kernel
          (kernel "unselected_async" (asm "cp.async.wait_group 0;"));
        D_lang.Def.Kernel (kernel "ordinary" D_lang.Stmt.Skip);
      ]
  in
  Alcotest.(check int)
    "selected ordinary protocol retained" 1
    (List.length parsed.kernels);
  Alcotest.(check string)
    "selected name" "ordinary"
    (Protocols.Kernel.name (List.hd parsed.kernels));
  Alcotest.(check int)
    "unselected async does not reject selected kernel" 0
    (List.length parsed.rejected)

let subgroup () =
  let target_config =
    Subgroup_matrix.Target_config.subgroup_size_exn 32
    |> Subgroup_matrix.Target_config.cuda_x_contiguous
  in
  let body =
    D_lang.Stmt.from_list [ call "__syncwarp" []; asm "cp.async.commit_group;" ]
  in
  match
    Subgroup_source.route_program ~target_config
      [ D_lang.Def.Kernel (kernel "warp_async" body) ]
  with
  | Error (Subgroup_source.Unsupported_expression { context; _ })
    when Stage0.Common.contains ~substring:"async assembly" context ->
      ()
  | Error error -> Alcotest.fail (Subgroup_source.error_to_string error)
  | Ok _ -> Alcotest.fail "subgroup analysis silently dropped async assembly"

let () =
  Alcotest.run "legacy async erasure rejection"
    [
      ( "source",
        [
          Alcotest.test_case "direct unsupported effects" `Quick direct;
          Alcotest.test_case "helper rejection propagation" `Quick helper;
          Alcotest.test_case "selected synchronous isolation" `Quick
            selected_synchronous;
          Alcotest.test_case "subgroup erasure guard" `Quick subgroup;
        ] );
    ]
