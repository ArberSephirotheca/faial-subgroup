open Stage0
open Protocols

type imp_kernel = Imp.Kernel.t
type proto_kernel = Protocols.Kernel.t

type 'a t = {
  options : Gv_parser.t;
  kernels : 'a list;
  rejected : Imp.Rejected_kernel.t list;
}

module Make (L : Logger.Logger) = struct
  module D = D_to_imp.Make (L)

  let imp_of_d_program ?(ignore_asserts = false)
      ?(opaque_calls = Opaque_call_policy.default) ?(warp_sites = false)
      (options : Gv_parser.t) (program : D_lang.Program.t) : imp_kernel t =
    (* The subgroup route names same-named kernels in the same way, from
       the same program, so the two routes agree on each kernel's name. *)
    let program, _ =
      D_lang.uniquify_global_kernel_names
        ~launch_wrappers:Stage0.Common.StringSet.empty program
    in
    let kernels =
      Phase_timer.measure "inference/d-to-imp" (fun () ->
          D.parse_program ~policy:opaque_calls ~warp_escapes:warp_sites program)
    in
    let kernels =
      if ignore_asserts then List.map Imp.Kernel.remove_global_asserts kernels
      else kernels
    in
    { options; kernels; rejected = [] }

  let proto_of_imp ?(only_globals = true) ?(rules = Imp.Idiom_rewrite.all)
      ?infer_cond_bound ?only_kernel (parsed : imp_kernel t) : proto_kernel t =
    let compiled, rejected =
      Phase_timer.measure "inference/imp-to-proto" (fun () ->
          Imp.Compiler.compile_all ~rules ?infer_cond_bound ?only_kernel parsed.kernels)
    in
    let global_names =
      parsed.kernels
      |> List.filter Imp.Kernel.is_global
      |> List.map Imp.Kernel.name |> Common.StringSet.of_list
    in
    {
      parsed with
      kernels =
        compiled
        |> List.filter (fun k ->
            (not only_globals) || (only_globals && Protocols.Kernel.is_global k));
      rejected =
        parsed.rejected @ rejected
        |> List.filter (fun (r : Imp.Rejected_kernel.t) ->
            (not only_globals) || Common.StringSet.mem r.kernel global_names);
    }

  let d_program_to_proto ?(ignore_asserts = false)
      ?(opaque_calls = Opaque_call_policy.default) ?(only_globals = true)
      ?(rules = Imp.Idiom_rewrite.all) ?infer_cond_bound ?only_kernel
      ?(warp_barriers = false) ?(warp_sites = false) (options : Gv_parser.t)
      (program : D_lang.Program.t) : proto_kernel t =
    let program =
      if warp_barriers || warp_sites then
        D_to_imp.mark_warp_barriers ~sites:warp_sites program
      else program
    in
    imp_of_d_program ~ignore_asserts ~opaque_calls ~warp_sites options program
    |> proto_of_imp ~only_globals ~rules ?infer_cond_bound ?only_kernel

  (* Shared JSON-to-Imp pipeline used by both [cu_to_imp] (live cu-to-json
     subprocess) and [cjson_to_imp] (cached cu-to-json output on disk). *)
  let imp_of_json ?(block_dim = None) ?(grid_dim = None)
      ?(ignore_asserts = false) ?(assume_launch = false) ?(exit_status = 2)
      ?(opaque_calls = Opaque_call_policy.default) (options : Gv_parser.t)
      (j : Yojson.Basic.t) : imp_kernel t =
    (* Override block_dim/grid_dim if they user provided *)
    let options =
      {
        options with
        block_dim =
          (match block_dim with Some b -> b | None -> options.block_dim);
        grid_dim =
          (match grid_dim with Some g -> g | None -> options.grid_dim);
      }
    in
    match
      Phase_timer.measure "inference/c-lang" (fun () -> C_lang.Program.parse j)
    with
    | Ok k1 ->
        let synth =
          if assume_launch then Synthesise_launches.rewrite_program else Fun.id
        in
        let d_ast =
          Phase_timer.measure "inference/d-lang" (fun () ->
              k1 |> D_lang.rewrite_program |> synth)
        in
        imp_of_d_program ~ignore_asserts ~opaque_calls options d_ast
    | Error e ->
        Rjson.print_error e;
        exit exit_status

  let cu_to_imp ?(abort_on_parsing_failure = true) ?(block_dim = None)
      ?(grid_dim = None) ?(includes = []) ?(macros = []) ?(exit_status = 2)
      ?(cu_to_json = "cu-to-json") ?(ignore_asserts = false)
      ?(assume_launch = false) ?(launch_params = false) ?(cbor = false)
      ?(opaque_calls = Opaque_call_policy.default) ?(extra_files = [])
      (fname : string) : imp_kernel t =
    (* [Cu_to_json.cu_to_json] internally records "inference/cu-to-json"
       (subprocess + pipe read) and either "inference/yojson-parse" or
       "inference/cbor-decode" depending on the wire format. *)
    let j =
      Cu_to_json.cu_to_json
        ~ignore_fail:(not abort_on_parsing_failure)
        ~on_error:(fun _ -> exit exit_status)
        ~includes ~macros ~exe:cu_to_json ~launch_params ~cbor
        (fname :: extra_files)
    in
    let options : Gv_parser.t =
      match Gv_parser.parse fname with
      | Some gv ->
          Logger.Colors.info (fun () ->
              "Found GPUVerify args in source file: " ^ Gv_parser.to_string gv);
          gv
      | None -> Gv_parser.make ()
    in
    imp_of_json ~block_dim ~grid_dim ~ignore_asserts ~assume_launch ~exit_status
      ~opaque_calls options j

  (* Loads a cached cu-to-json output (.cjson). [Gv_parser] is intentionally
     skipped — the source file's // args: header isn't reachable from the
     cache path, so block/grid/etc. must come from CLI flags. *)
  let cjson_to_imp ?(block_dim = None) ?(grid_dim = None)
      ?(ignore_asserts = false) ?(assume_launch = false) ?(exit_status = 2)
      ?(opaque_calls = Opaque_call_policy.default) (fname : string) :
      imp_kernel t =
    (* Mirror the cu-to-json split: time the read separately from the
       Yojson parse. The "inference/yojson-parse" label is shared with
       the cu-to-json path so dataset sweeps can compare like-for-like. *)
    let raw =
      Phase_timer.measure "inference/cjson-load" (fun () ->
          try In_channel.with_open_text fname In_channel.input_all
          with Sys_error e ->
            prerr_endline ("cjson: " ^ e);
            exit exit_status)
    in
    let j =
      Phase_timer.measure "inference/yojson-parse" (fun () ->
          try Yojson.Basic.from_string raw
          with Yojson.Json_error e ->
            prerr_endline ("cjson: invalid JSON in " ^ fname ^ ": " ^ e);
            exit exit_status)
    in
    imp_of_json ~block_dim ~grid_dim ~ignore_asserts ~assume_launch ~exit_status
      ~opaque_calls (Gv_parser.make ()) j

  (* The WGSL and GLSL front ends both produce a W_lang program. An entry
     point's workgroup size is the launch's block size unless the user gave
     --block-dim or the size is not fixed by the shader. *)
  let w_program_to_imp ?(fixed_workgroup_size = true) ~block_dim ~grid_dim
      ~ignore_asserts (p : W_lang.Program.t) : imp_kernel t =
    let options : Gv_parser.t = Gv_parser.make () in
    let entry_sizes =
      List.filter_map
        (function W_lang.ProgramEntry.EntryPoint e -> Some e.workgroup_size | _ -> None)
        p
    in
    let options =
      {
        options with
        block_dim =
          (match (block_dim, entry_sizes) with
          | Some b, _ -> b
          | None, [ size ] when fixed_workgroup_size -> size
          | None, _ -> options.block_dim);
        grid_dim =
          (match grid_dim with Some g -> g | None -> options.grid_dim);
      }
    in
    let kernels =
      Phase_timer.measure "inference/w-to-imp" (fun () -> W_to_imp.translate p)
    in
    let kernels =
      if ignore_asserts then List.map Imp.Kernel.remove_global_asserts kernels
      else kernels
    in
    { options; kernels; rejected = [] }

  let wgsl_to_imp ?(block_dim = None) ?(grid_dim = None) ?(exit_status = 2)
      ?(wgsl_to_json = "wgsl-to-json") ?(ignore_asserts = false)
      (fname : string) : imp_kernel t =
    let j =
      Phase_timer.measure "inference/wgsl-to-json" (fun () ->
          Wgsl_to_json.wgsl_to_json
            ~on_error:(fun _ -> exit exit_status)
            ~exe:wgsl_to_json fname)
    in
    match
      Phase_timer.measure "inference/w-lang" (fun () -> W_lang.Program.parse j)
    with
    | Ok p -> w_program_to_imp ~block_dim ~grid_dim ~ignore_asserts p
    | Error e ->
        Rjson.print_error e;
        exit exit_status

  (* A GLSL compute shader as W_lang (G_to_w), and whether it uses a
     subgroup built-in. *)
  type glsl = { unit_ : G_lang.t; program : W_lang.Program.t; uses_subgroup : bool }

  let glsl_to_w ?(exit_status = 2) ?(glsl_to_json = "glsl-to-json")
      ?(macros = []) ?(includes = []) (fname : string) : glsl =
    let j =
      Phase_timer.measure "inference/glsl-to-json" (fun () ->
          Glsl_to_json.glsl_to_json
            ~on_error:(fun _ -> exit exit_status)
            ~exe:glsl_to_json ~macros ~includes fname)
    in
    let unit_and_program =
      Phase_timer.measure "inference/g-lang" (fun () ->
          Result.bind (G_lang.parse j) (fun u ->
              Result.map (fun p -> (u, p)) (G_to_w.translate u)))
    in
    match unit_and_program with
    | Ok (unit_, (program, uses_subgroup)) -> { unit_; program; uses_subgroup }
    | Error e ->
        prerr_endline ("glsl: " ^ e);
        exit exit_status

  let glsl_w_to_imp ?(block_dim = None) ?(grid_dim = None)
      ?(ignore_asserts = false) (g : glsl) : imp_kernel t =
    let u = g.unit_ and p = g.program and uses_subgroup = g.uses_subgroup in
    (* A workgroup size given by specialization constants is chosen at
       pipeline creation, so the entry point fixes no block size; the
       launch facts (--block-dim, its default, or --all-dims) apply. *)
    let spec_sized = List.exists Option.is_some u.local_size_spec_id in
    let parsed =
      w_program_to_imp ~fixed_workgroup_size:(not spec_sized) ~block_dim
        ~grid_dim ~ignore_asserts p
    in
    (* A hardware guarantee, kept under --ignore-asserts. *)
    let parsed =
      if uses_subgroup then
        let axiom =
          Imp.Stmt.Assert (Imp.Assert.make G_to_w.subgroup_axiom Global)
        in
        let kernels =
          List.map
            (fun (k : Imp.Kernel.t) ->
              if Imp.Kernel.is_global k then
                { k with code = Imp.Stmt.Seq (axiom, k.code) }
              else k)
            parsed.kernels
        in
        { parsed with kernels }
      else parsed
    in
    if spec_sized then
      let kernels =
        List.map
          (fun (k : Imp.Kernel.t) ->
            if Imp.Kernel.is_global k then { k with block_dim = None } else k)
          parsed.kernels
      in
      { parsed with kernels }
    else parsed

  let glsl_to_imp ?(block_dim = None) ?(grid_dim = None) ?(exit_status = 2)
      ?(glsl_to_json = "glsl-to-json") ?(ignore_asserts = false) ?(macros = [])
      ?(includes = []) (fname : string) : imp_kernel t =
    glsl_to_w ~exit_status ~glsl_to_json ~macros ~includes fname
    |> glsl_w_to_imp ~block_dim ~grid_dim ~ignore_asserts

  let is_glsl (fname : string) : bool =
    String.ends_with ~suffix:".comp" fname
    || String.ends_with ~suffix:".glsl" fname

  let to_imp ?(abort_on_parsing_failure = true) ?(block_dim = None)
      ?(grid_dim = None) ?(includes = []) ?(macros = []) ?(exit_status = 2)
      ?(cu_to_json = "cu-to-json") ?(wgsl_to_json = "wgsl-to-json")
      ?(ignore_asserts = false) ?(assume_launch = false)
      ?(launch_params = false) ?(cbor = false)
      ?(opaque_calls = Opaque_call_policy.default) ?(extra_files = [])
      (fname : string) : imp_kernel t =
    let single_file (kind : string) : unit =
      if extra_files <> [] then (
        prerr_endline
          ("Several input files are only supported for CUDA sources, not "
         ^ kind ^ ".");
        exit exit_status)
    in
    if String.ends_with ~suffix:".wgsl" fname then (
      single_file "WGSL";
      wgsl_to_imp ~block_dim ~grid_dim ~exit_status ~wgsl_to_json
        ~ignore_asserts fname)
    else if is_glsl fname then (
      single_file "GLSL";
      glsl_to_imp ~block_dim ~grid_dim ~exit_status ~ignore_asserts ~macros
        ~includes fname)
    else if String.ends_with ~suffix:".cjson" fname then (
      single_file "cached cu-to-json output";
      cjson_to_imp ~block_dim ~grid_dim ~exit_status ~ignore_asserts
        ~assume_launch ~opaque_calls fname)
    else
      cu_to_imp ~abort_on_parsing_failure ~block_dim ~grid_dim ~includes ~macros
        ~exit_status ~cu_to_json ~ignore_asserts ~assume_launch ~launch_params
        ~cbor ~opaque_calls ~extra_files fname

  let to_proto ?(abort_on_parsing_failure = true) ?(block_dim = None)
      ?(grid_dim = None) ?(includes = []) ?(exit_status = 2)
      ?(only_globals = true) ?(macros = []) ?(cu_to_json = "cu-to-json")
      ?(ignore_asserts = false) ?(assume_launch = false)
      ?(launch_params = false) ?(cbor = false) ?(rules = Imp.Idiom_rewrite.all)
      ?infer_cond_bound ?(opaque_calls = Opaque_call_policy.default)
      ?(extra_files = []) (fname : string) : proto_kernel t =
    let parsed =
      to_imp ~cu_to_json ~abort_on_parsing_failure ~block_dim ~grid_dim
        ~includes ~exit_status ~macros ~ignore_asserts ~assume_launch
        ~launch_params ~cbor ~opaque_calls ~extra_files fname
    in
    proto_of_imp ~only_globals ~rules ?infer_cond_bound parsed
end

module Default = Make (Logger.Colors)
module Silent = Make (Logger.Silent)
