open Stage0

(* -------- Define the actual tests: ------------- *)

(* GLSL compute shaders go through glsl-to-json, G_to_w, and the WGSL
   pipeline. Exit code 2 marks a shader rejected explicitly. *)
let tests =
  [
    ("drf-saxpy.comp", [], 0);
    ("racy-saxpy.comp", [], 1);
    ("drf-shared-barrier.comp", [], 0);
    ("racy-shared-no-barrier.comp", [], 1);
    (* A fixed local_size is the launch size; --block-dim overrides it. *)
    ("drf-fixed-local-size.comp", [], 0);
    ("drf-fixed-local-size.comp", [ "--block-dim=64" ], 1);
    (* A size from specialization constants is not fixed by the shader:
       the launch facts apply (1024 threads by default). *)
    ("racy-spec-local-size.comp", [], 1);
    ("racy-spec-local-size.comp", [ "--block-dim=32" ], 0);
    ("racy-spec-local-size.comp", [ "--all-dims" ], 1);
    (* Scalar buffer members and scalar shared variables are memory. *)
    ("racy-buffer-scalar-member.comp", [], 1);
    ("racy-shared-scalar.comp", [], 1);
    ("drf-atomic-counter.comp", [], 0);
    ("drf-loop-barrier.comp", [], 0);
    ("racy-loop-missing-barrier.comp", [], 1);
    ("drf-function-call.comp", [], 0);
    ("racy-function-call.comp", [], 1);
    (* A switch becomes a chain of ifs, with fall-through. *)
    ("drf-switch.comp", [], 0);
    ("racy-switch-fallthrough.comp", [], 1);
    ("drf-local-invocation-index.comp", [], 0);
    ("racy-local-invocation-id-x.comp", [], 1);
    (* A do-while body runs before the first test. *)
    ("racy-do-while-first-iteration.comp", [], 1);
    (* A subgroup barrier orders the invocations of one subgroup (equal
       gl_SubgroupID), and only where the whole subgroup reaches it. *)
    ("racy-subgroup-barrier.comp", [], 1);
    ("drf-subgroup-barrier.comp", [ "--assume=gl_SubgroupSize <= 64" ], 0);
    ("drf-subgroup-barrier.comp", [], 1);
    ("racy-subgroup-barrier-divergent.comp", [ "--assume=gl_SubgroupSize <= 64" ], 1);
    ("racy-subgroup-barrier-partial.comp", [ "--assume=gl_SubgroupSize <= 64" ], 1);
    ("drf-subgroup-barrier-uniform-branch.comp", [ "--assume=gl_SubgroupSize <= 64" ], 0);
    (* Every subgroup operation, scalar or vector, of any element type, gives
       an unknown value; none is rejected. *)
    ("drf-subgroup-operations.comp", [], 0);
    ("drf-subgroup-add-vec4.comp", [], 0);
    ("racy-subgroup-broadcast-index.comp", [], 1);
    (* Images and textures are arrays indexed by the coordinate. *)
    ("drf-image-store.comp", [], 0);
    ("racy-image-store-column.comp", [], 1);
    ("drf-texel-fetch-copy.comp", [], 0);
    (* Vectors, structs, and helpers that return them are split into
       scalar leaves. *)
    ("drf-vector-locals.comp", [], 0);
    ("racy-vector-locals.comp", [], 1);
    ("drf-struct-helper.comp", [], 0);
    ("racy-struct-helper.comp", [], 1);
    ("drf-uniform-struct.comp", [], 0);
    (* A run-time index into a run-time-chosen element. *)
    ("drf-nested-runtime-index.comp", [], 0);
    ("racy-nested-runtime-index.comp", [], 1);
    (* A variable assigned in a loop is unknown after the loop. *)
    ("racy-loop-assign.comp", [], 1);
    (* A helper that returns early gives an unknown value. *)
    ("racy-helper-early-return.comp", [], 1);
    ("drf-helper-return-chain.comp", [], 0);
    (* A loop variable declared before the loop has its exit value after it. *)
    ("racy-loop-var-after-loop.comp", [], 1);
    (* Small literal loops with a conditional increment are unrolled
       (ExecuTorch's int8 output tile store). *)
    ("drf-unroll-conditional-increment.comp", [], 0);
    ("drf-unroll-store-helper.comp", [], 0);
    (* A const local computed from a specialization constant is the same in
       every invocation; it was an unknown local per invocation. *)
    ("drf-spec-constant-expression.comp", [], 0);
    (* An out argument is unknown after the call. *)
    ("racy-out-parameter.comp", [], 1);
    (* So is a private global that a helper uses. *)
    ("racy-private-global-helper.comp", [], 1);
    ("drf-private-global.comp", [], 0);
    (* A component of a memory element stands for the whole element. *)
    ("drf-shared-vec4-components.comp", [], 0);
    (* So does a member of an element whose struct is too large to split. *)
    ("drf-large-struct-member.comp", [], 0);
    ("racy-large-struct-member.comp", [], 1);
    ("racy-shared-vec4-component.comp", [], 1);
    (* coopMatStore: one invocation of the subgroup stores each element, so
       a subgroup does not race with itself; tiles that overlap race. *)
    ("drf-coopmat-tiles.comp", [], 0);
    ("racy-coopmat-overlapping-rows.comp", [], 1);
    ("racy-coopmat-same-tile.comp", [], 1);
    ("drf-coopmat-shared-staging.comp", [], 0);
    ("racy-coopmat-missing-barrier.comp", [], 1);
    (* A tile row or column covers its size in bits of array elements. *)
    ("drf-coopmat-packed-column-major.comp", [], 0);
    ("racy-coopmat-packed-stride.comp", [], 1);
    (* A tile size from a specialization constant is rejected. *)
    ("unsupported-coopmat-spec-size.comp", [], 2);
  ]

(* With --subgroup-size, a kernel that reaches a subgroup barrier or
   collective takes the subgroup route (Vulkan target): its report must
   contain the given line. A collective or subgroup barrier that part of a
   subgroup reaches is partial participation (exit 1), whatever the memory
   verdict. *)
let sg = [ "--subgroup-size=32" ]

let subgroup_tests =
  [
    (* A subgroup barrier orders the invocations of one subgroup. *)
    ("drf-subgroup-barrier.comp", sg, 0, "drf_full: drf");
    ("racy-subgroup-barrier.comp", sg, 1, "mem_drf: not_drf");
    ("drf-subgroup-barrier-uniform-branch.comp", sg, 0, "drf_full: drf");
    ("racy-subgroup-barrier-skipped.comp", sg, 1, "mem_drf: not_drf");
    ("racy-subgroup-barrier-skipped.comp", [], 1, "data-race");
    ("racy-subgroup-barrier-divergent.comp", sg, 1, "mem_drf: not_drf");
    ("racy-subgroup-barrier-partial.comp", sg, 1, "mem_drf: not_drf");
    ( "racy-subgroup-barrier-partial.comp", sg, 1,
      "subgroup_barrier control_depth=1 outcome=partial_participation" );
    (* A barrier in a loop sends the memory check to the loop protocol,
       split by gl_SubgroupID. *)
    ("drf-subgroup-barrier-loop.comp", sg, 0, "drf_full: drf");
    ("racy-subgroup-barrier-loop.comp", sg, 1, "mem_drf: not_drf");
    (* Collectives. *)
    ("drf-subgroup-add-vec4.comp", sg, 0, "drf_full: drf");
    ("drf-subgroup-operations.comp", sg, 0, "drf_full: drf");
    ("drf-subgroup-uniform-reduce.comp", sg, 0, "drf_full: drf");
    ("drf-subgroup-shuffle-xor-loop.comp", sg, 0, "drf_full: drf");
    ("partial-subgroup-add-lane-branch.comp", sg, 1, "drf_full: partial_participation");
    ("partial-subgroup-add-lane-branch.comp", [], 0, "is DRF");
    ("partial-subgroup-ballot-after-return.comp", sg, 1, "drf_full: partial_participation");
    ("partial-subgroup-add-lane-loop.comp", sg, 1, "drf_full: partial_participation");
    (* A collective's value is unknown. *)
    ("racy-subgroup-broadcast-index.comp", sg, 1, "mem_drf: not_drf");
    ("racy-subgroup-shuffle-index.comp", sg, 1, "mem_drf: not_drf");
    ("racy-subgroup-shuffle-index.comp", [], 1, "data-race");
    ("alarm-subgroup-shuffle-xor-index.comp", sg, 1, "mem_drf: not_drf");
    (* A kernel without subgroup operations stays on the ordinary route. *)
    ("drf-saxpy.comp", sg, 0, "is DRF");
  ]

let unsupported : Fpath.t list = [] |> List.map (fun x -> Fpath.(v "." / x))

(* ---- Testing-specific code ----- *)

let faial_drf_path : Fpath.t = Files.from_string "../../drf/bin/main.exe"

let faial_drf ?(args = []) (fname : Fpath.t) : Subprocess.t =
  Subprocess.make
    (Fpath.to_string faial_drf_path)
    (args @ [ fname |> Fpath.to_string ])

let all_tests : (string * string list * int * string) list =
  List.map (fun (x, args, status) -> (x, args, status, "")) tests
  @ subgroup_tests

let used_files : Fpath.Set.t =
  all_tests
  (* get just the filenames as paths *)
  |> List.map (fun (x, _, _, _) -> Fpath.(v "." / x))
  (* convert to a set *)
  |> Fpath.Set.of_list

let missed_files (dir : Fpath.t) : Fpath.Set.t =
  let all_cu_files : Fpath.Set.t =
    dir |> Files.read_dir
    |> List.filter (Fpath.has_ext ".comp")
    |> Fpath.Set.of_list
  in
  let unsupported = Fpath.Set.of_list unsupported in
  Fpath.Set.diff (Fpath.Set.diff all_cu_files used_files) unsupported

let check_glsl_to_json () : unit =
  match
    Subprocess.make "glsl-to-json" [ "--version" ] |> Subprocess.check_output
  with
  | Some ver -> print_endline ("Found: " ^ ver)
  | None ->
      print_endline "GLSL-TO-JSON NOT FOUND! Skipping tests related to GLSL.";
      exit 0

let () =
  let open Fpath in
  check_glsl_to_json ();
  let jobs = Parallel.test_jobs () in
  print_endline "Checking examples for DRF:";
  print_endline (Parallel.test_jobs_banner ());
  Stdlib.flush_all ();
  all_tests
  |> Parallel.map ~jobs (fun (filename, args, _, _) ->
         Phase_timer.time_it (fun () ->
             faial_drf ~args (v filename) |> Subprocess.run_split))
  |> List.combine all_tests
  |> List.iter (fun ( (filename, args, expected_status, expected_line),
                      (elapsed, (given : Subprocess.Completed2.t)) ) ->
      let str_args = if args = [] then "" else String.concat " " args ^ " " in
      let bullet =
        match expected_status with
        | 0 -> "DRF:   "
        | 1 -> "RACY:  "
        | 2 -> "PARSE: "
        | _ -> "?:     "
      in
      print_string (bullet ^ "faial-drf " ^ str_args ^ filename);
      let has_line =
        expected_line = ""
        || Common.contains ~substring:expected_line given.stdout
      in
      (if given.status = Unix.WEXITED expected_status && has_line then
         Printf.printf " ✔ %.2fs\n" elapsed
       else
         let exit_code = Subprocess.exit_code given.status |> string_of_int in
         print_endline " ✘";
         print_endline
           "------------------------ OUTPUT ------------------------";
         print_endline given.stdout;
         print_endline given.stderr;
         print_endline
           ("ERROR: Expected return code "
           ^ string_of_int expected_status
           ^ (if expected_line = "" then "" else " and the line \"" ^ expected_line ^ "\"")
           ^ " but got " ^ exit_code);
         exit 1);
      Stdlib.flush_all ());
  unsupported
  |> List.iter (fun f ->
      if not (Files.exists f) then (
        print_endline ("Missing unsupported file: " ^ Fpath.to_string f);
        exit 1)
      else print_endline ("TODO:  " ^ Fpath.to_string f));
  let missed = missed_files (v ".") in
  if not (Fpath.Set.is_empty missed) then (
    let missed =
      missed |> Fpath.Set.to_list |> List.sort Fpath.compare
      |> List.map Fpath.to_string |> String.concat " "
    in
    print_endline "";
    print_endline ("ERROR: The following files are not being checked: " ^ missed);
    exit (-1))
  else ()
