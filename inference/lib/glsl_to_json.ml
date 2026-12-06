open Stage0

(* Run glsl-to-json (built from glsl-to-json/ against the pinned
   third_party/glslang) and parse its output. *)
let glsl_to_json_res ?(exe = "glsl-to-json") ?(macros = []) ?(includes = [])
    (fname : string) : (Yojson.Basic.t, int * string) Result.t =
  let args =
    List.map (fun m -> "-D" ^ m) macros
    @ List.map (fun i -> "-I" ^ i) includes
    @ [ fname ]
  in
  let cmd = Filename.quote_command exe args in
  let r, j =
    Unix.open_process_in cmd
    |> Subprocess.with_process_in (fun ic ->
        try Ok (Yojson.Basic.from_channel ic)
        with Yojson.Json_error e -> Error e)
  in
  match (r, j) with
  | Unix.WEXITED 0, Ok j -> Ok j
  | Unix.WEXITED n, Ok _ ->
      Error (n, "Expecting exit status 0, but got " ^ string_of_int n)
  | Unix.WEXITED n, Error e -> Error (n, "Error parsing output: " ^ e)
  | _, Error e -> Error (1, e)
  | _, _ -> Error (1, "Unknown error")

let glsl_to_json ?(exe = "glsl-to-json") ?(macros = []) ?(includes = [])
    ?(on_error = exit) (fname : string) : Yojson.Basic.t =
  match glsl_to_json_res ~exe ~macros ~includes fname with
  | Ok x -> x
  | Error (r, m) ->
      prerr_endline ("glsl-to-json: " ^ m);
      on_error r
