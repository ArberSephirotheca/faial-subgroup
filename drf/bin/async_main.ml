(* Both supplied protocols and admitted native source use the same typed
   effects, obligation construction and solver route. JSON shape/CLI handling
   here does not interpret an instruction or decide a semantic verdict. *)
let annotate fields = function
  | `Assoc report -> `Assoc (report @ fields)
  | _ -> assert false

let bounded_json channel =
  let buffer = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec read () =
    let n = input channel chunk 0 (Bytes.length chunk) in
    if n <> 0 then (
      if Buffer.length buffer + n > 131072 then
        failwith "Request exceeds 128 KiB";
      Buffer.add_subbytes buffer chunk 0 n;
      read ())
  in
  read ();
  Yojson.Basic.from_string (Buffer.contents buffer)

let supplied ?guarantees ?reachability () =
  Drf.Async_protocol.verify_json ?guarantees ?reachability (bounded_json stdin)
  |> annotate [ ("input_kind", `String "supplied_protocol") ]

let candidate ?guarantees ?reachability path =
  let channel = open_in_bin path in
  let declaration =
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () -> bounded_json channel)
  in
  Drf.Async_contract.verify_json ?guarantees ?reachability ~contract:declaration
    (bounded_json stdin)
  |> annotate [ ("input_kind", `String "supplied_contract_candidate") ]

let cuda ?guarantees ?reachability source_path config_path =
  let config = Yojson.Basic.from_file config_path in
  let kernel =
    match config with
    | `Assoc fields -> (
        match List.assoc_opt "kernel" fields with
        | Some (`String _ as value) -> value
        | _ -> `Null)
    | _ -> `Null
  in
  let origin =
    [
      ("input_kind", `String "cuda_ast");
      ("source_path", `String source_path);
      ("source_config", config);
    ]
  in
  let extraction status =
    ("extraction", `Assoc [ ("status", `String status); ("kernel", kernel) ])
  in
  (* An unsupported extraction is not evidence that a semantic contract is
     missing. Preserve that conservative distinction even for unknown asm. *)
  let lower =
    try
      let source = Yojson.Basic.from_file source_path in
      Inference.Async_source.lower_json ~config ~source
    with Yojson.Json_error reason | Failure reason | Sys_error reason ->
      Error reason
  in
  match lower with
  | Error reason ->
      Drf.Async_protocol.unknown ?guarantees ~category:Extraction_gap reason
      |> annotate (origin @ [ extraction "unsupported" ])
  | Ok (request, metadata) ->
      Drf.Async_protocol.verify_request ?guarantees ?reachability request
      |> annotate
           (origin
           @ [
               extraction "complete_for_declared_subset";
               ("source", metadata);
               ("model", Drf.Async_protocol.request_to_json request);
               ( "analysis_scope",
                 `String
                   "Configured single CTA; admitted extracted memory/protocol \
                    effects, with explicit allocation and integer-domain \
                    premises. No numerical-correctness or compiler-refinement \
                    claim." );
             ])

(* [--guarantees FILE] selects the target guarantees the check may use; see
   Drf.Async_guarantee. Without it every route keeps the default rules.
   [--reachability] adds a per-access reachability report for non-vacuity
   checks; without it reports are unchanged. *)
let guarantee_set path =
  match Drf.Async_guarantee.of_json (Yojson.Basic.from_file path) with
  | Ok set -> set
  | Error reason -> failwith ("Invalid guarantees: " ^ reason)

let () =
  let result =
    try
      let rec options guarantees reachability = function
        | "--guarantees" :: path :: rest when Option.is_none guarantees ->
            options (Some (guarantee_set path)) reachability rest
        | "--reachability" :: rest when not reachability ->
            options guarantees true rest
        | rest -> (guarantees, reachability, rest)
      in
      let guarantees, reachability, args =
        options None false
          (match Array.to_list Sys.argv with _ :: rest -> rest | [] -> [])
      in
      match args with
      | [] -> supplied ?guarantees ~reachability ()
      | [ "--candidate-contract"; path ] ->
          candidate ?guarantees ~reachability path
      | [ "--cuda-json"; source; "--config"; config ] ->
          cuda ?guarantees ~reachability source config
      | _ ->
          Drf.Async_protocol.unknown ?guarantees
            "Usage: faial-async [--guarantees GUARANTEES] [--reachability] \
             [--cuda-json EXPORTED_AST --config CONFIG | --candidate-contract \
             DECLARATION]; with no route arguments read a supplied protocol \
             from stdin"
    with Yojson.Json_error reason | Failure reason | Sys_error reason ->
      Drf.Async_protocol.unknown reason
  in
  (* A response is successful transport even when its semantic verdict is not
     Verified. The Rust-facing CLI owns user-facing 0/1/2 status mapping. *)
  print_endline (Yojson.Basic.to_string result)
