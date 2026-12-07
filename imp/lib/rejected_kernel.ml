module Location = Stage0.Location

module Reason = struct
  type t =
    | RecursiveCall of { path : string list }
    | UndefinedKernel of { path : string list }
    | UnnamedRegion of { location : Location.t; region : string }
    | WriteThroughCall of { location : Location.t }
    | UnnamedStoreTarget of { location : Location.t }
    | UnsupportedStatement of { location : Location.t; what : string }
    | UnsupportedAsyncAsm of { location : Location.t option; template : string }

  let to_string : t -> string = function
    | RecursiveCall _ -> "recursive calls are unsupported"
    | UndefinedKernel _ ->
        "called a function that cannot be analyzed (missing function body)"
    | UnnamedRegion _ -> "unsupported field access"
    | WriteThroughCall _ -> "unsupported assignment target"
    | UnnamedStoreTarget _ -> "unsupported assignment target"
    | UnsupportedStatement { what; _ } -> "unsupported " ^ what
    | UnsupportedAsyncAsm _ -> "async assembly requires lifetime-aware analysis"

  let hint : t -> string option = function
    | RecursiveCall { path } ->
        Some ("Call cycle is " ^ String.concat " -> " path ^ ".")
    | UndefinedKernel { path } ->
        Some
          ("Reached through " ^ String.concat " -> " path
         ^ ". Consider including the definition by analyzing several files at \
            once, or pass --opaque-calls=skip-all to ignore every such call.")
    | UnnamedRegion { region; _ } ->
        Some
          ("The memory " ^ region
         ^ " is reached from an array faial knows, and faial cannot say which \
            region it is. Analyzing the kernel without it would answer for a \
            program with that access missing.")
    | WriteThroughCall _ ->
        Some
          "Assigning to what a function returns needs the location it returns, \
           and a function is analyzed for the value it returns. Assign through \
           the pointer or the array itself."
    | UnnamedStoreTarget _ ->
        Some
          "The store goes to a member of an address that faial cannot name, \
           such as a choice between two pointers. Analyzing the kernel without \
           it would answer for a program with that store missing. Store \
           through a named pointer or array."
    | UnsupportedStatement _ ->
        Some
          "Analyzing the kernel without modeling this statement would answer \
           for a different program."
    | UnsupportedAsyncAsm { template; _ } ->
        Some
          ("The ordinary protocol cannot discard the outstanding effects of "
         ^ template
         ^ ". Use the admitted Faial async source route; unsupported async \
            instructions remain Unknown.")

  let label : t -> string = function
    | RecursiveCall _ -> "recursive-call"
    | UndefinedKernel _ -> "undefined-kernel"
    | UnnamedRegion _ -> "unnamed-region"
    | WriteThroughCall _ -> "write-through-call"
    | UnnamedStoreTarget _ -> "unnamed-store-target"
    | UnsupportedStatement _ -> "unsupported-statement"
    | UnsupportedAsyncAsm _ -> "unsupported-async-asm"

  let path : t -> string list = function
    | RecursiveCall { path } | UndefinedKernel { path } -> path
    | UnnamedRegion _ | WriteThroughCall _ | UnnamedStoreTarget _ | UnsupportedStatement _
    | UnsupportedAsyncAsm _ -> []

  let location : t -> Location.t option = function
    | RecursiveCall _ | UndefinedKernel _ -> None
    | UnnamedRegion { location; _ } | WriteThroughCall { location } | UnnamedStoreTarget { location }
    | UnsupportedStatement { location; _ } ->
        Some location
    | UnsupportedAsyncAsm { location; _ } -> location
end

type t = { kernel : string; reason : Reason.t }

let make ~(kernel : string) ~(reason : Reason.t) : t = { kernel; reason }

let to_string (r : t) : string =
  "kernel '" ^ r.kernel ^ "' is unsupported: " ^ Reason.to_string r.reason

let to_json (r : t) : Yojson.Basic.t =
  `Assoc
    ([
       ("kernel_name", `String r.kernel);
       ("reason", `String (Reason.label r.reason));
       ( "path",
         `List (Reason.path r.reason |> List.map (fun (x : string) -> `String x))
       );
     ]
    @
    match Reason.location r.reason with
    | Some l -> [ ("location", Location.to_json l) ]
    | None -> [])
