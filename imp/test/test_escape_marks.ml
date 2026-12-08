(* The marks of [return], [break] and [continue] ([Sync.warp_escape]) that
   [Infer_stmt.infer ~escapes:true] leaves for the participation check. *)
open Protocols
open Imp
open Infer_stmt

let var (name : string) : Variable.t = Variable.from_name name
let tid : Infer_exp.t = NExp (Var Variable.tid_x)

(* threadIdx.x == [k]: a condition that the lanes of a warp disagree on. *)
let lane_is (k : int) : Infer_exp.t = BExp (NRel (Eq, tid, NExp (Num k)))

let site : t =
  Sync (Sync.warp_site ~operation:"__shfl_sync" ~full_mask:true ())

(* for (int i = 0; i < 8; i++) [body] *)
let for_ (body : t) : t =
  let i = var "i" in
  For
    {
      init = Decl { var = i; ty = Ty.int; init = Some (NExp (Num 0)) };
      cond = BExp (NRel (Lt Signed, NExp (Var i), NExp (Num 8)));
      inc =
        Assign
          {
            var = i;
            ty = Ty.int;
            data = NExp (Binary (Plus Signed, NExp (Var i), NExp (Num 1)));
          };
      body;
    }

(* The marks of the code, in order. *)
let rec marks : Stmt.t -> string list = function
  | Sync s -> (
      match s.site with
      | Some (Escape (Leave _)) -> [ "leave" ]
      | Some (Escape e) -> [ Sync.escape_to_string e ]
      | Some (Rejoin _) -> [ "rejoin" ]
      | Some (Site _) -> [ "site" ]
      | None -> [])
  | Seq (p, q) | If (_, p, q) -> marks p @ marks q
  | For (_, p) | Star p -> marks p
  | _ -> []

let lower ?(helper = false) ?(escapes = true) (s : t) : string list =
  infer ~helper ~escapes s |> fst |> marks

let check (name : string) (expected : string list) (got : string list) : unit =
  Alcotest.(check (list string)) name expected got

let test_kernel () : unit =
  let early = If (lane_is 0, Return None, Skip) in
  check "a return before a site" [ "return"; "site" ]
    (lower (from_list [ early; site ]));
  check "a return in a block that does more"
    [ "return"; "site" ]
    (lower
       (from_list
          [
            If
              ( lane_is 0,
                Seq (Assign { var = var "x"; ty = Ty.int; data = NExp (Num 1) }, Return None),
                Skip );
            site;
          ]));
  check "a break and a continue in a loop"
    [ "break"; "continue"; "site" ]
    (lower
       (for_
          (from_list
             [ If (lane_is 0, Break, Skip); If (lane_is 1, Continue, Skip); site ])));
  check "the last return is the end, not an escape" [ "site" ]
    (lower (from_list [ site; Return None ]));
  check "no marks for the other protocols" [ "site" ]
    (lower ~escapes:false
       (from_list [ early; for_ (If (lane_is 0, Break, Skip)); site ]))

let test_helper () : unit =
  (* The branches become branches over the code after them: no thread is
     gone from code that the protocol does not put under the condition. *)
  check "a return in a branch of a helper" [ "site" ]
    (lower ~helper:true (from_list [ If (lane_is 0, Return None, Skip); site ]));
  check "a return in a loop of a helper, up to the end of the helper"
    [ "leave"; "site"; "rejoin" ]
    (lower ~helper:true
       (from_list [ for_ (If (lane_is 0, Return None, Skip)); site ]));
  check "a helper that returns a value from a loop"
    [ "leave"; "site"; "rejoin" ]
    (lower ~helper:true
       (from_list
          [
            for_ (If (lane_is 0, Return (Some (NExp (Num 1))), Skip));
            site;
            Return (Some (NExp (Num 0)));
          ]));
  check "a helper with no return left has no end mark" [ "break"; "site" ]
    (lower ~helper:true (from_list [ for_ (If (lane_is 0, Break, Skip)); site ]))

let () =
  Alcotest.run "escape marks"
    [
      ( "escape marks",
        [
          ("kernel", `Quick, test_kernel);
          ("helper", `Quick, test_helper);
        ] );
    ]
