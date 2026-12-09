(* The participation check on the protocol ([Drf.Participation]): a warp
   site is uniform when two threads of one warp cannot disagree on reaching
   it in the same loop iteration. *)
open Protocols
open Exp
module P = Drf.Participation

let var (name : string) : Variable.t = Variable.from_name name
let tid_x : nexp = Var Variable.tid_x
let n : nexp = Var (var "n")

let site : Code.t =
  Code.Sync (Sync.warp_site ~operation:"__shfl_sync" ~full_mask:true ())

(* A kernel in a block of [x] by [y] threads, with the parameter [n]. *)
let kernel ~(x : int) ~(y : int) (code : Code.t) : Kernel.t =
  {
    name = "k";
    global_variables = Params.from_list [ (var "n", Ty.int) ];
    local_variables = Params.empty;
    arrays = Variable.Map.empty;
    pre =
      b_and_ex
        [
          n_ge tid_x (Num 0);
          n_lt tid_x (Num x);
          n_ge (Var Variable.tid_y) (Num 0);
          n_lt (Var Variable.tid_y) (Num y);
          n_eq (Var Variable.tid_z) (Num 0);
        ];
    code;
    visibility = Visibility.Global;
    grid_dim = None;
    block_dim = Some (Dim3.make ~x ~y ());
  }

let verdicts ?(x = 64) ?(y = 1) (code : Code.t) : string list =
  P.check ~warp_size:32 ~block_dim:(Dim3.make ~x ~y ()) (kernel ~x ~y code)
  |> List.map (fun (s : P.site) -> P.verdict_to_string s.verdict)

let check (name : string) (expected : string list) (got : string list) : unit =
  Alcotest.(check (list string)) name expected got

let loop (i : string) (bound : nexp) (body : Code.t) : Code.t =
  Code.Loop { cond_range = Cond_range.of_range (Range.make (var i) bound); body }

let test_conditions () : unit =
  check "a site at the top level" [ "uniform" ] (verdicts site);
  check "under a parameter" [ "uniform" ]
    (verdicts (Code.If (n_gt n (Num 3), site, Skip)));
  check "under the parity of the lane" [ "not_uniform" ]
    (verdicts (Code.If (n_eq (n_mod tid_x (Num 2)) (Num 0), site, Skip)));
  check "in the branch that the lane does not take" [ "not_uniform" ]
    (verdicts (Code.If (n_eq (n_mod tid_x (Num 2)) (Num 0), Skip, site)));
  check "under a value the protocol does not know" [ "not_uniform" ]
    (verdicts
       (Code.Decl
          {
            var = var "u";
            ty = Ty.int;
            cond = Bool true;
            body = Code.If (n_gt (Var (var "u")) (Num 0), site, Skip);
          }))

let test_loops () : unit =
  check "a loop with a parameter bound" [ "uniform" ] (verdicts (loop "i" n site));
  check "a loop whose bound depends on the lane" [ "not_uniform" ]
    (verdicts (loop "i" (n_mod tid_x (Num 4)) site));
  (* The two threads are in the same iteration: a condition on the loop
     variable alone is the same for both. *)
  check "a condition on the loop variable" [ "uniform" ]
    (verdicts (loop "i" n (Code.If (n_gt (Var (var "i")) (Num 1), site, Skip))))

let test_warp_index () : unit =
  let in_warp_0 = Code.If (n_eq (n_div tid_x (Num 32)) (Num 0), site, Skip) in
  check "threadIdx.x / 32 in a block of 64" [ "uniform" ] (verdicts in_warp_0);
  (* In a block of 48 by 2, the second warp has threads 32..47 of row 0 and
     0..15 of row 1: they disagree on threadIdx.x / 32. *)
  check "threadIdx.x / 32 in a block of 48 by 2" [ "not_uniform" ]
    (verdicts ~x:48 ~y:2 in_warp_0);
  check "threadIdx.x / 32 in a block of 64 by 2" [ "uniform" ]
    (verdicts ~x:64 ~y:2 in_warp_0)

let test_sites () : unit =
  let barrier = Code.Sync (Sync.syncwarp ()) in
  let block_barrier = Code.Sync (Sync.syncthreads ()) in
  check "a full-mask __syncwarp is a site, __syncthreads is not" [ "uniform" ]
    (verdicts (Code.Seq (block_barrier, barrier)));
  check "sites come in source order"
    [ "uniform"; "not_uniform" ]
    (verdicts
       (Code.Seq (site, Code.If (n_lt tid_x (Num 5), barrier, Skip))))

(* What takes a thread away from each site: the escape, or else the
   verdict. *)
let reasons (code : Code.t) : string list =
  P.check ~warp_size:32 ~block_dim:(Dim3.make ~x:64 ~y:1 ()) (kernel ~x:64 ~y:1 code)
  |> List.map (fun (s : P.site) ->
         match s.escape with
         | Some e -> Sync.escape_to_string e
         | None -> P.verdict_to_string s.verdict)

(* The rule is that of the complete warp: a thread that left with [return]
   or [break] is absent from the sites that it does not run. *)
let test_escapes () : unit =
  let leave (e : Sync.escape) : Code.t = Code.Sync (Sync.warp_escape e) in
  let even = n_eq (n_mod tid_x (Num 2)) (Num 0) in
  let param = n_gt n (Num 3) in
  let i : nexp = Var (var "i") in
  let seq = Code.seq in
  let if_ c p = Code.If (c, p, Skip) in
  check "after a return that some lanes take" [ "return" ]
    (reasons (seq (if_ even (leave Return)) site));
  check "after a return that the warp takes together" [ "uniform" ]
    (reasons (seq (if_ param (leave Return)) site));
  check "before a return" [ "uniform" ]
    (reasons (seq site (if_ even (leave Return))));
  check "in the other branch of a return" [ "uniform" ]
    (reasons (Code.If (param, if_ even (leave Return), site)));
  check "after a branch with a return" [ "return" ]
    (reasons (seq (if_ param (if_ even (leave Return))) site));
  check "before a return, in a loop: a later iteration is after it" [ "return" ]
    (reasons (loop "i" n (seq site (if_ even (leave Return)))));
  check "after a loop with a return" [ "return" ]
    (reasons (seq (loop "i" n (if_ even (leave Return))) site));
  (* The site in the loop is not uniform; the one after the loop is, as
     every lane is back there. *)
  check "a break that the lanes take in different iterations"
    [ "break"; "uniform" ]
    (reasons
       (seq
          (loop "i" n (seq site (if_ (n_eq i (n_mod tid_x (Num 4))) (leave Break))))
          site));
  check "a break on the loop variable alone" [ "uniform" ]
    (reasons (loop "i" n (seq site (if_ (n_eq i (Num 2)) (leave Break)))));
  check "a break of an inner loop" [ "uniform" ]
    (reasons (loop "i" n (seq (loop "j" n (if_ even (leave Break))) site)));
  check "a return in an inner loop" [ "return" ]
    (reasons (loop "i" n (seq (loop "j" n (if_ even (leave Return))) site)));
  check "after a continue" [ "continue" ]
    (reasons (loop "i" n (seq (if_ even (leave Continue)) site)));
  (* The lane is back in the next iteration. *)
  check "before a continue" [ "uniform" ]
    (reasons (loop "i" n (seq site (if_ even (leave Continue)))));
  check "after a loop with a continue" [ "uniform" ]
    (reasons (seq (loop "i" n (if_ even (leave Continue))) site));
  (* A [return] in a helper function takes a lane to the end of the code
     of the call, not out of the kernel. *)
  let rejoin (k : int) : Code.t = Code.Sync (Sync.warp_rejoin k) in
  let helper (k : int) (rest : Code.t) : Code.t =
    seq (loop "j" n (if_ even (leave (Leave k)))) (seq rest (rejoin k))
  in
  check "in a helper, after its return; and after the call"
    [ "helper return"; "uniform" ]
    (reasons (seq (helper 1 site) site));
  check "after a call in a loop, in the next iteration" [ "uniform" ]
    (reasons (loop "i" n (seq site (helper 1 Skip))));
  check "in a helper, after a call that it makes" [ "helper return" ]
    (reasons (helper 1 (seq (helper 2 Skip) site)));
  (* A site that the lanes do not reach together has no escape to name. *)
  check "the condition of the site comes first" [ "not_uniform" ]
    (reasons (seq (if_ even (leave Return)) (if_ even site)))

(* The protocol has no jump. With a [goto] in the kernel, the check does
   not know which statements a thread runs, and no site gets a pass. *)
let test_goto () : unit =
  let jump : Code.t = Code.Sync (Sync.warp_escape Sync.Goto) in
  let param = n_gt n (Num 3) in
  check "a goto that the warp takes together" [ "goto" ]
    (reasons (Code.seq (Code.If (param, jump, Skip)) site));
  check "a goto after the site" [ "goto" ]
    (reasons (Code.seq site (Code.If (param, jump, Skip))));
  check "every site of the kernel" [ "goto"; "goto" ]
    (reasons (Code.seq site (Code.seq jump (loop "i" n site))));
  check "the verdict is not a pass" [ "not_uniform" ]
    (verdicts (Code.seq site jump))

(* In a block of 32 by 8 each row is a warp. The check needs the block
   size for that: without it, it has no relation between the row and the
   warp. *)
let test_rows () : unit =
  let in_row = Code.If (n_lt (Var Variable.tid_y) n, site, Skip) in
  check "a condition on the row, in a block of 32 by 8" [ "uniform" ]
    (verdicts ~x:32 ~y:8 in_row);
  check "the same in a block of 16 by 8" [ "not_uniform" ]
    (verdicts ~x:16 ~y:8 in_row);
  check "the same when the check does not have the block size"
    [ "not_uniform" ]
    (P.check ~warp_size:32 (kernel ~x:32 ~y:8 in_row)
    |> List.map (fun (s : P.site) -> P.verdict_to_string s.verdict))

let () =
  Alcotest.run "participation"
    [
      ( "participation",
        [
          ("conditions", `Quick, test_conditions);
          ("loops", `Quick, test_loops);
          ("warp index", `Quick, test_warp_index);
          ("sites", `Quick, test_sites);
          ("escapes", `Quick, test_escapes);
          ("goto", `Quick, test_goto);
          ("rows", `Quick, test_rows);
        ] );
    ]
