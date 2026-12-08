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

let () =
  Alcotest.run "participation"
    [
      ( "participation",
        [
          ("conditions", `Quick, test_conditions);
          ("loops", `Quick, test_loops);
          ("warp index", `Quick, test_warp_index);
          ("sites", `Quick, test_sites);
        ] );
    ]
