(* Memory-consistency-model assumptions threaded through the analyses.

   Distinct from [Architecture.t]: architecture describes the hardware
   shape (what counts as a thread, what globals exist); the memory
   model describes the inter-thread orderings the analysis treats as
   given.

   - [warp_synchronous]: pre-Volta semantics. Threads within the same
     warp execute in lockstep, so an implicit barrier holds between
     every statement for any two threads with equal warp id. Under
     this assumption a same-warp pair cannot race; cross-warp pairs
     keep normal race-detection semantics. Opt-in soundness downgrade:
     the verdict only holds on pre-Volta hardware (or with
     [-arch sm_60 -Xptxas -dlcm=cg] and no independent thread
     scheduling features).
   - [warp_pairs]: which thread pairs a race goal ranges over, by the warp
     of each thread (warps of [warp_size] consecutive linear thread ids).
     The loop protocol of a subgroup kernel is checked twice, once for
     same-warp pairs with [__syncwarp] as a barrier and once for the other
     pairs without it; together the two cover every pair. A GLSL or WGSL
     kernel with a subgroup barrier is checked the same way, with Vulkan's
     subgroups: two threads of one workgroup with equal [gl_SubgroupID]. *)

type warp_pairs =
  | All_pairs
  | Same_warp of int
  | Different_warps of int
  | Same_subgroup
  | Different_subgroups

(* [block_dim]: the block size of the launch, when the analysis fixes one.
   The warp of a thread depends on it, and the kernel has it as numbers by
   the time the warp rule is added: without it the rule's [blockDim.x] was
   a free name, so two threads of one warp could count as different warps
   in a two-dimensional block. *)
type t = {
  warp_synchronous : bool;
  warp_pairs : warp_pairs;
  block_dim : Dim3.t option;
}

let default : t =
  { warp_synchronous = false; warp_pairs = All_pairs; block_dim = None }

let to_string (m : t) : string =
  let base = if m.warp_synchronous then "warp-synchronous" else "standard" in
  match m.warp_pairs with
  | All_pairs -> base
  | Same_warp size -> Printf.sprintf "%s, same-warp pairs (size %d)" base size
  | Different_warps size ->
      Printf.sprintf "%s, different-warp pairs (size %d)" base size
  | Same_subgroup -> base ^ ", same-subgroup pairs"
  | Different_subgroups -> base ^ ", different-subgroup pairs"
