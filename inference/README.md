# Inference

Inference turns CUDA and WGSL ASTs, read as JSON, into Faial's memory-access
protocol. Tests pin the behavior; this note keeps only what the code and the
tests cannot say.

- The subgroup extension branches from normalized CUDA `D_lang`, before the
  ordinary lowering, because that lowering drops the details of warp
  operations.
- Without `--subgroup-size` the CLI uses the upstream lowering, which does
  not prove subgroup participation.
- The pointer model resolves aliases with a known base and offset. It is not
  a general byte-layout or union model.
- Extraction never marks a site as repeating (`may_repeat`), so loops with
  barriers are unsound on the subgroup route today; see the
  [DRF guide](../drf/README.md#known-soundness-bug-loops-on-the-subgroup-route).
