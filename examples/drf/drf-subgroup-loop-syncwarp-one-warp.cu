// Only warp 0 enters the loop; its two __syncwarp per iteration order its
// own accesses, and warp 1 accesses nothing.
__global__ void loop_syncwarp_one_warp(int *out) {
  __shared__ int s[32];
  int v = 0;
  if (threadIdx.x < 32) {
    for (int it = 0; it < 4; ++it) {
      s[threadIdx.x] = v;
      __syncwarp();
      v = s[(threadIdx.x + 1) % 32];
      __syncwarp();
    }
    out[threadIdx.x] = v;
  }
}
