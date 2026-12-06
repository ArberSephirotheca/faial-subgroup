// Each warp reads only its own 32 elements, and two __syncwarp per
// iteration order those accesses, so two warps never touch one element.
__global__ void loop_syncwarp_warp_local(int *out) {
  __shared__ int s[64];
  int base = threadIdx.x / 32 * 32;
  int v = 0;
  for (int it = 0; it < 4; ++it) {
    s[threadIdx.x] = v;
    __syncwarp();
    v = s[base + (threadIdx.x + 1) % 32];
    __syncwarp();
  }
  out[threadIdx.x] = v;
}
