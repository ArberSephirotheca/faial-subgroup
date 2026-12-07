// DRF with one warp: the read sits under the same condition as the warp
// barrier, so when c is false no thread reads.
__global__ void k(int *out, int c) {
  __shared__ int s[32];
  unsigned t = threadIdx.x;
  s[t] = t;
  if (c) {
    __syncwarp();
    out[t] = s[(t + 1) % 32];
  }
}
