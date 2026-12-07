// Racy with one warp: when c is false nothing orders thread 0's write of
// s[1] before thread 1's read of it.
__global__ void k(int *out, int c) {
  __shared__ int s[32];
  unsigned t = threadIdx.x;
  s[t] = t;
  if (c) __syncwarp();
  out[t] = s[(t + 1) % 32];
}
