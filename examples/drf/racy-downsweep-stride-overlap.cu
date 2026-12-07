// Racy with 64 threads: thread t reads s[ai + stride], which thread t + 1
// writes in the same iteration.
__global__ void k(float *s) {
  unsigned t = threadIdx.x;
  unsigned stride = 128;
  for (int d = 1; d < blockDim.x; d *= 2) {
    stride >>= 1;
    __syncthreads();
    if (t < 2 * d) {
      int ai = stride * (t + 1) - 1;
      s[ai] += s[ai + stride];
    }
  }
}
