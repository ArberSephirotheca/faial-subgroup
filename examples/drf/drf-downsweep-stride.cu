// The down-sweep of a work-efficient scan, with 64 threads. In the
// iteration with d, stride is 64 / d, and the thread t < d uses the pair
// (stride * (2t + 1) - 1, stride * (2t + 2) - 1).
__global__ void k(float *s) {
  unsigned t = threadIdx.x;
  unsigned stride = 128;
  for (int d = 1; d < blockDim.x; d *= 2) {
    stride >>= 1;
    __syncthreads();
    if (t < d) {
      int ai = stride * (2 * t + 1) - 1;
      int bi = stride * (2 * t + 2) - 1;
      float v = s[ai];
      s[ai] = s[bi];
      s[bi] += v;
    }
  }
}
