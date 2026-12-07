// The up-sweep of drf-scan-stride.cu with bi = ai + stride: that is the ai
// of thread t + 1, which reads it in the same iteration.
__global__ void k(float *s) {
  unsigned t = threadIdx.x;
  unsigned stride = 1;
  for (int d = blockDim.x; d > 0; d >>= 1) {
    __syncthreads();
    stride *= 2;
    if (t < d) {
      int ai = stride * t + stride / 2 - 1;
      int bi = ai + stride;
      s[bi] += s[ai];
    }
  }
}
