// The up-sweep of a work-efficient scan. In iteration k, stride is
// 2^(k+1) for every thread, and the thread t < d reads and writes the
// pair (stride * t + stride / 2 - 1, stride * t + stride - 1): the pairs of
// two threads are disjoint.
__global__ void k(float *s) {
  unsigned t = threadIdx.x;
  unsigned stride = 1;
  for (int d = blockDim.x; d > 0; d >>= 1) {
    __syncthreads();
    stride *= 2;
    if (t < d) {
      int ai = stride * t + stride / 2 - 1;
      int bi = ai + stride / 2;
      s[bi] += s[ai];
    }
  }
}
