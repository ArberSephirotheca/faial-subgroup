// Racy: f returns early for t > 0, but every thread then stores to y[0].
__device__ void f(unsigned t) { if (t > 0) return; }
__global__ void k(int *y) {
  f(threadIdx.x);
  y[0] = threadIdx.x;
}
