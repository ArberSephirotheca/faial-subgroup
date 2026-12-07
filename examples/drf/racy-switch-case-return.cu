// Racy: f(1) is 20, so every thread stores to y[0].
__device__ int f(int n) {
  switch (n) { case 0: return 10; case 1: return 20; default: return 30; }
}
__global__ void k(int *y) {
  if (f(1) == 20) y[0] = threadIdx.x;
}
