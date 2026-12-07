// Racy: for n > 3 the helper returns 0 and every thread writes y[0].
__device__ int f(int n) {
  if (n > 3) return 0;
  return 1;
}
__global__ void k(int *y, int n) {
  if (f(n)) y[threadIdx.x] = 1;
  else y[0] = threadIdx.x;
}
