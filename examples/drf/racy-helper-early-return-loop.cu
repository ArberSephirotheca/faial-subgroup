// Racy: for n > 3 the helper returns 0 and every thread writes y[0].
__device__ int f(int n) {
  int r;
  for (int i = 0; i < n; i++) {
    if (i == 3) { r = 0; return r; }
  }
  r = 1;
  return r;
}
__global__ void k(int *y, int n) {
  if (f(n)) y[threadIdx.x] = 1;
  else y[0] = threadIdx.x;
}
