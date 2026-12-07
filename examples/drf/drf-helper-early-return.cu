// DRF: the helper's value is only stored, at the thread's own element.
__device__ int f(int n) {
  if (n > 3) return 0;
  return 1;
}
__global__ void k(int *y, int n) { y[threadIdx.x] = f(n); }
