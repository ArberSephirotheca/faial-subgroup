// DRF: the write after the early return runs only for i != 0, never here.
__device__ int f(int *y, int i) {
  if (i == 0) return 0;
  y[0] = threadIdx.x;
  return 1;
}
__global__ void k(int *y, int *z) { z[threadIdx.x] = f(y, 0); }
