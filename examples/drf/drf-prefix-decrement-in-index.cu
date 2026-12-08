// DRF: --i gives 0 for thread 1, which stores to y[0]; thread 0 stores to y[1].
__global__ void k(int *y) {
  int i = 1;
  if (threadIdx.x == 1) y[--i] = threadIdx.x;
  if (threadIdx.x == 0) y[1] = threadIdx.x;
}
