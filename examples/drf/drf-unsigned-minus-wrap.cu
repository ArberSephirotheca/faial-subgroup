// DRF: threadIdx.x - 1 < 1 holds only for threadIdx.x == 1 (unsigned wrap).
__global__ void k(int *y) {
  if (threadIdx.x - 1 < 1) y[0] = threadIdx.x;
}
