// DRF: a return in each branch of the last if.
__device__ unsigned pick(int i, unsigned a, unsigned b) {
  if (i == 0) return a; else return b;
}
__global__ void k(int *y) { y[pick(1, 0, threadIdx.x)] = threadIdx.x; }
