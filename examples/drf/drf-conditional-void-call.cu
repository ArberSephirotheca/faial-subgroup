// DRF: only thread 0 of block 0 calls h, which writes y[0].
__device__ void h(int *y, int t) { y[0] = t; }
__global__ void k(int *y) {
  (threadIdx.x == 0 && blockIdx.x == 0) ? h(y, threadIdx.x) : (void)0;
}
