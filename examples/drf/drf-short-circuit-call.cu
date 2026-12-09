// DRF: only one thread calls f, which writes y[0].
__device__ int f(int *y, int t) { y[0] = t; return 1; }
__global__ void k(int *y) {
  if (threadIdx.x == 0 && blockIdx.x == 0 && f(y, threadIdx.x)) { }
}
