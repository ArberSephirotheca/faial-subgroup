// Racy: thread 0 and thread 1 call h, which writes y[0].
__device__ void h(int *y, int t) { y[0] = t; }
__global__ void k(int *y) {
  (threadIdx.x < 2) ? h(y, threadIdx.x) : (void)0;
}
