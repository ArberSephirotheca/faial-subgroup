// DRF: every thread runs i++.
__global__ void k(int *y) {
  int i = 0;
  if (threadIdx.x < 4096 && i++ == 0) { }
  y[i + threadIdx.x] = threadIdx.x;
}
