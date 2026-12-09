// Not uniform: a lane that returned is absent from the shuffles of the
// later iterations, and the lanes return in different iterations.
__global__ void k(int *y) {
  int v = threadIdx.x;
  for (int i = 0; i < 8; i++) {
    v = __shfl_sync(0xffffffff, v, 0);
    if (i == threadIdx.x % 4) return;
  }
  y[threadIdx.x] = v;
}
