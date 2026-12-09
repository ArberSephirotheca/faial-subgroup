// Not uniform: the lanes leave the loop in different iterations, so a lane
// that stays shuffles with lanes that are after the loop.
__global__ void k(int *y) {
  int v = threadIdx.x;
  for (int i = 0; i < 8; i++) {
    v = __shfl_sync(0xffffffff, v, 0);
    if (i == threadIdx.x % 4) break;
  }
  y[threadIdx.x] = v;
}
