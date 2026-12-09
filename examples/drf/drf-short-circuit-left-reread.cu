// DRF: v is 1 for every thread, so each writes its own cell.
__global__ void k(int *y) {
  int i = 2;
  int v = (i < 3 && i++ >= 0) ? 1 : 0;
  y[v * threadIdx.x] = threadIdx.x;
}
