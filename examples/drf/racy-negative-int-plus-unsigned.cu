// Racy: off is -1, so thread 1 stores to y[0], as thread 0 does.
__global__ void k(int *y) {
  int off = -1;
  if (threadIdx.x == 1) y[threadIdx.x + off] = threadIdx.x;
  if (threadIdx.x == 0) y[0] = threadIdx.x;
}
