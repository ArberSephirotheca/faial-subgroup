// A mask of sixteen lanes: the analysis needs the complete warp.
__global__ void k(int *y) {
  int v = threadIdx.x;
  v += __shfl_xor_sync(0xffff, v, 1);
  y[threadIdx.x] = v;
}
