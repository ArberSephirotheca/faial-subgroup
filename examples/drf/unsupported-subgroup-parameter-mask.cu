// The mask is a parameter: the analysis does not know its lanes.
__global__ void k(int *y, unsigned m) {
  int v = threadIdx.x;
  v += __shfl_xor_sync(m, v, 1);
  y[threadIdx.x] = v;
}
