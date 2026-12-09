// (1u << 31) - 1 is a mask of 31 lanes: lane 31 does not take part.
__global__ void k(int *y) {
  int v = threadIdx.x;
  v += __shfl_xor_sync((1u << 31) - 1, v, 1);
  y[threadIdx.x] = v;
}
