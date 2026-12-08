// Racy: l is -1 for thread 0, so it stores to y[blockDim.x - 1], as the
// last thread does. The sum was not wrapped: 2^32 - 1 + blockDim.x.
__global__ void k(int *y) {
  int l = threadIdx.x - 1;
  y[l + blockDim.x] = 1;
  y[threadIdx.x] = 2;
}
