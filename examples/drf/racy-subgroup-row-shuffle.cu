// With blockDim (32, 8), each row is one warp, and all of row 0 shuffles.
// With blockDim (16, 8), a warp holds two rows, and only half of the first
// warp shuffles.
__global__ void k(int *y) {
  int v = threadIdx.x;
  if (threadIdx.y == 0) {
    v += __shfl_xor_sync(0xffffffff, v, 1);
  }
  y[threadIdx.y * blockDim.x + threadIdx.x] = v;
}
