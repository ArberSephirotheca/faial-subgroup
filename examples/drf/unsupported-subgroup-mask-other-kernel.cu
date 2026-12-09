// The first kernel votes with the lanes that are active, a mask that the
// analysis does not model. The second kernel uses the complete warp.
__global__ void active(int *y, int n) {
  if (__all_sync(__activemask(), n > 0)) {
    y[threadIdx.x] = 1;
  }
}
__global__ void full(int *y) {
  y[threadIdx.x] = __shfl_xor_sync(0xffffffff, (int)threadIdx.x, 1);
}
