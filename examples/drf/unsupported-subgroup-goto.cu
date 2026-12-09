// The protocol has no jump: a kernel with a goto gets no pass for its
// warp operations, also when every lane takes the same jump.
__global__ void k(int *y, int n) {
  int v = threadIdx.x;
  if (n > 0) goto done;
  v += __shfl_xor_sync(0xffffffff, v, 1);
done:
  y[threadIdx.x] = v;
}
