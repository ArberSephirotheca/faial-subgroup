// Not uniform: in each iteration, eight lanes continue before the shuffle.
__global__ void k(int *y) {
  int v = threadIdx.x;
  for (int i = 0; i < 4; i++) {
    if (threadIdx.x % 4 == i) continue;
    v += __shfl_xor_sync(0xffffffff, v, 1);
  }
  y[threadIdx.x] = v;
}
