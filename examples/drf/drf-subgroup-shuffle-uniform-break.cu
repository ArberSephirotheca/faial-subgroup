// Uniform: all lanes leave the loop in the same iteration.
__global__ void k(int *y, int n) {
  int v = threadIdx.x;
  for (int i = 0; i < 8; i++) {
    v = __shfl_sync(0xffffffff, v, 0);
    if (i == n) break;
  }
  y[threadIdx.x] = v;
}
