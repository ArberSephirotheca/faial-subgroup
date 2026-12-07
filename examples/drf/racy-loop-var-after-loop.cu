// Racy: after the loop k == 64 in every thread below 64.
__global__ void k(int *t, int *u) {
  int k = threadIdx.x;
  for (; k < 64; k++) {
    u[threadIdx.x] = k;
  }
  t[k] = threadIdx.x;
}
