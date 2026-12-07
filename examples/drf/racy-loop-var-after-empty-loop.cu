// Racy: after the loop k == 64 in every thread, also for an empty loop.
__global__ void k(int *t) {
  int k = threadIdx.x;
  for (; k < 64; k++) {
  }
  t[k] = threadIdx.x;
}
