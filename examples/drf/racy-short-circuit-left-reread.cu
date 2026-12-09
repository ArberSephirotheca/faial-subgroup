// Racy: v is 1 for every thread (i is 2, then 3), so each writes y[0].
__global__ void k(int *y) {
  int i = 2;
  int v = (i < 3 && i++ >= 0) ? 1 : 0;
  y[(1 - v) * threadIdx.x] = threadIdx.x;
}
