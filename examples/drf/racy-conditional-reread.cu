// Racy: v is 2 for every thread (the old value of i), so each writes y[0].
__global__ void k(int *y) {
  int i = 2;
  int v = (i < 3) ? i++ : 7;
  y[(v - 2) * threadIdx.x] = threadIdx.x;
}
