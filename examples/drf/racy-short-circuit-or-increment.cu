// Racy: i is 3 after the operator for every thread, so each writes y[3].
__global__ void k(int *y) {
  int i = 2;
  if (i > 5 || i++ > 100) { }
  y[i + 0 * threadIdx.x] = threadIdx.x;
}
