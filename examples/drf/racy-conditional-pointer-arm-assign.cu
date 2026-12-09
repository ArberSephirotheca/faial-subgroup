// Racy: only thread 1 runs j = 0, in an arm whose value is a pointer, so
// threads 0 and 1 write y[1].
__global__ void k(int *y, int *z) {
  int j = 1;
  int *p = (threadIdx.x == 1) ? y + (j = 0) : y;
  p[j + threadIdx.x] = threadIdx.x;
}
