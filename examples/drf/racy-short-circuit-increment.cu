// Racy: only thread 1 runs i++, so threads 1 and 2 write y[2].
__global__ void k(int *y) {
  int i = 0;
  if (threadIdx.x == 1 && i++ == 0) { }
  y[i + threadIdx.x] = threadIdx.x;
}
