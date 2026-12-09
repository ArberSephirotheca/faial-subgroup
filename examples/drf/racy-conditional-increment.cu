// Racy: only thread 1 runs i++, so threads 1 and 2 write y[2].
__global__ void k(int *y) {
  int i = 0;
  int v = (threadIdx.x == 1) ? i++ : 7;
  y[i + threadIdx.x] = v + threadIdx.x;
}
