// Racy: i++ gives 0, so threads 0 and 1 both store to y[0].
__global__ void k(int *y) {
  int i = 0;
  if (threadIdx.x == 1) y[i++] = threadIdx.x;
  if (threadIdx.x == 0) y[0] = threadIdx.x;
}
