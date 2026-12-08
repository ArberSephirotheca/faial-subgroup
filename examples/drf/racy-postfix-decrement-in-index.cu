// Racy: i-- gives 1, so threads 0 and 1 both store to y[1].
__global__ void k(int *y) {
  int i = 1;
  if (threadIdx.x == 1) y[i--] = threadIdx.x;
  if (threadIdx.x == 0) y[1] = threadIdx.x;
}
