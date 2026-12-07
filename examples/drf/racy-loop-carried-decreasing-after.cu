// Racy: the loop runs 10 times, so c == 10 and every thread writes y[0].
__global__ void k(int *y) {
  int c = 0;
  for (int i = 9; i >= 0; i--) c += 1;
  if (c == 10) y[0] = threadIdx.x;
}
