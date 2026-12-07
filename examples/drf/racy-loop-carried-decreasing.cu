// Racy: at i == 5 the loop has run 4 times (9, 8, 7, 6), so c == 4 and
// every thread writes y[0].
__global__ void k(int *y) {
  int c = 0;
  for (int i = 9; i >= 0; i--) {
    if (c == 4 && i == 5) y[0] = threadIdx.x;
    c += 1;
  }
}
