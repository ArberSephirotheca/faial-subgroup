// Racy: c is 0, 0, 1 at i = 0, 1, 2 (reset to 0 at i == 0), so at i == 2
// every thread writes y[0].
__global__ void k(int *y, int n) {
  int c = 0;
  for (int i = 0; i < n; i++) {
    if (c == 1 && i == 2) y[0] = threadIdx.x;
    c += 1;
    if (i == 0) c = 0;
  }
}
