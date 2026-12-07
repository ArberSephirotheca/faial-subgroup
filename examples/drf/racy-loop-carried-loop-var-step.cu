// Racy: c is 0 + 1 + 2 = 3 at i == 3, so every thread writes y[0].
__global__ void k(int *y, int n) {
  int c = 0;
  for (int i = 0; i < n; i++) {
    if (c == 3 && i == 3) y[0] = threadIdx.x;
    c += i;
  }
}
