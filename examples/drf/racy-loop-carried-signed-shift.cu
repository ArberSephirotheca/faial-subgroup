// Racy: x is -8, -4, -2, -1, -1 at i = 0..4 (an arithmetic shift rounds
// down), so at i == 4 every thread writes y[0].
__global__ void k(int *y, int n) {
  int x = -8;
  for (int i = 0; i < n; i++) {
    if (x == -1 && i == 4) y[0] = threadIdx.x;
    x >>= 1;
  }
}
