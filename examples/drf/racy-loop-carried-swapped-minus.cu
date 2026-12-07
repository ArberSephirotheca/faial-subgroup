// Racy: c alternates 0, 10, 0, 10, ... (c = 10 - c), so in iteration 1
// c == 10 and every thread writes y[0].
__global__ void k(int *y, int n) {
  int c = 0;
  for (int i = 0; i < n; i++) {
    if (c == 10 && i == 1) y[0] = threadIdx.x;
    c = 10 - c;
  }
}
