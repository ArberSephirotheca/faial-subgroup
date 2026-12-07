// Racy for n >= 3: the loop stops at i == 1, so c == 2 and every thread
// writes y[0].
__global__ void k(int *y, int n) {
  int c = 0;
  for (int i = 0; i < n; i++) {
    c += 1;
    if (i == 1) break;
  }
  if (c == 2 && n >= 3) y[0] = threadIdx.x;
}
