// Racy: the loop stops early when y[i + 64] == 1, so c == 1 can hold for
// n > 5, and every thread then stores to y[0].
__global__ void k(int *y, int n) {
  int c = 0;
  for (int i = 0; i < n; i++) { if (y[i + 64] == 1) i = n; c++; }
  if (c == 1 && n > 5) y[0] = threadIdx.x;
}
