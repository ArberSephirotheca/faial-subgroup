// Racy: with m == 4 the loop runs for i = 0, 1 (m 4 -> 3 -> 2), so
// c == 2 and every thread stores to y[0].
__global__ void k(int *y, int m0) {
  int m = m0;
  int c = 0;
  for (int i = 0; i < m; i++) { m -= 1; c += 1; }
  if (c == 2 && m0 == 4) y[0] = threadIdx.x;
}
