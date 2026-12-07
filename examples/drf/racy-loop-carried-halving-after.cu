// Racy: d takes 64, 32, ..., 1 (7 values), so c == 7 and every thread
// writes y[0].
__global__ void k(int *y) {
  int c = 0;
  for (int d = 64; d > 0; d >>= 1) c += 1;
  if (c == 7) y[0] = threadIdx.x;
}
