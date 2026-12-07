// Racy: for n = 6, s takes 6, 3, 1, so every thread writes y[0].
__global__ void k(int *y, int n) {
  for (int s = n; s > 0; s >>= 1)
    if (s == 3) y[0] = threadIdx.x;
}
