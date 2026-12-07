// Racy: s takes 6, 3, 1, so every thread writes y[0] when s == 3.
__global__ void k(int *y) {
  for (int s = 6; s > 0; s >>= 1)
    if (s == 3) y[0] = threadIdx.x;
}
