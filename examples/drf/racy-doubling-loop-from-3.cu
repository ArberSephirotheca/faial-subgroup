// Racy: s takes 3, 6, 12, so every thread writes y[0] when s == 6.
__global__ void k(int *y) {
  for (int s = 3; s < 20; s <<= 1)
    if (s == 6) y[0] = threadIdx.x;
}
