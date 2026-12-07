// DRF: s takes 8, 4, 2, 1 and never 3.
__global__ void k(int *y) {
  for (int s = 8; s > 0; s >>= 1)
    if (s == 3) y[0] = threadIdx.x;
}
