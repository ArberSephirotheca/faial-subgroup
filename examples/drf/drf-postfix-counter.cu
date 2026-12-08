// DRF: each thread stores to y[t * 4 + j] for j = 0..3; the postfix counter
// gives 0, 1, 2, 3.
__global__ void k(int *y) {
  int j = 0;
  int base = threadIdx.x * 4;
  y[base + j++] = 1;
  y[base + j++] = 2;
  y[base + j++] = 3;
  y[base + j++] = 4;
}
