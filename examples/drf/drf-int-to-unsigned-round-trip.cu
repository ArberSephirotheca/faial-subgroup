// DRF: (unsigned)(-1) + 1 wraps to 0 and back: each thread stores to y[t].
__global__ void k(int *y) {
  int off = -1;
  unsigned i = threadIdx.x + (unsigned)off + 1;
  y[i] = threadIdx.x;
}
