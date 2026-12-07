// Racy: v is -1, so u is 2^32 - 1 and every thread stores to y[0].
__global__ void k(int *y, int v) {
  unsigned u = v;
  if (v == -1 && u > 1000) y[0] = threadIdx.x;
}
