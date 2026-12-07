// Racy: q copies p, the store through q sets i to 0, so every thread stores
// to y[0].
__global__ void k(int *y) {
  unsigned i = threadIdx.x;
  unsigned *p = &i;
  unsigned *q = p;
  *q = 0;
  y[i] = threadIdx.x;
}
