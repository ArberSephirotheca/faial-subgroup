// Rejected: a pointer to a local. The store through it went nowhere, so i
// kept threadIdx.x (i is 0: every thread stores to y[0], a race).
__global__ void k(int *y) {
  unsigned i = threadIdx.x;
  unsigned *p = &i;
  *p = 0;
  y[i] = threadIdx.x;
}
