__device__ void zero(unsigned *p) { *p = 0; }
// Racy: zero sets i to 0 through the pointer, so every thread stores to
// y[0].
__global__ void k(int *y) {
  unsigned i = threadIdx.x;
  zero(&i);
  y[i] = threadIdx.x;
}
