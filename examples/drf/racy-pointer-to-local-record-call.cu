struct R { unsigned a; unsigned b; };
__device__ void zero(R *p) { p->a = 0; }
// Racy: zero sets x.a to 0, so every thread stores to y[0].
__global__ void k(int *y) {
  R x;
  x.a = threadIdx.x;
  zero(&x);
  y[x.a] = threadIdx.x;
}
