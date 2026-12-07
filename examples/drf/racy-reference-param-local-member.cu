struct R { unsigned a; unsigned b; };
__device__ void set(unsigned &x) { x = 0; }
// Racy: set makes x.a 0, so every thread stores to out[0].
__global__ void k(unsigned *out) {
  R x;
  x.a = threadIdx.x;
  set(x.a);
  out[x.a] = threadIdx.x;
}
