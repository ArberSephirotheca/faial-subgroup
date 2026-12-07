struct R { unsigned a; unsigned b; __device__ void put(unsigned v) { a = v; } };
// Racy: the method sets x.a to 0, so every thread stores to out[0].
__global__ void k(unsigned *out) {
  R x;
  x.a = threadIdx.x;
  x.b = 0;
  x.put(0);
  out[x.a] = threadIdx.x;
}
