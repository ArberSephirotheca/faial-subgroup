struct R { unsigned a; unsigned b; __device__ void put(unsigned v) { a = v; } };
// Racy: every thread stores to r[1].a through a method called on r + 1.
__global__ void k(R *r) {
  (r + 1)->put(threadIdx.x);
}
