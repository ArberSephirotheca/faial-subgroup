struct R { unsigned a; unsigned b; __device__ void put(unsigned v) { a = v; } };
// Racy: every thread stores to r[0].a through a method called on r.
__global__ void k(R *r) {
  r->put(threadIdx.x);
}
