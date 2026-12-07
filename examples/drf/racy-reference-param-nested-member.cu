struct In { unsigned x; };
struct R { In in; unsigned b; };
__device__ void set(unsigned &x, unsigned v) { x = v; }
// Racy: every thread stores to r[0].in.x through a reference parameter.
__global__ void k(R *r) {
  set(r[0].in.x, threadIdx.x);
}
