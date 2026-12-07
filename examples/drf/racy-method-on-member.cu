struct In { unsigned x; __device__ void put(unsigned v) { x = v; } };
struct R { In in; unsigned b; };
// Racy: every thread stores to r[0].in.x through a method on a member.
__global__ void k(R *r) {
  r[0].in.put(threadIdx.x);
}
