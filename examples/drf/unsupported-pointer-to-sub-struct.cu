struct In { unsigned x; };
struct R { In in; unsigned b; };
// Rejected: a pointer to a sub-struct of an element points into a copy
// (every thread stores to r[0].in.x, a race).
__global__ void k(R *r) {
  In *p = &r[0].in;
  p->x = threadIdx.x;
}
