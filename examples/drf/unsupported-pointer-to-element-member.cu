struct R { unsigned a; unsigned b; };
// Rejected: a pointer to a member of an element points into a copy (every
// thread stores to r[0].a, a race).
__global__ void k(R *r) {
  unsigned *p = &r[0].a;
  *p = threadIdx.x;
}
