struct R { unsigned a[4]; };
// Rejected: a member array of an element points into a copy (every thread
// stores to r[0].a[1], a race).
__global__ void k(R *r) {
  unsigned *p = r[0].a;
  p[1] = threadIdx.x;
}
