// Rejected: a reference bound to memory; the store through it went to a
// copy (every thread stores to y[0], a race).
__global__ void k(unsigned *y) {
  unsigned int &cell = y[0];
  cell = threadIdx.x;
}
