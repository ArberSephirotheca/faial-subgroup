__device__ void add(unsigned *p, unsigned v) { *p += v; }
// DRF: the local stays private; each thread stores to its own y[i].
__global__ void k(int *y) {
  unsigned s = 0;
  add(&s, 1);
  y[threadIdx.x] = s;
}
