// The helper reassigns the variable it returns: every thread writes data[0].
__device__ int slot(unsigned g) {
  int r = g;
  r = 0;
  return r;
}
__global__ void k(unsigned *data) { data[slot(threadIdx.x)] = threadIdx.x; }
