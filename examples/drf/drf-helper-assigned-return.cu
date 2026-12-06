// The returned variable gets its value after its declaration; each thread
// writes its own element.
__device__ int slot(unsigned g) {
  int r;
  r = g;
  return r;
}
__global__ void k(unsigned *data) { data[slot(threadIdx.x)] = threadIdx.x; }
