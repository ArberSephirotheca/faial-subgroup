// DRF: an atomic counter in a static local is one cell for all threads, so
// each thread gets its own slot.
__global__ void k(int *y) {
  static int count = 0;
  int slot = atomicAdd(&count, 1);
  y[slot] = threadIdx.x;
}
