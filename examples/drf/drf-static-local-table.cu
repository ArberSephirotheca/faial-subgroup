// DRF: a static table that no one writes is the same for every thread.
__global__ void k(int *y) {
  static const int table[4] = {0, 1, 2, 3};
  y[threadIdx.x] = table[threadIdx.x % 4];
}
