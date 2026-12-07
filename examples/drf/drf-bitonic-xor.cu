// DRF bitonic sort: j is a power of two, so i ^ j pairs the threads.
__global__ void k(int *a) {
  __shared__ int s[256];
  unsigned i = threadIdx.x;
  s[i] = a[i];
  __syncthreads();
  for (unsigned k = 2; k <= 256; k <<= 1) {
    for (unsigned j = k >> 1; j > 0; j >>= 1) {
      unsigned ixj = i ^ j;
      if (ixj > i) {
        int x = s[i];
        int y = s[ixj];
        if (x > y) { s[i] = y; s[ixj] = x; }
      }
      __syncthreads();
    }
  }
  a[i] = s[i];
}
