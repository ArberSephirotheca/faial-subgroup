// DRF with 64 threads: idx is t + 64 * i in iteration i, so each thread
// writes its own cells.
__global__ void k(int *y, int n) {
  int idx = threadIdx.x;
  for (int i = 0; i < n; i++) {
    y[idx] = i;
    idx += 64;
  }
}
