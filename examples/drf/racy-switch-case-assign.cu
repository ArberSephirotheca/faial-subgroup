// Racy for n == 0: idx is 0 in every thread.
__global__ void k(int *y, int n) {
  int idx;
  switch (n) {
    case 0: idx = 0; break;
    default: idx = threadIdx.x; break;
  }
  y[idx] = threadIdx.x;
}
