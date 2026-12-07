// DRF: every case stores to the thread's own cell; case 1 falls through.
__global__ void k(int *y, int n) {
  int off = 0;
  switch (n) {
    case 1: off += 1;
    case 2: off += 2; break;
    default: off = 0;
  }
  y[threadIdx.x * 8 + off] = threadIdx.x;
}
