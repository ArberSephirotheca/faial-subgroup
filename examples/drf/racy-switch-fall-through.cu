// Racy: for n == 1, case 1 falls through into case 2, so off == 3 and
// every thread stores to y[0].
__global__ void k(int *y, int n) {
  int off = 0;
  switch (n) {
    case 1: off += 1;
    case 2: off += 2; break;
    default: off = 0;
  }
  y[(3 - off) * threadIdx.x] = threadIdx.x;
}
