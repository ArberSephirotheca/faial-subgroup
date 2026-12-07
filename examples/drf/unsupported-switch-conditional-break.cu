// Rejected: case 0 leaves the switch under a condition, which the
// lowering of a switch into conditions does not cover.
__global__ void k(int *y, int n) {
  int idx = threadIdx.x;
  switch (n) {
    case 0: if (n > 3) break; idx = 0; break;
    default: break;
  }
  y[idx] = threadIdx.x;
}
