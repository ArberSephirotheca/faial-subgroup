// Racy: l is -2 for thread 0 and -1 for thread 1; both become 1, so both
// store to y[1].
__global__ void k(int *y) {
  int l = threadIdx.x - 1 - 1;
  if (l < 0) l = 1;
  y[l] = threadIdx.x;
}
