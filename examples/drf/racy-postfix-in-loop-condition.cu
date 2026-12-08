// Racy: i-- tests the old value, so the body runs for i = 1 and i = 0;
// thread 1 at i = 0 and thread 0 at i = 1 both store to y[1].
__global__ void k(int *y) {
  unsigned i = 2;
  while (i-- > 0) { y[threadIdx.x + i] = threadIdx.x; }
}
