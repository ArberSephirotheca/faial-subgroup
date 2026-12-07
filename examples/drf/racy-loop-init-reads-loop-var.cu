// Racy for i0 == 4: i is 2 at the loop, which runs for i = 2, 3, so c == 2
// and every thread stores to y[0]. The assignment before the loop reads i:
// as the loop's init it ran twice.
__global__ void k(int *y, int i0) {
  int i = i0;
  int c = 0;
  i = i - 2;
  for (; i < 4; i++) { c++; }
  if (c == 2 && i0 == 4) y[0] = threadIdx.x;
}
