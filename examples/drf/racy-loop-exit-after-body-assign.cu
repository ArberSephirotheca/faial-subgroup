// Racy: the body sets i to 20 at i == 2, so i is 21 after the loop and
// every thread stores to y[0].
__global__ void k(int *y) {
  int i;
  for (i = 0; i < 10; i++) { if (i == 2) i = 20; }
  if (i == 21) y[0] = threadIdx.x;
}
