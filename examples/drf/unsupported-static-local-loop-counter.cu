// Rejected: a static loop counter is one variable for all threads.
__global__ void k(int *y) {
  for (static int g = 0; g < 4; ++g) {
    y[g] = threadIdx.x;
  }
}
