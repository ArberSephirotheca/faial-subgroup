// Racy: a is 2^32 - 2 for thread 0, so it stores to y[0], as thread 5
// does. The subgroup route read the differences as signed (a == -2).
__global__ void k(int *y) {
  __syncwarp();
  unsigned a = (threadIdx.x - 1) + (threadIdx.x - 1);
  if (a > 1000) y[0] = threadIdx.x;
  if (threadIdx.x == 5) y[0] = 1;
}
