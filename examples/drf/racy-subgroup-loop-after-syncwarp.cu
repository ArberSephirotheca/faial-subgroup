// Racy: thread 0 stores to y[1] at i = 1 and thread 1 at i = 0. The
// subgroup route compared two threads in the same iteration only.
__global__ void k(int *y) {
  __syncwarp();
  for (unsigned i = 0; i < 2; i++) { y[threadIdx.x + i] = threadIdx.x; }
}
