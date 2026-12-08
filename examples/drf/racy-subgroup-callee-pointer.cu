__device__ void zero(unsigned *p) { *p = 0; }
// Racy: zero sets a to 0, so every thread stores to y[0]. The subgroup
// route kept a == threadIdx.x after the call.
__global__ void k(int *y) {
  __syncwarp();
  unsigned a = threadIdx.x;
  zero(&a);
  y[a] = threadIdx.x;
}
