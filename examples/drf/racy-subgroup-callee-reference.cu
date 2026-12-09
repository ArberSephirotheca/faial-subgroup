__device__ void sw(unsigned &a, unsigned &b) { unsigned t = a; a = b; b = t; }
// Racy: sw makes a 0, so every thread stores to y[0]. The subgroup route
// kept a == threadIdx.x after the call.
__global__ void k(int *y) {
  __syncwarp();
  unsigned a = threadIdx.x, b = 0;
  sw(a, b);
  y[a] = threadIdx.x;
}
