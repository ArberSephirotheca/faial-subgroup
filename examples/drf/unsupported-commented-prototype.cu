/** Stores v to p[0]. */
__device__ void put(int *p, int v);
// Rejected: put's body is not in this file, so its store to y[0] is
// unknown. The documentation comment made the declaration look like a
// function with an empty body, and the kernel was DRF.
__global__ void k(int *y) {
  y[threadIdx.x + 1] = 1;
  put(y, threadIdx.x);
}
