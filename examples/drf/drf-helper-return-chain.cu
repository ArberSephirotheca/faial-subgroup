// DRF: pick(0, t, 0) is t, so each thread writes its own element.
__device__ unsigned pick(int i, unsigned a, unsigned b) {
  if (i == 0) return a;
  return b;
}
__global__ void k(int *y) { y[pick(0, threadIdx.x, 0)] = threadIdx.x; }
