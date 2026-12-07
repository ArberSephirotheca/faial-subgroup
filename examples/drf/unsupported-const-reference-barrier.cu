// Rejected: the const reference reads x[0] after the barrier, and thread 0
// writes it before the barrier.
__global__ void k(float *x, float *y) {
  const float &v = x[0];
  if (threadIdx.x == 0) x[0] = 1.0f;
  __syncthreads();
  y[threadIdx.x] = v;
}
