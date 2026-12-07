// DRF: a const reference to the thread's own element, no barrier.
__global__ void k(float *y, const float *x) {
  const float &v = x[threadIdx.x];
  y[threadIdx.x] = v;
}
