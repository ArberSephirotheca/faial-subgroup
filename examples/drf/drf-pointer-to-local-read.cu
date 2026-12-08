// DRF: reads through a pointer to a local reach no memory.
__global__ void k(float *y) {
  float4 v = make_float4(threadIdx.x, 0, 0, 0);
  const float *p = &v.x;
  y[threadIdx.x] = p[0] + p[1];
}
