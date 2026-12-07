// As drf-scan-stride.cu, with the barrier at the end of the loop body.
__global__ void k(float *s) {
  unsigned t = threadIdx.x;
  unsigned stride = 1;
  for (int d = blockDim.x; d > 0; d >>= 1) {
    stride *= 2;
    if (t < d) {
      int ai = stride * t + stride / 2 - 1;
      int bi = ai + stride / 2;
      s[bi] += s[ai];
    }
    __syncthreads();
  }
}
