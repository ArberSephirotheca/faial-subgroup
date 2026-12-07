// DRF with 64 threads: stride is 128 after the loop.
__global__ void k(float *s) {
  unsigned t = threadIdx.x;
  unsigned stride = 1;
  for (int d = blockDim.x; d > 0; d >>= 1) {
    stride *= 2;
  }
  if (stride == 128) {
    s[t] = 1.0f;
  } else {
    s[0] = 1.0f;
  }
}
