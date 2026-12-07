// Racy: as racy-scan-stride-overlap.cu, with stride doubled in the
// increment slot.
__global__ void k(float *s) {
  unsigned t = threadIdx.x;
  unsigned stride = 2;
  for (int d = blockDim.x; d > 0; d >>= 1, stride *= 2) {
    __syncthreads();
    if (t < d) {
      int ai = stride * t + stride / 2 - 1;
      int bi = ai + stride;
      s[bi] += s[ai];
    }
  }
}
