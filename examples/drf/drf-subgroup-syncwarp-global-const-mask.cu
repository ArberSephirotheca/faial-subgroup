// DRF: as drf-subgroup-syncwarp-const-mask.cu, with the full mask in a
// const at file scope.
static const unsigned FULL_MASK = 0xffffffffu;
__global__ void k(int *out) {
  __shared__ int s[64];
  int base = threadIdx.x / 32 * 32;
  s[threadIdx.x] = threadIdx.x;
  __syncwarp(FULL_MASK);
  int v = s[base + (threadIdx.x + 1) % 32];
  __syncwarp(FULL_MASK);
  out[threadIdx.x] = v;
}
