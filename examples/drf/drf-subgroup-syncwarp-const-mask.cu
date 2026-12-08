// DRF: each warp reads only its own 32 elements, after a __syncwarp whose
// mask is a const local initialized with the full mask.
__global__ void k(int *out) {
  const unsigned mask = 0xffffffff;
  __shared__ int s[64];
  int base = threadIdx.x / 32 * 32;
  s[threadIdx.x] = threadIdx.x;
  __syncwarp(mask);
  int v = s[base + (threadIdx.x + 1) % 32];
  __syncwarp(mask);
  out[threadIdx.x] = v;
}
