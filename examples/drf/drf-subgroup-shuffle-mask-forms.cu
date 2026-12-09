// The spellings of the full mask: each kernel shuffles with the complete
// warp.
#define FULL 0xffffffff
const unsigned global_mask = 0xffffffffu;
__global__ void hex(int *y) {
  y[threadIdx.x] = __shfl_xor_sync(0xFFFFFFFFu, (int)threadIdx.x, 1);
}
__global__ void macro(int *y) {
  y[threadIdx.x] = __shfl_xor_sync(FULL, (int)threadIdx.x, 1);
}
__global__ void complement(int *y) {
  y[threadIdx.x] = __shfl_xor_sync(~0u, (int)threadIdx.x, 1);
}
__global__ void signed_complement(int *y) {
  y[threadIdx.x] = __shfl_xor_sync(~0, (int)threadIdx.x, 1);
}
__global__ void minus_one(int *y) {
  y[threadIdx.x] = __shfl_xor_sync(-1, (int)threadIdx.x, 1);
}
__global__ void cast_minus_one(int *y) {
  y[threadIdx.x] = __shfl_xor_sync((unsigned)-1, (int)threadIdx.x, 1);
}
__global__ void shift(int *y) {
  y[threadIdx.x] = __shfl_xor_sync((1ull << 32) - 1, (int)threadIdx.x, 1);
}
__global__ void const_local(int *y) {
  const unsigned mask = 0xffffffff;
  y[threadIdx.x] = __shfl_xor_sync(mask, (int)threadIdx.x, 1);
}
__global__ void const_global(int *y) {
  y[threadIdx.x] = __shfl_xor_sync(global_mask, (int)threadIdx.x, 1);
}
