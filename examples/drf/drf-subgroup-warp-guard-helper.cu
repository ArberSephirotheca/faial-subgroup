// Uniform: the condition is on the warp index, so the first warp is
// complete in the helper. Each lane writes its own element.
__device__ void reduce(int *y, int lane) {
  int v = lane;
  for (int i = 1; i < 4; ++i) {
    v += __shfl_sync(0xffffffff, v, i);
  }
  y[lane] = v;
}
__global__ void k(int *y) {
  const int tid = threadIdx.x;
  const int warp = tid >> 5;
  if (warp < 1) reduce(y + blockIdx.x * 32, tid & 31);
}
