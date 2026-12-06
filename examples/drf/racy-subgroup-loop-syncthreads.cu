// The same race across loop iterations with a block barrier; the warp
// reduction after the loop sends the kernel to the subgroup route.
__device__ int warp_reduce_sum(int value);

__global__ void loop_syncthreads(int *out) {
  __shared__ int s[64];
  int v = 0;
  for (int it = 0; it < 4; ++it) {
    s[threadIdx.x] = v;
    __syncthreads();
    v = s[(threadIdx.x + 1) % 64];
  }
  out[threadIdx.x] = warp_reduce_sum(v);
}
