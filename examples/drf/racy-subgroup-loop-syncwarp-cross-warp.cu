// __syncwarp orders the threads of one warp only: thread t of warp 0 reads
// the element that thread t + 32 of warp 1 writes in the same iteration.
__global__ void loop_syncwarp_cross_warp(int *out) {
  __shared__ int s[64];
  int v = 0;
  for (int it = 0; it < 4; ++it) {
    s[threadIdx.x] = v;
    __syncwarp();
    v = s[(threadIdx.x + 32) % 64];
    __syncwarp();
  }
  out[threadIdx.x] = v;
}
