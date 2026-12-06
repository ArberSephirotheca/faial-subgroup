// With blockDim (16, 2), warp 0 holds both rows, so only half of it
// reaches the __syncwarp. With blockDim (32, 2), each row is one warp.
__global__ void y_branch_syncwarp(int *out) {
  __shared__ int s[32];
  if (threadIdx.y == 0) {
    s[threadIdx.x] = threadIdx.x;
    __syncwarp();
    out[threadIdx.x] = s[(threadIdx.x + 1) % 16];
  }
}
