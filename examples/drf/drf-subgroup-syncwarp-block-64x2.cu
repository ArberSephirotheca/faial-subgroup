// blockDim (64, 2): each warp is 32 threads of one row, so thread (x, y)
// with x < 32 and thread (31 - x, y) are in one warp and __syncwarp
// orders the write and the read.
__global__ void syncwarp_block_64x2(int *out) {
  __shared__ int s[2][64];
  int x = threadIdx.x, y = threadIdx.y;
  s[y][x] = x;
  __syncwarp();
  if (x < 32)
    out[y * 64 + x] = s[y][31 - x];
}
