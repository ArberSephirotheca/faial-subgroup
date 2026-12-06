// blockDim (48, 2): CUDA warp 1 holds threads (32..47, 0) and (0..15, 1),
// and warp 2 holds (16..47, 1). Thread (0, 1) reads the element that
// thread (31, 1) writes, so __syncwarp does not order the two.
__global__ void syncwarp_block_48x2(int *out) {
  __shared__ int s[2][48];
  int x = threadIdx.x, y = threadIdx.y;
  s[y][x] = x;
  __syncwarp();
  if (x < 32)
    out[y * 48 + x] = s[y][31 - x];
}
