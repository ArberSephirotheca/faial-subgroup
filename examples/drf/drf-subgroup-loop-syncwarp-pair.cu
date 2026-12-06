// A second __syncwarp orders the read before the next iteration's write,
// so the kernel is free of data races.
__global__ void loop_syncwarp_pair(int *out) {
  __shared__ int s[32];
  int v = 0;
  for (int it = 0; it < 4; ++it) {
    s[threadIdx.x] = v;
    __syncwarp();
    v = s[(threadIdx.x + 1) % 32];
    __syncwarp();
  }
  out[threadIdx.x] = v;
}
