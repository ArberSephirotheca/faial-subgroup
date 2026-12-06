// Iteration i+1 writes s[t] while thread t-1 may still read s[t] from
// iteration i: the one __syncwarp per iteration orders the write before the
// read, but nothing orders the read before the next write.
__global__ void loop_syncwarp(int *out) {
  __shared__ int s[32];
  int v = 0;
  for (int it = 0; it < 4; ++it) {
    s[threadIdx.x] = v;
    __syncwarp();
    v = s[(threadIdx.x + 1) % 32];
  }
  out[threadIdx.x] = v;
}
