// Uniform: continue ends one iteration only, so every lane is at the
// shuffle of the next iteration.
__global__ void k(int *y) {
  int v = threadIdx.x;
  for (int i = 0; i < 4; i++) {
    v += __shfl_xor_sync(0xffffffff, v, 1);
    if (threadIdx.x % 4 == i) continue;
    y[threadIdx.x * 4 + i] = v;
  }
}
