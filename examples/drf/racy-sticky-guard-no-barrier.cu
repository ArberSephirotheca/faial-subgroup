// Racy with 512 threads: as drf-sticky-guard-halving.cu without the
// barrier, so thread 128 writes s[128] in iteration 0 while thread 0
// reads it in iteration 1.
__global__ void k(float *s, int levels) {
  unsigned tid = threadIdx.x;
  unsigned nt = 256;
  for (int i = 0; i < levels; i++) {
    if (tid < nt) {
      s[tid] += s[tid + nt];
      nt >>= 1;
    }
  }
}
