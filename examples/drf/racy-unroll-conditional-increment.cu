// Racy: as drf-unroll-conditional-increment.cu with base = x, so the
// second write of thread x is the first write of thread x + 1.
__global__ void k(int *t, int n) {
  int base = threadIdx.x;
  int idx = base;
  for (int j = 0; j < 2; j++) {
    if (base + j < n) {
      t[idx++] = j;
    }
  }
}
