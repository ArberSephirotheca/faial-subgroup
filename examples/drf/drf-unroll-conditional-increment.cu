// DRF: each thread writes its own pair t[2x], t[2x + 1], the second only
// when 2x + 1 < n. The increment under the condition makes idx unknown in
// a loop; the two literal iterations are unrolled, so it is exact.
__global__ void k(int *t, int n) {
  int base = 2 * threadIdx.x;
  int idx = base;
  for (int j = 0; j < 2; j++) {
    if (base + j < n) {
      t[idx++] = j;
    }
  }
}
