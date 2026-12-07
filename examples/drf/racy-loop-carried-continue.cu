// Racy for n == 2: only i == 0 reaches c += 1, so c == 1 and every
// thread writes y[0].
__global__ void k(int *y, int n) {
  int c = 0;
  for (int i = 0; i < n; i++) {
    if (i % 2 == 1) continue;
    c += 1;
  }
  if (c == 1 && n == 2) y[0] = threadIdx.x;
}
