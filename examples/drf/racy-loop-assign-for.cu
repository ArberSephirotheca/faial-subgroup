// After the loop c = n - 1, so for n >= 4 every thread writes y[0].
__global__ void k(int *y, int n) {
  int c = 0;
  for (int i = 0; i < n; i++) c = i;
  if (c > 2) y[0] = threadIdx.x;
}
