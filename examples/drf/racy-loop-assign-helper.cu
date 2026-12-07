// The helper returns n - 1, so for n >= 4 every thread writes y[0].
__device__ int last(int n) {
  int c = 0;
  for (int i = 0; i < n; i++) c = i;
  return c;
}
__global__ void k(int *y, int n) {
  if (last(n) > 2) y[0] = threadIdx.x;
}
