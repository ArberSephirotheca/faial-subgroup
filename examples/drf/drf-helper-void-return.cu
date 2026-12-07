// DRF: f writes y[t] only where t < n; the return guards the helper only.
__device__ void f(int *y, unsigned t, unsigned n) {
  if (t >= n) return;
  y[t] = 1;
}
__global__ void k(int *y, unsigned n) {
  f(y, threadIdx.x, n);
  y[threadIdx.x + 4096] = threadIdx.x;
}
