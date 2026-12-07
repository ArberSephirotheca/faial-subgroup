// Racy: f returns from inside a loop for t > 0, then every thread stores
// to y[0].
__device__ void f(unsigned t, int n) {
  for (int i = 0; i < n; i++) { if (t > 0) return; }
}
__global__ void k(int *y, int n) {
  f(threadIdx.x, n);
  y[0] = threadIdx.x;
}
