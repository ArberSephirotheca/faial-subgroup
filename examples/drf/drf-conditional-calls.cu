// DRF: each arm calls a helper that writes the thread's own cell.
__device__ int f(int *y, int t) { y[2 * t] = t; return 1; }
__device__ int g(int *y, int t) { y[2 * t + 1] = t; return 2; }
__global__ void k(int *y, int *z) {
  int v = (threadIdx.x % 2 == 0) ? f(y, threadIdx.x) : g(y, threadIdx.x);
  z[threadIdx.x] = v;
}
