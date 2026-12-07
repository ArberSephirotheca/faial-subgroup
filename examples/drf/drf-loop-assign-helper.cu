// The helper's value is unknown to the checker, but each thread writes its
// own element.
__device__ int last(int n) {
  int c = 0;
  for (int i = 0; i < n; i++) c = i;
  return c;
}
__global__ void k(int *y, int n) { y[threadIdx.x] = last(n); }
