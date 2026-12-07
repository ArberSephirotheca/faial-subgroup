// The value after the loop is unknown to the checker, but each thread
// writes its own element.
__global__ void k(int *y, int n) {
  int c = 0;
  for (int i = 0; i < n; i++) c = i;
  y[threadIdx.x] = c;
}
