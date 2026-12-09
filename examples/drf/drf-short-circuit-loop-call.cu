// DRF: the loop condition calls a helper that reads; each thread writes its own cell.
__device__ int ok(int *a, int i) { return a[i] > 0; }
__global__ void k(int *y, int *a) {
  int c = 0;
  for (int i = 0; i < 4 && ok(a, i); i++) c++;
  y[threadIdx.x] = c;
}
