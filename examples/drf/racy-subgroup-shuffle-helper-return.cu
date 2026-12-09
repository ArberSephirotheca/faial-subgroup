// Not uniform: the shuffle is in the helper, after a loop that some lanes
// leave with return.
__device__ int find(int *a, int key) {
  int v = key;
  for (int i = 0; i < 8; i++) {
    if (a[i] == key) return i;
  }
  v = __shfl_sync(0xffffffff, v, 0);
  return v;
}
__global__ void k(int *y, int *a) {
  int v = find(a, threadIdx.x);
  y[threadIdx.x] = v;
}
