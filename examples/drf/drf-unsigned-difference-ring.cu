// DRF: the ring neighbor. Thread 0 stores to y[blockDim.x - 1] and thread
// t > 0 to y[t - 1].
__global__ void k(int *y) {
  int l = threadIdx.x - 1;
  y[(l + blockDim.x) % blockDim.x] = threadIdx.x;
}
