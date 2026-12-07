// Each block stores the value it loaded from shared memory in its own
// element: the value is data, not part of the index.
__global__ void k(int *y, const int *x) {
  __shared__ int s;
  if (threadIdx.x == 0) s = x[blockIdx.x];
  __syncthreads();
  if (threadIdx.x == 0) y[blockIdx.x] = s;
}
