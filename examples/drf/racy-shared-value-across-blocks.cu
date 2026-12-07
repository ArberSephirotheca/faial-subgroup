// Racy: two blocks b1 != b2 with b1 + x[b1] == b2 + x[b2] write one element.
__global__ void k(int *y, const int *x) {
  __shared__ int s;
  if (threadIdx.x == 0) s = x[blockIdx.x];
  __syncthreads();
  if (threadIdx.x == 0) y[blockIdx.x + s] = blockIdx.x;
}
