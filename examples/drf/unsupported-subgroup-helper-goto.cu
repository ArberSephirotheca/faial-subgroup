// The same for a goto in a helper that the kernel calls.
__device__ int pick(int v, int n) {
  if (n > 0) goto out;
  v += 1;
out:
  return v;
}
__global__ void k(int *y, int n) {
  int v = pick(threadIdx.x, n);
  v += __shfl_xor_sync(0xffffffff, v, 1);
  y[threadIdx.x] = v;
}
