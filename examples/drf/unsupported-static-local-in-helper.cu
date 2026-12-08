__device__ int next_slot() { static int c = 0; return c++; }
// Rejected: the helper's static counter is one variable for all threads.
__global__ void k(int *y) {
  y[next_slot()] = threadIdx.x;
}
