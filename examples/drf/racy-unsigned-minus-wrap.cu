// Racy with 1002 threads: thread 0 (0 - 1 wraps to 2^32 - 1) and thread 1001
// both pass the test and write y[0].
__global__ void k(int *y) {
  if (threadIdx.x - 1 >= 1000) y[0] = threadIdx.x;
}
