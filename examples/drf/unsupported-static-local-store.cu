// Rejected: a static local is one variable for all threads. After one thread
// sets it, another can read that value, so two threads can store to y[0].
__global__ void k(int *y) {
  static int last = 0;
  last = threadIdx.x;
  y[last] = threadIdx.x;
}
