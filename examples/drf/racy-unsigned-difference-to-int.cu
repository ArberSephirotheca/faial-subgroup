// Racy with 3 threads: thread 0 has left = -1 -> 1; thread 2 has left = 1.
__global__ void k(int *y) {
  int left = threadIdx.x - 1;
  if (left < 0) left = 1;
  y[left] = threadIdx.x;
}
