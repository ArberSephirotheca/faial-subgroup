// Racy with 3 threads: threadIdx.x - 2 + 2 is threadIdx.x (mod 2^32), so
// threads 0 and 1 both store to y[0].
__global__ void k(int *y) {
  if (threadIdx.x - 2 + 2 < 2) y[0] = threadIdx.x;
}
