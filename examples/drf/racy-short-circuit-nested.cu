// Racy: thread 3 passes the first operand, fails the second, and runs i++;
// threads 3 and 4 then write y[4].
__global__ void k(int *y, int n) {
  int i = 0;
  if (threadIdx.x == 3 && (n > 1000000 || i++ == 0)) { }
  y[i + threadIdx.x] = threadIdx.x;
}
