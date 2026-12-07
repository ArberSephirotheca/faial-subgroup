// Racy: threads 0-3 pass tid < 4, so all of them set c = 1 and write
// t[0]. If-conversion merged n first and tested tid < n with n == 1.
__global__ void k(int *t) {
  unsigned tid = threadIdx.x;
  unsigned n = 4;
  unsigned c = 0;
  if (tid < n) {
    n = n >> 2;
    c = 1;
  }
  if (c == 1) t[0] = tid;
}
