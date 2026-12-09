// Racy: only the first arm runs, so j stays 0 and each thread writes y[0].
__global__ void k(int *y) {
  int i = 2;
  int j = 0;
  int v = (i < 3) ? i++ : j++;
  y[j * threadIdx.x + v - 2] = threadIdx.x;
}
