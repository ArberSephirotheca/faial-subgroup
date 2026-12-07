// Racy: for tid < 4 the branch swaps a and b, so a == 7 and every such
// thread writes t[0]; a cycle of merges needs the old values.
__global__ void k(int *t) {
  unsigned tid = threadIdx.x;
  int a = 3;
  int b = 7;
  if (tid < 4) {
    int x = a;
    a = b;
    b = x;
  }
  if (a == 7 && b == 3) t[0] = tid;
}
