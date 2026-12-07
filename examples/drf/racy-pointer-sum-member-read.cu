// Racy: thread 0 writes r[0].a while the others read it.
struct S { int a; int b; };
__global__ void k(S *r, int *z) {
  if (threadIdx.x == 0) r[0].a = 1;
  else z[threadIdx.x] = (r + 0)->a;
}
