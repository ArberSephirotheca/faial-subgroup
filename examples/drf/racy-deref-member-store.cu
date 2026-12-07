// Racy: every thread writes r[0].a.
struct S { int a; int b; };
__global__ void k(S *r, int *z) { (*r).a = threadIdx.x; z[threadIdx.x] = 1; }
