// The store target is a choice between two pointers, which faial cannot
// name, so the kernel is rejected rather than checked without the store.
struct S { int a; int b; };
__global__ void k(S *r, S *q, int c, int *z) { (c ? r : q)->a = threadIdx.x; z[threadIdx.x] = 1; }
