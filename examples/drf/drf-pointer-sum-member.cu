// DRF: each thread reads and writes only its own element.
struct S { int a; int b; };
__global__ void k(S *r) { (r + threadIdx.x)->b = (r + threadIdx.x)->a + 1; }
