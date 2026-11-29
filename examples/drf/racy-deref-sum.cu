// A dereference of a sum of more than one term. Only *(A + n) was read as
// a subscript; this shape matched nothing and left no access behind, so
// the store vanished and the kernel was reported data-race free.
__global__ void k(int *A, int i, int j) {
  if (threadIdx.x == 0) *(A + i + j) = 0;
  if (threadIdx.x == 1) A[i + j] = 1;
}
