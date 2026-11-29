// The same view with the same literal stored on both sides. Two stores of
// one literal are taken not to conflict, which cannot be relied on when
// the width of one of them is unknown, so the view gives up its payload.
__global__ void k(int *A) {
  long double *p = (long double *)A;
  if (threadIdx.x == 0) *p = 0;
  if (threadIdx.x == 1) A[3] = 0;
}
