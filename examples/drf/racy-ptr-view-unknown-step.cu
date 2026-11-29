// A view at a type whose step the analysis does not know. Neither where an
// access through it lands nor how many elements it covers can be said, so
// it is taken to reach any element of A. Reading it in A's own units
// instead would put this store on A[0] alone.
__global__ void k(int *A) {
  long double *p = (long double *)A;
  if (threadIdx.x == 0) *p = 0;
  if (threadIdx.x == 1) A[3] = 1;
}
