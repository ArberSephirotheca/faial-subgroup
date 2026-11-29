// The other half of racy-ptr-view-cast-subscript.cu: the store covers
// bytes 0 to 3 and the direct write is to byte 4, so keeping the cast must
// not turn the view into one that reaches everything.
__global__ void k(char *A) {
  if (threadIdx.x == 0) ((int *)A)[0] = 1;
  if (threadIdx.x == 1) A[4] = 7;
}
