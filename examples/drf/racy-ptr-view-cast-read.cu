// The load side: eight bytes are read through the cast, elements 0 and 1
// of A, and element 1 is stored by another thread.
__global__ void k(int *A, long *out) {
  if (threadIdx.x == 0) out[0] = *reinterpret_cast<long *>(A);
  if (threadIdx.x == 1) A[1] = 1;
}
