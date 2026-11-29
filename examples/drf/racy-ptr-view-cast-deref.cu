// The same view written as a dereference, with the C++ spelling of the
// cast. The eight bytes stored are elements 0 and 1 of A, and the second
// of them is written directly.
__global__ void k(int *A) {
  if (threadIdx.x == 0) *reinterpret_cast<long *>(A) = 0;
  if (threadIdx.x == 1) A[1] = 1;
}
