// An offset added after the cast counts in the type cast to: the store is
// to bytes 8i to 8i+7 of A, which are elements 2i and 2i+1. Folding the
// sum into A[i] would read the offset in A's own units, and would take
// the store for one element as well.
__global__ void k(int *A, int i) {
  if (threadIdx.x == 0) *((long *)A + i) = 0;
  if (threadIdx.x == 1) A[2 * i + 1] = 1;
}
