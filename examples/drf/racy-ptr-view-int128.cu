// A 128-bit integer is wider than any scalar the analysis has a domain
// for, and a pointer to one still steps by sixteen bytes. The store is to
// elements 0 to 3 of A. With no width for the type the view stepped in
// ints, and the store was taken for a store to A[0].
__global__ void k(int *A) {
  __uint128_t *p = reinterpret_cast<__uint128_t *>(A);
  if (threadIdx.x == 0) *p = 0;
  if (threadIdx.x == 1) A[3] = 1;
}
