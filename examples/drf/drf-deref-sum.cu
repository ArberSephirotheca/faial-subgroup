// The other half of racy-deref-sum.cu: every thread stores its own cell,
// with the address written as a sum of three terms.
__global__ void k(int *A, int i) {
  *(A + i + threadIdx.x) = 0;
}
