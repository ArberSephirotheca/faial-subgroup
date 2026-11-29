// The other half of racy-ptr-view-int128.cu: thread t stores the four
// elements 4t to 4t+3 as one 128-bit word, which is how a vectorised copy
// is written, and no two threads share an element.
__global__ void k(int *A) {
  __uint128_t *p = reinterpret_cast<__uint128_t *>(A) + threadIdx.x;
  *p = 0;
}
