// Racy: set writes 5 into k through the reference, so every thread stores
// to y[5].
__device__ void set(int &a) { a = 5; }
__global__ void k(int *y) {
  int k = threadIdx.x;
  set(k);
  y[k] = threadIdx.x;
}
