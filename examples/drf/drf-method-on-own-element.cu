struct R { unsigned a; unsigned b; __device__ void put(unsigned v) { a = v; } };
// DRF: each thread calls the method on its own element.
__global__ void k(R *r) {
  r[threadIdx.x].put(threadIdx.x);
}
