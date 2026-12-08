struct R { unsigned a; unsigned b; __device__ void put(unsigned v) { a = v; } };
// DRF: each thread calls the method on its own element through a pointer.
__global__ void k(R *r) {
  R *p = r + threadIdx.x;
  p->put(threadIdx.x);
}
