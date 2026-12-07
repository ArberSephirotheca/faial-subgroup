struct R { unsigned a; };
__device__ void put(R &x, unsigned v) { x.a = v; __syncthreads(); }
// Rejected: a member store through a reference parameter before a barrier
// (thread i + 1 stores to r[i + 1].a while thread i reads it, a race).
__global__ void k(R *r) {
  unsigned n = r[threadIdx.x + 1].a;
  put(r[threadIdx.x], n);
}
