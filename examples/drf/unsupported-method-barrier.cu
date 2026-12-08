struct R { unsigned a; __device__ void put(unsigned v) { a = v; __syncthreads(); } };
// Rejected: the method stores to its object before a barrier, but the
// caller writes the element back after the call. Thread i + 1 stores to
// r[i + 1].a while thread i reads it, a race.
__global__ void k(R *r) {
  unsigned n = r[threadIdx.x + 1].a;
  r[threadIdx.x].put(n);
}
