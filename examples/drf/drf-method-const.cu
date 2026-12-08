struct R { unsigned a; unsigned b; __device__ unsigned get() const { return a; } };
// DRF: a const method only reads r[0].
__global__ void k(R *r, unsigned *out) {
  out[threadIdx.x] = r[0].get();
}
