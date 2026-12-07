// DRF with 512 threads: in iteration k the threads below nt = 256 >> k
// read s[tid + nt] and write s[tid]; nt halves only under the guard, so
// once a thread fails tid < nt it never passes it again.
__global__ void k(float *s, int levels) {
  unsigned tid = threadIdx.x;
  unsigned nt = 256;
  for (int i = 0; i < levels; i++) {
    if (tid < nt) {
      s[tid] += s[tid + nt];
      nt >>= 1;
    }
    __syncthreads();
  }
}
