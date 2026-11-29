// The other half of drf-arg-record-offset-fields.cu: the threads are three
// records apart and store four, so the last of one is the first of the
// next.
struct Pair { int a; int b; };

__device__ void store(Pair *p, int v) {
  for (int i = 0; i < 4; i++) {
    p[i].a = v;
    p[i].b = v;
  }
}

__global__ void k(Pair *out) {
  store(out + threadIdx.x * 3, threadIdx.x);
}
