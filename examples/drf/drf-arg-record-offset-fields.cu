// The same with a record of two fields, eight bytes: thread t is handed
// the four records from 4t on. Read as bytes, the offset landed part-way
// into the records and the stores came out as ranges that overlapped.
struct Pair { int a; int b; };

__device__ void store(Pair *p, int v) {
  for (int i = 0; i < 4; i++) {
    p[i].a = v;
    p[i].b = v;
  }
}

__global__ void k(Pair *out) {
  store(out + threadIdx.x * 4, threadIdx.x);
}
