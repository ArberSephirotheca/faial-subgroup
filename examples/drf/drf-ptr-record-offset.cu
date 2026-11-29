// A pointer into an array of records, taken with no cast. The memory behind
// R is cells of the fields' type and p steps by the record, so the two
// types differ without anything having been retyped: p counts in R's own
// units, and thread t stores field q of record t + 6, which no other
// thread touches. Taking the difference in types for a cast put the store
// anywhere in R.
struct Quad { short p; short q; short r; short s; };

__global__ void k(Quad *R) {
  Quad *p = R + 5;
  p[threadIdx.x + 1].q = threadIdx.x;
}
