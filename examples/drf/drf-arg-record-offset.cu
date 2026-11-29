// A pointer to a record steps by the record, so the offset of an argument
// counts records: thread t is handed the eight records from 8t on and
// stores all of them. The offset used to stay in records while the callee
// read it back as bytes and divided by the width of a cell, which halved
// it for this two-byte record, the shape of __nv_bfloat16, and put thread
// 1's first record on thread 0's fifth.
struct Half { unsigned short bits; };

__device__ void store(Half *p, unsigned short v) {
  for (int i = 0; i < 8; i++) p[i].bits = v;
}

__global__ void k(Half *out) {
  store(out + threadIdx.x * 8, threadIdx.x);
}
