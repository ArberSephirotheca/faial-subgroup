// The other half of drf-arg-record-offset.cu, and the reason the halved
// offset was more than a false alarm. Thread t stores record 2t through
// the call, so thread 3 stores record 6, which thread 0 stores directly.
// With the offset halved the call reached records 0 to 3 only, and with
// four threads nothing was left to meet the direct store.
struct Half { unsigned short bits; };

__device__ void store(Half *p, unsigned short v) {
  p[0].bits = v;
}

__global__ void k(Half *out) {
  store(out + threadIdx.x * 2, threadIdx.x);
  if (threadIdx.x == 0) out[6].bits = 9;
}
