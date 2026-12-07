// A helper that returns early and then mixes its state, as a hash does
// (lookup3's final, as in HeCBench jenkins-hash). If-conversion of the
// return copied each mixing step into the next one, so the term doubled
// at each step and the check did not end; past a size budget the branch
// is not converted. Each thread writes its own cell.
#define rot(x, k) (((x) << (k)) | ((x) >> (32 - (k))))

__device__ unsigned mix(unsigned a, unsigned b, unsigned c, unsigned k0,
                        unsigned k1, unsigned k2, unsigned n) {
  switch (n) {
    case 12: c += k2; b += k1; a += k0; break;
    case 11: c += k2 & 0xffffff; b += k1; a += k0; break;
    case 10: c += k2 & 0xffff; b += k1; a += k0; break;
    case 9: c += k2 & 0xff; b += k1; a += k0; break;
    case 8: b += k1; a += k0; break;
    case 7: b += k1 & 0xffffff; a += k0; break;
    case 6: b += k1 & 0xffff; a += k0; break;
    case 5: b += k1 & 0xff; a += k0; break;
    case 4: a += k0; break;
    case 3: a += k0 & 0xffffff; break;
    case 2: a += k0 & 0xffff; break;
    case 1: a += k0 & 0xff; break;
    case 0: return c;
  }
  c ^= b; c -= rot(b, 14);
  a ^= c; a -= rot(c, 11);
  b ^= a; b -= rot(a, 25);
  c ^= b; c -= rot(b, 16);
  a ^= c; a -= rot(c, 4);
  b ^= a; b -= rot(a, 14);
  c ^= b; c -= rot(b, 24);
  return c;
}

__global__ void k(unsigned *out, const unsigned *in, unsigned n) {
  unsigned t = threadIdx.x;
  out[t] = mix(in[t], in[t + 1], in[t + 2], in[t + 3], in[t + 4], in[t + 5], n);
}
