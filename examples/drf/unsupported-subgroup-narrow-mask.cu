// (unsigned char)-1 is 255: this __syncwarp has a mask of eight lanes, and
// does not order lanes 8 and 23.
__global__ void k(int *y) {
  __shared__ int s[32];
  s[threadIdx.x] = threadIdx.x;
  __syncwarp((unsigned char)-1);
  y[threadIdx.x] = s[31 - threadIdx.x];
}
