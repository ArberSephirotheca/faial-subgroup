// Two kernels named k. The first is rejected (it writes a static local);
// the second is DRF. With --subgroup-size the routes numbered the two
// differently, and the run stopped instead of giving both results.
__global__ void k(int *y) { static int s; s = 1; y[threadIdx.x] = s; }
__global__ void k(float *y) { y[threadIdx.x] = 1; }
