/** Doubles y. */
__global__ void scale(float *y);
// DRF: one kernel, declared with a documentation comment and then defined.
// The comment made the declaration a second kernel, so the subgroup route
// renamed the definition scale_2 and lost its result.
__global__ void scale(float *y) { y[threadIdx.x] *= 2; }
