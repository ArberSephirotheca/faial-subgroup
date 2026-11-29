// The expression form of a pointer view: the cast sits at the subscript
// rather than at a declaration, so there is no pointer variable whose type
// could carry the width. The store covers bytes 0 to 3 of A and meets the
// direct write to byte 3. Reading the subscript as A[0] would cover one
// byte and lose the collision.
__global__ void k(char *A) {
  if (threadIdx.x == 0) ((int *)A)[0] = 1;
  if (threadIdx.x == 1) A[3] = 7;
}
