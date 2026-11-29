// The expression form of a pointer view, where the cast sits at the
// subscript rather than at a declaration, with a record as the view. The
// parser deletes a cast whose sides are not both integer scalars, so
// ((F4 *)A)[0] used to reach the D-AST as A[0] with no trace of the width,
// and faial reported the kernel data-race free although the store covers
// elements 0 to 3 and collides with the direct write to element 3.
//
// The type of the access survives the deleted cast, and the base is now
// given the pointer type the access goes through. For a scalar view that
// resolves the access (racy-ptr-view-cast-subscript.cu). For a record the
// fields are bound to the bytes they cover only when the pointer is
// declared (F4 *p = (F4 *)A), so this kernel is declined as an unsupported
// field access. That is the sound answer, and it is not yet the precise
// one.
struct F4 { float x, y, z, w; };

__global__ void k(float *A, F4 v) {
  if (threadIdx.x == 0) ((F4 *)A)[0] = v;
  if (threadIdx.x == 1) A[3] = 7.0f;
}
