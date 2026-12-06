// A real CUDA kernel. These switches remove or alter actual instructions;
// they are compiler test controls, never verifier annotations.
__device__ unsigned long long __cvta_generic_to_shared(const void *);
#ifdef FAULT_HELPER
__device__ void opaque_effect(int *);
#endif

__global__ void native_copy(const int *src, int *dst, unsigned int N) {
  __shared__ int tile[4];
  const unsigned int lane = threadIdx.x;
#ifdef FAULT_OVERFLOW
    const int overflow = 2147483647 + (int)lane;
#endif
#ifdef FAULT_STATIC_LOCAL
  static unsigned int saved = 0;
#endif
#ifdef FAULT_STATIC_LOOP
  for (static unsigned int k = 0; k < N; ++k) {
#elif defined(SIGNED_LOOP)
  for (int k = 0; k < N; ++k) {
#else
  for (unsigned int k = 0; k < N; ++k) {
#endif
#ifdef ONE_SLOT
    const unsigned int index = lane;
#else
    const unsigned int index = 2 * (k % 2) + lane;
#endif
    #ifdef FAULT_ADDRESS
    const unsigned int shared = (unsigned int)(unsigned long long)(tile + index);
#else
    const unsigned int shared = (unsigned int)__cvta_generic_to_shared(tile + index);
#endif
    asm volatile("cp.async.ca.shared.global [%0], [%1], 4;"
                 :: "r"(shared), "l"(src + 2 * k + lane) : "memory");
#ifndef FAULT_NO_COMMIT
    asm volatile("cp.async.commit_group;" ::: "memory");
#endif
#ifndef FAULT_NO_WAIT
#ifdef FAULT_WAIT_ONE
    asm volatile("cp.async.wait_group 1;" ::: "memory");
#else
    asm volatile("cp.async.wait_group 0;" ::: "memory");
#endif
#endif
#ifndef FAULT_NO_READY
#ifdef FAULT_PARTICIPANT
    if (lane == 0)
#endif
      __syncthreads();
#endif
#ifdef ONE_SLOT
    dst[2 * k + lane] = tile[(lane + 1) % 2];
#else
    dst[2 * k + lane] = tile[2 * (k % 2) + (lane + 1) % 2];
#endif
#ifndef FAULT_NO_REUSE
    __syncthreads();
#endif
  }
#ifdef FAULT_HELPER
  opaque_effect(dst);
#endif
}

// An ordinary entry in the same translation unit checks per-kernel isolation.
__global__ void ordinary_safe(int *dst) { dst[threadIdx.x] = threadIdx.x; }

// The legacy source route must propagate an async rejection through helpers.
__device__ void async_helper() {
    asm volatile("cp.async.wait_group 0;" ::: "memory");
}
__global__ void async_helper_caller() { async_helper(); }
