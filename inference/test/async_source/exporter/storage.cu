__global__ void storage_probe() {
  unsigned int automatic = 0;
  static unsigned int persistent = 0;
  __shared__ unsigned int tile[2];
  for (static unsigned int generation = 0; generation < 2; ++generation) {
    tile[automatic] = persistent;
  }
}
