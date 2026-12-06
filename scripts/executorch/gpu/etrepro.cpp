// Run ExecuTorch Vulkan shader variants with the dispatch parameters that
// ExecuTorch's host code uses, and check the results.
//
//   etrepro qcs4w <spv> <N> <M> <K> <runs>
//   etrepro reduce2d <spv> <counted 0|1> <lx> <ly> <lz> <C> <H> <W> <runs>
//
// No robustness feature is enabled (ExecuTorch enables none). The steps that
// build the shaders and this program are in documentation/executorch.md.
#include <vulkan/vulkan.h>

#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <map>
#include <string>
#include <vector>

#define CHECK(x)                                                             \
  do {                                                                       \
    VkResult r_ = (x);                                                       \
    if (r_ != VK_SUCCESS) {                                                  \
      std::fprintf(stderr, "%s failed: %d (line %d)\n", #x, r_, __LINE__);  \
      std::exit(3);                                                          \
    }                                                                        \
  } while (0)

static VkInstance inst;
static VkPhysicalDevice pd;
static VkDevice dev;
static VkQueue queue;
static uint32_t qfam;
static VkCommandPool pool;
static VkPhysicalDeviceMemoryProperties memprops;

static uint32_t mem_type(uint32_t bits, VkMemoryPropertyFlags want) {
  for (uint32_t i = 0; i < memprops.memoryTypeCount; ++i)
    if ((bits & (1u << i)) && (memprops.memoryTypes[i].propertyFlags & want) == want) return i;
  std::fprintf(stderr, "no memory type\n");
  std::exit(3);
}

static void init() {
  VkApplicationInfo app{VK_STRUCTURE_TYPE_APPLICATION_INFO};
  app.apiVersion = VK_API_VERSION_1_1;
  VkInstanceCreateInfo ici{VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO};
  ici.pApplicationInfo = &app;
  CHECK(vkCreateInstance(&ici, nullptr, &inst));
  uint32_t n = 0;
  vkEnumeratePhysicalDevices(inst, &n, nullptr);
  std::vector<VkPhysicalDevice> pds(n);
  vkEnumeratePhysicalDevices(inst, &n, pds.data());
  pd = pds.at(0);
  VkPhysicalDeviceProperties props;
  vkGetPhysicalDeviceProperties(pd, &props);
  std::printf("device: %s, driver %u, api %u.%u\n", props.deviceName, props.driverVersion,
              VK_VERSION_MAJOR(props.apiVersion), VK_VERSION_MINOR(props.apiVersion));
  vkGetPhysicalDeviceMemoryProperties(pd, &memprops);
  vkGetPhysicalDeviceQueueFamilyProperties(pd, &n, nullptr);
  std::vector<VkQueueFamilyProperties> qf(n);
  vkGetPhysicalDeviceQueueFamilyProperties(pd, &n, qf.data());
  qfam = UINT32_MAX;
  for (uint32_t i = 0; i < n; ++i)
    if (qf[i].queueFlags & VK_QUEUE_COMPUTE_BIT) { qfam = i; break; }
  float prio = 1.0f;
  VkDeviceQueueCreateInfo qci{VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO};
  qci.queueFamilyIndex = qfam;
  qci.queueCount = 1;
  qci.pQueuePriorities = &prio;
  VkPhysicalDeviceFeatures feats{};  // nothing enabled, as in ExecuTorch
  VkDeviceCreateInfo dci{VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO};
  dci.queueCreateInfoCount = 1;
  dci.pQueueCreateInfos = &qci;
  dci.pEnabledFeatures = &feats;
  CHECK(vkCreateDevice(pd, &dci, nullptr, &dev));
  vkGetDeviceQueue(dev, qfam, 0, &queue);
  VkCommandPoolCreateInfo pci{VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO};
  pci.queueFamilyIndex = qfam;
  pci.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
  CHECK(vkCreateCommandPool(dev, &pci, nullptr, &pool));
}

struct Buf {
  VkBuffer b;
  VkDeviceMemory m;
  VkDeviceSize size;
  void* p;
};

static Buf make_buf(VkDeviceSize size, VkBufferUsageFlags usage) {
  Buf r{};
  r.size = size;
  VkBufferCreateInfo bci{VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO};
  bci.size = size;
  bci.usage = usage | VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT;
  CHECK(vkCreateBuffer(dev, &bci, nullptr, &r.b));
  VkMemoryRequirements req;
  vkGetBufferMemoryRequirements(dev, r.b, &req);
  VkMemoryAllocateInfo mai{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};
  mai.allocationSize = req.size;
  mai.memoryTypeIndex =
      mem_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
  CHECK(vkAllocateMemory(dev, &mai, nullptr, &r.m));
  CHECK(vkBindBufferMemory(dev, r.b, r.m, 0));
  CHECK(vkMapMemory(dev, r.m, 0, size, 0, &r.p));
  return r;
}

struct Img {
  VkImage i;
  VkDeviceMemory m;
  VkImageView v;
  uint32_t w, h, d;
  bool is3d;
};

static VkCommandBuffer begin() {
  VkCommandBufferAllocateInfo ai{VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO};
  ai.commandPool = pool;
  ai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
  ai.commandBufferCount = 1;
  VkCommandBuffer cb;
  CHECK(vkAllocateCommandBuffers(dev, &ai, &cb));
  VkCommandBufferBeginInfo bi{VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO};
  bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
  CHECK(vkBeginCommandBuffer(cb, &bi));
  return cb;
}

static void submit(VkCommandBuffer cb) {
  CHECK(vkEndCommandBuffer(cb));
  VkFenceCreateInfo fci{VK_STRUCTURE_TYPE_FENCE_CREATE_INFO};
  VkFence f;
  CHECK(vkCreateFence(dev, &fci, nullptr, &f));
  VkSubmitInfo si{VK_STRUCTURE_TYPE_SUBMIT_INFO};
  si.commandBufferCount = 1;
  si.pCommandBuffers = &cb;
  CHECK(vkQueueSubmit(queue, 1, &si, f));
  VkResult r = vkWaitForFences(dev, 1, &f, VK_TRUE, 20ull * 1000 * 1000 * 1000);  // 20 s limit
  if (r != VK_SUCCESS) {
    std::fprintf(stderr, "fence wait: %d\n", r);
    std::exit(4);
  }
  vkDestroyFence(dev, f, nullptr);
  vkFreeCommandBuffers(dev, pool, 1, &cb);
}

static void barrier_all(VkCommandBuffer cb) {
  VkMemoryBarrier mb{VK_STRUCTURE_TYPE_MEMORY_BARRIER};
  mb.srcAccessMask = VK_ACCESS_MEMORY_WRITE_BIT;
  mb.dstAccessMask = VK_ACCESS_MEMORY_READ_BIT | VK_ACCESS_MEMORY_WRITE_BIT | VK_ACCESS_HOST_READ_BIT;
  vkCmdPipelineBarrier(cb, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,
                       VK_PIPELINE_STAGE_ALL_COMMANDS_BIT | VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &mb, 0, nullptr, 0,
                       nullptr);
}

static Img make_img(uint32_t w, uint32_t h, uint32_t d, bool is3d) {
  Img r{};
  r.w = w; r.h = h; r.d = d; r.is3d = is3d;
  VkImageCreateInfo ici{VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO};
  ici.imageType = is3d ? VK_IMAGE_TYPE_3D : VK_IMAGE_TYPE_2D;
  ici.format = VK_FORMAT_R32G32B32A32_SFLOAT;
  ici.extent = {w, h, d};
  ici.mipLevels = 1;
  ici.arrayLayers = 1;
  ici.samples = VK_SAMPLE_COUNT_1_BIT;
  ici.tiling = VK_IMAGE_TILING_OPTIMAL;
  ici.usage = VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_STORAGE_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
              VK_IMAGE_USAGE_TRANSFER_DST_BIT;
  ici.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
  CHECK(vkCreateImage(dev, &ici, nullptr, &r.i));
  VkMemoryRequirements req;
  vkGetImageMemoryRequirements(dev, r.i, &req);
  VkMemoryAllocateInfo mai{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};
  mai.allocationSize = req.size;
  mai.memoryTypeIndex = mem_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
  CHECK(vkAllocateMemory(dev, &mai, nullptr, &r.m));
  CHECK(vkBindImageMemory(dev, r.i, r.m, 0));
  VkImageViewCreateInfo vci{VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO};
  vci.image = r.i;
  vci.viewType = is3d ? VK_IMAGE_VIEW_TYPE_3D : VK_IMAGE_VIEW_TYPE_2D;
  vci.format = ici.format;
  vci.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
  CHECK(vkCreateImageView(dev, &vci, nullptr, &r.v));
  VkCommandBuffer cb = begin();
  VkImageMemoryBarrier ib{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};
  ib.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
  ib.newLayout = VK_IMAGE_LAYOUT_GENERAL;
  ib.srcQueueFamilyIndex = ib.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
  ib.image = r.i;
  ib.subresourceRange = vci.subresourceRange;
  ib.dstAccessMask = VK_ACCESS_MEMORY_READ_BIT | VK_ACCESS_MEMORY_WRITE_BIT;
  vkCmdPipelineBarrier(cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, 0, 0, nullptr, 0,
                       nullptr, 1, &ib);
  submit(cb);
  return r;
}

static void img_copy(Img& im, Buf& staging, bool to_image) {
  VkCommandBuffer cb = begin();
  VkBufferImageCopy c{};
  c.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
  c.imageExtent = {im.w, im.h, im.d};
  if (to_image)
    vkCmdCopyBufferToImage(cb, staging.b, im.i, VK_IMAGE_LAYOUT_GENERAL, 1, &c);
  else
    vkCmdCopyImageToBuffer(cb, im.i, VK_IMAGE_LAYOUT_GENERAL, staging.b, 1, &c);
  barrier_all(cb);
  submit(cb);
}

struct Binding {
  VkDescriptorType type;
  Buf* buf;
  Img* img;
};

struct Pipe {
  VkShaderModule sm;
  VkDescriptorSetLayout dsl;
  VkPipelineLayout pl;
  VkPipeline p;
  VkDescriptorPool dp;
  VkDescriptorSet ds;
  VkSampler sampler;
};

static Pipe make_pipe(const char* spv, const std::vector<Binding>& binds, uint32_t pc_size,
                      const std::vector<int32_t>& spec) {
  Pipe r{};
  std::ifstream f(spv, std::ios::binary);
  std::vector<char> code((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
  if (code.empty()) { std::fprintf(stderr, "cannot read %s\n", spv); std::exit(3); }
  VkShaderModuleCreateInfo smi{VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO};
  smi.codeSize = code.size();
  smi.pCode = reinterpret_cast<const uint32_t*>(code.data());
  CHECK(vkCreateShaderModule(dev, &smi, nullptr, &r.sm));
  std::vector<VkDescriptorSetLayoutBinding> lb;
  std::map<VkDescriptorType, uint32_t> counts;
  for (uint32_t i = 0; i < binds.size(); ++i) {
    VkDescriptorSetLayoutBinding b{};
    b.binding = i;
    b.descriptorType = binds[i].type;
    b.descriptorCount = 1;
    b.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    lb.push_back(b);
    counts[binds[i].type]++;
  }
  VkDescriptorSetLayoutCreateInfo dli{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO};
  dli.bindingCount = lb.size();
  dli.pBindings = lb.data();
  CHECK(vkCreateDescriptorSetLayout(dev, &dli, nullptr, &r.dsl));
  VkPushConstantRange pcr{VK_SHADER_STAGE_COMPUTE_BIT, 0, pc_size};
  VkPipelineLayoutCreateInfo pli{VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO};
  pli.setLayoutCount = 1;
  pli.pSetLayouts = &r.dsl;
  pli.pushConstantRangeCount = pc_size ? 1 : 0;
  pli.pPushConstantRanges = &pcr;
  CHECK(vkCreatePipelineLayout(dev, &pli, nullptr, &r.pl));
  std::vector<VkSpecializationMapEntry> me;
  for (uint32_t i = 0; i < spec.size(); ++i) me.push_back({i, i * 4u, 4u});
  VkSpecializationInfo si{(uint32_t)me.size(), me.data(), spec.size() * 4, spec.data()};
  VkComputePipelineCreateInfo cpi{VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO};
  cpi.stage = {VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO};
  cpi.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
  cpi.stage.module = r.sm;
  cpi.stage.pName = "main";
  cpi.stage.pSpecializationInfo = &si;
  cpi.layout = r.pl;
  CHECK(vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &cpi, nullptr, &r.p));
  std::vector<VkDescriptorPoolSize> ps;
  for (auto& kv : counts) ps.push_back({kv.first, kv.second});
  VkDescriptorPoolCreateInfo dpi{VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO};
  dpi.maxSets = 1;
  dpi.poolSizeCount = ps.size();
  dpi.pPoolSizes = ps.data();
  CHECK(vkCreateDescriptorPool(dev, &dpi, nullptr, &r.dp));
  VkDescriptorSetAllocateInfo dai{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO};
  dai.descriptorPool = r.dp;
  dai.descriptorSetCount = 1;
  dai.pSetLayouts = &r.dsl;
  CHECK(vkAllocateDescriptorSets(dev, &dai, &r.ds));
  VkSamplerCreateInfo sci{VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO};
  sci.magFilter = sci.minFilter = VK_FILTER_NEAREST;
  sci.addressModeU = sci.addressModeV = sci.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_BORDER;
  sci.borderColor = VK_BORDER_COLOR_FLOAT_TRANSPARENT_BLACK;
  CHECK(vkCreateSampler(dev, &sci, nullptr, &r.sampler));
  std::vector<VkDescriptorBufferInfo> bi(binds.size());
  std::vector<VkDescriptorImageInfo> ii(binds.size());
  std::vector<VkWriteDescriptorSet> w;
  for (uint32_t i = 0; i < binds.size(); ++i) {
    VkWriteDescriptorSet ws{VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET};
    ws.dstSet = r.ds;
    ws.dstBinding = i;
    ws.descriptorCount = 1;
    ws.descriptorType = binds[i].type;
    if (binds[i].buf) {
      bi[i] = {binds[i].buf->b, 0, VK_WHOLE_SIZE};
      ws.pBufferInfo = &bi[i];
    } else {
      ii[i] = {r.sampler, binds[i].img->v, VK_IMAGE_LAYOUT_GENERAL};
      ws.pImageInfo = &ii[i];
    }
    w.push_back(ws);
  }
  vkUpdateDescriptorSets(dev, w.size(), w.data(), 0, nullptr);
  return r;
}

// Dispatch [reps] times in one command buffer; returns milliseconds.
static double dispatch(Pipe& p, const void* pc, uint32_t pc_size, uint32_t gx, uint32_t gy, uint32_t gz,
                       int reps = 1) {
  VkCommandBuffer cb = begin();
  vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_COMPUTE, p.p);
  vkCmdBindDescriptorSets(cb, VK_PIPELINE_BIND_POINT_COMPUTE, p.pl, 0, 1, &p.ds, 0, nullptr);
  if (pc_size) vkCmdPushConstants(cb, p.pl, VK_SHADER_STAGE_COMPUTE_BIT, 0, pc_size, pc);
  for (int i = 0; i < reps; ++i) {
    vkCmdDispatch(cb, gx, gy, gz);
    barrier_all(cb);
  }
  auto t0 = std::chrono::steady_clock::now();
  submit(cb);
  return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
}

static uint32_t div_up(uint32_t a, uint32_t b) { return (a + b - 1) / b; }

// linear_qcs4w_tiled_buffer_buffer_buffer_texture2d_float_o4x1, as
// QuantizedLinearQCSNW.cpp dispatches it: local {64,1,1}; global
// {div_up(N/4, 2) * div_up(M, 1), 1, 1}; push constants = WHCN sizes of out
// {N,M}, mat1 {K,M}, and the prepacked weight {N/2, K}.
static int run_qcs4w(const char* spv, uint32_t N, uint32_t M, uint32_t K, int runs) {
  const uint32_t NT = N / 4;         // output texels per row
  const uint32_t guard = 16;         // texels after the tensor
  const float sentinel = -12345.0f;
  Buf out = make_buf((M * NT + guard) * 16, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
  Buf in = make_buf(M * (K / 4) * 16, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
  const uint32_t wbytes = ((K * (N / 2)) + 3) / 4 * 4;  // uint8 tensor {K, N/2}
  Buf w = make_buf(wbytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
  float* inp = (float*)in.p;
  for (uint32_t m = 0; m < M; ++m)
    for (uint32_t k = 0; k < K; ++k) inp[m * K + k] = float(m + 1);
  std::memset(w.p, 0x99, wbytes);  // every 4-bit weight is 9, i.e. 1 after the -8 offset
  Img scales = make_img(NT, 1, 1, false);
  Buf st = make_buf(NT * 16, VK_BUFFER_USAGE_TRANSFER_SRC_BIT);
  for (uint32_t i = 0; i < NT * 4; ++i) ((float*)st.p)[i] = 1.0f;
  img_copy(scales, st, true);
  Pipe p = make_pipe(spv,
                     {{VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, &out, nullptr},
                      {VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, &in, nullptr},
                      {VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, &w, nullptr},
                      {VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, nullptr, &scales}},
                     48, {64, 1, 1});
  int32_t pc[12] = {(int32_t)N, (int32_t)M, 1, 1, (int32_t)K, (int32_t)M, 1, 1, (int32_t)(N / 2), (int32_t)K, 1, 1};
  const uint32_t gwg_x = div_up(NT, 2) * M;
  std::printf("qcs4w: N=%u (N %% 8 = %u) M=%u K=%u; global {%u,1,1}, local {64,1,1}, %u workgroups; runs=%d\n", N,
              N % 8, M, K, gwg_x, div_up(gwg_x, 64), runs);
  std::vector<int> wrong_count(M * NT, 0);
  std::map<std::string, int> wrong_values;
  int guard_written = 0, other_wrong = 0;
  for (int run = 0; run < runs; ++run) {
    float* o = (float*)out.p;
    for (uint32_t i = 0; i < (M * NT + guard) * 4; ++i) o[i] = sentinel;
    dispatch(p, pc, 48, div_up(gwg_x, 64), 1, 1);
    for (uint32_t m = 0; m < M; ++m)
      for (uint32_t t = 0; t < NT; ++t) {
        const float expect = float(K * (m + 1));
        bool ok = true;
        for (int c = 0; c < 4; ++c) ok = ok && o[(m * NT + t) * 4 + c] == expect;
        if (!ok) {
          wrong_count[m * NT + t]++;
          if (t != 0) other_wrong++;
          char b[96];
          std::snprintf(b, sizeof b, "row %u texel %u: got %g, expected %g", m, t, o[(m * NT + t) * 4], expect);
          if (run == 0 && wrong_values.size() < 6) wrong_values[b]++;
        }
      }
    bool g = false;
    for (uint32_t i = M * NT * 4; i < (M * NT + guard) * 4; ++i) g = g || o[i] != sentinel;
    if (g) {
      guard_written++;
      if (run == 0)
        std::printf("  run 0: texel %u (one past the tensor) = %g %g %g %g\n", M * NT, o[M * NT * 4],
                    o[M * NT * 4 + 1], o[M * NT * 4 + 2], o[M * NT * 4 + 3]);
    }
  }
  int rows_hit = 0, total = 0;
  for (uint32_t m = 1; m < M; ++m) {
    if (wrong_count[m * NT]) rows_hit++;
    total += wrong_count[m * NT];
  }
  std::printf("  first texel of a row (rows 1..%u) wrong: %d of %u rows at least once; %d of %u row-runs\n", M - 1,
              rows_hit, M - 1, total, (M - 1) * runs);
  std::printf("  row 0 texel 0 wrong in %d runs; other texels wrong: %d\n", wrong_count[0], other_wrong);
  std::printf("  write past the end of the tensor: %d of %d runs\n", guard_written, runs);
  for (auto& kv : wrong_values) std::printf("  e.g. %s\n", kv.first.c_str());
  if (rows_hit) {
    std::printf("  rows with a wrong first texel (run counts):");
    for (uint32_t m = 1; m < M; ++m)
      if (wrong_count[m * NT]) std::printf(" %u:%d", m, wrong_count[m * NT]);
    std::printf("\n");
  }
  return 0;
}

// sum2d_float (texture3d), as Reduce.cpp dispatches it for dims [-2, -1] of
// an NCHW input with keepdim: channels-packed, so packed_dim = 2 (C),
// reduce_dim1 = 1 (H), reduce_dim2 = 0 (W), group_dim = 2. Global
// {1, 1, C/4}; the local size is a parameter.
static int run_reduce2d(const char* spv, bool counted, uint32_t lx, uint32_t ly, uint32_t lz, uint32_t C, uint32_t H,
                        uint32_t W, int runs) {
  const uint32_t D = C / 4;
  Img tin = make_img(W, H, D, true);
  Img tout = make_img(1, 1, D, true);
  Buf st = make_buf(W * H * D * 16, VK_BUFFER_USAGE_TRANSFER_SRC_BIT);
  float* s = (float*)st.p;
  std::vector<double> expect(D * 4, 0.0);
  for (uint32_t z = 0; z < D; ++z)
    for (uint32_t y = 0; y < H; ++y)
      for (uint32_t x = 0; x < W; ++x)
        for (uint32_t c = 0; c < 4; ++c) {
          float v = float((x + 2 * y + 3 * z + c) % 7);
          s[(((z * H + y) * W) + x) * 4 + c] = v;
          expect[z * 4 + c] += v;
        }
  img_copy(tin, st, true);
  Buf limits = make_buf(16, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
  Buf sizes = make_buf(16, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
  int32_t lim[4] = {(int32_t)W, (int32_t)H, (int32_t)D, 0};
  int32_t sz[4] = {(int32_t)W, (int32_t)H, (int32_t)C, 1};
  std::memcpy(limits.p, lim, 16);
  std::memcpy(sizes.p, sz, 16);
  Buf cnt = make_buf(4 * (64 + D), VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
  std::vector<Binding> binds = {{VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, nullptr, &tout},
                                {VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, nullptr, &tin},
                                {VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, &limits, nullptr},
                                {VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, &sizes, nullptr}};
  if (counted) binds.push_back({VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, &cnt, nullptr});
  Pipe p = make_pipe(spv, binds, 0, {(int32_t)lx, (int32_t)ly, (int32_t)lz, 2, 1, 0, 2});
  // Reduce.cpp: extents = logical_limits(out) = {1, 1, D}, extents[reduce_dim1] = 1.
  const uint32_t gx = div_up(1, lx), gy = div_up(1, ly), gz = div_up(D, lz);
  std::printf("reduce2d%s: C=%u H=%u W=%u; local {%u,%u,%u}; %u x %u x %u workgroups\n", counted ? " (counters)" : "",
              C, H, W, lx, ly, lz, gx, gy, gz);
  std::memset(cnt.p, 0, cnt.size);
  double ms = dispatch(p, nullptr, 0, gx, gy, gz, runs);
  Buf ost = make_buf(D * 16, VK_BUFFER_USAGE_TRANSFER_DST_BIT);
  img_copy(tout, ost, false);
  float* o = (float*)ost.p;
  int bad = 0;
  for (uint32_t i = 0; i < D * 4; ++i)
    if (std::fabs(o[i] - expect[i]) > 1e-3 * std::fabs(expect[i]) + 1e-3) bad++;
  std::printf("  output: %u values, %d wrong (texel z=0: %g %g %g %g, expected %g %g %g %g)\n", D * 4, bad, o[0], o[1],
              o[2], o[3], expect[0], expect[1], expect[2], expect[3]);
  std::printf("  %d dispatches in %.2f ms\n", runs, ms);
  if (counted) {
    uint32_t* c = (uint32_t*)cnt.p;
    std::printf("  writes to shared_vecs[smi] in workgroup z=0 (smi 0..15), all runs:");
    for (int i = 0; i < 16; ++i) std::printf(" %u", c[i]);
    std::printf("\n  writes to each output texel, all runs (z=0..%u):", std::min(D, 8u) - 1);
    for (uint32_t z = 0; z < std::min(D, 8u); ++z) std::printf(" %u", c[64 + z]);
    std::printf("\n  per dispatch: %.1f writes per output texel\n", double(c[64]) / runs);
  }
  return bad ? 1 : 0;
}

int main(int argc, char** argv) {
  if (argc < 2) return 2;
  init();
  std::string mode = argv[1];
  if (mode == "qcs4w" && argc == 7)
    return run_qcs4w(argv[2], std::atoi(argv[3]), std::atoi(argv[4]), std::atoi(argv[5]), std::atoi(argv[6]));
  if (mode == "reduce2d" && argc == 11)
    return run_reduce2d(argv[2], std::atoi(argv[3]) != 0, std::atoi(argv[4]), std::atoi(argv[5]), std::atoi(argv[6]),
                        std::atoi(argv[7]), std::atoi(argv[8]), std::atoi(argv[9]), std::atoi(argv[10]));
  std::fprintf(stderr, "bad arguments\n");
  return 2;
}
