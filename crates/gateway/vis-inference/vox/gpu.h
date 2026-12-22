using B = id<MTLBuffer>;
using Pipeline = id<MTLComputePipelineState>;
id<MTLDevice> dev;
id<MTLCommandQueue> queue;
map<string, Pipeline> pipes;
map<string, B> buffers;
map<string, int> positions;
B weights;
const unsigned char *base;
void initGpu(const unsigned char *ptr, size_t bytes) {
  base = ptr;
  dev = MTLCreateSystemDefaultDevice();
  queue = [dev newCommandQueue];
  weights = [dev newBufferWithBytesNoCopy:(void *)ptr
                                   length:(bytes + 16383) & ~size_t(16383)
                                  options:MTLResourceStorageModeShared
                              deallocator:nil];
  check(weights != nil);
  NSError *err = nil;
  auto opts = [MTLCompileOptions new];
  opts.mathMode = MTLMathModeSafe;
  NSString *src = [NSString stringWithUTF8String:
#include "shader.inc"
  ];
  auto lib = [dev newLibraryWithSource:src options:opts error:&err];
  if (!lib) {
    NSLog(@"%@", err);
    throw runtime_error("metal library");
  }
  for (NSString *name in lib.functionNames) {
    auto pipeline =
        [dev newComputePipelineStateWithFunction:[lib newFunctionWithName:name]
                                           error:&err];
    if (!pipeline) {
      NSLog(@"%@", err);
      throw runtime_error("pipeline");
    }
    pipes.emplace(name.UTF8String, pipeline);
  }
}
B buf(string name, int size) {
  auto &b = buffers[name];
  if (!b || b.length < size * 4)
    b = [dev newBufferWithLength:size * 4 options:MTLResourceStorageModeShared];
  check(b != nil);
  return b;
}
F tf(F input, string p, int depth, int d, int len, bool causal,
     const F *noise = nullptr, const float *dt = nullptr) {
  @autoreleasepool {
    int n = noise ? 22 : input.size() / d, off = causal ? positions[p] : 0;
    check(n > 0 && n % len == 0 && off + n <= 1024);
    auto cmd = [queue commandBuffer];
    auto enc = [cmd computeCommandEncoder];
    auto use = [&](string name) {
      [enc setComputePipelineState:pipes.at(name)];
    };
    auto bind = [&](int i, B b, int offset = 0) {
      [enc setBuffer:b offset:offset * 4 atIndex:i];
    };
    auto weight = [&](int i, string name) {
      [enc setBuffer:weights offset:w.at(name).p - base atIndex:i];
    };
    auto dims = [&](int i, int a, int b = 0, int c = 0, int e = 0) {
      int v[] = {a, b, c, e};
      [enc setBytes:v length:16 atIndex:i];
    };
    auto run = [&](int groups) {
      [enc dispatchThreadgroups:MTLSizeMake(groups, 1, 1)
          threadsPerThreadgroup:MTLSizeMake(128, 1, 1)];
    };
    B x = buf("x", n * d), h = buf("h", n * d), q = buf("q", n * 2048),
      o = buf("o", n * 2048), z = buf("z", n * d);
    B cs = buf("cs", len * 64), sn = buf("sn", len * 64);
    bool rotate = p != "residual_lm";
    if (rotate) {
      auto inv = vec(p + ".rope.inv_freq", 64),
           scale = vec(p + ".rope.short_factor", 64);
      for (int i = 0; i < len * 64; i++) {
        float a = (off + i / 64) * inv[i % 64] / scale[i % 64];
        ((float *)cs.contents)[i] = cosf(a);
        ((float *)sn.contents)[i] = sinf(a);
      }
    }
    if (!noise)
      memcpy(x.contents, input.data(), input.size() * 4);
    auto rms = [&](string a) {
      use("rms");
      bind(0, x);
      bind(1, h);
      weight(2, a + ".weight");
      dims(3, d);
      run(n);
    };
    auto project = [&](B src, vector<pair<string, B>> out) {
      int k = w.at(out[0].first + ".weight").k * 8;
      auto triple = [&](int idx, string a) {
        weight(idx, a + ".weight");
        weight(idx + 1, a + ".scales");
        weight(idx + 2, a + ".biases");
      };
      use(n == 1 ? "mv" : "linear");
      bind(0, src);
      int sizes[3] = {};
      for (int j = 0; j < 3; j++) {
        auto [a, b] = out[j < out.size() ? j : 0];
        if (j < out.size())
          sizes[j] = w.at(a + ".weight").n;
        bind(1 + j, b, (out.size() == 3 && j) ? off * 256 : 0);
        triple(4 + 3 * j, a);
      }
      dims(13, k, sizes[0], sizes[1], sizes[2]);
      // Only continuation keeps a 24-row tail. The audio prefix can be
      // present or cached, so both paths must use the same matrix reduction.
      const int originalRows = n + off;
      const int rows = continuation && originalRows % 24 == 1 ? 24 : 32;
      if (n > 1)
        dims(14, n, rows);
      int total = sizes[0] + sizes[1] + sizes[2];
      run(n == 1 ? total / 16 : ((n + rows - 1) / rows) * (total / 32));
    };
    auto residual = [&]() {
      use("plus_res");
      bind(0, x);
      bind(1, z);
      run(n * d / 128);
    };
    B state = buf("flow", 256), aux = buf("aux", 8192),
      out = buf("projected", 4096), prefix = buf("prefix", 5 * 14336);
    if (noise) {
      check(input.size() == 5 * 14336 && noise->size() == 256);
      memcpy(state.contents, noise->data(), 1024);
      memcpy(prefix.contents, input.data(), input.size() * 4);
    }
    string est = "feat_decoder.estimator.";
    for (int step = 0; step < (noise ? 5 : 1); step++) {
      if (noise) {
        n = 4;
        project(state, {{est + "in_proj", out}});
        n = 22;
        use("prepare");
        bind(0, x);
        bind(1, out);
        bind(2, prefix, step * 14336);
        weight(3, est + "in_proj.bias");
        run(176);
      }
      for (int l = 0; l < depth; l++) {
        string a = p + ".layers." + to_string(l), att = a + ".self_attn.",
               mlp = a + ".mlp.";
        int mid = w.at(mlp + "gate_proj.weight").n;
        B k = buf(causal ? a + "k" : "key", (causal ? 1024 : n) * 256),
          v = buf(causal ? a + "v" : "val", (causal ? 1024 : n) * 256);
        rms(a + ".input_layernorm");
        project(
            h, {{att + "q_proj", q}, {att + "k_proj", k}, {att + "v_proj", v}});
        if (rotate) {
          use("rope");
          bind(0, q);
          bind(1, k);
          bind(2, v);
          bind(3, cs);
          bind(4, sn);
          dims(5, n, len, off, 1);
          run(n * 9);
        }
        use("attend");
        bind(0, q);
        bind(1, k);
        bind(2, v);
        bind(3, o);
        dims(4, n, len, off, causal);
        run(n * 16);
        project(o, {{att + "o_proj", z}});
        residual();
        rms(a + ".post_attention_layernorm");
        B g = buf("gate", mid * n), u = buf("up", mid * n);
        project(h, {{mlp + "gate_proj", g}, {mlp + "up_proj", u}});
        use("gated");
        bind(0, g);
        bind(1, u);
        run(mid * n / 128);
        project(g, {{mlp + "down_proj", z}});
        residual();
      }
      rms(p + ".norm");
      if (noise) {
        use("select_states");
        bind(0, h);
        bind(1, aux);
        run(64);
        n = 8;
        project(aux, {{est + "out_proj", out}});
        n = 22;
        use("flowstep");
        bind(0, out);
        bind(1, state);
        weight(2, est + "out_proj.bias");
        [enc setBytes:dt + step length:4 atIndex:3];
        uint32_t prompt = continuation;
        [enc setBytes:&prompt length:4 atIndex:4];
        run(1);
      }
    }
    [enc endEncoding];
    [cmd commit];
    [cmd waitUntilCompleted];
    if (cmd.error) {
      NSLog(@"%@", cmd.error);
      throw runtime_error("GPU error");
    }
    if (causal)
      positions[p] += n;
    if (noise) {
      F y(256);
      memcpy(y.data(), state.contents, 1024);
      return y;
    }
    memcpy(input.data(), h.contents, input.size() * 4);
    return input;
  }
}
