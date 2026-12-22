#include "noise.h"
#include "polish.h"
#include "voice_band.h"
#include <future>
#include <memory>
#include "vae.h"
#include "vox_bpe.h"
#include <sys/mman.h>
#include <fcntl.h>
#include <sys/stat.h>
#include <unistd.h>
#include <bit>

#include <Accelerate/Accelerate.h>
#include <CommonCrypto/CommonDigest.h>
enum Kind { float32, bfloat16, packed32 };
static string digest(const void *p, size_t n) {
  unsigned char bytes[CC_SHA256_DIGEST_LENGTH];
  CC_SHA256(p, static_cast<CC_LONG>(n), bytes);
  string out;
  for (auto v : bytes) {
    constexpr char digits[] = "0123456789abcdef";
    out.push_back(digits[v >> 4]);
    out.push_back(digits[v & 15]);
  }
  return out;
}
// The TSTT exporter shortens names that exceed the directory field.
static map<string, string> aliases() {
  map<string, string> result;
  for (int i = 0; i < 12; i++) {
    auto base = "feat_decoder.estimator.decoder.layers." + to_string(i) + ".";
    auto add = [&](string key) {
      if (key.size() >= 64)
        result.emplace(key.substr(0, 44) + "." +
                           digest(key.data(), key.size()).substr(0, 16),
                       key);
    };
    add(base + "post_attention_layernorm.weight");
    for (string proj : {"q", "k", "v", "o"})
      for (string part : {"weight", "scales", "biases"})
        add(base + "self_attn." + proj + "_proj." + part);
  }
  return result;
}
void check(bool ok) {
  if (!ok)
    throw runtime_error("invalid Vox model or tensor");
}
struct Weight {
  const unsigned char *p;
  int n, k;
  Kind type;
};
float bf(const unsigned char *p, int i) {
  return bit_cast<float>(unsigned(((const uint16_t *)p)[i]) << 16);
}
F last(const F &x, int n) { return F(x.end() - n, x.end()); }
F cat(const F &a, const F &b) {
  F y = a;
  y.insert(y.end(), b.begin(), b.end());
  return y;
}
F silu(F x) {
  for (float &v : x)
    v /= 1 + expf(-v);
  return x;
}
#import <Metal/Metal.h>
struct Model {
#include "gpu.h"
  VAE vae;
  map<string, Weight> w;

  Model() {
    int fd = open("VOX2.tstt", O_RDONLY);
    struct stat st{};
    check(fd >= 0 && !fstat(fd, &st) && st.st_size == 1371581888);
    auto p = (const unsigned char *)mmap(nullptr, st.st_size, PROT_READ,
                                         MAP_PRIVATE, fd, 0);
    close(fd);
    check(p != MAP_FAILED);
    ifstream h("VOX2.header", ios::binary);
    constexpr size_t tensors = 1601;
    vector<char> hdr(HDR_SIZE + sizeof(tdir_t) * tensors);
    check(h.read(hdr.data(), hdr.size()) && !memcmp(p, hdr.data(), hdr.size()));
    // Shapes and strides are compiled into the Metal kernels.
    check(digest(hdr.data(), hdr.size()) ==
          "cadbf150a59b22c6195ed55c3f7655f6c4e6546b4236920f1dfca7f5d575558e");
    auto names = aliases();
    auto d = (const tdir_t *)(p + HDR_SIZE);
    for (int i = 0; i < tensors; i++) {
      auto &t = d[i];
      check(t.offset <= st.st_size && t.nbytes <= st.st_size - t.offset);
      if (t.dtype == DT_F16)
        continue;
      string key(t.name, strnlen(t.name, sizeof(t.name)));
      if (names.contains(key))
        key = names.at(key);
      size_t count = 1;
      for (int j = 0; j < t.ndim; j++)
        count *= t.shape[j];
      Kind type = t.dtype == DT_F32
                      ? float32
                      : (t.nbytes == count * 4 ? packed32 : bfloat16);
      w.emplace(key,
                Weight{p + t.offset, int(t.shape[0]), int(t.shape[1]), type});
    }
    auto init = async(launch::async, [this]() { vae.init("VOX2"); });
    initGpu(p, st.st_size);
    init.get();
  }
  F vec(string k, int n) {
    auto v = w.at(k);
    F y(n);
    for (int i = 0; i < n; i++)
      y[i] = v.type == float32 ? ((float *)v.p)[i] : bf(v.p, i);
    return y;
  }
  void unpack(string p, float *out, int first, int count) {
    auto a = w.at(p + ".weight");
    if (a.type != packed32) {
      for (int i = 0; i < count * a.k; i++)
        out[i] = bf(a.p, first * a.k + i);
      return;
    }
    auto sc = w.at(p + ".scales").p, bi = w.at(p + ".biases").p;
    int width = a.k * 8;
    for (int g = first * width / 64; g < (first + count) * width / 64; g++) {
      float s = bf(sc, g), b = bf(bi, g);
      auto q = a.p + g * 32;
      for (int i = 0; i < 32; i++) {
        *out++ = s * (q[i] & 15) + b;
        *out++ = s * (q[i] >> 4) + b;
      }
    }
  }
  bool ready = false;
  bool continuation = false;
  struct Speaker {
    string transcript;
    F ref, features;
    vector<int> prefix;
    map<string, F> prefixKV;
    map<string, F> promptHistory;
  };
  Speaker speaker;
  F scratch;
  map<string, F> dense;
  F times[6];
  F lin(const F &x, string p) {
    auto a = w.at(p + ".weight");
    int k = a.k * (a.type == packed32 ? 8 : 1), n = a.n, m = x.size() / k;
    check(m > 0 && x.size() == k * m);
    F y(m * n);
    int tile = min(n, 256);
    scratch.resize(tile * k);
    if (a.type == bfloat16) {
      auto &matrix = dense[p];
      if (matrix.empty()) {
        matrix.resize(n * k);
        unpack(p, matrix.data(), 0, n);
      }
      cblas_sgemm(CblasRowMajor, CblasNoTrans, CblasTrans, m, n, k, 1, x.data(),
                  k, matrix.data(), k, 0, y.data(), n);
    } else
      for (int s = 0; s < n; s += tile) {
        int r = min(tile, n - s);
        unpack(p, scratch.data(), s, r);
        cblas_sgemm(CblasRowMajor, CblasNoTrans, CblasTrans, m, r, k, 1,
                    x.data(), k, scratch.data(), k, 0, y.data() + s, n);
      }
    if (w.contains(p + ".bias")) {
      auto b = vec(p + ".bias", n);
      for (int i = 0; i < y.size(); i++)
        y[i] += b[i % n];
    }
    return y;
  }
  F fsq(const F &x) {
    auto h = lin(x, "fsq_layer.in_proj");
    for (auto &v : h)
      v = nearbyintf(tanhf(v) * 9) / 9;
    return lin(h, "fsq_layer.out_proj");
  }
  F feat(const F &x) {
    int n = x.size() / 256;
    auto cls = vec("feat_encoder.special_token", 1024),
         f = lin(x, "feat_encoder.in_proj");
    F y;
    for (int i = 0; i < n; i++) {
      y.insert(y.end(), cls.begin(), cls.end());
      y.insert(y.end(), f.begin() + 4096 * i, f.begin() + 4096 * (i + 1));
    }
    auto z = tf(y, "feat_encoder.encoder", 12, 1024, 5, false);
    F o;
    for (int i = 0; i < n; i++)
      o.insert(o.end(), z.begin() + 5120 * i, z.begin() + 5120 * i + 1024);
    return lin(o, "enc_to_lm_proj");
  }
  Noise rng;
  F diff(const F &mu, const F &cond) {
    string p = "feat_decoder.estimator.";
    F x(256);
    rng.fill(x.data());
    auto embedding = [&](float t, string name) {
      F a(1024);
      for (int j = 0; j < 512; j++) {
        float f = 1000 * t * expf(-logf(10000) * j / 511);
        a[j] = sinf(f);
        a[512 + j] = cosf(f);
      }
      return lin(silu(lin(a, p + name + ".linear_1")), p + name + ".linear_2");
    };
    auto grid = [](int i) {
      constexpr float t[] = {1.f,      0.92578125f,  0.83203125f, 0.70703125f,
                             0.53125f, 0.298828125f, 0.f};
      return t[i];
    };
    auto c = lin(cond, p + "cond_proj");
    F prefix;
    float deltas[5];
    for (int i = 1; i < 6; i++) {
      float t = grid(i), dt = t - grid(i + 1);
      auto &emb = times[i];
      if (emb.empty()) {
        emb = embedding(t, "time_mlp");
        auto dt0 = embedding(0, "delta_time_mlp");
        for (int j = 0; j < 1024; j++)
          emb[j] += dt0[j];
      }
      auto suffix = cat(emb, c);
      for (int j = 0; j < 2; j++) {
        if (j == 0)
          prefix.insert(prefix.end(), mu.begin(), mu.end());
        else
          prefix.resize(prefix.size() + 2048);
        prefix.insert(prefix.end(), suffix.begin(), suffix.end());
      }
      deltas[i - 1] = dt;
    }
    return tf(std::move(prefix), p + "decoder", 12, 1024, 11, false, &x,
              deltas);
  }
  const string &loadVoice(const Bpe &tok) {
    if (!speaker.features.empty())
      return speaker.transcript;
    auto &ref = speaker.ref;
    ref.resize(17 * 256);
    ifstream input("baritone.f", ios::binary);
    check(bool(input.read((char *)ref.data(), ref.size() * 4)));
    check(input.peek() == EOF && all_of(ref.begin(), ref.end(),
                                       [](float v) { return isfinite(v); }));
    auto &transcript = speaker.transcript;
    ifstream prompt("baritone.pl.txt");
    check(bool(getline(prompt, transcript)) && !transcript.empty() &&
          transcript.size() <= 1024);
    speaker.prefix = tok.encode(transcript);
    speaker.prefix.resize(min<size_t>(64, speaker.prefix.size()));
    speaker.features = feat(ref);
    return transcript;
  }
  // Save only the fixed transcript. No user text or audio is shared.
  void savePrefix() {
    size_t count = speaker.prefix.size() * 256;
    for (auto &[key, buffer] : buffers) {
      if (!(key.starts_with("base_lm.layers.") ||
            key.starts_with("residual_lm.layers.")))
        continue;
      auto data = static_cast<const float *>(buffer.contents);
      check(count * sizeof(float) <= buffer.length);
      speaker.prefixKV.emplace(key, F(data, data + count));
    }
  }
  void say(vector<int> ids, uint32_t seed, uint32_t request, bool prompt, bool polishVoice) {
    continuation = prompt;
    check(ids.size() > 0 && ids.size() <= 512);

    positions.clear();
    vae.hist.clear();
    rng.seed(seed);
    const int patches = int(speaker.ref.size() / 256);
    const auto &f = speaker.features;
    const auto &ref = speaker.ref;
    auto &promptHistory = speaker.promptHistory;
    const auto &prefix = speaker.prefix;
    const bool matches = continuation && !prefix.empty() &&
                         ids.size() >= prefix.size() &&
                         equal(prefix.begin(), prefix.end(), ids.begin());
    if (matches && !speaker.prefixKV.empty()) {
      size_t count = prefix.size();
      // Keep the original single-row tail on the same reduction path.
      if ((ids.size() + 1 + patches) % 24 == 1)
        count -= count % 24;
      for (const auto &[key, data] : speaker.prefixKV)
        memcpy(buffers.at(key).contents, data.data(), count * 256 * sizeof(float));
      positions["base_lm"] = positions["residual_lm"] = count;
      ids.erase(ids.begin(), ids.begin() + count);
    }
    ids.push_back(101);
    // Continuation places speech after the text, so only text KV can be reused.
    if (continuation) {
      ready = false;
      ids.insert(ids.end(), patches, 0);
    } else if (ready) {
      positions["base_lm"] = positions["residual_lm"] = patches + 2;
    } else {
      ids.insert(ids.begin(), 104);
      ids.insert(ids.begin(), patches, 0);
      ids.insert(ids.begin(), 103);
    }
    int n = ids.size();
    F x(n * 2048);
    for (int i = 0; i < n; i++) {
      check(ids[i] >= 0 && ids[i] < 73448);
      unpack("base_lm.embed_tokens", x.data() + i * 2048, ids[i], 1);
    }
    int audioStart = continuation ? n - patches : 1;
    if (!ready)
      copy(f.begin(), f.end(), x.begin() + audioStart * 2048);
    auto h = tf(x, "base_lm", 28, 2048, n, true), g = ready ? F{} : fsq(h);
    F z(n * 4096);
    for (int i = 0; i < n; i++) {
      bool audio = !ready && i >= audioStart && i < audioStart + patches;
      auto &a = audio ? g : h;
      copy_n(a.data() + 2048 * i, 2048, z.data() + 4096 * i);
      if (audio)
        copy_n(x.data() + 2048 * i, 2048, z.data() + 4096 * i + 2048);
    }
    auto lm = last(continuation ? g : h, 2048),
         res = last(
             tf(lin(z, "fusion_concat_proj"), "residual_lm", 8, 2048, n, true),
             2048);
    if (matches && speaker.prefixKV.empty())
      savePrefix();
    ready = !continuation;
    F cond(256);
    if (continuation) {
      cond = last(ref, 256);
      // Prime the causal decoder without sending reference speech to the sink.
      if (promptHistory.empty()) {
        vae.decode(last(ref, 3 * 256), false);
        promptHistory = vae.hist;
      } else {
        vae.hist = promptHistory;
      }
    }
    // A request owns its overlap and gain history. Join the audio task first.
    std::unique_ptr<VoiceBand> band;
    if (polishVoice) band = std::make_unique<VoiceBand>();
    future<void> audio;
    int limit = 299;
    for (int step = 0; step < 300; step++) {
      auto y = diff(cat(lin(lm, "lm_to_dit_proj"), lin(res, "res_to_dit_proj")),
                    cond);
      auto stop = lin(silu(lin(lm, "stop_proj")), "stop_head");
      bool done = (step > 2 && stop[1] > stop[0]) || step == limit;
      if (audio.valid())
        audio.get();
      F pcm;
      if (done && continuation && step < limit) {
        // The stop head can fire mid-word. Defer a loud ending by at most
        // ten patches. Only a true final decode may flush the VAE history.
        auto history = vae.hist;
        pcm = vae.decode(y, true);
        constexpr int tail = 1200; // 25 ms at 48 kHz
        check(pcm.size() >= tail);
        float energy = 0;
        for (auto it = pcm.end() - tail; it != pcm.end(); ++it)
          energy += *it * *it;
        if (energy > tail * 0.001f) {
          limit = min(limit, step + 10);
          vae.hist = std::move(history);
          pcm.clear();
          done = false;
        }
      }
      audio = async(launch::async, [this, y, done, request, &band, pcm = std::move(pcm)]() mutable {
        if (pcm.empty())
          pcm = vae.decode(y, done);
        check(!pcm.empty() && pcm.size() <= 8192);
        for (auto v : pcm)
          check(isfinite(v));
        if (band) {
          pcm = band->process(pcm, done);
          for (float &v : pcm) {
            check(isfinite(v));
            // No utterance-wide peak normalization in a live stream.
            if (fabsf(v) > 0.98f)
              v = copysignf(0.98f + 0.02f * tanhf((fabsf(v) - 0.98f) / 0.02f), v);
          }
        }
        // Flushing the filter can extend the last frame beyond the wire limit.
        for (size_t offset = 0; offset < pcm.size(); offset += 8192) {
          uint32_t count = uint32_t(min<size_t>(8192, pcm.size() - offset));
          uint32_t header[] = {request, count};
          cout.write(reinterpret_cast<char *>(header), sizeof(header));
          cout.write(reinterpret_cast<char *>(pcm.data() + offset), count * sizeof(float))
              .flush();
          check(bool(cout));
        }
      });
      if (done) {
        audio.get();
        uint32_t end[] = {request, 0};
        cout.write(reinterpret_cast<char *>(end), sizeof(end)).flush();
        check(bool(cout));
        break;
      }
      auto feat_in = feat(y);
      lm = fsq(tf(feat_in, "base_lm", 28, 2048, 1, true));
      res = tf(lin(cat(lm, feat_in), "fusion_concat_proj"), "residual_lm", 8,
               2048, 1, true);
      cond = y;
    }
  }
};
int main() {
  @autoreleasepool {
    try {
      char magic[4];
      check(bool(cin.read(magic, 4)) && !memcmp(magic, "VOXS", 4));
      Bpe tok;
      Model model;
      while (cin.peek() != EOF) {
        uint32_t request[4];
        check(
            bool(cin.read(reinterpret_cast<char *>(request), sizeof(request))));
        check(request[2] > 0 && request[2] <= 8192);
        string text(request[2], ' ');
        check(bool(cin.read(text.data(), text.size())));
        check(request[3] == 2 || request[3] == 3);
        bool polishVoice = request[3] & 1;
        const auto &transcript = model.loadVoice(tok);
        bool usePrompt = !transcript.empty();
        auto spoken = polishVoice ? speakPolish(text) : text;
        if (spoken.size() > 8192) spoken = text;
        auto ids = tok.encode(usePrompt ? transcript + " " + spoken : spoken);
        if (ids.size() > 512 && spoken != text) {
          // Keep long requests that fitted before expansion playable.
          spoken = text;
          ids = tok.encode(usePrompt ? transcript + " " + spoken : spoken);
        }
        if (usePrompt && ids.size() > 512) {
          ids = tok.encode(spoken);
          usePrompt = false;
        }
        model.say(std::move(ids), request[1], request[0], usePrompt, polishVoice);
      }
    } catch (const exception &e) {
      cerr << e.what() << endl;
      return 1;
    }
  }
}
