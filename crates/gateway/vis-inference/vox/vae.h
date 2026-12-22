#include <Accelerate/Accelerate.h>
extern "C" {
#include "internal.h"
}
#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <map>
#include <stdexcept>
#include <string>
#include <vector>
using namespace std;
using F = vector<float>;
struct Tensor {
  int o, k, c;
  F v;
};
struct VAE {
  map<string, Tensor> w;
  map<string, F> hist;
  Tensor &at(string key) { return w.at(key); }
  void init(string path) {
    ifstream f(path + ".tstt", ios::binary),
        expected(path + ".header", ios::binary);
    vector<char> h((istreambuf_iterator<char>(expected)), {});
    if (h.size() < 76 || h.size() > 2000000)
      throw runtime_error("bad directory");
    vector<char> actual(h.size());
    if (!f.read(actual.data(), actual.size()) || actual != h)
      throw runtime_error("wrong directory");
    auto d = (const tdir_t *)(h.data() + 76);
    for (size_t j = 0; j < (h.size() - 76) / 128; j++) {
      auto &t = d[j];
      string key(t.name, strnlen(t.name, 64));
      if (key.find("audio_vae.decoder.") != 0 && key.find("q8.") != 0)
        continue;
      if (key.find("audio_vae.decoder.") == 0)
        key = key.substr(18);
      if (t.nbytes > 160000000 || t.offset < h.size() || t.ndim > 4)
        throw runtime_error("bad tensor");
      vector<unsigned char> b(t.nbytes);
      f.seekg(t.offset);
      if (!f.read((char *)b.data(), b.size()))
        throw runtime_error("truncated");
      int o = t.shape[0], k = t.shape[1], c = t.shape[2];
      F a;
      if (t.dtype == DT_F16) {
        a.reserve(b.size() / 2);
        for (auto p = (const _Float16 *)b.data();
             p < (const _Float16 *)(b.data() + b.size()); p++)
          a.push_back(*p);
      } else if (key.starts_with("q8.") && key.ends_with("w")) {
        auto prefix = key.substr(0, key.size() - 1);
        auto &scale = at(prefix + "b").v, &bias = at(prefix + "g").v;
        if (scale.size() * 64 < b.size() || bias.size() * 64 < b.size())
          throw runtime_error("invalid scales");
        a.resize(b.size());
        for (size_t i = 0; i < b.size(); i++)
          a[i] = scale[i / 64] * b[i] + bias[i / 64];
      } else
        throw runtime_error("bad type");
      w.emplace(key, Tensor{o, k, c, std::move(a)});
    }
  }
  F mul(const F &x, const Tensor &wt, const float *bias, int c) {
    if (x.size() % c || wt.v.size() != size_t(wt.o) * c || c % 4)
      throw runtime_error("bad matrix");
    int t = x.size() / c;
    F y(t * wt.o);
    cblas_sgemm(CblasRowMajor, CblasNoTrans, CblasTrans, t, wt.o, c, 1,
                x.data(), c, wt.v.data(), c, 0, y.data(), wt.o);
    if (bias)
      for (int i = 0; i < t; i++)
        for (int j = 0; j < wt.o; j++)
          y[i * wt.o + j] += bias[j];
    return y;
  }
  F temp;
  void snake(F &x, string p) {
    const auto &a = at(p + ".alpha").v;
    int count = x.size(), d = a.size();
    if (!d || count % d)
      throw runtime_error("invalid alpha");
    temp.resize(count);
    for (int i = 0; i < count; i += d)
      for (int j = 0; j < d; j++)
        temp[i + j] = x[i + j] * a[j];
    vvsinf(temp.data(), temp.data(), &count);
    for (int i = 0; i < count; i += d)
      for (int j = 0; j < d; j++) {
        float v = temp[i + j];
        x[i + j] += v * v / (a[j] + 1e-9f);
      }
  }
  map<string, F> packed_dw;
  F conv(const F &x, string p, int stride = 1, int dil = 1, bool dw = false) {
    auto &a = at(p + ".weight");
    auto &b = at(p + ".bias").v;
    int c = dw ? a.o : a.c, n = x.size() / c,
        history = stride == 1 ? (a.k - 1) * dil : 2 * ((stride + 1) / 2);
    if (a.k == 1)
      return mul(x, a, b.data(), c);
    auto &mem = hist[p];
    mem.resize(c * history);
    F z = mem;
    z.insert(z.end(), x.begin(), x.end());
    copy(z.end() - mem.size(), z.end(), mem.begin());
    int t = (n + history - (a.k - 1) * dil - 1) / stride + 1;
    if (dw && a.c == 1) {
      auto &matrix = packed_dw[p];
      if (matrix.empty()) {
        matrix.resize(c * a.k);
        for (int j = 0; j < c; j++)
          for (int k = 0; k < a.k; k++)
            matrix[k * c + j] = a.v[j * a.k + k];
      }
      F y(t * c);
      for (int i = 0; i < t; i++) {
        float *dst = y.data() + i * c;
        copy_n(b.data(), c, dst);
        for (int k = 0; k < a.k; k++) {
          auto src = z.data() + (i * stride + k * dil) * c;
          auto wt = matrix.data() + k * c;
          for (int j = 0; j < c; j++)
            dst[j] += src[j] * wt[j];
        }
      }
      return y;
    }
    if (dw || c == 1 || a.o == 1) {
      F y(t * a.o);
      for (int i = 0; i < t; i++)
        for (int j = 0; j < a.o; j++) {
          float s = b[j];
          for (int k = 0; k < a.k; k++) {
            int idx = (i * stride + k * dil) * c + (dw ? j : 0);
            for (int l = 0; l < a.c; l++)
              s += z[idx + l] * a.v[(j * a.k + k) * a.c + l];
          }
          y[i * a.o + j] = s;
        }
      return y;
    }
    F packed(t * a.k * c);
    for (int i = 0; i < t; i++)
      copy_n(z.data() + i * stride * c, a.k * c, packed.data() + i * a.k * c);
    return mul(packed, a, b.data(), a.k * c);
  }
  F res(F x, string p) {
    int d = 1;
    for (int i = 1; i <= 3; i++, d *= 3) {
      auto r = p + ".res" + to_string(i);
      F y = x;
      snake(y, r + ".snake1");
      y = conv(y, r + ".conv1", 1, d, true);
      snake(y, r + ".snake2");
      y = conv(y, r + ".conv2");
      if (y.size() != x.size())
        throw runtime_error("residual");
      for (size_t j = 0; j < x.size(); j++)
        x[j] += y[j];
    }
    return x;
  }
  F decode(F x, bool last) {
    x = conv(conv(x, "conv_in.layers.0", 1, 1, true), "conv_in.layers.1");
    int i = 0, c = 2048;
    for (int s : {8, 6, 5, 2, 2, 2}) {
      string j = to_string(i++), p = "blocks.layers." + j,
             h = "sr_cond_layers." + j;
      auto &sc = at(h + ".scale_embed.weight").v,
           &bs = at(h + ".bias_embed.weight").v;
      for (size_t l = 0; l < x.size(); l++)
        x[l] = x[l] * sc[3 * c + l % c] + bs[3 * c + l % c];
      snake(x, p + ".snake");
      int n = x.size() / c;
      auto y = mul(x, at("q8." + j + "w"), nullptr, c);
      c /= 2;
      auto &carry = hist[p];
      carry.resize(s * c);
      auto &bias = at(p + ".conv_t.bias").v;
      x.resize((n * s + (last ? s % 2 : 0)) * c);
      for (int t = 0; t < n; t++) {
        for (int k = 0; k < s * c; k++)
          x[t * s * c + k] = y[2 * t * s * c + k] + carry[k] + bias[k % c];
        copy_n(y.data() + (2 * t + 1) * s * c, s * c, carry.data());
      }
      if (last && s % 2)
        for (int k = 0; k < c; k++)
          x[n * s * c + k] = carry[k] + bias[k];
      x = res(std::move(x), p);
    }
    snake(x, "snake_out");
    x = conv(x, "conv_out");
    for (auto &v : x)
      v = tanhf(v);
    return x;
  }
};
