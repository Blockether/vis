#include <algorithm>
#include <bit>
#include <cmath>
#include <cstdint>
#include <array>
// Threefry2x32 with one split per 4 x 64 latent patch.
struct Noise {
  using Key = std::array<uint32_t, 2>;
  Key key;
  static Key pair(Key k, uint32_t x, uint32_t y) {
    const uint32_t keys[] = {k[0], k[1], 0x1bd11bdaU ^ k[0] ^ k[1]};
    const int rotation[] = {13, 15, 26, 6, 17, 29, 16, 24};
    x += keys[0];
    y += keys[1];
    for (int r = 0; r < 20; r++) {
      x += y;
      y = std::rotl(y, rotation[r % 8]) ^ x;
      if ((r % 4) == 3) {
        int j = r / 4 + 1;
        x += keys[j % 3];
        y += keys[(j + 1) % 3] + j;
      }
    }
    return {x, y};
  }
  void seed(uint32_t s) { key = {0, s}; }
  static float normal(uint32_t u) {
    float p = std::min(0.99999994f, float(u) * 0x1p-32f);
    float v = 2.f * p - 0.99999994f;
    double lo = -6, hi = 6;
    for (int i = 0; i < 28; i++) {
      double t = (lo + hi) * 0.5;
      if (std::erf(t * 0.7071067811865475) < v)
        lo = t;
      else
        hi = t;
    }
    uint32_t bits = std::bit_cast<uint32_t>(float((lo + hi) * 0.5));
    return std::bit_cast<float>((bits + 32767 + ((bits >> 16) & 1)) &
                                0xffff0000u);
  }
  void fill(float *out) {
    auto a = pair(key, 0, 2), b = pair(key, 1, 3);
    key = {a[0], b[0]};
    Key draw = {a[1], b[1]};
    for (int i = 0; i < 128; i++) {
      auto values = pair(draw, i, i + 128);
      for (int j = 0; j < 2; j++)
        out[(i % 4) * 64 + i / 4 + 32 * j] = normal(values[j]);
    }
  }
};
