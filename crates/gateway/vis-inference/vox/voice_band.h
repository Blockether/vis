#pragma once
#include <Accelerate/Accelerate.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <deque>
#include <numbers>
#include <stdexcept>
#include <vector>

// 20 ms Hann windows, 5 ms hop. Keep the gain smooth across VAE patches.
// The envelope needs five future frames; the overlap adds another 10 ms.
class VoiceBand {
  static constexpr int N = 960, hop = 240, radius = 5;
  using Block = std::array<float, N>;
  struct Frame {
    Block real, imag;
    float release, protection;
  };
  struct Transform {
    vDSP_DFT_Setup plan;
    explicit Transform(vDSP_DFT_Direction direction)
        : plan(vDSP_DFT_zop_CreateSetup(nullptr, N, direction)) {
      if (!plan) throw std::runtime_error("Voice transform unavailable");
    }
    ~Transform() { vDSP_DFT_DestroySetup(plan); }
    Transform(const Transform &) = delete;
    Transform &operator=(const Transform &) = delete;
  };
  Transform forward{vDSP_DFT_FORWARD}, inverse{vDSP_DFT_INVERSE};
  Block window{}, shape{}, overlap{}, norm{};
  std::array<float, radius * 2 + 1> kernel{};
  std::deque<Frame> frames;
  std::deque<float> envelope, past;
  std::vector<float> input = std::vector<float>(N / 2);
  int skip = N / 2;
  size_t pending = 0;

  void analyze(const float *p) {
    Block data, zeros{};
    for (int i = 0; i < N; ++i) data[i] = p[i] * window[i];
    auto &frame = frames.emplace_back();
    vDSP_DFT_Execute(forward.plan, data.data(), zeros.data(),
                     frame.real.data(), frame.imag.data());
    auto level = [&](int first, int last) {
      float power = 0;
      for (int i = first; i <= last; ++i)
        power += frame.real[i] * frame.real[i] + frame.imag[i] * frame.imag[i];
      return 10 * std::log10(1e-14f + power / (N * N / 4));
    };
    float low = level(2, 64), high = level(110, 230);
    auto unit = [](float x) { return std::clamp(x, 0.f, 1.f); };
    // Strong high-frequency consonants should retain their energy.
    envelope.push_back(unit((low - high - 10) / 13) * unit((low + 50) / 15));
    if (envelope.size() > 13) envelope.pop_front();
    frame.release = *std::max_element(envelope.begin(), envelope.end());
    frame.protection = unit((low - high + 10) / 12);
  }

  void emit(std::vector<float> &out) {
    Frame &frame = frames.front();
    float gain = 0;
    for (int i = -radius; i <= radius; ++i) {
      int pos = int(past.size()) + i;
      int count = int(past.size() + frames.size());
      if (pos < 0) pos = -pos - 1;
      if (pos >= count) pos = std::max(0, 2 * count - pos - 1);
      gain += kernel[i + radius] * (pos < int(past.size()) ? past[pos]
                                  : frames[pos - past.size()].release);
    }
    gain *= frame.protection;
    for (int i = 0; i < N; ++i) {
      float scale = std::exp(shape[i] * gain);
      frame.real[i] *= scale;
      frame.imag[i] *= scale;
    }
    Block data, unused;
    vDSP_DFT_Execute(inverse.plan, frame.real.data(), frame.imag.data(),
                     data.data(), unused.data());
    for (int i = 0; i < N; ++i) {
      overlap[i] += data[i] * window[i] / N;
      norm[i] += window[i] * window[i];
    }
    for (int i = 0; i < hop; ++i) {
      if (skip) --skip;
      else if (pending) {
        out.push_back(overlap[i] / norm[i]);
        --pending;
      }
    }
    for (Block *b : {&overlap, &norm}) {
      std::move(b->begin() + hop, b->end(), b->begin());
      std::fill(b->end() - hop, b->end(), 0.f);
    }
    past.push_back(frame.release);
    if (past.size() > radius) past.pop_front();
    frames.pop_front();
  }

public:
  VoiceBand() {
    constexpr int hz[] = {0, 4500, 6200, 7600, 8400, 10200, 12500, 24000};
    constexpr float db[] = {0, 0, 4, 10, 11, 6, 0, 0};
    for (int i = 0; i < N; ++i) {
      window[i] = 0.5 - 0.5 * std::cos(2 * std::numbers::pi * i / N);
      int f = std::min(i, N-i) * 50, j = 1;
      while (hz[j] < f) ++j;
      float t = float(f - hz[j-1]) / (hz[j] - hz[j-1]);
      shape[i] = -std::log(10.f) / 20 * std::lerp(db[j-1], db[j], t);
    }
    float sum = 0;
    for (int i = -radius; i <= radius; ++i) {
      kernel[i + radius] = std::exp(-0.5f * i * i / (1.3f * 1.3f));
      sum += kernel[i + radius];
    }
    for (float &v : kernel) v /= sum;
  }

  std::vector<float> process(const std::vector<float> &pcm, bool last) {
    std::vector<float> out;
    pending += pcm.size();
    input.insert(input.end(), pcm.begin(), pcm.end());
    if (last) input.resize(input.size() + N / 2 + (hop - input.size() % hop) % hop);
    size_t i = 0;
    for (; i + N <= input.size(); i += hop) {
      analyze(input.data() + i);
      if (frames.size() > radius) emit(out);
    }
    input.erase(input.begin(), input.begin() + i);
    if (last) {
      while (!frames.empty()) emit(out);
      for (size_t j = 0; j < pending; ++j) out.push_back(overlap.at(j) / norm.at(j));
      pending = 0;
    }
    return out;
  }
};
