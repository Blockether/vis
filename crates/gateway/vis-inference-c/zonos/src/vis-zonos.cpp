// C interface of the ZONOS3-Mini voice engine; the CLI flow of zonos3-cli --tts in embedding mode.
#include "vis-zonos.h"
#include <cstdlib>
#include <cstring>
#include <string>
#include <vector>
#include "spk-encoder.h"
#include "zac.h"
#include "zonos3-generation.h"
#include "zonos3.h"

struct vz_engine {
    zonos3_model model;
    zac_model codec;
    spk_model speaker;
};

static const int MAX_FRAMES = 450;
static const int SILENCE_PREFILL = 3;

extern "C" vz_engine *vz_load(const char *backbone, const char *codec, const char *speaker) {
    vz_engine *e = new vz_engine();
    if (!zonos3_model_load(e->model, backbone, false)) {
        delete e;
        return nullptr;
    }
    if (!zac_load(e->codec, codec, false)) {
        zonos3_model_free(e->model);
        delete e;
        return nullptr;
    }
    if (!spk_load(e->speaker, speaker, false)) {
        zac_free(e->codec);
        zonos3_model_free(e->model);
        delete e;
        return nullptr;
    }
    return e;
}

extern "C" void vz_free(vz_engine *e) {
    if (!e) return;
    spk_free(e->speaker);
    zac_free(e->codec);
    zonos3_model_free(e->model);
    delete e;
}

extern "C" int vz_rate(const vz_engine *) { return 44100; }

extern "C" int vz_speaker_dim(const vz_engine *e) { return (int) e->model.hp.speaker_dim; }

extern "C" int vz_embed(vz_engine *e, const float *pcm, size_t n, float *out, size_t cap) {
    std::vector<float> emb;
    if (!e || !pcm || !spk_embed(e->speaker, pcm, (int64_t) n, 44100, emb)) return -1;
    if (emb.size() != e->model.hp.speaker_dim || emb.size() > cap) return -1;
    std::memcpy(out, emb.data(), emb.size() * sizeof(float));
    return (int) emb.size();
}

extern "C" int vz_speak(vz_engine *e, const char *text, const float *embedding, size_t dim, uint32_t seed, float **out,
                        size_t *n) {
    if (!e || !text || !embedding || !out || !n || dim != e->model.hp.speaker_dim) return -1;
    *out = nullptr;
    *n = 0;
    zonos3_prompt_options opt;
    opt.speaker_embedding = embedding;
    opt.silence_prefill_frames = SILENCE_PREFILL;
    zonos3_prompt prompt;
    if (!zonos3_build_prompt(e->model, std::string(text), opt, prompt, nullptr)) return -2;
    if ((int64_t) prompt.n_rows + MAX_FRAMES > (int64_t) e->model.hp.n_ctx_train) return -3;
    zonos3_sampling sp;
    sp.seed = seed;
    std::vector<int32_t> generated;
    int eos = -1;
    int frames = zonos3_generate(e->model, prompt, MAX_FRAMES, sp, 1.0f, generated, eos);
    if (frames < 0) return -4;
    std::vector<int32_t> codes = zonos3_prefill_codes(e->model, prompt);
    codes.insert(codes.end(), generated.begin(), generated.end());
    int total = prompt.prefill_frames + frames;
    std::vector<float> audio;
    if (!zac_decode(e->codec, codes.data(), total, (int) e->model.hp.n_codebooks, eos, audio)) return -5;
    size_t skip = (size_t) prompt.prefill_frames * (size_t) zac_samples_per_frame(e->codec);
    if (skip > audio.size()) skip = audio.size();
    audio.erase(audio.begin(), audio.begin() + (std::ptrdiff_t) skip);
    float gain = zac_output_gain(e->codec, -1.0);
    for (float &s : audio) s *= gain;
    zonos3_soft_limit(audio.data(), audio.size());
    float *buf = (float *) std::malloc(audio.size() * sizeof(float) + 1);
    if (!buf) return -6;
    std::memcpy(buf, audio.data(), audio.size() * sizeof(float));
    *out = buf;
    *n = audio.size();
    return 0;
}

extern "C" void vz_free_pcm(float *pcm) { std::free(pcm); }
