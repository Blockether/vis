/* C interface of the ZONOS3-Mini voice engine inside vis-inference-c. */
#ifndef VIS_ZONOS_H
#define VIS_ZONOS_H
#include <stddef.h>
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif
typedef struct vz_engine vz_engine;
/* Loads the backbone, codec and speaker encoder GGUF files. NULL on error. */
vz_engine *vz_load(const char *backbone, const char *codec, const char *speaker);
void vz_free(vz_engine *e);
/* Output sample rate (44100) and speaker embedding size (192). */
int vz_rate(const vz_engine *e);
int vz_speaker_dim(const vz_engine *e);
/* Speaker embedding of mono 44.1 kHz audio into out[cap]. Returns its size, or -1. */
int vz_embed(vz_engine *e, const float *pcm, size_t n, float *out, size_t cap);
/* Speaks text in the voice of the embedding. *out is malloc'd 44.1 kHz mono; free with vz_free_pcm. 0 on success. */
int vz_speak(vz_engine *e, const char *text, const float *embedding, size_t dim, uint32_t seed, float **out, size_t *n);
void vz_free_pcm(float *pcm);
#ifdef __cplusplus
}
#endif
#endif
