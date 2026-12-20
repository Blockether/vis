#ifndef VIS_TRANSCRIBE_H
#define VIS_TRANSCRIBE_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct VisTranscriber VisTranscriber;
typedef void (*VisProgress)(void *context, uint32_t percent);

// Blocking calls. Pass UTF-8 paths, not file URIs. Borrow inputs until return.
// Free every returned JSON string once with vis_transcribe_free.
char *vis_transcribe_status(const char *directory);
// On error *out is NULL. Keep model files unchanged until close.
char *vis_transcribe_open(const char *directory, VisTranscriber **out);

// One call at a time per handle. Language: auto or a supported code.
// Mode: verbatim or clean. Optional progress runs on the caller's thread.
// WAV: 16 kHz PCM16 or IEEE float32, mono or stereo.
char *vis_transcribe_wav(VisTranscriber *handle, const char *path,
                         const char *language, const char *mode, VisProgress progress, void *context);
// Samples: finite, normalized mono 16 kHz. Count is in samples, not bytes.
char *vis_transcribe_pcm(VisTranscriber *handle, const float *samples, size_t count,
                         const char *language, const char *mode, VisProgress progress, void *context);
// May run on another thread or inside progress. Wait for the call to return.
void vis_transcribe_cancel(VisTranscriber *handle);
// Close once after all calls, including cancel, have returned.
void vis_transcribe_close(VisTranscriber *handle);
void vis_transcribe_free(char *json);

#ifdef __cplusplus
}
#endif
#endif
