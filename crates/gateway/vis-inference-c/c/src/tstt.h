/* tstt: tiny speech-to-text inference engine (C99, no dependencies).
 * Runs NeMo Conformer-CTC and FastConformer hybrid TDT/CTC models converted with tools/convert.py. Offline
 * (whole-utterance) mode. Files with a TDT head decode with greedy TDT by default (TSTT_FLAG_CTC: CTC head). */
#ifndef TSTT_H
#define TSTT_H
#include <stddef.h>
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif

typedef struct tstt_model tstt_model;
typedef struct tstt_state tstt_state;

/* Load-time options (bitmask for tstt_load_ex / tstt_load_from_memory_ex). The defaults (0) are the fastest
 * measured configuration; the flags exist for A/B measurement and for special targets. */
#define TSTT_FLAG_Q4_GROUPED 1       /* keep int4 weights grouped (one scale per 16/32 weights, slower kernel)
                                        instead of requantizing them to per-channel int8 at load */
#define TSTT_FLAG_F32_ATTENTION 2    /* quantized models: keep QK^T, QP^T and AV in fp32 instead of int8 */
#define TSTT_FLAG_BASELINE_KERNELS 4 /* ignore optional CPU features (arm64 dotprod, x86 AVX2) */
#define TSTT_FLAG_DEQUANT 8          /* dequantize int8/int4/f16 weights to fp32 at load (useful with the Accelerate
                                        build, where fp32 GEMM is the fastest path) */
#define TSTT_FLAG_NO_VNNI 16         /* x86: use the AVX2 table even if the CPU has AVX-VNNI (A/B measurement) */
#define TSTT_FLAG_CTC 32             /* decode with the CTC head even if the file also has a TDT head (TDT is the
                                        default for such files: more accurate, slightly slower) */
#define TSTT_FLAG_NO_FP16 64         /* arm64: no f16 GEMM even if the CPU has FP16 arithmetic (f16 weights are then
                                        widened to f32 at load; A/B measurement) */
#define TSTT_FLAG_NO_POS_CACHE 128  /* int8 attention: recompute the position rows every utterance instead of
                                        caching them per model (A/B measurement; results are the same) */
#define TSTT_FLAG_FAST_LSTM 256      /* TDT: LSTM sigmoid / tanh on the vectorized exp of the kernel table instead of
                                        libm expf / tanhf (faster decoding; the LSTM state differs in the last bits) */
#define TSTT_FLAG_NO_FILE_ROWSUMS 512 /* x86 AVX-VNNI: compute the int8 weight row sums at load even when the file stores
                                        them (tools/add_rowsums.py; A/B measurement; results are the same) */
#define TSTT_FLAG_NO_PANELS 2048     /* int8 products without packed panels (src/panels.h); the results are the same */
#define TSTT_FLAG_NO_STYLE_GUARD 1024 /* Cohere v3: turn off the decoder punctuation guard (src/cohere.inc) and keep the
                                        model's plain greedy output, as the reference implementation gives it */

/* Load a .tstt file. Weights are memory-mapped (int4 weights are unpacked onto the heap). The file is fully
 * validated (sizes, offsets, shapes against the hyper-parameters); a malformed file returns NULL, never crashes.
 * Returns NULL on any error (a message goes to stderr). */
tstt_model *tstt_load(const char *path);
tstt_model *tstt_load_ex(const char *path, int flags);
/* Reads the parts of the model file that are not in memory and returns the bytes it read: at most the size of the file,
 * 0 when all is there, on an error, and on systems without mincore. Other threads may use the model meanwhile, but
 * tstt_free must wait. The caller must not call it when the system is short of memory. */
size_t tstt_prefetch(const tstt_model *m);
/* Use a model image already in memory (e.g. flash on a microcontroller, or a WASM heap buffer).
 * The buffer must stay alive and be 64-byte aligned (checked). */
tstt_model *tstt_load_from_memory(const void *buf, size_t size);
tstt_model *tstt_load_from_memory_ex(const void *buf, size_t size, int flags);
void tstt_free(tstt_model *m);

/* Maximum input length accepted by tstt_transcribe (1 hour). Attention is O(T^2), so for long recordings prefer
 * tstt_transcribe_chunked() which keeps memory and compute linear in audio length. */
#define TSTT_MAX_SAMPLES (16000 * 3600)

/* Transcribe 16 kHz mono float samples in [-1, 1]. Writes a NUL-terminated UTF-8 transcript (lowercase English for
 * Conformer-CTC/TDT models; punctuated multilingual text for Cohere Transcribe 2 models).
 * Returns the transcript byte length (0 = nothing recognized, including audio too short to produce a frame), or -1 on
 * error: NULL model, n_samples < 0 or > TSTT_MAX_SAMPLES, NaN/Inf samples, or out of memory.
 * tstt_transcribe uses the model's default state (not thread-safe); for concurrent sessions on one shared immutable
 * model (or a caller-provided static arena on embedded targets), use tstt_state below. */
int tstt_transcribe(tstt_model *m, const float *audio, int n_samples, char *out, size_t out_cap);
/* A GigaAM emission identifies the bytes written for a non-blank token and
 * the start of its encoder frame. Confidence is the token's softmax score
 * before script bias, with blank included. The callback runs synchronously. Discard
 * emissions for a failed or truncated reading. Other models write text only. */
typedef struct {
    char *text;
    size_t cap;
    void *context;
    void (*emit)(void *context, int token_id, size_t start, size_t end, uint64_t time_ms, float confidence);
    /* The confidence of each token in the reading without the preferred words, before the first emit and only
     * if they change the reading: how well the sound fits the language. output.plain can be NULL. */
    void (*plain)(void *context, float confidence);
} tstt_output;

/* One window on st, a state of m. A reading with Cyrillic letters also yields a second one that prefers Latin letters. */
int tstt_transcribe_auto(const tstt_model *m, tstt_state *st, const float *audio, int n_samples, tstt_output primary,
                         tstt_output latin);

/* on = 1: the next readings of whole windows on this state prefer the words of software developers (words.c) over others
 * that sound the same: "zrób commit" and not "zrób co mit". The default is 0. Verbatim readings, live streams and the
 * Latin reading of tstt_transcribe_auto never do it. Returns 0, or -1 for a model that is not GigaAM. */
int tstt_state_prefer_software(tstt_state *st, int on);

/* Live transcription (GigaAM models). Feed 16 kHz mono samples as they arrive. chunk_ms (160, 320 or 640) sets the
 * attention chunk and so the latency. Each feed writes only the new text (NUL-terminated) and returns its byte
 * length, or -1 on error. final = 1 transcribes the rest; the stream then takes no more samples. Language and
 * mode come from the model's default state (tstt_set_language, tstt_set_mode). NULL for other models. */
typedef struct tstt_stream tstt_stream;
/* lang NULL copies the language and the mode of the model. With a code (or "auto") the call reads nothing that a
 * setter or a reading changes, so it may run beside both. */
tstt_stream *tstt_stream_new(const tstt_model *m, const char *lang, int chunk_ms, int threads);
int tstt_stream_feed(tstt_stream *s, const float *pcm, int n_samples, int final, char *out, size_t out_cap);
/* Byte ranges refer to this feed's output. Frame times refer to the start of the stream. */
int tstt_stream_decode(tstt_stream *s, const float *pcm, int n_samples, int final, tstt_output output);
/* Copies the live state of src into dst, so a reading of an unfinished chunk (final = 1 on dst) can be thrown away.
 * Both need the same model and chunk size. Returns 0, or -1 on error. */
int tstt_stream_copy(tstt_stream *dst, const tstt_stream *src);
void tstt_stream_free(tstt_stream *s);

/* A second file with the int8 weights as the matrix unit of this CPU reads them (GigaAM). It saves the packing in each
 * product and holds the size of the model on disk, but not in memory. State: 0 = no gain here, 1 = could use one,
 * 2 = in use. tstt_panels_use comes before the first reading and returns -1 when the file does not fit the model.
 * tstt_panels_write fills `part` and renames it to `path`; it runs beside readings. Both return 0 or -1. */
int tstt_panels_state(const tstt_model *m);
int tstt_panels_use(tstt_model *m, const char *path);
int tstt_panels_write(const tstt_model *m, const char *part, const char *path);

/* Long-audio chunked transcription: splits audio at low-energy pauses into windows of up to max_chunk_s seconds
 * (default 20.0f if <= 0), transcribes windows concurrently across the model's thread pool on one shared immutable
 * model, and joins transcripts in exact chronological order (deterministic across any thread count). */
int tstt_transcribe_chunked(tstt_model *m, const float *audio, int n_samples, float max_chunk_s, char *out, size_t out_cap);
/* Start samples of the chunks tstt_transcribe_chunked would decode (16 kHz). Writes up to cap starts and returns the
 * chunk count, or -1 for invalid input. Chunk i ends where chunk i+1 starts; the last one ends at n_samples. */
int tstt_split(const float *audio, int n_samples, float max_chunk_s, int *starts, int cap);

/* Per-session mutable state (work arena, quantization scratch, optional position cache, thread pool).
 * An immutable tstt_model loaded once (e.g. from XIP flash or mmap) can be shared concurrently by multiple states. */
tstt_state *tstt_state_new(const tstt_model *m);
void tstt_state_free(tstt_state *st);
/* Attach a caller-provided 64-byte-aligned arena buffer (never freed or reallocated by tstt; pass NULL to return to
 * heap allocation). Returns 0 on success, -1 on bad arguments or alignment. */
int tstt_state_set_arena(tstt_state *st, void *buf, size_t cap);
/* Exact arena bytes needed by tstt_transcribe_state() for n_samples at the given thread count (0 if too short). */
size_t tstt_state_arena_bytes(const tstt_model *m, int n_samples, int threads);
int tstt_state_set_threads(tstt_state *st, int n);
int tstt_state_get_threads(const tstt_state *st);
void tstt_state_bytes(const tstt_state *st, size_t *arena, size_t *pos_cache, int *pos_cache_frames);
int tstt_transcribe_state(const tstt_model *m, tstt_state *st, const float *audio, int n_samples, char *out, size_t out_cap);

/* Text to speech (Pokka models, built with TSTT_POKKA). One voice says one text at a time and keeps its buffers and
 * threads for the next text. The model must stay alive. tstt_voice_begin takes token ids and the latents of a speaker
 * (frames x 32); it returns 0, or -1 for bad input or no memory. tstt_voice_next writes the next piece of 24 kHz mono
 * audio, at most TSTT_VOICE_PCM samples, and returns its length: 0 at the end, -1 on error. */
typedef struct tstt_voice tstt_voice;
#define TSTT_VOICE_PCM (58 * 240)
tstt_voice *tstt_voice_new(const tstt_model *m, int threads);
int tstt_voice_begin(tstt_voice *v, const uint32_t *tokens, int n_tokens, const float *latents, int frames, uint64_t seed,
                     int max_steps);
int tstt_voice_next(tstt_voice *v, float *pcm);
void tstt_voice_free(tstt_voice *v);

/* Threads (default 1). n > 1 starts a pool of n-1 worker threads owned by the model; GEMMs are split along output
 * columns, attention along (head, query block), elementwise work along rows. Transcripts are bit-identical for any
 * thread count. Returns the number of threads now in use (1 if threads are unavailable or compiled out with
 * -DTSTT_NO_THREADS). Idle workers sleep after 0.05 ms or less. Not thread-safe with a concurrent tstt_transcribe. */
int tstt_set_threads(tstt_model *m, int n);
int tstt_get_threads(const tstt_model *m);
/* Physical cores of the fastest kind and of all kinds; 0 when the system does not tell. matrix is 1 when the int8
 * products run on the matrix unit of an Apple chip (SME2). */
void tstt_cores(int *fast, int *all, int *matrix);

/* Multilingual / transcript-mode options (used by Cohere Transcribe 2 models; ignored / return 0 on other models).
 * lang: 2-letter ISO code ("en", "ar", "zh", ...), or NULL / "" / "auto" for automatic language detection (default).
 * mode: "verbatim" (default, keeps fillers/repetitions) or "clean". Stored per tstt_state so one immutable model can
 * serve concurrent sessions in different languages. Returns 0 on success, -1 on unsupported language/mode. */
int tstt_state_set_language(tstt_state *st, const char *lang);
int tstt_state_set_mode(tstt_state *st, const char *mode);
int tstt_set_language(tstt_model *m, const char *lang);
int tstt_set_mode(tstt_model *m, const char *mode);

/* Debug: if set, intermediate activations are written as raw float32 files into this directory
 * (mel.f32 [T][80], sub.f32 [T'][d], l00..lNN.f32 [T'][d], logits.f32 [T'][V+1]). */
void tstt_set_dump_dir(tstt_model *m, const char *dir);
const char *tstt_info(const tstt_model *m); /* human readable summary */
/* Heap the model keeps between utterances: the work arena (grown to the longest utterance so far) and the int8
 * attention position-row cache (TSTT_FLAG_NO_POS_CACHE: none), which serves utterances up to pos_cache_frames
 * encoder frames. Any pointer may be NULL. */
void tstt_session_bytes(const tstt_model *m, size_t *arena, size_t *pos_cache, int *pos_cache_frames);

/* Read ranges on the original 16 kHz mono sample clock. Close each successful open. */
typedef struct tstt_wav tstt_wav;
tstt_wav *tstt_wav_open(const char *path, int *n_samples);
int tstt_wav_read(tstt_wav *wav, int start, int count, float *out);
void tstt_wav_close(tstt_wav *wav);

/* WAV helper: reads 16 kHz PCM16 / float32 WAV (mono, or stereo averaged). Caller frees *samples.
 * Returns 0 on success, -1 on error. */
int tstt_read_wav(const char *path, float **samples, int *n_samples);

/* ---------------------------------------------------------------- BERT text classifier
 * A 'VBRT' model (tools/convert_bert.py or tools/convert_modern.py) includes the tokenizer, encoder and
 * classification head. Text is scored in windows of `win` tokens including the two special tokens,
 * `stride` tokens apart, at most `maxwin` windows picked evenly over a longer input (the first and last are always
 * scored); the score of the text is the highest window score. Used to spot prompt injection in tool output and
 * documents. One loaded model can be scored from several threads at once: a call keeps all of its state to itself. */
typedef struct vis_bert vis_bert;
/* Maps and validates a .vbrt file, or uses a model image already in memory (the buffer must stay alive and be
 * 64-byte aligned). NULL on a malformed model (a message goes to stderr). */
vis_bert *vis_bert_load(const char *path);
vis_bert *vis_bert_load_from_memory(const void *buf, size_t size);
void vis_bert_free(vis_bert *b);
/* Token ids of text[0..len), without [CLS]/[SEP] (add them yourself for a window). Writes up to cap ids and, when it is
 * not NULL, cap (start, end) byte span pairs (the range of the word a piece came from). A cap of len + 2 is always
 * enough. Returns the token count, which may exceed cap (nothing else is written then), or -1 on an error. */
long vis_bert_tokenize(const vis_bert *b, const char *text, size_t len, int *ids, size_t cap, uint32_t *spans);
/* Injection probability of text[0..len): the sigmoid of the highest window logit, with the byte range of that window
 * (win_start/win_end, both optional). `probs`, when not NULL, receives the probability of each window up to `cap`.
 * Returns 0, or -1 on an error (allocation, input over 2^32-1 bytes). */
int vis_bert_score_ex(const vis_bert *b, const char *text, size_t len, float *prob, size_t *win_start,
                      size_t *win_end, float *probs, int cap);
/* vis_bert_score_ex without the per-window probabilities; -1.0 on an error. */
float vis_bert_score(const vis_bert *b, const char *text, size_t len, size_t *win_start, size_t *win_end);
/* Human-readable model summary ("" for NULL). */
const char *vis_bert_info(const vis_bert *b);

/* ---------------------------------------------------------------- voice activity detection
 * A 'VVAD' model (tools/convert_fireredvad.py, FireRedVAD Stream-VAD): the speech probability of each 10 ms frame of
 * 16 kHz audio, causal, with no lookahead past the 25 ms frame. One loaded model serves any number of streams; a stream
 * is used by one thread at a time. Frame i covers samples [160 i, 160 i + 400) of everything fed since the last reset,
 * and its probability does not depend on how the audio was split into calls. */
typedef struct tstt_vad tstt_vad;
typedef struct tstt_vad_stream tstt_vad_stream;
/* Reads and validates a .vvad file, or uses a model image already in memory (the buffer must stay alive and be
 * 64-byte aligned). NULL on a malformed model (a message goes to stderr). */
tstt_vad *tstt_vad_load(const char *path);
tstt_vad *tstt_vad_load_from_memory(const void *buf, size_t size);
void tstt_vad_free(tstt_vad *v);
const char *tstt_vad_info(const tstt_vad *v); /* human-readable summary ("" for NULL) */
tstt_vad_stream *tstt_vad_stream_new(const tstt_vad *v);
void tstt_vad_stream_reset(tstt_vad_stream *s); /* forget all audio: the next sample starts frame 0 */
void tstt_vad_stream_free(tstt_vad_stream *s);
/* Frames that feeding n_samples more would complete (-1 for bad arguments). */
long tstt_vad_frames(const tstt_vad_stream *s, long n_samples);
/* Feeds samples in [-1, 1] and writes the probability of each completed frame. Returns the frame count, or -1 (and
 * takes nothing) for a NULL stream, NaN/Inf samples or cap below tstt_vad_frames. */
int tstt_vad_feed(tstt_vad_stream *s, const float *pcm, int n_samples, float *prob, int cap);

#ifdef __cplusplus
}
#endif
#endif
