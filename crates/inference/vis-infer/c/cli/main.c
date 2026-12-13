/* tstt command line.
 *   tstt serve [--port N] [--model FILE] ...           local app for the web app (cli/serve.c; tstt serve --help)
 *   tstt --version
 *   tstt -m model.tstt file.wav [file2.wav ...]      print transcripts
 *   tstt -m model.tstt -l list.tsv                    TSV rows "id<TAB>wav_path[<TAB>...]" -> "id<TAB>hyp" on stdout
 *   tstt -m model.tstt --dump DIR file.wav            also write intermediate activations
 *   tstt -m model.tstt --stream 640 file.wav          live transcription in 640 ms packets (GigaAM; 160, 320, 640)
 *   tstt -m voice.tstt --tts TEXT --voice M1 --lang pl --out out.wav    speech synthesis (Supertonic files)
 * Load options (for A/B measurements; defaults are the fastest measured configuration):
 *   --q4-grouped   keep int4 weights on the grouped kernel      --attn-f32   fp32 attention products
 *   --baseline     no optional CPU features (no dotprod/AVX2)   --dequant    int8/int4 -> fp32 at load
 *   --no-vnni      x86: AVX2 table even if the CPU has AVX-VNNI  --ctc        CTC head even if the file has a TDT head
 *   --no-fp16      arm64: no f16 GEMM (f16 weights -> f32 at load)
 *   --no-pos-cache recompute the attention position rows per utterance (A/B; same results)
 *   --fast-lstm    TDT: vectorized LSTM sigmoid / tanh (not libm; LSTM state differs in the last bits)
 *   --no-file-rowsums  x86 AVX-VNNI: compute int8 weight row sums at load even if the file has them (A/B; same results)
 *   --no-style-guard   Cohere: no punctuation guard (plain greedy output, as the reference implementation gives it)
 *   -t N           N threads (default 1; results are identical for any N)
 * Timing (model load, total audio, total compute, RTF) goes to stderr. Compute time excludes WAV file I/O. */
#define _POSIX_C_SOURCE 200809L
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include "../src/tstt.h"

#ifndef TSTT_VERSION
#define TSTT_VERSION "0.3.0-dev"
#endif
#if defined(__wasi__) || defined(TSTT_NO_SERVE)
static int tstt_serve_main(int argc, char **argv, const char *argv0) {
    (void)argc; (void)argv; (void)argv0;
    fprintf(stderr, "tstt serve is not available in this build\n");
    return 2;
}
#else
int tstt_serve_main(int argc, char **argv, const char *argv0); /* cli/serve.c */
#endif

static double now(void) {
    struct timespec ts;
#ifdef _WIN32
    timespec_get(&ts, TIME_UTC);
#else
    clock_gettime(CLOCK_MONOTONIC, &ts);
#endif
    return ts.tv_sec + ts.tv_nsec * 1e-9;
}

static double total_audio = 0, total_compute = 0;
static char text[1 << 16];
static int use_chunk = 0;
static float chunk_s = 0.0f; /* 0 = model default (20 s Conformer, 30 s Cohere) */
static int stream_ms = 0;     /* --stream MS: live transcription in packets of MS milliseconds (GigaAM) */
static double *lat;           /* time of each stream feed */
static int nlat, clat;

static int cmp_d(const void *a, const void *b) {
    const double x = *(const double *)a, y = *(const double *)b;
    return (x > y) - (x < y);
}

/* Feeds the samples in packets of stream_ms, then a final flush; the text is the sum of the increments. */
static int run_stream(tstt_model *m, const float *a, int n) {
    tstt_stream *s = tstt_stream_new(m, stream_ms, tstt_get_threads(m));
    if (!s) { fprintf(stderr, "tstt: --stream needs a GigaAM model and 160, 320 or 640 ms\n"); return -1; }
    const int step = 16 * stream_ms;
    size_t len = 0;
    int r = 0;
    text[0] = 0;
    for (int i = 0;; i += step) {
        const int last = i >= n, k = last ? 0 : (n - i < step ? n - i : step);
        const double t1 = now();
        r = tstt_stream_feed(s, last ? NULL : a + i, k, last, text + len, sizeof text - len);
        const double dt = now() - t1;
        if (nlat == clat) {
            double *p = (double *)realloc(lat, sizeof *lat * (size_t)(clat ? 2 * clat : 1024));
            if (p) { lat = p; clat = clat ? 2 * clat : 1024; }
        }
        if (nlat < clat) lat[nlat++] = dt;
        if (r < 0) break;
        len += (size_t)r;
        if (last) break;
    }
    tstt_stream_free(s);
    return r < 0 ? -1 : (int)len;
}

static void wr16(FILE *f, uint16_t v) {
    fputc((int)(v & 255), f);
    fputc((int)((v >> 8) & 255), f);
}

static void wr32(FILE *f, uint32_t v) {
    fputc((int)(v & 255), f);
    fputc((int)((v >> 8) & 255), f);
    fputc((int)((v >> 16) & 255), f);
    fputc((int)((v >> 24) & 255), f);
}

/* 16-bit mono WAV at tstt_tts_rate(). */
static int write_wav(const char *path, const float *pcm, int n) {
    FILE *f = fopen(path, "wb");
    if (!f) {
        perror(path);
        return -1;
    }
    const uint32_t sr = (uint32_t)tstt_tts_rate(), bytes = (uint32_t)n * 2;
    fwrite("RIFF", 1, 4, f);
    wr32(f, 36 + bytes);
    fwrite("WAVEfmt ", 1, 8, f);
    wr32(f, 16); /* PCM, mono, 16 bit */
    wr16(f, 1);
    wr16(f, 1);
    wr32(f, sr);
    wr32(f, sr * 2);
    wr16(f, 2);
    wr16(f, 16);
    fwrite("data", 1, 4, f);
    wr32(f, bytes);
    for (int i = 0; i < n; i++) {
        const float v = pcm[i] * 32767.0f;
        const int16_t s = (int16_t)(v < -32768.0f ? -32768 : v > 32767.0f ? 32767 : (int)(v < 0 ? v - 0.5f : v + 0.5f));
        fputc(s & 255, f);
        fputc((s >> 8) & 255, f);
    }
    return fclose(f) == 0 ? 0 : -1;
}

/* Speech synthesis: the samples go to `out` (or nowhere), timing into the totals the summary line prints. */
static int run_tts(tstt_model *m, const char *text, const char *lang, const char *voice, int steps, float speed,
                   unsigned long long seed, const char *out) {
    float *pcm = NULL;
    const double t0 = now();
    const int n = tstt_tts(m, text, lang, voice, steps, speed, seed, &pcm);
    total_compute += now() - t0;
    if (n < 0 || !pcm) {
        tstt_pcm_free(pcm);
        fprintf(stderr, "tstt: synthesis failed (not a Supertonic model, unknown voice, or out of memory)\n");
        return 1;
    }
    total_audio += (double)n / (double)tstt_tts_rate();
    int rc = 0;
    if (out && write_wav(out, pcm, n) != 0) rc = 1;
    tstt_pcm_free(pcm);
    return rc;
}

static int run(tstt_model *m, const char *id, const char *path) {
    float *a = NULL;
    int n = 0;
    if (tstt_read_wav(path, &a, &n) != 0) { fprintf(stderr, "cannot read %s\n", path); return 1; }
    double t0 = now();
    int r = stream_ms ? run_stream(m, a, n)
          : use_chunk ? tstt_transcribe_chunked(m, a, n, chunk_s, text, sizeof text)
                      : tstt_transcribe(m, a, n, text, sizeof text);
    total_compute += now() - t0;
    if (r < 0) fprintf(stderr, "%s: transcription failed (invalid samples or out of memory)\n", path);
    total_audio += n / 16000.0;
    free(a);
    if (r < 0) return 1;
    if (id) printf("%s\t%s\n", id, text);
    else printf("%s\n", text);
    fflush(stdout);
    return 0;
}

int main(int argc, char **argv) {
    const char *model = NULL, *list = NULL, *dumpdir = NULL, *lang = NULL, *mode = NULL, *tts = NULL, *out = NULL;
    const char *voice = "M1";
    int first = argc, flags = 0, threads = 1, steps = 0;
    float speed = 0.0f;
    unsigned long long seed = 0;
    if (argc > 1 && !strcmp(argv[1], "serve")) return tstt_serve_main(argc - 1, argv + 1, argv[0]);
    if (argc > 1 && (!strcmp(argv[1], "--version") || !strcmp(argv[1], "version"))) { printf("tstt %s\n", TSTT_VERSION); return 0; }
    for (int i = 1; i < argc; i++) {
        if (!strcmp(argv[i], "-m") && i + 1 < argc) model = argv[++i];
        else if (!strcmp(argv[i], "-l") && i + 1 < argc) list = argv[++i];
        else if (!strcmp(argv[i], "--dump") && i + 1 < argc) dumpdir = argv[++i];
        else if (!strcmp(argv[i], "--q4-grouped")) flags |= TSTT_FLAG_Q4_GROUPED;
        else if (!strcmp(argv[i], "--attn-f32")) flags |= TSTT_FLAG_F32_ATTENTION;
        else if (!strcmp(argv[i], "--baseline")) flags |= TSTT_FLAG_BASELINE_KERNELS;
        else if (!strcmp(argv[i], "--dequant")) flags |= TSTT_FLAG_DEQUANT;
        else if (!strcmp(argv[i], "--no-vnni")) flags |= TSTT_FLAG_NO_VNNI;
        else if (!strcmp(argv[i], "--ctc")) flags |= TSTT_FLAG_CTC;
        else if (!strcmp(argv[i], "--no-fp16")) flags |= TSTT_FLAG_NO_FP16;
        else if (!strcmp(argv[i], "--no-pos-cache")) flags |= TSTT_FLAG_NO_POS_CACHE;
        else if (!strcmp(argv[i], "--fast-lstm")) flags |= TSTT_FLAG_FAST_LSTM;
        else if (!strcmp(argv[i], "--no-file-rowsums")) flags |= TSTT_FLAG_NO_FILE_ROWSUMS;
        else if (!strcmp(argv[i], "--no-style-guard")) flags |= TSTT_FLAG_NO_STYLE_GUARD;
        else if (!strcmp(argv[i], "--chunk")) use_chunk = 1;
        else if (!strcmp(argv[i], "--chunk-s") && i + 1 < argc) { use_chunk = 1; chunk_s = (float)atof(argv[++i]); }
        else if (!strcmp(argv[i], "--lang") && i + 1 < argc) lang = argv[++i];
        else if (!strcmp(argv[i], "--clean")) mode = "clean";
        else if (!strcmp(argv[i], "--verbatim")) mode = "verbatim";
        else if (!strcmp(argv[i], "--stream") && i + 1 < argc) stream_ms = atoi(argv[++i]);
        else if (!strcmp(argv[i], "--tts") && i + 1 < argc) tts = argv[++i];
        else if (!strcmp(argv[i], "--voice") && i + 1 < argc) voice = argv[++i];
        else if (!strcmp(argv[i], "--steps") && i + 1 < argc) steps = atoi(argv[++i]);
        else if (!strcmp(argv[i], "--speed") && i + 1 < argc) speed = (float)atof(argv[++i]);
        else if (!strcmp(argv[i], "--seed") && i + 1 < argc) seed = strtoull(argv[++i], NULL, 10);
        else if (!strcmp(argv[i], "--out") && i + 1 < argc) out = argv[++i];
        else if (!strcmp(argv[i], "-t") && i + 1 < argc) threads = atoi(argv[++i]);
        else { first = i; break; }
    }
    if (!model || (!tts && !list && first >= argc)) {
        fprintf(stderr, "usage: %s -m model.tstt [--dump DIR] [--chunk] [--chunk-s SEC] [--lang CODE] [--verbatim|--clean]\n"
                        "       [--q4-grouped] [--attn-f32] [--baseline] [--dequant] [--no-vnni] [--ctc] [--no-fp16]\n"
                        "       [--no-pos-cache] [--fast-lstm] [--no-file-rowsums] [--no-style-guard] [-t threads] (-l list.tsv | file.wav ...)\n"
                        "       %s -m voice.tstt --tts TEXT [--voice M1] [--lang pl] [--steps 5] [--speed 1.05] [--seed N] [--out FILE]\n"
                        "       %s serve [--port N] [--model FILE] ...   local app for the web app (--help for options)\n",
                argv[0], argv[0], argv[0]);
        return 2;
    }
    double t0 = now();
    tstt_model *m = tstt_load_ex(model, flags);
    if (!m) return 1;
    double tload = now() - t0;
    if (dumpdir) tstt_set_dump_dir(m, dumpdir);
    if (lang && !tts && tstt_set_language(m, lang) != 0) /* --lang is the decoded language, or the spoken one */ { fprintf(stderr, "tstt: unsupported language '%s'\n", lang); tstt_free(m); return 1; }
    if (mode && tstt_set_mode(m, mode) != 0) { fprintf(stderr, "tstt: unsupported mode '%s'\n", mode); tstt_free(m); return 1; }
    if (threads > 1) threads = tstt_set_threads(m, threads);
    int err = 0;
    if (tts) {
        err = run_tts(m, tts, lang ? lang : "en", voice, steps, speed, seed, out);
    } else if (list) {
        FILE *f = fopen(list, "r");
        if (!f) { perror(list); return 1; }
        char line[4096];
        while (fgets(line, sizeof line, f)) {
            char *id = strtok(line, "\t\n"), *path = strtok(NULL, "\t\n");
            if (id && path) err |= run(m, id, path);
        }
        fclose(f);
    } else {
        for (int i = first; i < argc; i++) err |= run(m, NULL, argv[i]);
    }
    fprintf(stderr, "[tstt] %s threads=%d\n[tstt] load %.1f ms, audio %.2f s, compute %.3f s, RTF %.5f\n", tstt_info(m), tstt_get_threads(m),
            tload * 1e3, total_audio, total_compute, total_audio > 0 ? total_compute / total_audio : 0);
    if (nlat) {
        qsort(lat, (size_t)nlat, sizeof *lat, cmp_d);
        fprintf(stderr, "[tstt] stream %d ms packets: %d feeds, feed time p50 %.1f ms, p95 %.1f ms, max %.1f ms\n", stream_ms, nlat,
                lat[nlat / 2] * 1e3, lat[(int)(nlat * 0.95)] * 1e3, lat[nlat - 1] * 1e3);
    }
    free(lat);
    size_t arena, pcache;
    int pframes;
    tstt_session_bytes(m, &arena, &pcache, &pframes);
    fprintf(stderr, "[tstt] session heap: work arena %.2f MiB, position cache %.2f MiB (up to %d frames)\n", arena / 1048576.0,
            pcache / 1048576.0, pframes);
    tstt_free(m);
    return err;
}
