/* Minimal RIFF/WAVE reader: PCM16 or IEEE float32, 16 kHz, mono or stereo (averaged). No resampling.
 * Robust to truncated files and to streaming headers (data size 0xFFFFFFFF): the data chunk is clamped to the bytes
 * actually present, and every size is checked before it is used. */
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "tstt.h"

static uint32_t rd32(const uint8_t *p) { return p[0] | (p[1] << 8) | (p[2] << 16) | ((uint32_t)p[3] << 24); }
static uint16_t rd16(const uint8_t *p) { return (uint16_t)(p[0] | (p[1] << 8)); }

int tstt_read_wav(const char *path, float **samples, int *n_samples) {
    *samples = NULL;
    *n_samples = 0;
    FILE *f = fopen(path, "rb");
    if (!f) return -1;
    uint8_t h[12], ch[8];
    int fmt = 0, nch = 0, bits = 0, ok = -1, have_fmt = 0;
    uint32_t rate = 0;
    long fsize = -1;
    if (fseek(f, 0, SEEK_END) == 0) fsize = ftell(f);
    if (fsize < 12 || fseek(f, 0, SEEK_SET) != 0) goto done;
    if (fread(h, 1, 12, f) != 12 || memcmp(h, "RIFF", 4) || memcmp(h + 8, "WAVE", 4)) goto done;
    while (fread(ch, 1, 8, f) == 8) {
        const uint32_t sz = rd32(ch + 4);
        const long pos = ftell(f);
        if (pos < 0) goto done;
        const uint64_t avail = (uint64_t)(fsize - pos); /* bytes left in the file */
        if (!memcmp(ch, "fmt ", 4)) {
            uint8_t b[40] = {0};
            if (sz < 16 || sz > sizeof b || fread(b, 1, sz, f) != sz) goto done;
            if (sz & 1) fseek(f, 1, SEEK_CUR);
            fmt = rd16(b); nch = rd16(b + 2); rate = rd32(b + 4); bits = rd16(b + 14);
            if (fmt == 0xFFFE && sz >= 26) fmt = rd16(b + 24); /* WAVE_FORMAT_EXTENSIBLE subformat */
            have_fmt = 1;
        } else if (!memcmp(ch, "data", 4)) {
            if (!have_fmt || rate != 16000 || nch < 1 || nch > 2 || !((fmt == 1 && bits == 16) || (fmt == 3 && bits == 32))) {
                fprintf(stderr, "%s: need 16 kHz mono/stereo PCM16 or float32 (got fmt=%d ch=%d rate=%u bits=%d)\n",
                        path, fmt, nch, rate, bits);
                goto done;
            }
            const uint64_t bytes = sz < avail ? sz : avail; /* streaming headers / truncated files */
            const int frame = bits / 8 * nch;
            const uint64_t n64 = bytes / (uint64_t)frame;
            if (n64 > (uint64_t)INT_MAX || n64 > (uint64_t)(SIZE_MAX / sizeof(float))) goto done;
            const size_t nbytes = (size_t)n64 * frame;
            uint8_t *raw = (uint8_t *)malloc(nbytes ? nbytes : 1);
            float *out = (float *)malloc(sizeof(float) * (n64 ? (size_t)n64 : 1));
            if (!raw || !out) { free(raw); free(out); goto done; }
            const size_t got = fread(raw, 1, nbytes, f);
            const int n = (int)(got / (size_t)frame);
            for (int i = 0; i < n; i++) {
                float acc = 0.f;
                for (int c = 0; c < nch; c++) {
                    const uint8_t *p = raw + ((size_t)i * nch + c) * (bits / 8);
                    if (fmt == 1) acc += (float)(int16_t)rd16(p) / 32768.f;
                    else { uint32_t u = rd32(p); float v; memcpy(&v, &u, 4); acc += v; }
                }
                out[i] = acc / nch;
            }
            free(raw);
            *samples = out;
            *n_samples = n;
            ok = 0;
            goto done;
        } else {
            const uint64_t skip = (uint64_t)sz + (sz & 1);
            if (skip > avail || fseek(f, (long)skip, SEEK_CUR) != 0) goto done;
        }
    }
done:
    fclose(f);
    return ok;
}
