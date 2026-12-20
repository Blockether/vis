/* Single-stream timing probe. Emit exact feed output only to the parent pipe. */
#include "tstt.h"
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

extern unsigned long long timers[128][STAGES];
static int warmup = 1;

void collect(int layers) {
    if (!warmup) {
        for (int i = 0; i <= layers; ++i)
            for (int j = 0; j < STAGES; ++j)
                fprintf(stderr, "%llu ", timers[i][j]);
        fputc('\n', stderr);
    }
    memset(timers, 0, sizeof timers);
}

int main(int argc, char **argv) {
    if (argc != 5) return 1;
    tstt_model *model = tstt_load(argv[1]);
    if (!model || tstt_set_language(model, argv[4]) < 0) return 2;
    uint32_t bytes;
    while (fread(&bytes, sizeof bytes, 1, stdin)) {
        tstt_stream *stream = tstt_stream_new(model, atoi(argv[2]), atoi(argv[3]));
        if (!stream || bytes % 2) return 3;
        while (bytes) {
            int16_t pcm[160];
            float samples[160];
            char text[4096];
            int n = bytes >= sizeof pcm ? 160 : (int)(bytes / 2);
            if (fread(pcm, 2, n, stdin) != (size_t)n) return 4;
            bytes -= n * 2;
            for (int i = 0; i < n; ++i) samples[i] = pcm[i] / 32768.f;
            int len = tstt_stream_feed(stream, samples, n, !bytes, text, sizeof text);
            if (len < 0 || len >= (int)sizeof text) return 5;
            if (!warmup) {
                fwrite(&len, sizeof len, 1, stdout);
                fwrite(text, 1, len, stdout);
            }
        }
        tstt_stream_free(stream);
        warmup = 0;
    }
    tstt_free(model);
    return 0;
}
