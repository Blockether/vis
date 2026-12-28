/* The audio of one spoken sentence, in pieces: no silence at its edges, no long pause, a higher tempo with the same
 * pitch, soft edges. The pieces do not change the result. Mono, 24 kHz. Used from src/speaker.rs. */
#include <math.h>
#include <stdlib.h>
#include <string.h>

enum {
    HOP = 240,          /* 10 ms */
    LEAD = 3,           /* hops kept before the first sound */
    TRAIL = 5,          /* hops kept after the last sound */
    PAUSE = 40,         /* hops of the longest pause */
    MIN_ACTIVE = 6,     /* hops with sound before a silence can end the sentence */
    SEGMENT = 1440, OVERLAP = 240, SEARCH = 360, BODY = SEGMENT - OVERLAP,
    NEED = SEARCH + SEGMENT,
    FADE = 120
};
#define SOUND 0.005f /* rms of a hop that is not silence */
#define QUIET 0.01f  /* rms below this belongs to a pause */

typedef struct { float *x; size_t len, cap; } buf_t;

typedef struct tstt_voice_audio {
    float hop[HOP], tail[OVERLAP];
    int hop_len, active, silent, stop_hops, stopped, started, joined, faded, step;
    float hold[PAUSE * HOP]; /* the lead before the first sound, then the pause that is open */
    int held, last_sound;
    buf_t in, out;
    size_t sent;
    int failed;
} tstt_voice_audio;

static void put(tstt_voice_audio *a, buf_t *b, const float *x, size_t n) {
    if (a->failed) return;
    if (b->len + n > b->cap) {
        const size_t cap = (b->len + n) * 2;
        float *grown = (float *)realloc(b->x, cap * sizeof(float));
        if (!grown) { a->failed = 1; return; }
        b->x = grown;
        b->cap = cap;
    }
    memcpy(b->x + b->len, x, n * sizeof(float));
    b->len += n;
}

static void drop(buf_t *b, size_t n) {
    memmove(b->x, b->x + n, (b->len - n) * sizeof(float));
    b->len -= n;
}

static void cross(const float *from, const float *to, float *o) {
    for (int i = 0; i < OVERLAP; i++) {
        const float mix = (float)i / OVERLAP;
        o[i] = from[i] * (1.f - mix) + to[i] * mix;
    }
}

/* Where in area[0, n) the wave is most like the tail. */
static size_t best(const float *tail, const float *area, size_t n) {
    double energy = 1e-6;
    float top = -INFINITY;
    size_t at = 0;
    for (int i = 0; i < OVERLAP; i++) energy += (double)area[i] * area[i];
    for (size_t o = 0; o + OVERLAP <= n; o++) {
        const float *x = area + o;
        float lane[8] = {0};
        for (int i = 0; i < OVERLAP; i += 8)
            for (int j = 0; j < 8; j++) lane[j] += tail[i + j] * x[i + j];
        const float dot = lane[0] + lane[1] + lane[2] + lane[3] + lane[4] + lane[5] + lane[6] + lane[7];
        const float score = dot / sqrtf((float)(energy > 1e-6 ? energy : 1e-6));
        if (score > top) { top = score; at = o; }
        if (o + OVERLAP < n) energy += (double)x[OVERLAP] * x[OVERLAP] - (double)x[0] * x[0];
    }
    return at;
}

/* Joins pieces that overlap where their waves match best (WSOLA). */
static void tempo(tstt_voice_audio *a, int last) {
    float mix[OVERLAP];
    if (a->failed) return;
    if (!a->joined) {
        if (a->in.len < 2 * NEED) {
            if (last && a->in.len) { put(a, &a->out, a->in.x, a->in.len); a->in.len = 0; }
            return;
        }
        put(a, &a->out, a->in.x, BODY);
        memcpy(a->tail, a->in.x + BODY, sizeof a->tail);
        drop(&a->in, (size_t)a->step);
        a->joined = 1;
    }
    size_t at = 0;
    for (; at + NEED <= a->in.len; at += (size_t)a->step) {
        const float *x = a->in.x + at + best(a->tail, a->in.x + at, SEARCH + OVERLAP);
        cross(a->tail, x, mix);
        put(a, &a->out, mix, OVERLAP);
        put(a, &a->out, x + OVERLAP, BODY - OVERLAP);
        memcpy(a->tail, x + BODY, sizeof a->tail);
    }
    drop(&a->in, at);
    if (last) { /* A step is shorter than what a piece needs, so more than one overlap is left. */
        const size_t n = a->in.len;
        const size_t o = best(a->tail, a->in.x, n < SEARCH + OVERLAP ? n : SEARCH + OVERLAP);
        cross(a->tail, a->in.x + o, mix);
        put(a, &a->out, mix, OVERLAP);
        put(a, &a->out, a->in.x + o + OVERLAP, n - o - OVERLAP);
        a->in.len = 0;
    }
}

static void one_hop(tstt_voice_audio *a, const float *x) {
    float power = 0.f;
    for (int i = 0; i < HOP; i++) power += x[i] * x[i];
    const float rms = sqrtf(power / HOP);
    const int sound = rms > SOUND;
    if (sound) { a->active++; a->silent = 0; }
    else if (a->active >= MIN_ACTIVE && ++a->silent == a->stop_hops) a->stopped = 1;
    if (!a->started) {
        if (!sound) {
            if (a->held == LEAD) { memmove(a->hold, a->hold + HOP, (LEAD - 1) * HOP * sizeof(float)); a->held--; }
            memcpy(a->hold + a->held++ * HOP, x, HOP * sizeof(float));
            return;
        }
        a->started = 1;
        put(a, &a->in, a->hold, (size_t)a->held * HOP);
        a->held = a->last_sound = 0;
    }
    if (rms >= QUIET) {
        put(a, &a->in, a->hold, (size_t)a->held * HOP);
        put(a, &a->in, x, HOP);
        a->held = a->last_sound = 0;
        return;
    }
    if (a->held == PAUSE) { /* the pause keeps its start, and its last piece joins the next word */
        float mix[HOP];
        cross(a->hold + (PAUSE - 1) * HOP, x, mix);
        memcpy(a->hold + (PAUSE - 1) * HOP, mix, sizeof mix);
    } else {
        memcpy(a->hold + a->held++ * HOP, x, HOP * sizeof(float));
    }
    if (sound) a->last_sound = a->held;
}

static float ramp(size_t i) { return 0.5f - 0.5f * cosf(3.14159265f * (float)i / (FADE - 1)); }

/* silence > 0: that many samples of silence after a sound end the sentence. NULL when out of memory. */
tstt_voice_audio *tstt_voice_audio_new(double speed, int silence) {
    tstt_voice_audio *a = speed >= 1.0 && speed <= 1.3 ? (tstt_voice_audio *)calloc(1, sizeof *a) : NULL;
    if (a) {
        a->step = (int)(BODY * speed + 0.5);
        a->stop_hops = silence > 0 ? (silence + HOP - 1) / HOP : -1;
    }
    return a;
}

void tstt_voice_audio_free(tstt_voice_audio *a) {
    if (!a) return;
    free(a->in.x);
    free(a->out.x);
    free(a);
}

/* Takes n samples. *ready points to the new audio until the next call. Returns its length, or -1 when out of memory.
 * last = 1 ends the sentence. */
int tstt_voice_audio_feed(tstt_voice_audio *a, const float *pcm, int n, int last, const float **ready) {
    if (a->sent) { drop(&a->out, a->sent); a->sent = 0; }
    for (int i = 0; i < n && !a->stopped;) {
        const int part = n - i < HOP - a->hop_len ? n - i : HOP - a->hop_len;
        memcpy(a->hop + a->hop_len, pcm + i, (size_t)part * sizeof(float));
        a->hop_len += part;
        i += part;
        if (a->hop_len == HOP) { a->hop_len = 0; one_hop(a, a->hop); }
    }
    if (last && a->started) {
        const int keep = a->last_sound + TRAIL < a->held ? a->last_sound + TRAIL : a->held;
        put(a, &a->in, a->hold, (size_t)keep * HOP);
        a->held = 0;
    }
    tempo(a, last);
    if (a->failed) return -1;
    if (!a->faded && a->out.len >= 2 * FADE) {
        for (size_t i = 0; i < FADE; i++) a->out.x[i] *= ramp(i);
        a->faded = 1;
    }
    if (last && a->out.len >= FADE)
        for (size_t i = 0; i < FADE; i++) a->out.x[a->out.len - 1 - i] *= ramp(i);
    /* The end stays here until it is known whether it is the end. */
    a->sent = last ? a->out.len : a->out.len > 2 * FADE ? a->out.len - FADE : 0;
    *ready = a->out.x;
    return (int)a->sent;
}

/* 1 when a silence ended the sentence: the voice can stop. */
int tstt_voice_audio_ended(const tstt_voice_audio *a) { return a->stopped; }
