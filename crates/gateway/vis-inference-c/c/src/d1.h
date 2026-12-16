#ifndef VIS_D1_H
#define VIS_D1_H
#include <stddef.h>
#include <stdint.h>

typedef struct d1_model d1_model;
typedef struct { const uint8_t *data; size_t len; } d1_media;
typedef struct { const char *const *forms; size_t count; } d1_label;

d1_model *d1_open(const char *model, const char *projector, int omni);
void d1_close(d1_model *model);
// The caller owns every input and output for the duration of the request.
typedef struct {
    int kind; // choice, score, noul
    const char *const *parts;
    size_t n_parts;
    const d1_label *labels;
    size_t count;
    float *scores;
    int tokens;
    float temperature;
} d1_question;

// 0 success, 1 invalid input, 2 too long, 3 inference failure.
int d1_eval(d1_model *model, d1_question *questions, size_t n,
            const d1_media *media, size_t n_media, int audio);
#endif
