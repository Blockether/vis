#ifndef VIS_D3_H
#define VIS_D3_H
#include <stddef.h>
#include <stdint.h>

typedef struct d3_model d3_model;

d3_model *d3_open(const char *model);
void d3_close(d3_model *model);
// The caller owns every input and output for the duration of the request.
typedef struct {
    int kind; // choice, score, noul
    const char *const *parts;
    size_t n_parts;
    size_t count;
    float *scores;
    int tokens;
    float temperature;
} d3_question;

// 0 success, 1 invalid input, 2 too long, 3 inference failure.
int d3_eval(d3_model *model, d3_question *questions, size_t n);
#endif
