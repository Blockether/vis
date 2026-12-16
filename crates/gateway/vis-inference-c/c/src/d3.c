#include "d3.h"
#include "d3_api.h"

#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define D3_WIDTH 4
#define D3_QUESTIONS 16
#define D3_CONTEXT 16384
#define D3_MAX_OPTIONS 64

struct d3_model {
    struct llama_model *model;
    struct llama_context *ctx;
    mtmd_context *projector;
    struct llama_batch_ext *batch;
    const struct llama_vocab *vocab;
    uint32_t context;
    uint32_t batch_size;
    llama_token labels[D3_MAX_OPTIONS];
    float temperatures[3];
    struct d3_token_cache *cache;
};

#include "d3_tokens.h"

static size_t min_size(size_t a, size_t b) {
    return a < b ? a : b;
}

// The D3 template assigns A..Z, then the two-letter codes that are single tokens.
static int init_head(d3_model *d3) {
    char value[64];
    if (LL(llama_model_meta_val_str)(d3->model, "qwen35.decision.type", value, sizeof(value)) < 0 ||
        strcmp(value, "vllm-d3")) return 0;
    int32_t vocab_size = LL(llama_vocab_n_tokens)(d3->vocab);
    size_t count = 0;
    for (int i = 0; i < 27 * 26 && count < D3_MAX_OPTIONS; ++i) {
        char code[] = {(char)('A' + i / 26 - 1), (char)('A' + i % 26)};
        int len = i < 26 ? 1 : 2;
        llama_token token;
        if (LL(llama_tokenize)(d3->vocab, code + 2 - len, len, &token, 1, false, false) == 1 &&
            token >= 0 && token < vocab_size) d3->labels[count++] = token;
    }
    if (count != D3_MAX_OPTIONS) return 0;
    const char *names[] = {"choice", "score", "noul"};
    for (int i = 0; i < 3; ++i) {
        char key[64];
        snprintf(key, sizeof(key), "qwen35.decision.temperature.%s", names[i]);
        int n = LL(llama_model_meta_val_str)(d3->model, key, value, sizeof(value));
        if (n <= 0 || (size_t)n >= sizeof(value)) return 0;
        float t = strtof(value, NULL);
        if (!isfinite(t) || t <= 0) return 0;
        d3->temperatures[i] = t;
    }
    return 1;
}

d3_model *d3_open(const char *model) {
    if (!model || !*model) return NULL;
    d3_model *d3 = calloc(1, sizeof(*d3));
    if (!d3) return NULL;

    struct llama_model_params model_params = LL(llama_model_default_params)();
    model_params.n_gpu_layers = -1;
    d3->model = LL(llama_model_load_from_file)(model, model_params);
    if (!d3->model) goto fail;
    d3->vocab = LL(llama_model_get_vocab)(d3->model);
    if (!d3->vocab) goto fail;
    if (!init_head(d3)) goto fail;
    struct llama_context_params params = LL(llama_context_default_params)();
    params.n_ctx = D3_CONTEXT;
    params.n_batch = D3_CONTEXT;
    params.n_ubatch = D3_CONTEXT;
    params.n_seq_max = D3_WIDTH;
    params.kv_unified = true;
    params.pooling_type = LLAMA_POOLING_TYPE_NONE;
    d3->ctx = LL(llama_init_from_model)(d3->model, params);
    if (!d3->ctx) goto fail;
    d3->context = LL(llama_n_ctx)(d3->ctx);
    d3->batch_size = LL(llama_n_ubatch)(d3->ctx);
    d3->batch = LL(llama_batch_ext_init)(d3->ctx);
    if (!d3->batch) goto fail;

    return d3;

fail:
    d3_close(d3);
    return NULL;
}

void d3_close(d3_model *d3) {
    if (!d3) return;
    d3_clear_tokens(d3);
    if (d3->projector) LL(mtmd_free)(d3->projector);
    if (d3->batch) LL(llama_batch_ext_free)(d3->batch);
    if (d3->ctx) LL(llama_free)(d3->ctx);
    if (d3->model) LL(llama_model_free)(d3->model);
    free(d3);
}

static int tokenize(d3_model *d3, const char *text, size_t len, size_t max, bool cache,
                    llama_token *out, size_t *written) {
    if (len > INT32_MAX) return 2;
    int32_t n = cache ? d3_cached_tokens(d3, text, len, out, (int32_t)max, true) :
        LL(llama_tokenize)(d3->vocab, text, (int32_t)len, out, (int32_t)max, false, true);
    if (n == INT32_MIN) return 2;
    if (n >= 0) {
        *written = (size_t)n;
        return 0;
    }
    *written = (size_t)-n;
    return 2;
}

static int add_token(d3_model *d3, llama_seq_id seq, llama_token token, llama_pos pos, bool output) {
    llama_pos positions[4] = {pos, pos, pos, pos};
    int32_t idx = LL(llama_batch_ext_add_token)(d3->batch, seq, token);
    if (idx < 0 || !LL(llama_batch_ext_set_pos)(d3->batch, idx, positions) ||
        !LL(llama_batch_ext_set_output_logits)(d3->batch, idx, output)) return -1;
    return idx;
}

static int run_batch(d3_model *d3) {
    return LL(llama_process)(d3->ctx, LLAMA_PROCESS_TYPE_DECODE, d3->batch) == 0 ? 0 : 3;
}

typedef struct {
    llama_token *text;
    size_t n;
    int32_t output;
} sequence;

// D3 attention is bidirectional: share tokens, never hidden states.
static int eval_batch(d3_model *d3, d3_question *qs, sequence *seqs, size_t n) {
    size_t prefix = 0;
    for (size_t i = 0; i < n; ++i) {
        const char *prompt = qs[i].parts[0];
        if (qs[i].n_parts != qs->n_parts || qs[i].n_parts > 2) return 1;
        sequence *s = &seqs[i];
        if (qs[i].n_parts == 2) {
            if (i == 0) {
                int rc = tokenize(d3, prompt, strlen(prompt), D3_CONTEXT, false, s->text, &prefix);
                qs->tokens = (int)min_size(prefix, INT_MAX);
                if (rc) return rc;
            } else {
                if (strcmp(qs[i].parts[0], qs->parts[0])) return 1;
                memcpy(s->text, seqs->text, prefix * sizeof(llama_token));
            }
            prompt = qs[i].parts[1];
        }
        int rc = tokenize(d3, prompt, strlen(prompt), D3_CONTEXT - prefix, true,
                          s->text + prefix, &s->n);
        s->n += prefix;
        qs[i].tokens = (int)min_size(s->n, INT_MAX);
        if (rc) return rc;
        if (!s->n) return 1;
        if (s->n > d3->context || s->n > d3->batch_size) return 2;
    }
    llama_memory_t memory = LL(llama_get_memory)(d3->ctx);
    for (size_t start = 0; start < n;) {
        if (memory) LL(llama_memory_clear)(memory, false);
        LL(llama_batch_ext_clear)(d3->batch);
        size_t end = start, used = 0;
        while (end < n && end - start < D3_WIDTH) {
            sequence *s = &seqs[end];
            if (used + s->n > d3->batch_size || used + s->n > d3->context) break;
            llama_seq_id id = (llama_seq_id)(end - start);
            for (size_t j = 0; j < s->n; ++j) {
                int32_t idx = add_token(d3, id, s->text[j], (llama_pos)j, j + 1 == s->n);
                if (idx < 0) return 3;
                s->output = idx;
            }
            used += s->n;
            ++end;
        }
        if (run_batch(d3)) return 3;
        for (size_t i = start; i < end; ++i) {
            const float *logits = LL(llama_get_logits_ith)(d3->ctx, seqs[i].output);
            if (!logits) return 3;
            for (size_t j = 0; j < qs[i].count; ++j) qs[i].scores[j] = logits[d3->labels[j]];
        }
        start = end;
    }
    return 0;
}

int d3_eval(d3_model *d3, d3_question *qs, size_t n) {
    if (!d3 || !qs || !n || n > D3_QUESTIONS) return 1;
    sequence seqs[D3_QUESTIONS] = {0};
    int rc = 1;
    for (size_t i = 0; i < n; ++i) {
        d3_question *q = &qs[i];
        if (!q->parts || !q->n_parts || q->n_parts > 2 || !q->scores || q->kind < 0 || q->kind > 2 ||
            !q->count || q->count > D3_MAX_OPTIONS) goto done;
        for (size_t j = 0; j < q->n_parts; ++j) if (!q->parts[j]) goto done;
        seqs[i].text = malloc(D3_CONTEXT * sizeof(llama_token));
        if (!seqs[i].text) {
            rc = 3;
            goto done;
        }
        q->temperature = d3->temperatures[q->kind];
    }
    rc = eval_batch(d3, qs, seqs, n);
done:
    for (size_t i = 0; i < n; ++i) free(seqs[i].text);
    return rc;
}

int d3_open_projector(d3_model *d3, const char *path) {
    if (!d3 || !path || !*path) return 5;
    if (d3->projector) return 0;
    if (!LL(mtmd_init_from_file)) return 4;
    struct mtmd_context_params params = LL(mtmd_context_params_default)();
    params.print_timings = false;
    d3->projector = LL(mtmd_init_from_file)(path, d3->model, params);
    if (!d3->projector) return 5;
    if (!LL(mtmd_support_vision)(d3->projector)) {
        LL(mtmd_free)(d3->projector);
        d3->projector = NULL;
        return 5;
    }
    return 0;
}

// A D3 question sees the full mixed batch in one decode. In particular, do not
// prefill the image separately: its hidden states depend on the question.
static int eval_image_question(d3_model *d3, d3_question *q, const mtmd_bitmap **images, size_t n_images) {
    size_t head = strlen(q->parts[0]), tail = strlen(q->parts[1]);
    if (tail >= SIZE_MAX - head) return 2;
    char *text = malloc(head + tail + 1);
    mtmd_input_chunks *chunks = LL(mtmd_input_chunks_init)();
    float *encoded = NULL;
    int rc = 3;
    if (!text || !chunks) goto done;
    memcpy(text, q->parts[0], head);
    memcpy(text + head, q->parts[1], tail + 1);
    const mtmd_input_text input = {text, head + tail, true, true};
    if (LL(mtmd_tokenize)(d3->projector, chunks, &input, images, n_images) != 0) {
        rc = 1;
        goto done;
    }
    size_t n_tokens = LL(mtmd_helper_get_n_tokens)(chunks);
    q->tokens = (int)min_size(n_tokens, INT_MAX);
    if (n_tokens > d3->context || n_tokens > d3->batch_size) {
        rc = 2;
        goto done;
    }
    int32_t width = LL(llama_model_n_embd_inp)(d3->model);
    if (width <= 0 || !n_tokens) goto done;
    size_t n_embd = (size_t)width, n_chunks = LL(mtmd_input_chunks_size)(chunks);
    size_t n_rows = 0;
    for (size_t i = 0; i < n_chunks; ++i) {
        const mtmd_input_chunk *chunk = LL(mtmd_input_chunks_get)(chunks, i);
        if (LL(mtmd_input_chunk_get_type)(chunk) == MTMD_INPUT_CHUNK_TYPE_IMAGE) {
            n_rows += LL(mtmd_input_chunk_get_n_tokens)(chunk);
        }
    }
    if (!n_rows || n_rows > SIZE_MAX / sizeof(float) / n_embd) goto done;
    encoded = malloc(n_rows * n_embd * sizeof(float));
    if (!encoded) goto done;

    llama_memory_t memory = LL(llama_get_memory)(d3->ctx);
    if (memory) LL(llama_memory_clear)(memory, false);
    LL(llama_batch_ext_clear)(d3->batch);
    bool mrope = LL(mtmd_decode_use_mrope)(d3->projector);
    llama_pos pos = 0;
    int32_t output = -1;
    float *rows = encoded;
    for (size_t i = 0; i < n_chunks; ++i) {
        const mtmd_input_chunk *chunk = LL(mtmd_input_chunks_get)(chunks, i);
        enum mtmd_input_chunk_type type = LL(mtmd_input_chunk_get_type)(chunk);
        if (type == MTMD_INPUT_CHUNK_TYPE_TEXT) {
            size_t count = 0;
            const llama_token *tokens = LL(mtmd_input_chunk_get_tokens_text)(chunk, &count);
            for (size_t j = 0; j < count; ++j) {
                output = add_token(d3, 0, tokens[j], pos++, false);
                if (output < 0) goto done;
            }
        } else if (type == MTMD_INPUT_CHUNK_TYPE_IMAGE) {
            const mtmd_image_tokens *image = LL(mtmd_input_chunk_get_tokens_image)(chunk);
            size_t count = LL(mtmd_input_chunk_get_n_tokens)(chunk);
            if (!image || LL(mtmd_encode_chunk)(d3->projector, chunk) != 0) goto done;
            const float *embd = LL(mtmd_get_output_embd)(d3->projector);
            if (!embd) goto done;
            memcpy(rows, embd, count * n_embd * sizeof(float));
            for (size_t j = 0; j < count; ++j) {
                llama_pos p = pos + (llama_pos)j;
                llama_pos positions[4] = {p, p, p, p};
                if (mrope) {
                    const struct mtmd_decoder_pos rel = LL(mtmd_image_tokens_get_decoder_pos)(image, pos, j);
                    positions[0] = rel.t;
                    positions[1] = rel.y;
                    positions[2] = rel.x;
                    positions[3] = rel.z;
                }
                const struct llama_embd row = { rows, 1, n_embd };
                int32_t idx = LL(llama_batch_ext_add_embd)(d3->batch, 0, row);
                if (idx < 0 || !LL(llama_batch_ext_set_pos)(d3->batch, idx, positions) ||
                    !LL(llama_batch_ext_set_output_logits)(d3->batch, idx, false)) goto done;
                rows += n_embd;
            }
            pos += LL(mtmd_input_chunk_get_n_pos)(chunk);
            output = -1;
        } else {
            goto done;
        }
    }
    if (output < 0 || !LL(llama_batch_ext_set_output_logits)(d3->batch, output, true) || run_batch(d3)) goto done;
    const float *logits = LL(llama_get_logits_ith)(d3->ctx, output);
    if (!logits) goto done;
    for (size_t j = 0; j < q->count; ++j) q->scores[j] = logits[d3->labels[j]];
    q->temperature = d3->temperatures[q->kind];
    rc = 0;
done:
    // The batch borrows its embedding rows until the decode completes.
    LL(llama_batch_ext_clear)(d3->batch);
    free(encoded);
    if (chunks) LL(mtmd_input_chunks_free)(chunks);
    free(text);
    return rc;
}

int d3_eval_images(d3_model *d3, d3_question *qs, size_t n, const d3_image *images, size_t n_images) {
    const mtmd_bitmap *bitmaps[4] = {0};
    if (!d3 || !d3->projector) return 4;
    if (!qs || !n || n > D3_QUESTIONS || !images || !n_images || n_images > 4) return 1;
    int rc = 1;
    mtmd_helper_init_opt opt = LL(mtmd_helper_init_opt_default)();
    for (size_t i = 0; i < n_images; ++i) {
        if (!images[i].data || !images[i].len) goto done;
        struct mtmd_helper_bitmap_wrapper file = LL(mtmd_helper_bitmap_init_from_buf)(
            d3->projector, images[i].data, images[i].len, false, opt);
        bitmaps[i] = file.bitmap;
        if (file.video_ctx) {
            LL(mtmd_helper_video_free)(file.video_ctx);
            goto done;
        }
        if (!file.bitmap || LL(mtmd_bitmap_is_audio)(file.bitmap)) goto done;
    }
    for (size_t i = 0; i < n; ++i) {
        d3_question *q = &qs[i];
        rc = 1;
        if (!q->parts || q->n_parts != 2 || !q->parts[0] || !q->parts[1] || !q->scores ||
            q->kind < 0 || q->kind > 2 || !q->count || q->count > D3_MAX_OPTIONS) goto done;
        rc = eval_image_question(d3, q, bitmaps, n_images);
        if (rc) goto done;
    }
done:
    for (size_t i = 0; i < n_images; ++i) {
        if (bitmaps[i]) LL(mtmd_bitmap_free)((mtmd_bitmap *)bitmaps[i]);
    }
    return rc;
}
