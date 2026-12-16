#include "d1.h"
#include "d1_api.h"

#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define D1_WIDTH 4
#define D1_QUESTIONS 16
#define D1_CONTEXT 16384
#define D1_MAX_OPTIONS 255
#define D1_OMNI_IMAGE_TEXT 896
#define D1_OMNI_AUDIO_TEXT 15360

struct d1_model {
    struct llama_model *model;
    struct llama_context *ctx;
    struct llama_batch_ext *batch;
    const struct llama_vocab *vocab;
    mtmd_context *projector;
    uint32_t context;
    uint32_t batch_size;
    uint32_t ubatch_size;
    int32_t embd_size;
    llama_token mask;
    int omni;
    struct d1_token_cache *cache;
};

#include "d1_tokens.h"

static size_t min_size(size_t a, size_t b) {
    return a < b ? a : b;
}

static size_t max_size(size_t a, size_t b) {
    return a > b ? a : b;
}

static d1_model *try_model(const char *model, const char *projector, int omni, bool generate, bool gpu) {
    if (!model || !*model) return NULL;
    d1_model *d1 = calloc(1, sizeof(*d1));
    if (!d1) return NULL;
    d1->omni = omni != 0;

    struct llama_model_params model_params = LL(llama_model_default_params)();
    ggml_backend_dev_t cpu_only[] = {NULL};
    if (!gpu) model_params.devices = cpu_only;
    model_params.n_gpu_layers = gpu ? -1 : 0;
    d1->model = LL(llama_model_load_from_file)(model, model_params);
    if (!d1->model) goto fail;
    d1->vocab = LL(llama_model_get_vocab)(d1->model);
    if (!d1->vocab) goto fail;
    d1->embd_size = LL(llama_model_n_embd_inp)(d1->model);
    if (d1->embd_size <= 0) goto fail;
    if (d1->omni) {
        d1->mask = LL(llama_vocab_mask)(d1->vocab);
        if (d1->mask == LLAMA_TOKEN_NULL || LL(llama_model_n_embd_out)(d1->model) != 3) goto fail;
    }

    struct llama_context_params params = LL(llama_context_default_params)();
    params.n_ctx = generate ? min_size(8192, LL(llama_model_n_ctx_train)(d1->model)) : D1_CONTEXT;
    params.n_batch = d1->omni ? D1_CONTEXT : 2048;
    params.n_ubatch = d1->omni ? D1_CONTEXT : 512;
    params.n_seq_max = generate ? 1 : (d1->omni ? D1_WIDTH : D1_WIDTH + 1);
    if (!gpu) {
        params.offload_kqv = false;
        params.op_offload = false;
    }
    params.kv_unified = true;
    params.embeddings = d1->omni;
    params.pooling_type = LLAMA_POOLING_TYPE_NONE;
    d1->ctx = LL(llama_init_from_model)(d1->model, params);
    if (!d1->ctx) goto fail;
    d1->context = LL(llama_n_ctx)(d1->ctx);
    d1->batch_size = LL(llama_n_batch)(d1->ctx);
    d1->ubatch_size = LL(llama_n_ubatch)(d1->ctx);
    d1->batch = LL(llama_batch_ext_init)(d1->ctx);
    if (!d1->batch) goto fail;

    if (projector && *projector) {
        struct mtmd_context_params mtmd_params = LL(mtmd_context_params_default)();
        if (!gpu) mtmd_params.use_gpu = false;
        mtmd_params.print_timings = false;
        mtmd_params.n_threads = params.n_threads_batch;
        d1->projector = LL(mtmd_init_from_file)(projector, d1->model, mtmd_params);
        if (!d1->projector) goto fail;
    }
    return d1;

fail:
    d1_close(d1);
    return NULL;
}

static d1_model *open_model(const char *model, const char *projector, int omni, bool generate) {
    if (d1_api.gpu) {
        d1_model *accelerated = try_model(model, projector, omni, generate, true);
        if (accelerated) return accelerated;
    }
    return try_model(model, projector, omni, generate, false);
}

d1_model *d1_open(const char *model, const char *projector, int omni) {
    return open_model(model, projector, omni, false);
}

void d1_close(d1_model *d1) {
    if (!d1) return;
    d1_clear_tokens(d1);
    if (d1->batch) LL(llama_batch_ext_free)(d1->batch);
    if (d1->projector) LL(mtmd_free)(d1->projector);
    if (d1->ctx) LL(llama_free)(d1->ctx);
    if (d1->model) LL(llama_model_free)(d1->model);
    free(d1);
}

static int tokenize(d1_model *d1, const char *text, size_t len, size_t max, int truncate, bool cache,
                    llama_token *out, size_t *written) {
    if (len > INT32_MAX) return 2;
    int32_t n = cache ? d1_cached_tokens(d1, text, len, out, (int32_t)max, true) :
        LL(llama_tokenize)(d1->vocab, text, (int32_t)len, out, (int32_t)max, false, true);
    if (n == INT32_MIN) return 2;
    if (n >= 0) {
        *written = (size_t)n;
        return 0;
    }
    if (!truncate) {
        *written = (size_t)-n;
        return 2;
    }
    if ((size_t)-n > SIZE_MAX / sizeof(llama_token)) return 2;
    // llama_tokenize does not write a prefix when the output buffer is short.
    llama_token *all = malloc((size_t)-n * sizeof(*all));
    if (!all) return 3;
    n = LL(llama_tokenize)(d1->vocab, text, (int32_t)len, all, -n, false, true);
    if (n >= (int32_t)max) {
        memcpy(out, all, max * sizeof(*out));
        *written = max;
    }
    free(all);
    return n >= (int32_t)max ? 0 : 3;
}

static int media_chunks(d1_model *d1, const d1_media *media, size_t count, int audio,
                        const char *text, mtmd_input_chunks *chunks) {
    if (count > SIZE_MAX / sizeof(mtmd_bitmap *)) return 1;
    const mtmd_bitmap **bitmaps = calloc(count, sizeof(*bitmaps));
    if (!bitmaps) return 3;
    int rc = 1;
    size_t loaded = 0;
    mtmd_helper_init_opt opt = LL(mtmd_helper_init_opt_default)();
    for (size_t i = 0; i < count; ++i) {
        if (!media[i].data || !media[i].len) goto done;
        struct mtmd_helper_bitmap_wrapper file = LL(mtmd_helper_bitmap_init_from_buf)(
            d1->projector, media[i].data, media[i].len, false, opt);
        if (file.bitmap) bitmaps[loaded++] = file.bitmap;
        if (file.video_ctx) {
            // D1 accepts still images and audio, not video containers.
            if (file.bitmap) LL(mtmd_bitmap_free)((mtmd_bitmap *)bitmaps[--loaded]);
            LL(mtmd_helper_video_free)(file.video_ctx);
            goto done;
        }
        if (!file.bitmap || LL(mtmd_bitmap_is_audio)(file.bitmap) != (audio != 0)) goto done;
    }
    const mtmd_input_text input = {text, strlen(text), true, true};
    rc = LL(mtmd_tokenize)(d1->projector, chunks, &input, bitmaps, count) == 0 ? 0 : 1;

done:
    for (size_t i = 0; i < loaded; ++i) LL(mtmd_bitmap_free)((mtmd_bitmap *)bitmaps[i]);
    free(bitmaps);
    return rc;
}

static int add_token(d1_model *d1, llama_seq_id seq, llama_token token, llama_pos pos, bool output) {
    int32_t idx = LL(llama_batch_ext_add_token)(d1->batch, seq, token);
    if (idx < 0 || !LL(llama_batch_ext_set_pos)(d1->batch, idx, &pos) ||
        !LL(llama_batch_ext_set_output_logits)(d1->batch, idx, output)) return -1;
    return idx;
}

static int run_batch(d1_model *d1) {
    return LL(llama_process)(d1->ctx, LLAMA_PROCESS_TYPE_DECODE, d1->batch) == 0 ? 0 : 3;
}

// Request-local storage. Different questions must never share attention in Omni.
typedef struct {
    const char *state;
    llama_token *text;
    size_t n;
    int32_t outputs[D1_MAX_OPTIONS];
} sequence;

typedef struct {
    mtmd_input_chunks *chunks;
    size_t tokens;
    float *encoded;
} attachment;

static int add_omni_media(d1_model *d1, attachment *input, llama_seq_id seq, llama_pos *pos) {
    const mtmd_input_chunks *chunks = input->chunks;
    bool first = !input->encoded;
    if (first) {
        if (input->tokens > SIZE_MAX / sizeof(float) / (size_t)d1->embd_size) return 3;
        input->encoded = calloc(input->tokens, (size_t)d1->embd_size * sizeof(float));
        if (!input->encoded) return 3;
    }
    for (size_t i = 0; i < LL(mtmd_input_chunks_size)(chunks); ++i) {
        const mtmd_input_chunk *chunk = LL(mtmd_input_chunks_get)(chunks, i);
        if (LL(mtmd_input_chunk_get_type)(chunk) == MTMD_INPUT_CHUNK_TYPE_TEXT) {
            size_t count = 0;
            const llama_token *tokens = LL(mtmd_input_chunk_get_tokens_text)(chunk, &count);
            for (size_t j = 0; j < count; ++j) {
                if (add_token(d1, seq, tokens[j], (*pos)++, false) < 0) return 3;
            }
        } else {
            size_t count = LL(mtmd_input_chunk_get_n_tokens)(chunk);
            if ((size_t)*pos + count > input->tokens) return 3;
            float *embd = input->encoded + (size_t)*pos * d1->embd_size;
            if (first) {
                if (LL(mtmd_encode_chunk)(d1->projector, chunk) != 0) return 3;
                const float *rows = LL(mtmd_get_output_embd)(d1->projector);
                if (!rows) return 3;
                memcpy(embd, rows, count * d1->embd_size * sizeof(float));
            }
            for (size_t j = 0; j < count; ++j) {
                const struct llama_embd row = {embd + j * d1->embd_size, 1, (size_t)d1->embd_size};
                // The D1 projector uses one linear position per embedding row.
                int32_t idx = LL(llama_batch_ext_add_embd)(d1->batch, seq, row);
                if (idx < 0 || !LL(llama_batch_ext_set_pos)(d1->batch, idx, pos) ||
                    !LL(llama_batch_ext_set_output_logits)(d1->batch, idx, false)) return 3;
                ++*pos;
            }
        }
    }
    return 0;
}

static int omni_text(d1_model *d1, sequence *shared, const char *const *parts, size_t n_parts,
                     size_t count, size_t limit, llama_token *text, size_t *n_text) {
    static const char state_mark[] = "<<d1omni:state>>";
    static const char question_mark[] = "<<d1omni:question>>";
    static const char option_mark[] = "<<d1omni:option>>";
    const size_t budget = max_size(96, min_size(24 * count + 32, limit / 2));
    const size_t option_max = max_size(2, budget > 3 * count ? (budget - 3 * count) / count : 0);

    size_t n_state = 0, state_at = 0, n_fixed = 0;
    int has_state = 0, rc = 0;

    for (size_t i = 0; i < n_parts; ++i) {
        const char *part = parts[i];
        if (!strncmp(part, state_mark, sizeof(state_mark) - 1)) {
            if (has_state) return 1;
            has_state = 1;
            state_at = n_fixed;
            part += sizeof(state_mark) - 1;
            if (shared->state && strcmp(part, shared->state)) return 1;
            if (!shared->text) {
                shared->state = part;
                shared->text = malloc(limit * sizeof(llama_token));
                if (!shared->text) return 3;
                rc = tokenize(d1, part, strlen(part), limit, 1, false, shared->text, &shared->n);
            }
            n_state = shared->n;
        } else {
            size_t cap = limit - n_fixed;
            if (!strncmp(part, question_mark, sizeof(question_mark) - 1)) {
                part += sizeof(question_mark) - 1;
                cap = min_size(cap, budget);
            } else if (!strncmp(part, option_mark, sizeof(option_mark) - 1)) {
                part += sizeof(option_mark) - 1;
                cap = min_size(cap, option_max);
            }
            size_t written = 0;
            if (cap) rc = tokenize(d1, part, strlen(part), cap, 1, true, text + n_fixed, &written);
            n_fixed += written;
        }
        if (rc) return rc;
    }

    // Keep the question and mask suffix; state uses only the remaining space.
    n_state = min_size(n_state, limit - n_fixed);
    memmove(text + state_at + n_state, text + state_at, (n_fixed - state_at) * sizeof(*text));
    if (n_state) memcpy(text + state_at, shared->text, n_state * sizeof(*text));
    *n_text = n_fixed + n_state;
    return 0;
}

static int eval_omni(d1_model *d1, d1_question *qs, sequence *seqs, size_t n,
                     attachment *input, int audio, sequence *shared) {
    size_t capacity = min_size(D1_CONTEXT, min_size(d1->context, min_size(d1->batch_size, d1->ubatch_size)));
    if (input->tokens >= capacity) {
        qs->tokens = (int)min_size(input->tokens, INT_MAX);
        return 2;
    }
    size_t limit = capacity - input->tokens;
    if (input->chunks) {
        limit = min_size(limit, audio ? D1_OMNI_AUDIO_TEXT : D1_OMNI_IMAGE_TEXT);
        if (limit < 64) {
            qs->tokens = (int)(input->tokens + 64);
            return 2;
        }
    }
    for (size_t i = 0; i < n; ++i) {
        sequence *s = &seqs[i];
        d1_question *q = &qs[i];
        int rc = omni_text(d1, shared, q->parts, q->n_parts, q->count, limit, s->text, &s->n);
        if (rc) return rc;
        q->tokens = (int)(input->tokens + s->n);
        size_t masks = 0;
        for (size_t j = 0; j < s->n; ++j) masks += s->text[j] == d1->mask;
        if (masks != q->count) return s->n == limit ? 2 : 1;
    }
    for (size_t start = 0; start < n;) {
        LL(llama_batch_ext_clear)(d1->batch);
        size_t used = 0, end = start;
        while (end < n && end - start < D1_WIDTH && used + qs[end].tokens <= capacity) {
            sequence *s = &seqs[end];
            llama_seq_id id = (llama_seq_id)(end - start);
            llama_pos pos = 0;
            if (input->chunks && add_omni_media(d1, input, id, &pos)) return 3;
            size_t output = 0;
            for (size_t j = 0; j < s->n; ++j) {
                bool mask = s->text[j] == d1->mask;
                int32_t idx = add_token(d1, id, s->text[j], pos++, mask);
                if (idx < 0) return 3;
                if (mask) s->outputs[output++] = idx;
            }
            used += qs[end++].tokens;
        }
        if (end == start || run_batch(d1)) return 3;
        for (size_t i = start; i < end; ++i) {
            for (size_t j = 0; j < qs[i].count; ++j) {
                const float *row = LL(llama_get_embeddings_ith)(d1->ctx, seqs[i].outputs[j]);
                if (!row || !isfinite(row[qs[i].kind])) return 3;
                qs[i].scores[j] = row[qs[i].kind];
            }
        }
        start = end;
    }
    return 0;
}

static int decode_text(d1_model *d1, const llama_token *text, size_t n_text,
                       llama_pos *pos, llama_seq_id id) {
    size_t i = 0;
    while (i < n_text) {
        LL(llama_batch_ext_clear)(d1->batch);
        size_t end = i + min_size(n_text - i, d1->batch_size);
        for (; i < end; ++i) {
            if (add_token(d1, id, text[i], (*pos)++, false) < 0) return 3;
        }
        if (run_batch(d1)) return 3;
    }
    return 0;
}

#include "generate.h"

static int grouped_scores(d1_model *d1, int32_t output, const d1_label *labels, size_t count, float *scores) {
    int32_t n_vocab = LL(llama_vocab_n_tokens)(d1->vocab);
    const float *logits = LL(llama_get_logits_ith)(d1->ctx, output);
    if (!logits) return 3;
    for (size_t i = 0; i < count; ++i) {
        if (!labels[i].forms || !labels[i].count) return 1;
        float best = -INFINITY;
        for (size_t j = 0; j < labels[i].count; ++j) {
            const char *form = labels[i].forms[j];
            if (!form) return 1;
            size_t len = strlen(form);
            if (len > INT32_MAX) return 1;
            llama_token token = LLAMA_TOKEN_NULL;
            int32_t n = d1_cached_tokens(d1, form, len, &token, 1, false);
            if (n == 1 && token >= 0 && token < n_vocab) best = fmaxf(best, logits[token]);
        }
        if (best == -INFINITY) return 1;
        if (!isfinite(best)) return 3;
        scores[i] = best;
    }
    return 0;
}

// Sequence zero holds the exact common token prefix, including projected media.
// Fork it only inside this request. Leave the final token for each output.
static int eval_causal(d1_model *d1, d1_question *qs, sequence *seqs, size_t n,
                       const attachment *input, size_t skip) {
    llama_pos pos = 0;
    size_t prefix = 0, common = 0;
    for (size_t i = 0; i < n; ++i) {
        const char *prompt = qs[i].parts[0];
        if (strncmp(prompt, qs->parts[0], skip)) return 1;
        prompt += skip;
        if (qs[i].n_parts != qs->n_parts || qs[i].n_parts > 2) return 1;
        sequence *s = &seqs[i];
        if (qs[i].n_parts == 2) {
            if (i == 0) {
                int rc = tokenize(d1, prompt, strlen(prompt), D1_CONTEXT, 0, false, s->text, &prefix);
                qs->tokens = (int)min_size(input->tokens + prefix, INT_MAX);
                if (rc) return rc;
            } else {
                if (strcmp(qs[i].parts[0], qs->parts[0])) return 1;
                memcpy(s->text, seqs->text, prefix * sizeof(llama_token));
            }
            prompt = qs[i].parts[1];
        }
        int rc = tokenize(d1, prompt, strlen(prompt), D1_CONTEXT - prefix, 0, true,
                          s->text + prefix, &s->n);
        s->n += prefix;
        qs[i].tokens = (int)min_size(input->tokens + s->n, INT_MAX);
        if (rc) return rc;
        if (!s->n) return 1;
        if ((size_t)qs[i].tokens >= d1->context) return 2;
        if (!i) common = n > 1 ? s->n - 1 : 0;
        else {
            size_t j = 0;
            while (j < common && j + 1 < s->n && seqs->text[j] == s->text[j]) ++j;
            common = j;
        }
    }
    if (input->chunks) {
        const mtmd_input_chunks *chunks = input->chunks;
        size_t n_chunks = LL(mtmd_input_chunks_size)(chunks);
        for (size_t i = 0; i < n_chunks; ++i) {
            const mtmd_input_chunk *chunk = LL(mtmd_input_chunks_get)(chunks, i);
            if (LL(mtmd_input_chunk_get_type)(chunk) == MTMD_INPUT_CHUNK_TYPE_TEXT) {
                size_t n = 0;
                const llama_token *text = LL(mtmd_input_chunk_get_tokens_text)(chunk, &n);
                if (decode_text(d1, text, n, &pos, 0)) return 3;
            } else if (LL(mtmd_helper_eval_chunk_single)(d1->projector, d1->ctx, chunk, pos,
                       0, (int32_t)d1->batch_size, false, &pos) != 0) {
                return 3;
            }
        }
    }
    if (common && decode_text(d1, seqs->text, common, &pos, 0)) return 3;
    llama_memory_t memory = LL(llama_get_memory)(d1->ctx);
    if (!memory) return 3;
    for (size_t start = 0; start < n;) {
        size_t end = start, used = 0;
        // Bound both the KV footprint and the physical decode batch.
        while (end < n && end - start < D1_WIDTH) {
            size_t tail = seqs[end].n - common;
            if (used + tail > d1->batch_size || pos + used + tail > d1->context) break;
            used += tail;
            ++end;
        }
        if (end == start) ++end;
        LL(llama_batch_ext_clear)(d1->batch);
        for (size_t i = start; i < end; ++i) {
            llama_seq_id id = (llama_seq_id)(i - start + 1);
            if (pos) LL(llama_memory_seq_cp)(memory, 0, id, 0, -1);
            sequence *s = &seqs[i];
            llama_pos p = pos;
            size_t j = common;
            if (s->n - j > d1->batch_size) {
                if (decode_text(d1, s->text + j, s->n - j - 1, &p, id)) return 3;
                j = s->n - 1;
                LL(llama_batch_ext_clear)(d1->batch);
            }
            for (; j < s->n; ++j) {
                int32_t idx = add_token(d1, id, s->text[j], p++, j + 1 == s->n);
                if (idx < 0) return 3;
                s->outputs[0] = idx;
            }
        }
        if (run_batch(d1)) return 3;
        for (size_t i = start; i < end; ++i) {
            int rc = grouped_scores(d1, seqs[i].outputs[0], qs[i].labels, qs[i].count, qs[i].scores);
            if (rc) return rc;
            if (end < n && !LL(llama_memory_seq_rm)(memory, (llama_seq_id)(i - start + 1), 0, -1)) return 3;
        }
        start = end;
    }
    return 0;
}

static float calibration(const d1_model *d1, int kind, size_t count, size_t n_media) {
    if (!d1->omni || n_media) return 1.0f;
    static const char *const kinds[] = {"choice", "score", "noul"};
    const char *bucket = count <= 2 ? "2" : count <= 5 ? "3_5" : count <= 10 ? "6_10" : "11";
    for (int i = 0; i < 2; ++i) {
        char key[64], value[64];
        snprintf(key, sizeof(key), "lfm2.decision.temperature.%s%s%s", kinds[kind],
                 i ? "" : ".", i ? "" : bucket);
        int32_t n = LL(llama_model_meta_val_str)(d1->model, key, value, sizeof(value));
        if (n <= 0 || (size_t)n >= sizeof(value)) continue;
        float temperature = strtof(value, NULL);
        if (isfinite(temperature) && temperature > 0) return temperature;
    }
    return 1.0f;
}

static int prepare_attachment(d1_model *d1, attachment *input, const d1_media *media,
                              size_t n_media, int audio, const char *prompt, size_t *skip) {
    const char *marker = LL(mtmd_get_marker)(d1->projector);
    if (!marker || !*marker) return 3;
    size_t len = strlen(marker);
    if (len > INT32_MAX / n_media) return 1;
    size_t bytes = len * n_media;
    if (!d1->omni) {
        const char *start = strstr(prompt, marker);
        if (!start) return 1;
        for (size_t i = 0; i < n_media; ++i) {
            if (strncmp(start, marker, len)) return 1;
            start += len;
        }
        bytes = *skip = (size_t)(start - prompt);
    }
    char *prefix = malloc(bytes + 1);
    if (!prefix) return 3;
    if (d1->omni) {
        for (size_t i = 0; i < n_media; ++i) memcpy(prefix + i * len, marker, len);
    } else memcpy(prefix, prompt, bytes);
    prefix[bytes] = 0;
    input->chunks = LL(mtmd_input_chunks_init)();
    int rc = input->chunks ? media_chunks(d1, media, n_media, audio, prefix, input->chunks) : 3;
    free(prefix);
    if (!rc) {
        input->tokens = LL(mtmd_helper_get_n_tokens)(input->chunks);
        if (!input->tokens) return 1;
    }
    return rc;
}

int d1_eval(d1_model *d1, d1_question *qs, size_t n,
            const d1_media *media, size_t n_media, int audio) {
    if (!d1 || !qs || !n || n > D1_QUESTIONS || n_media > 4 ||
        (n_media && (!media || !d1->projector)) || (audio && (!d1->omni || n_media != 1))) return 1;
    sequence seqs[D1_QUESTIONS] = {0}, shared = {0};
    attachment input = {0};
    size_t skip = 0;
    int rc = 1;
    for (size_t i = 0; i < n; ++i) {
        d1_question *q = &qs[i];
        if (!q->parts || !q->n_parts || !q->scores || q->kind < 0 || q->kind > 2 ||
            !q->count || q->count > D1_MAX_OPTIONS || (!d1->omni && !q->labels)) goto done;
        for (size_t j = 0; j < q->n_parts; ++j) if (!q->parts[j]) goto done;
        seqs[i].text = malloc(D1_CONTEXT * sizeof(llama_token));
        if (!seqs[i].text) {
            rc = 3;
            goto done;
        }
        q->temperature = calibration(d1, q->kind, q->count, n_media);
    }
    if (n_media) {
        rc = prepare_attachment(d1, &input, media, n_media, audio, qs->parts[0], &skip);
        if (rc) goto done;
    }
    llama_memory_t memory = LL(llama_get_memory)(d1->ctx);
    if (memory) LL(llama_memory_clear)(memory, true);
    if (d1->omni) rc = eval_omni(d1, qs, seqs, n, &input, audio, &shared);
    else rc = eval_causal(d1, qs, seqs, n, &input, skip);

done:
    if (input.chunks) LL(mtmd_input_chunks_free)(input.chunks);
    free(input.encoded);
    free(shared.text);
    for (size_t i = 0; i < n; ++i) free(seqs[i].text);
    return rc;
}
