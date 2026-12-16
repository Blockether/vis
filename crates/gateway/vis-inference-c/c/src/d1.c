#include "d1.h"
#include "d1_api.h"

#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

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
};

static size_t min_size(size_t a, size_t b) {
    return a < b ? a : b;
}

static size_t max_size(size_t a, size_t b) {
    return a > b ? a : b;
}

d1_model *d1_open(const char *model, const char *projector, int omni) {
    if (!model || !*model) return NULL;
    d1_model *d1 = calloc(1, sizeof(*d1));
    if (!d1) return NULL;
    d1->omni = omni != 0;

    struct llama_model_params model_params = LL(llama_model_default_params)();
    model_params.n_gpu_layers = -1;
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
    params.n_ctx = D1_CONTEXT;
    params.n_batch = d1->omni ? D1_CONTEXT : 2048;
    params.n_ubatch = d1->omni ? D1_CONTEXT : 512;
    params.n_seq_max = 1;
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

void d1_close(d1_model *d1) {
    if (!d1) return;
    if (d1->batch) LL(llama_batch_ext_free)(d1->batch);
    if (d1->projector) LL(mtmd_free)(d1->projector);
    if (d1->ctx) LL(llama_free)(d1->ctx);
    if (d1->model) LL(llama_model_free)(d1->model);
    free(d1);
}

static int tokenize(const d1_model *d1, const char *text, size_t len, size_t max, int truncate,
                    llama_token *out, size_t *written) {
    if (len > INT32_MAX) return 2;
    int32_t n = LL(llama_tokenize)(d1->vocab, text, (int32_t)len, out, (int32_t)max, false, true);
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

static char *join_parts(const char *const *parts, size_t count) {
    size_t len = 0;
    for (size_t i = 0; i < count; ++i) {
        size_t n = strlen(parts[i]);
        if (n > INT32_MAX - len) return NULL;
        len += n;
    }
    char *text = malloc(len + 1);
    if (!text) return NULL;
    char *end = text;
    for (size_t i = 0; i < count; ++i) {
        size_t n = strlen(parts[i]);
        memcpy(end, parts[i], n);
        end += n;
    }
    *end = '\0';
    return text;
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

static int add_token(d1_model *d1, llama_token token, llama_pos pos, bool output) {
    int32_t idx = LL(llama_batch_ext_add_token)(d1->batch, 0, token);
    if (idx < 0 || !LL(llama_batch_ext_set_pos)(d1->batch, idx, &pos) ||
        !LL(llama_batch_ext_set_output_logits)(d1->batch, idx, output)) return -1;
    return idx;
}

static int run_batch(d1_model *d1) {
    return LL(llama_process)(d1->ctx, LLAMA_PROCESS_TYPE_DECODE, d1->batch) == 0 ? 0 : 3;
}

static int add_omni_media(d1_model *d1, const mtmd_input_chunks *chunks, llama_pos *pos) {
    for (size_t i = 0; i < LL(mtmd_input_chunks_size)(chunks); ++i) {
        const mtmd_input_chunk *chunk = LL(mtmd_input_chunks_get)(chunks, i);
        if (LL(mtmd_input_chunk_get_type)(chunk) == MTMD_INPUT_CHUNK_TYPE_TEXT) {
            size_t count = 0;
            const llama_token *tokens = LL(mtmd_input_chunk_get_tokens_text)(chunk, &count);
            for (size_t j = 0; j < count; ++j) {
                if (add_token(d1, tokens[j], (*pos)++, false) < 0) return 3;
            }
        } else {
            if (LL(mtmd_encode_chunk)(d1->projector, chunk) != 0) return 3;
            const float *embd = LL(mtmd_get_output_embd)(d1->projector);
            if (!embd) return 3;
            size_t count = LL(mtmd_input_chunk_get_n_tokens)(chunk);
            for (size_t j = 0; j < count; ++j) {
                const struct llama_embd row = {embd + j * d1->embd_size, 1, (size_t)d1->embd_size};
                // The D1 projector uses one linear position per embedding row.
                int32_t idx = LL(llama_batch_ext_add_embd)(d1->batch, 0, row);
                if (idx < 0 || !LL(llama_batch_ext_set_pos)(d1->batch, idx, pos) ||
                    !LL(llama_batch_ext_set_output_logits)(d1->batch, idx, false)) return 3;
                ++*pos;
            }
        }
    }
    return 0;
}

static int omni_text(const d1_model *d1, const char *const *parts, size_t n_parts,
                     size_t count, size_t limit, llama_token *text, size_t *n_text) {
    static const char state_mark[] = "<<d1omni:state>>";
    static const char question_mark[] = "<<d1omni:question>>";
    static const char option_mark[] = "<<d1omni:option>>";
    const size_t budget = max_size(96, min_size(24 * count + 32, limit / 2));
    const size_t option_max = max_size(2, budget > 3 * count ? (budget - 3 * count) / count : 0);
    llama_token *state = malloc(limit * sizeof(*state));
    if (!state) return 3;
    size_t n_state = 0, state_at = 0, n_fixed = 0;
    int has_state = 0, rc = 0;

    for (size_t i = 0; i < n_parts; ++i) {
        const char *part = parts[i];
        if (!strncmp(part, state_mark, sizeof(state_mark) - 1)) {
            if (has_state) {
                rc = 1;
                goto done;
            }
            has_state = 1;
            state_at = n_fixed;
            part += sizeof(state_mark) - 1;
            rc = tokenize(d1, part, strlen(part), limit, 1, state, &n_state);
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
            if (cap) rc = tokenize(d1, part, strlen(part), cap, 1, text + n_fixed, &written);
            n_fixed += written;
        }
        if (rc) goto done;
    }

    // Keep the question and mask suffix; state uses only the remaining space.
    n_state = min_size(n_state, limit - n_fixed);
    memmove(text + state_at + n_state, text + state_at, (n_fixed - state_at) * sizeof(*text));
    memcpy(text + state_at, state, n_state * sizeof(*text));
    *n_text = n_fixed + n_state;

done:
    free(state);
    return rc;
}

static int eval_omni(d1_model *d1, int kind, const char *const *parts, size_t n_parts,
                     const mtmd_input_chunks *chunks, size_t n_media_tokens, int audio,
                     size_t count, float *scores, int *n_tokens) {
    size_t limit = min_size(D1_CONTEXT, min_size(d1->context, min_size(d1->batch_size, d1->ubatch_size)));
    if (n_media_tokens >= limit) {
        *n_tokens = (int)min_size(n_media_tokens, INT_MAX);
        return 2;
    }
    limit -= n_media_tokens;
    if (chunks) {
        limit = min_size(limit, audio ? D1_OMNI_AUDIO_TEXT : D1_OMNI_IMAGE_TEXT);
        if (limit < 64) {
            *n_tokens = (int)(n_media_tokens + 64);
            return 2;
        }
    }
    llama_token *text = malloc(limit * sizeof(*text));
    if (!text) return 3;
    size_t n_text = 0;
    int rc = omni_text(d1, parts, n_parts, count, limit, text, &n_text);
    if (rc) goto done;

    size_t n_masks = 0;
    for (size_t i = 0; i < n_text; ++i) n_masks += text[i] == d1->mask;
    if (n_masks != count) {
        rc = n_text == limit ? 2 : 1;
        *n_tokens = (int)(n_media_tokens + n_text);
        goto done;
    }

    // Omni is bidirectional: media and text must be in the same physical batch.
    LL(llama_batch_ext_clear)(d1->batch);
    llama_pos pos = 0;
    if (chunks && (rc = add_omni_media(d1, chunks, &pos)) != 0) goto done;
    int32_t masks[D1_MAX_OPTIONS];
    size_t output = 0;
    for (size_t i = 0; i < n_text; ++i) {
        bool is_mask = text[i] == d1->mask;
        int32_t idx = add_token(d1, text[i], pos++, is_mask);
        if (idx < 0) {
            rc = 3;
            goto done;
        }
        if (is_mask) masks[output++] = idx;
    }
    rc = run_batch(d1);
    if (rc) goto done;
    for (size_t i = 0; i < count; ++i) {
        const float *row = LL(llama_get_embeddings_ith)(d1->ctx, masks[i]);
        if (!row || !isfinite(row[kind])) {
            rc = 3;
            goto done;
        }
        scores[i] = row[kind];
    }
    *n_tokens = (int)(n_media_tokens + n_text);

done:
    free(text);
    return rc;
}

static int decode_text(d1_model *d1, const llama_token *text, size_t n_text,
                       llama_pos *pos, bool last) {
    size_t i = 0;
    while (i < n_text) {
        LL(llama_batch_ext_clear)(d1->batch);
        size_t end = i + min_size(n_text - i, d1->batch_size);
        for (; i < end; ++i) {
            if (add_token(d1, text[i], (*pos)++, last && i + 1 == n_text) < 0) return 3;
        }
        if (run_batch(d1)) return 3;
    }
    return 0;
}

static int grouped_scores(d1_model *d1, const d1_label *labels, size_t count, float *scores) {
    int32_t n_vocab = LL(llama_vocab_n_tokens)(d1->vocab);
    const float *logits = LL(llama_get_logits_ith)(d1->ctx, -1);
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
            int32_t n = LL(llama_tokenize)(d1->vocab, form, (int32_t)len, &token, 1, false, false);
            if (n == 1 && token >= 0 && token < n_vocab) best = fmaxf(best, logits[token]);
        }
        if (best == -INFINITY) return 1;
        if (!isfinite(best)) return 3;
        scores[i] = best;
    }
    return 0;
}

static int eval_causal(d1_model *d1, const char *prompt, const mtmd_input_chunks *chunks,
                       size_t chunk_tokens, const d1_label *labels, size_t count,
                       float *scores, int *n_tokens) {
    llama_pos pos = 0;
    if (chunks) {
        llama_pos n_pos = LL(mtmd_helper_get_n_pos)(chunks);
        if (n_pos <= 0 || chunk_tokens == 0) return 1;
        if ((uint32_t)n_pos >= d1->context) {
            *n_tokens = (int)min_size(chunk_tokens, INT_MAX);
            return 2;
        }
        size_t n_chunks = LL(mtmd_input_chunks_size)(chunks);
        if (!n_chunks || LL(mtmd_input_chunk_get_type)(LL(mtmd_input_chunks_get)(chunks, n_chunks - 1))
                != MTMD_INPUT_CHUNK_TYPE_TEXT) return 1;
        for (size_t i = 0; i < n_chunks; ++i) {
            const mtmd_input_chunk *chunk = LL(mtmd_input_chunks_get)(chunks, i);
            if (LL(mtmd_input_chunk_get_type)(chunk) == MTMD_INPUT_CHUNK_TYPE_TEXT) {
                size_t n = 0;
                const llama_token *text = LL(mtmd_input_chunk_get_tokens_text)(chunk, &n);
                if (decode_text(d1, text, n, &pos, i + 1 == n_chunks)) return 3;
            } else if (LL(mtmd_helper_eval_chunk_single)(d1->projector, d1->ctx, chunk, pos,
                       0, (int32_t)d1->batch_size, false, &pos) != 0) {
                return 3;
            }
        }
        *n_tokens = (int)chunk_tokens;
    } else {
        llama_token *text = malloc(d1->context * sizeof(*text));
        if (!text) return 3;
        size_t n = 0;
        int rc = tokenize(d1, prompt, strlen(prompt), d1->context, 0, text, &n);
        if (!rc) {
            if (!n) rc = 1;
            else if (n >= d1->context) rc = 2;
            else rc = decode_text(d1, text, n, &pos, true);
        }
        free(text);
        *n_tokens = (int)n;
        if (rc) return rc;
    }
    return grouped_scores(d1, labels, count, scores);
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

int d1_eval(d1_model *d1, int kind, const char *const *parts, size_t n_parts,
            const d1_media *media, size_t n_media, int audio,
            const d1_label *labels, size_t count, float *scores,
            int *tokens, float *temperature) {
    if (!d1 || !parts || !n_parts || !scores || !tokens || !temperature ||
        count < 1 || count > D1_MAX_OPTIONS || kind < 0 || kind > 2 ||
        (!d1->omni && !labels) || n_media > 4 || (n_media && (!media || !d1->projector)) ||
        (audio && (!d1->omni || n_media != 1))) return 1;
    for (size_t i = 0; i < n_parts; ++i) if (!parts[i]) return 1;

    char *prompt = NULL;
    mtmd_input_chunks *chunks = NULL;
    size_t chunk_tokens = 0;
    int rc = 3;
    if (!d1->omni) {
        prompt = join_parts(parts, n_parts);
        if (!prompt) goto done;
    }
    if (n_media) {
        if (d1->omni) {
            const char *marker = LL(mtmd_get_marker)(d1->projector);
            size_t len = strlen(marker);
            if (!len || n_media > INT32_MAX / len) {
                rc = 1;
                goto done;
            }
            prompt = malloc(len * n_media + 1);
            if (!prompt) goto done;
            for (size_t i = 0; i < n_media; ++i) memcpy(prompt + i * len, marker, len);
            prompt[len * n_media] = '\0';
        }
        chunks = LL(mtmd_input_chunks_init)();
        if (!chunks) goto done;
        rc = media_chunks(d1, media, n_media, audio, prompt, chunks);
        if (rc) goto done;
        chunk_tokens = LL(mtmd_helper_get_n_tokens)(chunks);
    }

    llama_memory_t memory = LL(llama_get_memory)(d1->ctx);
    if (memory) LL(llama_memory_clear)(memory, true);
    if (d1->omni) {
        rc = eval_omni(d1, kind, parts, n_parts, chunks, chunk_tokens, audio, count, scores, tokens);
    } else {
        rc = eval_causal(d1, prompt, chunks, chunk_tokens, labels, count, scores, tokens);
    }
    if (!rc) *temperature = calibration(d1, kind, count, n_media);

done:
    if (chunks) LL(mtmd_input_chunks_free)(chunks);
    free(prompt);
    return rc;
}
