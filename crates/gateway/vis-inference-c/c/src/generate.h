// Single-sequence generation shares the D1 loader, batches and media decoder.
d1_model *vis_generate_open(const char *model, const char *projector) {
    return open_model(model, projector, 0, true);
}

typedef struct {
    const char *prompt;
    const d1_media *media;
    size_t count;
    int audio, raw, limit;
    float temperature;
    char *output;
    int capacity, written, tokens, generated;
    bool (*cancelled)(const void *);
    const void *state;
} generation;

static char *format_prompt(d1_model *m, generation *g) {
    const char *marker = g->count ? LL(mtmd_get_marker)(m->projector) : "";
    if (!marker || (g->count && (!*marker || strstr(g->prompt, marker)))) return NULL;
    size_t n = strlen(marker);
    if (n > 1024) return NULL;
    char *text = malloc(n * g->count + strlen(g->prompt) + 1);
    if (!text) return NULL;
    for (size_t i = 0; i < g->count; i++) memcpy(text + i * n, marker, n);
    memcpy(text + g->count * n, g->prompt, strlen(g->prompt) + 1);
    const char *tmpl = LL(llama_model_chat_template)(m->model, NULL);
    if (!tmpl || !*tmpl || g->raw) return text;
    struct llama_chat_message msg = {"user", text};
    int cap = 2 * (int)strlen(text) + 4096;
    char *chat = malloc(cap);
    int len = chat ? LL(llama_chat_apply_template)(tmpl, &msg, 1, true, chat, cap) : -1;
    free(text);
    if (len <= 0 || len >= cap) {
        free(chat);
        return NULL;
    }
    chat[len] = 0;
    return chat;
}

static int next_token(d1_model *m, llama_token token, llama_pos *pos) {
    LL(llama_batch_ext_clear)(m->batch);
    if (add_token(m, 0, token, (*pos)++, true) < 0) return 3;
    return run_batch(m);
}

static int prefill(d1_model *m, generation *g, const char *text, llama_pos *pos) {
    if (!g->count) {
        llama_token tokens[8192];
        int n = LL(llama_tokenize)(m->vocab, text, (int)strlen(text), tokens, 8192, true, true);
        if (n < 0 || n + g->limit > (int)m->context) return 2;
        if (!n) return 1;
        g->tokens = n;
        if (decode_text(m, tokens, n - 1, pos, 0)) return 3;
        return next_token(m, tokens[n - 1], pos);
    }
    mtmd_input_chunks *chunks = LL(mtmd_input_chunks_init)();
    if (!chunks) return 3;
    int rc = media_chunks(m, g->media, g->count, g->audio, text, chunks);
    if (!rc) {
        size_t n = LL(mtmd_helper_get_n_tokens)(chunks);
        if (n > m->context || n + g->limit > m->context) rc = 2;
        else {
            g->tokens = (int)n;
            if (LL(mtmd_helper_eval_chunks)(m->projector, m->ctx, chunks, 0, 0,
                    (int)m->batch_size, true, pos)) rc = 3;
        }
    }
    LL(mtmd_input_chunks_free)(chunks);
    return rc;
}

int vis_generate(d1_model *m, generation *g) {
    if (g->count) {
        if (!m->projector) return 1;
        if (g->audio ? !LL(mtmd_support_audio)(m->projector)
                     : !LL(mtmd_support_vision)(m->projector)) return 1;
    }
    llama_memory_t memory = LL(llama_get_memory)(m->ctx);
    if (!memory) return 3;
    LL(llama_memory_clear)(memory, true);
    char *text = format_prompt(m, g);
    if (!text) return 1;
    llama_pos pos = 0;
    int rc = prefill(m, g, text, &pos);
    free(text);
    if (rc) return rc;
    struct llama_sampler *chain = LL(llama_sampler_chain_init)(LL(llama_sampler_chain_default_params)());
    if (!chain) return 3;
    if (g->temperature > 0) {
        LL(llama_sampler_chain_add)(chain, LL(llama_sampler_init_temp)(g->temperature));
        LL(llama_sampler_chain_add)(chain, LL(llama_sampler_init_dist)(LLAMA_DEFAULT_SEED));
    } else {
        LL(llama_sampler_chain_add)(chain, LL(llama_sampler_init_greedy)());
    }
    while (g->generated < g->limit) {
        if (g->cancelled(g->state)) { rc = 3; break; }
        llama_token token = LL(llama_sampler_sample)(chain, m->ctx, -1);
        if (token == LLAMA_TOKEN_NULL) { rc = 3; break; }
        if (LL(llama_vocab_is_eog)(m->vocab, token)) break;
        int len = LL(llama_token_to_piece)(m->vocab, token, g->output + g->written,
                                         g->capacity - g->written, 0, false);
        if (len < 0) { rc = 2; break; }
        g->written += len;
        if (++g->generated == g->limit) break;
        rc = next_token(m, token, &pos);
        if (rc) break;
    }
    LL(llama_sampler_free)(chain);
    return rc;
}
