#ifndef VIS_D3_API_H
#define VIS_D3_API_H

#include "../d3-headers/llama.h"

#define D3_LLAMA_API(X) \
    X(llama_backend_init) \
    X(llama_log_get) \
    X(llama_log_set) \
    X(llama_model_default_params) \
    X(llama_model_load_from_file) \
    X(llama_model_free) \
    X(llama_model_get_vocab) \
    X(llama_vocab_n_tokens) \
    X(llama_model_meta_val_str) \
    X(llama_context_default_params) \
    X(llama_init_from_model) \
    X(llama_free) \
    X(llama_n_ctx) \
    X(llama_n_ubatch) \
    X(llama_get_memory) \
    X(llama_memory_clear) \
    X(llama_tokenize) \
    X(llama_batch_ext_init) \
    X(llama_batch_ext_free) \
    X(llama_batch_ext_clear) \
    X(llama_batch_ext_add_token) \
    X(llama_batch_ext_set_output_logits) \
    X(llama_batch_ext_set_pos) \
    X(llama_process) \
    X(llama_get_logits_ith)

struct d3_api {
#define D3_SLOT(name) __typeof__(&name) name;
    D3_LLAMA_API(D3_SLOT)
#undef D3_SLOT
};

extern struct d3_api d3_api;
#define LL(name) (d3_api.name)

// Rust serializes initialization and publishes the loaded table before use.
// libdir is a trusted absolute directory (UTF-8 on Windows).
int d3_load_api(const char *libdir);

#endif
