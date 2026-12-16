#ifndef VIS_D1_API_H
#define VIS_D1_API_H

#include "llama.h"
#include "mtmd.h"
#include "mtmd-helper.h"

#define D1_LLAMA_API(X) \
    X(llama_backend_init) \
    X(llama_log_get) \
    X(llama_log_set) \
    X(llama_model_default_params) \
    X(llama_model_load_from_file) \
    X(llama_model_free) \
    X(llama_model_get_vocab) \
    X(llama_vocab_mask) \
    X(llama_vocab_n_tokens) \
    X(llama_model_n_embd_inp) \
    X(llama_model_n_embd_out) \
    X(llama_model_meta_val_str) \
    X(llama_context_default_params) \
    X(llama_init_from_model) \
    X(llama_free) \
    X(llama_n_ctx) \
    X(llama_n_batch) \
    X(llama_n_ubatch) \
    X(llama_get_memory) \
    X(llama_memory_seq_cp) \
    X(llama_memory_seq_rm) \
    X(llama_memory_clear) \
    X(llama_tokenize) \
    X(llama_batch_ext_init) \
    X(llama_batch_ext_free) \
    X(llama_batch_ext_clear) \
    X(llama_batch_ext_add_token) \
    X(llama_batch_ext_add_embd) \
    X(llama_batch_ext_set_output_logits) \
    X(llama_batch_ext_set_pos) \
    X(llama_process) \
    X(llama_get_embeddings_ith) \
    X(llama_get_logits_ith)

#define GENERATE_API(X) \
    X(llama_model_n_ctx_train) \
    X(llama_model_chat_template) \
    X(llama_chat_apply_template) \
    X(llama_vocab_is_eog) \
    X(llama_token_to_piece) \
    X(llama_sampler_chain_default_params) \
    X(llama_sampler_chain_init) \
    X(llama_sampler_chain_add) \
    X(llama_sampler_init_temp) \
    X(llama_sampler_init_dist) \
    X(llama_sampler_init_greedy) \
    X(llama_sampler_sample) \
    X(llama_sampler_free)

#define D1_MTMD_API(X) \
    X(mtmd_context_params_default) \
    X(mtmd_helper_log_set) \
    X(mtmd_init_from_file) \
    X(mtmd_free) \
    X(mtmd_get_marker) \
    X(mtmd_helper_init_opt_default) \
    X(mtmd_helper_bitmap_init_from_buf) \
    X(mtmd_helper_video_free) \
    X(mtmd_bitmap_free) \
    X(mtmd_bitmap_is_audio) \
    X(mtmd_input_chunks_init) \
    X(mtmd_input_chunks_free) \
    X(mtmd_input_chunks_size) \
    X(mtmd_input_chunks_get) \
    X(mtmd_input_chunk_get_type) \
    X(mtmd_input_chunk_get_tokens_text) \
    X(mtmd_input_chunk_get_n_tokens) \
    X(mtmd_helper_get_n_tokens) \
    X(mtmd_tokenize) \
    X(mtmd_encode_chunk) \
    X(mtmd_get_output_embd) \
    X(mtmd_helper_eval_chunk_single)

#define GENERATE_MTMD_API(X) \
    X(mtmd_support_audio) \
    X(mtmd_support_vision) \
    X(mtmd_helper_eval_chunks)

struct d1_api {
#define D1_SLOT(name) __typeof__(&name) name;
    D1_LLAMA_API(D1_SLOT)
    GENERATE_API(D1_SLOT)
    D1_MTMD_API(D1_SLOT)
    GENERATE_MTMD_API(D1_SLOT)
    bool gpu;
#undef D1_SLOT
};

extern struct d1_api d1_api;
#define LL(name) (d1_api.name)

// Rust serializes initialization and publishes the loaded table before use.
// libdir is a trusted absolute directory (UTF-8 on Windows).
int d1_load_api(const char *libdir, bool generate);
bool d1_load_media(const char *libdir, bool generate);
const char *d1_device(size_t index);

#endif
