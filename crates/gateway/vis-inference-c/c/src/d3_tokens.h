#ifndef VIS_D3_TOKENS_H
#define VIS_D3_TOKENS_H

// One fixed allocation per model, used only for instructions, options and labels.
#define D3_TOKEN_CACHE_SETS 32
#define D3_TOKEN_CACHE_WAYS 2
#define D3_TOKEN_CACHE_BYTES 512
#define D3_TOKEN_CACHE_TOKENS 128

struct d3_token_entry {
    uint32_t hash;
    size_t len;
    int32_t count;
    bool special;
    bool valid;
    char text[D3_TOKEN_CACHE_BYTES];
    llama_token tokens[D3_TOKEN_CACHE_TOKENS];
};

struct d3_token_set {
    struct d3_token_entry entries[D3_TOKEN_CACHE_WAYS];
    unsigned next;
};

struct d3_token_cache {
    struct d3_token_set sets[D3_TOKEN_CACHE_SETS];
};

static uint32_t d3_token_hash(const char *text, size_t len, bool special) {
    uint32_t hash = UINT32_C(2166136261) ^ (uint32_t)special;
    for (size_t i = 0; i < len; ++i) {
        hash = (hash ^ (unsigned char)text[i]) * UINT32_C(16777619);
    }
    return hash;
}

static int d3_cached_tokens(d3_model *d3, const char *text, size_t len, llama_token *out,
                            int32_t capacity, bool special) {
    if (len > INT32_MAX) return INT32_MIN;
    if (!text || len > D3_TOKEN_CACHE_BYTES) {
        return LL(llama_tokenize)(d3->vocab, text, (int32_t)len, out, capacity, false, special);
    }

    uint32_t hash = d3_token_hash(text, len, special);
    size_t index = hash % D3_TOKEN_CACHE_SETS;
    if (d3->cache) {
        const struct d3_token_set *set = &d3->cache->sets[index];
        for (size_t i = 0; i < D3_TOKEN_CACHE_WAYS; ++i) {
            const struct d3_token_entry *entry = &set->entries[i];
            if (!entry->valid || entry->hash != hash || entry->special != special ||
                entry->len != len || memcmp(entry->text, text, len) != 0) continue;
            if (capacity < entry->count) return -entry->count;
            if (entry->count) memcpy(out, entry->tokens, (size_t)entry->count * sizeof(*out));
            return entry->count;
        }
    }

    int32_t count = LL(llama_tokenize)(d3->vocab, text, (int32_t)len, out, capacity, false, special);
    if (count < 0 || count > D3_TOKEN_CACHE_TOKENS) return count;
    if (!d3->cache) {
        d3->cache = calloc(1, sizeof(*d3->cache));
        if (!d3->cache) return count;
    }

    struct d3_token_set *set = &d3->cache->sets[index];
    struct d3_token_entry *entry = &set->entries[set->next];
    set->next = (set->next + 1) % D3_TOKEN_CACHE_WAYS;
    entry->hash = hash;
    entry->len = len;
    entry->count = count;
    entry->special = special;
    entry->valid = true;
    memcpy(entry->text, text, len);
    if (count) memcpy(entry->tokens, out, (size_t)count * sizeof(*out));
    return count;
}

static void d3_clear_tokens(d3_model *d3) {
    free(d3->cache);
    d3->cache = NULL;
}

#endif
