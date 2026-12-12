/* A SentencePiece unigram tokenizer (the XLM-R family: multilingual-e5, paraphrase-multilingual-MiniLM), the
 * tokenizer kind next to the WordPiece one in bert_tok.c. Normalization is the model's own precompiled charsmap
 * (a Darts double-array trie of byte rewrites, so no Unicode tables live in the engine), then a space collapse, the
 * metaspace replacement of spaces by U+2581 and a Viterbi search over the piece scores. */
#ifndef TSTT_SPM_H
#define TSTT_SPM_H
#include <stddef.h>
#include <stdint.h>

/* A WhitespaceSplit pre-tokenizer runs before Metaspace: a space ends a word and empty words vanish (the tokenizer
 * of paraphrase-multilingual-MiniLM). Without it Metaspace alone turns every space into a piece boundary and a
 * trailing space yields a bare U+2581 (the tokenizer of the e5 models). */
#define SPM_WS_SPLIT 1

typedef struct spm spm;

/* pieces: n NUL-terminated UTF-8 pieces in id order (the model's vocabulary); scores: their log-probabilities;
 * charsmap: the tokenizer's precompiled normalization table, NULL for none; added: "id\ttext\n" lines of tokens that
 * match the raw text before normalization (optional). NULL on a malformed table. */
spm *spm_new(const uint8_t *pieces, size_t pieces_bytes, int n, const float *scores, const uint8_t *charsmap,
             size_t charsmap_bytes, const uint8_t *added, size_t added_bytes, int flags, int unk);
void spm_free(spm *s);

/* Ids of text[0..len) without <s>/</s>. Writes up to cap ids and span pairs (start, end byte offsets in text) and
 * returns the count produced, which may exceed cap; -1 on an allocation error. `spans` may be NULL. */
long spm_ids(const spm *s, const char *text, size_t len, int *ids, size_t cap, uint32_t *spans);

#endif
