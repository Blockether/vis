/* A byte-level BPE tokenizer with the normalization a ModernBERT tokenizer file describes, next to the WordPiece one
 * (bert_tok.c) and the unigram one (spm.c). tools/modern_bpe.py resolves the tokenizer into the packed data this
 * tokenizer reads: the normalizer as a short op list, the Metaspace pre-tokenizer, the vocabulary, the merge ranks and
 * the added tokens. No JSON, no regex engine and no Unicode table lives in the engine.
 *
 * The normalizer ops run over codepoints: the four ANSI escape rewrites, per-character rewrites, full NFKC and the
 * space -> U+2581 rewrite. The last one also marks the word breaks the pre-tokenizer splits on. */
#ifndef TSTT_BPE_H
#define TSTT_BPE_H
#include <stddef.h>
#include <stdint.h>

typedef struct bpe bpe;

/* data: the packed tokenizer (tools/modern_bpe.py), bytes long, with n pieces and unk the unknown id. NULL on
 * malformed data. */
bpe *bpe_new(const uint8_t *data, size_t bytes, int n, int unk);
void bpe_free(bpe *b);

/* Ids of text[0..len) without the special tokens. Writes up to cap ids and span pairs (start, end byte offsets in text)
 * and returns the count produced, which may exceed cap; -1 on an allocation error or a text longer than 4 GiB. A token
 * gets the byte range of the word it came from; an added token gets its own. `spans` may be NULL. */
long bpe_ids(const bpe *b, const char *text, size_t len, int *ids, size_t cap, uint32_t *spans);

#endif
