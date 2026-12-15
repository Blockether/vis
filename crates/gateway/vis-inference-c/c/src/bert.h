/* BERT classifier internals: the WordPiece tokenizer (bert_tok.c) and the encoder (bert.c) share this header. */
#ifndef TSTT_BERT_H
#define TSTT_BERT_H
#include <stddef.h>
#include <stdint.h>

/* Normalization switches, matching a HuggingFace BertNormalizer in the model file (hparams tokenizer flags). */
#define BERT_TOK_CLEAN 1         /* drop control characters, other whitespace becomes a space */
#define BERT_TOK_LOWER 2         /* lowercase (Unicode simple case mapping) */
#define BERT_TOK_STRIP_ACCENTS 4 /* NFD and drop the combining marks (polish "zażółć" -> "zazolc") */
#define BERT_TOK_CHINESE 8       /* a CJK character is a word of its own */
/* A SentencePiece unigram tokenizer instead of WordPiece (spm.c): the model file carries the pieces, their scores, the
 * precompiled charsmap and the added tokens in place of a plain vocabulary. */
#define BERT_TOK_SPM 16
#define BERT_TOK_SPM_WS 32 /* a WhitespaceSplit pre-tokenizer runs before the metaspace */

typedef struct bert_tok bert_tok;

/* Builds the vocabulary index from the model file's NUL-separated pieces (BERT uncased basic tokenizer +
 * greedy longest-match WordPiece). NULL on a malformed vocabulary. */
bert_tok *bert_tok_new(const char *vocab, size_t bytes, int flags, int unk);
void bert_tok_free(bert_tok *t);

/* Ids of text[0..len), without [CLS]/[SEP]. Writes up to cap ids and span pairs (start, end byte offsets in text;
 * a piece gets the byte range of the word it came from) and returns the count produced, which may exceed cap. -1 on
 * an allocation error. `spans` may be NULL. */
long bert_tok_ids(const bert_tok *t, const char *text, size_t len, int *ids, size_t cap, uint32_t *spans);

#endif
