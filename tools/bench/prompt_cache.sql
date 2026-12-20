-- sqlite3 -readonly -header -csv ~/.vis/vis.mdb/store.db < tools/bench/prompt_cache.sql
-- Each row measures a stored iteration. Cost includes output, not just cache misses.
-- Keep steps without usage in the window so a missing sample cannot move a fold.
WITH steps AS (
    SELECT session_turn_state_id AS turn_id, position, created_at,
           llm_actual_provider AS provider, llm_actual_model AS model,
           input_tokens, input_cache_read_tokens AS cache_read_tokens,
           input_cache_write_tokens AS cache_write_tokens,
           output_tokens, cost_usd, prompt_cache_continuity AS continuity,
           fold_count, lag(fold_count) OVER turn AS previous_fold_count,
           lag(input_tokens) OVER turn AS previous_input,
           lag(position) OVER turn AS previous_position
    FROM session_turn_iteration
    WINDOW turn AS (PARTITION BY session_turn_state_id ORDER BY position)
)
SELECT turn_id, position, created_at, provider, model, continuity,
       CASE WHEN previous_position = position - 1 THEN previous_fold_count END AS previous_fold_count,
       fold_count, input_tokens, cache_read_tokens, cache_write_tokens,
       input_tokens - cache_read_tokens AS input_without_read,
       input_tokens - cache_read_tokens - cache_write_tokens AS regular_input,
       1.0 * cache_read_tokens / input_tokens AS cache_hit_ratio,
       -- A shorter cache read than the prior input can also reflect a deliberate rewrite.
       CASE WHEN previous_position = position - 1 AND previous_input > 0
            THEN max(0, min(previous_input, input_tokens) - cache_read_tokens)
       END AS prior_input_gap,
       output_tokens, cost_usd
FROM steps
WHERE input_tokens > 0
ORDER BY created_at, turn_id, position;
