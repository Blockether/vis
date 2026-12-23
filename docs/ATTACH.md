# Session attach protocol

Attach streams session events alongside the raw session log, SDK topics and Task polling. See `contract/schema/gateway.json` and `contract/fixtures/attach-stream.json`. Current protocol and both minimums are 26. `session.attached.turn` has the revision of every step and the open step of the running turn, or null. See [TRANSCRIPT.md](TRANSCRIPT.md).

## Check a contract change

1. Check the runtime lock, distribution, attach schema and fixture, protocol and OpenAPI control 413. After a contract change, run `cargo run --bin vis-gen`.
2. Run `tools/test-env stage` and `tools/test-env stage-docs`. Verify the installed session peer.
3. Run `.github/scripts/check --full`, the SDK suite and native socket check. Verify recovery by ID with protocol 26 clients.

## Capture and tests

The hub captures head, floor, start state and watch under one mutable borrow. The writer looks up retained ranges without pinning the ring and reads snapshots without holding a journal worker. Incomplete or oversized ranges reset the stream. Evicted live frames can be read by journal reference.

Each stream gets at most two workers, with a two-second deadline per wait. Detach, replacement and close cancel waits. A worker holds its slot until exit. A synchronous projection can outlast the deadline.

| SPEC | Check |
| --- | --- |
| K2, K3; R6-2, R6-5 | `sends_open_step_before_detail_and_changes_watches`, `drops_queued_snapshots_for_replaced_and_detached_generations`, `rejects_malformed_unordered_and_over_limit_controls_atomically`, the interleaving test, and `a_full_ring_resumes_after_a_diagnostic_and_terminal` |
| K7 | `resumes_stored_queue_and_terminal_before_open_next_turn`, `delete_or_close_wins_while_capture_is_loading`, and the restart socket check |
| K6, K8; R6-1, R6-3, R6-4; R7-3, R7-9 | `contract_attach_stream_fixture` and `snapshot_plus_tail_matches_full_replay_for_interleavings` |
| R7-2, R8-3, R9-3 | `resets_a_slow_read_and_sends_the_other_session_within_the_read_limit`, `completed_read_precedes_all_queued_live_frames_and_damage_only_resets_attach`, and `bounds_reads_that_ignore_cancellation_through_ten_generations` |
| R6-6, R7-4 | `drops_open_step_after_the_matching_publisher_parks` checks the open step |
| R6-7, R7-5, R7-6 | `projects_live_and_missed_app_frames_before_measuring`, `resets_a_resume_that_exceeds_the_missed_budget`, `a_queued_capture_does_not_keep_evicted_frames_alive`, and the fixture |
| N4 | `oversized_block_output_elides_and_recovers_full_stdout_by_turn_id` sends an oversized projected frame through attach, then reads the stored turn and exact stdout by ID. Normal tool stdout is projected before the stream checks the frame size. |
| R6-9, R7-7 | `starts_live_activity_diffs_from_the_snapshot_receipt`, `mirrored_delete_removes_sink`, `forgetting_one_session_keeps_only_the_sibling_activity_baseline` |
| R6-11; raw log | `raw_cursor_requires_one_sid_and_a_nonnegative_cursor`, `raw_log_reports_gap_at_head_then_the_next_event`; protocol 26 checks raw route refusals; `live_close_loses_only_the_picture_on_attach_and_raw_sockets` checks live and replay output |
| R7-1, R8-2, R9-2 | `delete_tree_fences_descendants_and_failed_delete_releases_fence`, `fenced_scope_reports_missing_without_closing_other_watches`, `delete_or_close_wins_while_capture_is_loading` |
| R7-8 | `body_cap_stream_secret_and_disconnect`, generator check; OpenAPI lists 413 |
| R8-1, R9-1, R9-4 | `seed_preserves_maximum_length_identity_and_correlation`; `rejects_oversized_start_fields_but_accepts_long_prompt_text` checks HTTP admission and validates the start from a test host and the seed against the payload schema |
| Stream cleanup | `slow_reader_is_closed_without_affecting_other_streams`, `body_cap_stream_secret_and_disconnect` |

Measure K1 under load. Run K4 and K5 with protocol 26 clients. The native host joins `gateway_pending_turn` before clients capture mirrored turns. The socket check verifies restart with a new epoch.

## Size limits

`.github/scripts/check --full` prints the gateway executable size.
