# Session attach protocol

Attach is the session event interface for clients. The raw single-session log,
the SDK topic bus, and Task polling remain. The attach routes are in
`contract/schema/gateway.json`. The fixture is `contract/fixtures/attach-stream.json`.
The gateway and the clients use protocol 24 (current, minimum client, minimum
gateway). See [GOLDEN.md](GOLDEN.md#record) for staging.

## Check a contract change

1. Check the runtime lock, distribution, attach schema and fixture, protocol,
   and control 413 in OpenAPI. Run `cargo run -p xtask -- gen` after a contract
   change.
2. Stage the locked packages and manual with `bin/golden stage` and
   `bin/golden stage-docs`. Use the first `bin/golden stage --paths` line
   as `VIS_GOLDEN_PACKAGE_HOME`. Stage the model profiles in GOLDEN.md and
   verify the installed session worker. The `cover-attach` plan records both
   attach operations, including attach, detach, reattach, and the 413 control
   body limit.
3. Run `bin/golden coverage --write` and `VIS_BUILD_JOBS=2 bin/check`. Verify
   by-ID recovery with the protocol 24 clients. Run the SDK suite, the
   native socket check, and browser attach. Browser chat uses one raw
   stream and reads the canonical turn row on a gap.

## Capture and tests

The event hub captures the head, floor, start state and watch under one mutable
borrow. The writer looks up the retained range without keeping a ring alive.
The writer reads a retained snapshot range without holding a journal worker.
An incomplete or oversized range gives a reset. A live frame that left the
ring can be read by reference from the journal. Each stream has at most two
workers, and each wait has a two-second deadline. Detach, replacement and close
cancel the wait. A worker that does not stop keeps its slot until it exits.
The deadline does not interrupt a single synchronous projection.

| SPEC | Check |
| --- | --- |
| K2, K3; R6-2, R6-5 | `sends_open_step_before_detail_and_changes_watches`, `drops_queued_snapshots_for_replaced_and_detached_generations`, `rejects_malformed_unordered_and_over_limit_controls_atomically`, the interleaving test, and `a_full_ring_resumes_after_a_diagnostic_and_terminal` |
| K7 | `resumes_stored_queue_and_terminal_before_open_next_turn`, `delete_or_close_wins_while_capture_is_loading`, and the restart socket check |
| K6, K8; R6-1, R6-3, R6-4; R7-3, R7-9 | `contract_attach_stream_fixture` and `snapshot_plus_tail_matches_full_replay_for_interleavings` |
| R7-2, R8-3, R9-3 | `resets_a_slow_read_and_sends_the_other_session_within_the_read_limit`, `completed_read_precedes_all_queued_live_frames_and_damage_only_resets_attach`, and `bounds_reads_that_ignore_cancellation_through_ten_generations` |
| R6-6, R7-4 | `drops_open_step_after_the_matching_publisher_parks` checks the open step; the Chromium test checks a stored bookmark after OPFS hydration |
| R6-7, R7-5, R7-6 | `projects_live_and_missed_app_frames_before_measuring`, `resets_a_resume_that_exceeds_the_missed_budget`, `a_queued_capture_does_not_keep_evicted_frames_alive`, and the fixture |
| N4 | `oversized_block_output_elides_and_recovers_full_stdout_by_turn_id` sends an oversized projected frame through attach, then reads the stored turn and exact stdout by ID. Normal tool stdout is projected before the stream checks the frame size. |
| R6-9, R7-7 | `starts_live_activity_diffs_from_the_snapshot_receipt`, `mirrored_delete_removes_sink`, `forgetting_one_session_keeps_only_the_sibling_activity_baseline` |
| R6-11; raw log | `raw_cursor_requires_one_sid_and_a_nonnegative_cursor`, `raw_log_reports_gap_at_head_then_the_next_event`; protocol 24 checks raw route refusals; `live_close_loses_only_the_picture_on_attach_and_raw_sockets` checks live and replay output |
| R7-1, R8-2, R9-2 | `delete_tree_fences_descendants_and_failed_delete_releases_fence`, `fenced_scope_reports_missing_without_closing_other_watches`, `delete_or_close_wins_while_capture_is_loading` |
| R7-8 | `body_cap_stream_secret_and_disconnect`, generator check; OpenAPI lists 413 |
| R8-1, R9-1, R9-4 | `seed_preserves_maximum_length_identity_and_correlation`; `rejects_oversized_start_fields_but_accepts_long_prompt_text` checks HTTP admission and validates the start from a test host and the seed against the payload schema |
| Stream cleanup | `slow_reader_is_closed_without_affecting_other_streams`, `body_cap_stream_secret_and_disconnect`, `tools/e2e/attach.py` |

Measure K1 under load and run K4 and K5 with the protocol 24 clients. The
native and browser hosts join `gateway_pending_turn` before they capture a
mirrored turn. The socket check also verifies a restart with a new epoch.

## Size limits

Attach adds the retained-range reader and the stream control path. In
Chromium, attach loads only when requested. The full browser limit is 413,956
gzip bytes. The native full build can add no more than 3 MiB to micro.
