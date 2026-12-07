# Provider wire fixtures

All values used as credentials in these tests are synthetic. No network
recording is necessary.

- `requests.jsonl` holds a one-message request for each Vis provider and each
  preset dialect, with the Vis vendor overrides. For providers without a
  specific case, the row pairs the generic request with the Vis base and auth.
- `chat-tool.sse` starts with the `hello` delta and a native tool-call
  preview. The second fragment and terminal complete the partial script to
  test the normalized call result.
- `messages-hidden.sse` holds a hidden-thinking Messages stream with one
  ping.
- `responses-progress.sse` holds a Responses progress script and its SSE
  framing.
- `gemini-signatures.json` holds a Gemini thought-signature case.
- `vis-anthropic-prompt.json` is the first `script-chat` request captured
  by a loopback Messages server during a turn. The session used the locked
  runtime, the user request `Run the prompt wire turn.`, and an `AGENTS.md`
  in the session root with `Fixture project instructions.` as its only line. The
  capture replaces only the generated Council group ID. It contains no
  headers, credentials, or request for the session title. Run
  `tools/e2e/prompt-wire.py` with the native runtime stage and `vis-micro`
  to compare a native turn.

These fixtures never enter the executable. Run them with
`cargo test -j2 -p vis-providers --test provider_wire`.
