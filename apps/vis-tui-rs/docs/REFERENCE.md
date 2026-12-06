# Accepted terminal reference

The old client and its exporters are pinned to
`b300b6221b5b0376515b8cca38e6f85f9dc3dda2`. This is the cutover base. It
has the Clojure client and the Rust client with attach protocol 24.
Do not change a reference file to make a test pass.

The cutover verification recorded 166 PTY scenarios with exact cells in
both dark and light, 10 pixel-identical PNG pairs, and 24 of 24 terminal
image checks. The 8,635 exported files matched in UTC and Europe/Warsaw.
The attach candidate passed 566 Rust tests and 17 of 17 terminal checks
on each gateway. These are acceptance results, not new runs in this change.

| Directory | Files | SHA-256 |
| --- | ---: | --- |
| `apps/vis-tui-rs/fixtures` | 32 | `3e73e2791051889bddf75a7b52598f893badcb9685defa7e63bde8a67f0ef7e7` |
| `apps/vis-tui-rs/golden` | 8635 | `e4a3eede656960fd5dcfa3ee48f9885238e5a51fba3b1d23cf86d316966d5d3e` |
| `apps/vis-tui-rs/e2e/worlds` | 72 | `819fda7caa55b0e1acd0eeb3b09e1b7e2b8a2be93f3b9a35a4c69a7e5d1cd090` |
| `apps/vis-tui-rs/e2e/scenarios` | 167 | `d906510d47d416836b55edd353570f1f5137bbe10de2d4f7e892d4c55151b9bb` |
| `packages/vis-contract/resources/vis-contract/fixtures` | 58 | `38dd326d97891e96e1ebbed76b1ad1d9eb1b6c77f7552122b8aadfc8a53cc4dd` |
| `resources/vis-docs/assets/screenshots` | 14 | `a7e9c5f8c1e27a4f59982db5670b4dc3f7267811063a5ab482f463a037ff9999` |

For each directory, sort Git-tracked file names by relative path. For each
file, hash the UTF-8 relative path, a NUL byte, and the 32-byte SHA-256 of
the file contents as one stream. The table gives the SHA-256 of that stream at the pin. The current tree adds a
`.txt` suffix to four lexer inputs that are not valid programs. Their bytes
are unchanged. The current `bin/export-goldens` applies the same name changes.
The size, theme, input file, and renderer are in each golden grid. The PTY
input steps are in `e2e/scenarios` and the replay data is in `e2e/worlds`.
The PTY count is the number of acceptance scenarios, not a count of the
`.tuid` files.

## Run the old exporter

Use a new directory outside the current checkout. Set `TMPDIR` to an
existing scratch directory. The old worktree needs GraalVM CE, Clojure,
and the dependencies at the pinned commit. Run from the repository root:

```sh
export TMPDIR=/absolute/path/to/scratch
ref="$TMPDIR/vis-tui-reference"
git worktree add --detach "$ref" b300b6221b5b0376515b8cca38e6f85f9dc3dda2
cd "$ref/apps/vis-tui-rs"
cargo build --locked -p tuidiff
export TUIDIFF_WORKSPACE="$TMPDIR/tuidiff-workspace"
TZ=UTC bin/export-goldens "$TMPDIR/reference-grids"
diff -qr golden "$TMPDIR/reference-grids"
TZ=Europe/Warsaw bin/check-goldens
```

Run `e2e/reference.sh` in that workspace for the old PTY client. See the
pinned copy of `docs/TUIDIFF.md` for the scenario, size, and theme options.
Use `TUIDIFF_RAW_OUTPUT=1` to save the terminal bytes. Save `--help`,
`--version`, and `--check-audio` output from the old packaged executable
when you compare release archives. Audio output depends on the host. The
old source launcher at the pin emits 24 help lines and `dev` as its version.
The SHA-256 of its help output is
`8a4797379f22c46b21cb4ccdceafae34c780d3cd50ce28f10af98aa7931b8016`.

To regenerate the five old documentation PNGs, use the same worktree:

```sh
cd "$ref/apps/vis-tui"
eval "$(../../bin/require-graalvm --export)"
clojure -X:deps prep
mkdir -p "$TMPDIR/reference-png"
clojure -Sdeps '{:aliases {:capture {:main-opts []}}}' -M:test:capture -e '(require (quote [com.blockether.vis.tui.docs-screenshots-test :as d]))
(let [out (str (System/getenv "TMPDIR") "/reference-png")]
  (d/write-screenshots! out) (d/write-nesting-screenshots! out))'
```

The five fresh PNGs from this command have a directory SHA-256 of
`32da20ca9f6cc07c35e16beadcd0c00687a39c0369e236ba243511c0c4719627`
on macOS ARM64. The tracked PNGs at the pin stay available through `git show`
even without Clojure. The current Rust workspace does not use this worktree to build,
launch, test, or capture PNGs.
