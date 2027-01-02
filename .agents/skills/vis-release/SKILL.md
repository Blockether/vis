---
name: vis-release
description: Make a Vis product release or a Companion app release. Use only when the user asks for a release.
disable-model-invocation: true
---
# Releases

Do these steps only when the user asks for a release.

- `[workspace.package] version` in the root `Cargo.toml` is the product version. `tools/release/release`, the gateway and `npm run sync:version` in `apps/vis-companion` read it. Do not edit the npm package versions by hand.
- A product release bumps that version, commits as `chore(release): vX.Y.Z`, pushes `main`, then pushes the annotated `vX.Y.Z` tag. The tag, the version and the current `main` must agree.
- To stage a release before tagging, run `gh workflow run release.yml --ref main` on the release commit. Wait for success. Check that `main` and the run still point to that commit before tagging. For seven days the tag can reuse the verified assets and notes without rebuilding. A second manual run verifies the candidate without uploading to a draft. Use `-f rebuild=true` to build again.
- The release workflow (`.github/workflows/release.yml`) runs `tools/release/release` on each target. Each target gives two `vis` archives with the same files (`.tar.gz` or `.zip`, and `.tar.zst`), the bootstrap executable and `SHA256SUMS`. Check each archive with `tools/release/test-release <archive> --verify-only`.
- Never move a published tag. Publish a new version instead.
- An app-only rebuild keeps the version and uses the git commit count as the build number.
- Use `npm run release:ios:store` / `release:android:store` or `npm run release:mobile`, not both. Only `release:mobile` creates `companion-v<version>-build.<N>`. Never create that tag by hand or submit the same build both ways.
- `CHANGELOG.md` comes from commit trailers. Each `feat`, `fix` and `perf` commit has `Changelog: <one sentence for users>` or `Changelog: none`; a change that needs action from users adds `Breaking: <what to do>`. `.githooks/check-commit-message` refuses a commit without them.
- Before the release commit: `cargo run --bin vis-changelog -- draft` shows the next section and lists commits without a trailer. Write those by hand, and a few highlights, under `## [Unreleased]`. Then `cargo run --bin vis-changelog -- release vX.Y.Z` moves that text and the generated lines into `## [vX.Y.Z] - YYYY-MM-DD`. Read the result and cut what users do not need.
- `.github/scripts/check --workspace` runs `cargo run --bin vis-changelog -- check`: the workspace version must have its section. The release workflow sets the GitHub release notes from that section (`vis-changelog notes vX.Y.Z`). Do not edit them on GitHub.
- The product tag sends Companion to TestFlight and Google Play test tracks after `promote`. Wait for the `mobile` job and check the draft for both `.ipa` and `.aab` before publishing. Do not upload the same build locally. Verify internal and external testing in App Store Connect and check Play Console before reporting availability. See `docs/RELEASE.md#testflight`.
