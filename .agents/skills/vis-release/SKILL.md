---
name: vis-release
description: Make a Vis product release or a Companion app release. Use only when the user asks for a release.
disable-model-invocation: true
---
# Releases

Do these steps only when the user asks for a release.

- `[workspace.package] version` in the root `Cargo.toml` is the product version. `bin/release`, the gateway, the terminal client and `npm run sync:version` in `apps/vis-companion` read it. Do not edit the npm package versions by hand.
- A product release bumps that version, commits as `chore(release): vX.Y.Z`, pushes `main`, then pushes the annotated `vX.Y.Z` tag. The tag, the version and the current `main` must agree.
- The release workflow (`.github/workflows/release.yml`) runs `bin/release` on each target. Each target gives a `vis` archive and the bootstrap executable, and `SHA256SUMS`. Check an archive with `bin/test-release <archive> --verify-only`.
- Never move a published tag. Publish a new version instead.
- An app-only rebuild keeps the version and uses the git commit count as the build number.
- Use `npm run release:ios:store` / `release:android:store` or `npm run release:mobile`, not both. Only `release:mobile` creates `companion-v<version>-build.<N>`. Never create that tag by hand or submit the same build both ways.
- Write the root `CHANGELOG.md` by hand: each product release commit adds its dated `## [vX.Y.Z] - YYYY-MM-DD` section. CI does not edit it.
- For a product release that includes TestFlight, start the iOS upload from the release commit. The GitHub tag only builds desktop installers. Verify the internal and external testing states in App Store Connect before reporting availability. See `docs/RELEASE.md#testflight`.
