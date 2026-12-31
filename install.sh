#!/bin/sh
# Install Vis on macOS or Linux: download the archive of the newest release,
# check it against the SHA256SUMS of that release, unpack vis-agent, then run
# `vis-agent install` with the arguments of this script. `vis-agent install`
# also installs shell completion: bash (bash-completion folder), zsh
# (site-functions or ~/.zfunc) and fish. --no-modify-path keeps the shell
# profiles unchanged.
#
#   curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh
#   curl -fsSL .../install.sh | sh -s -- --track beta --components web
#
# VIS_AGENT_TAG selects a release (vX.Y.Z or beta-<commit>) for this binary.
# VIS_REPO_SLUG selects another GitHub repository. VIS_AGENT_RELEASES uses a
# local release folder (<dir>/<tag>/<asset>, <dir>/latest) for tests.
set -eu

die() {
    echo "install.sh: $*" >&2
    exit 1
}

case "$(uname -s)/$(uname -m)" in
    Darwin/arm64) target=aarch64-apple-darwin ;;
    # A shell under Rosetta shows x86_64 on Apple silicon too.
    Darwin/x86_64)
        if [ "$(sysctl -n hw.optional.arm64 2>/dev/null)" = 1 ]; then
            target=aarch64-apple-darwin
        else
            die "Intel Macs are not supported; Vis needs Apple Silicon"
        fi ;;
    Linux/x86_64) target=x86_64-unknown-linux-gnu ;;
    Linux/aarch64 | Linux/arm64) target=aarch64-unknown-linux-gnu ;;
    *) die "no Vis release for $(uname -s) $(uname -m)" ;;
esac
slug="${VIS_REPO_SLUG:-Blockether/vis}"
tag="${VIS_AGENT_TAG:-}"

tmp=$(mktemp -d "${TMPDIR:-/tmp}/vis-install.XXXXXX")
trap 'rm -rf "$tmp"' EXIT INT TERM

fetch() { # fetch <name> <file>
    if [ -n "${VIS_AGENT_RELEASES:-}" ]; then
        if [ -z "$tag" ]; then
            tag=$(cat "$VIS_AGENT_RELEASES/latest") || die "no latest release in $VIS_AGENT_RELEASES"
        fi
        cp "$VIS_AGENT_RELEASES/$tag/$1" "$2" || die "the release $tag has no $1"
    else
        if [ -n "$tag" ]; then
            url="https://github.com/$slug/releases/download/$tag/$1"
        else
            url="https://github.com/$slug/releases/latest/download/$1"
        fi
        if command -v curl >/dev/null 2>&1; then
            curl -fsSL --proto '=https' --tlsv1.2 -o "$2" "$url" || die "cannot download $url"
        elif command -v wget >/dev/null 2>&1; then
            wget -q --https-only -O "$2" "$url" || die "cannot download $url"
        else
            die "install curl or wget first"
        fi
    fi
}

# One release archive holds the program and all that it installs. Without tar, get the
# program alone. It then downloads the archive itself.
fetch SHA256SUMS "$tmp/SHA256SUMS"
program="vis-agent-$target"
asset=$program
if command -v tar >/dev/null 2>&1 && command -v gzip >/dev/null 2>&1; then
    asset=$(awk -v target="$target" '
        { sub(/^\*/, "", $2) }
        $2 ~ ("^vis-[0-9][0-9A-Za-z.-]*-" target "\\.tar\\.gz$") { print $2; exit }
    ' "$tmp/SHA256SUMS")
    [ -n "$asset" ] || die "SHA256SUMS has no archive for $target"
fi
fetch "$asset" "$tmp/$asset"
want=$(awk -v name="$asset" '$2 == name || $2 == "*" name { print $1; exit }' "$tmp/SHA256SUMS")
[ -n "$want" ] || die "SHA256SUMS has no line for $asset"
if command -v sha256sum >/dev/null 2>&1; then
    got=$(sha256sum "$tmp/$asset" | awk '{ print $1 }')
elif command -v shasum >/dev/null 2>&1; then
    got=$(shasum -a 256 "$tmp/$asset" | awk '{ print $1 }')
else
    die "install sha256sum or shasum first"
fi
[ "$got" = "$want" ] || die "checksum mismatch for $asset: expected $want, got $got"
if [ "$asset" != "$program" ]; then
    tar -xzf "$tmp/$asset" -C "$tmp" vis-agent-native || die "cannot unpack $asset"
    program=vis-agent-native
    export VIS_AGENT_ARCHIVE="$tmp/$asset"
fi
mv "$tmp/$program" "$tmp/vis-agent"
chmod 755 "$tmp/vis-agent"
"$tmp/vis-agent" install "$@"
