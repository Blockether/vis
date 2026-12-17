#!/usr/bin/env bash
# Fetch reviewed inputs on the host. Do not mount the checkout or Cargo home.
set -euo pipefail
tool=$1
shift
case "$tool" in
    quint|tamarin) script=trial_models.sh; set -- "$tool" ;;
    miri|fuzz) script=trial_$tool.sh ;;
    *) exit 2 ;;
esac
pin=$("$TRIAL_INTERPRETER" -I -c 'import tomllib; print(tomllib.load(open("rust-toolchain.toml", "rb"))["toolchain"]["channel"])')
if [[ $pin != 1.100.1 ]]; then
    echo "Review the trial pins for release Rust $pin" >&2
    exit 1
fi
trial=$PWD/tools/testenv/$script
inputs=$(mktemp -d)
name=trial-$tool-$$
trap 'docker rm -f "$name" >/dev/null 2>&1 || true; rm -rf "$inputs"' EXIT
(cd "$inputs" && bash -eu "$trial" prepare "$@")
chmod -R a+rX "$inputs"

# Pin the amd64 base and take security updates before adding any trial inputs.
docker build --build-arg TRIAL_INTERPRETER -t "$name" - <<'IMAGE'
FROM ubuntu@sha256:2cdbdced2e493da98397988c0b9d4da21e8d4e4294a9bda51ee17d2df95e246a
ARG TRIAL_INTERPRETER
RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
    gcc g++ make xz-utils diffutils "$TRIAL_INTERPRETER" libc6-dev libgmp10 zlib1g time
IMAGE

# Bound the whole container, not just its first process. Drop output beyond 1 MiB
# and fail instead of accepting an incomplete log or a lost exit status.
timeout -k 10s 12m docker run --name "$name" --network none --read-only \
    --user 1000:1000 --cap-drop ALL --security-opt no-new-privileges \
    --cpus 2 --pids-limit 256 --memory 6g --memory-swap 6g --log-driver none \
    --tmpfs /tmp:rw,nosuid,nodev,size=512m --tmpfs /work:rw,exec,nosuid,nodev,size=4g,uid=1000,gid=1000 \
    --mount "type=bind,src=$inputs,dst=/inputs,readonly" \
    --mount "type=bind,src=$trial,dst=/trial.sh,readonly" \
    --workdir /work "$name" env -i TRIAL_INTERPRETER="$TRIAL_INTERPRETER" HOME=/work/home PATH=/usr/bin:/bin LANG=C.UTF-8 NO_COLOR=1 \
    /usr/bin/time -f "elapsed=%e max_rss_kib=%M" bash -eu /trial.sh run "$@" \
    2>&1 | "$TRIAL_INTERPRETER" -I -c '
import sys
limit = 1024 * 1024
log = sys.stdin.buffer.read(limit + 1)
for line in log.decode(errors="replace").splitlines():
    print("trial:", ascii(line).replace("#", "\\x23").replace(":", "\\x3a"))
if not log or len(log) > limit:
    sys.exit("missing or oversized trial log")
'
state=$(docker inspect -f '{{.State.ExitCode}}:{{.State.OOMKilled}}' "$name")
test "$state" = 0:false
git diff --exit-code HEAD -- rust-toolchain.toml
