#!/usr/bin/env bash
# Bring the dev Vis of this checkout up to date. The gateway restarts only when it is down or its
# build changed. A live Vite stays, because it shows changes itself. launchd owns both, see
# docs/dev/DEV.md.
# `./dev.sh --open` also copies the gateway token and opens Companion and the design system.
set -euo pipefail
if [[ $(uname) != Darwin ]]; then
    echo 'dev.sh: the dev instance needs launchd, so it runs only on macOS' >&2
    exit 1
fi
if (($# > 1)) || [[ ${1-} != '' && $1 != --open ]]; then
    echo 'usage: ./dev.sh [--open]' >&2
    exit 2
fi
cd "$(dirname "$0")"

dev=$HOME/.local/share/vis-dev-main
domain=gui/$(id -u)
gateway_url=http://127.0.0.1:17890
web_url=http://127.0.0.1:15273
design_url=http://127.0.0.1:15274
start_limit=120

# Take new commits only when nothing local can conflict. Other sessions share this checkout.
git fetch --quiet origin main || echo "dev.sh: no fetch, using the local commits" >&2
if ! git merge-base --is-ancestor origin/main HEAD; then
    git -c advice.diverging=false merge --ff-only origin/main ||
        echo "dev.sh: origin/main has commits that this checkout lacks. Run: git pull --rebase --autostash" >&2
fi

new_packages=''
companion=apps/vis-companion
if [[ $companion/package-lock.json -nt $companion/node_modules/.package-lock.json ]]; then
    (cd "$companion" && npm ci)
    new_packages=1
fi

# Cargo compiles only what changed. The old gateway serves until the new one is built.
cargo build -p vis-gateway-server --bin vis
# macOS checks a new binary for more than a second at its first run. The old gateway still serves.
target/debug/vis --version >/dev/null

# Follow the logs from here, so an old line cannot count as a start.
exec 3< <(exec tail -q -n 0 -F "$dev/gateway.log" "$dev/web.log" 2>/dev/null)
tail_pid=$!
trap 'kill "$tail_pid" 2>/dev/null || true' EXIT

# Stop daemons that launchd does not own, and extension processes that outlived their gateway.
managed=$(launchctl list | awk '$3 == "local.vis.dev.gateway" { print $1 }')
while read -r pid parent command; do
    [[ $parent == 1 && $pid != "$managed" ]] || continue
    if [[ $command =~ /vis(-agent)?\ gateway\ start\  ]] ||
        { [[ $command =~ /vis-ext-p([0-9]+)- ]] && ! kill -0 "${BASH_REMATCH[1]}" 2>/dev/null; }; then
        echo "dev.sh: stop $pid ${command:0:100}"
        kill "$pid" 2>/dev/null || true
    fi
done < <(ps -axo pid=,ppid=,command=)

alive() {
    curl --fail --silent --output /dev/null --max-time 5 "$1"
}

# Another session may have built the binary, so compare it with the start of the running process.
gateway_current() {
    local started
    [[ $managed =~ ^[0-9]+$ ]] && alive "$gateway_url/healthz" || return 1
    started=$(LC_ALL=C ps -o lstart= -p "$managed" | xargs)
    started=$(LC_ALL=C /bin/date -j -f '%a %b %d %T %Y' "$started" +%s)
    (($(/usr/bin/stat -f %m target/debug/vis) < started))
}

# SIGTERM lets the gateway close its database. launchd then starts the job again.
restart() {
    local label=local.vis.dev.$1
    echo "dev.sh: start $1"
    if ! launchctl print "$domain/$label" >/dev/null 2>&1; then
        launchctl bootstrap "$domain" "$dev/$1.plist"
    elif ! launchctl kill SIGTERM "$domain/$label" 2>/dev/null; then
        launchctl kickstart "$domain/$label"
    fi
}

gateway_up='' web_up=''
if gateway_current; then
    echo 'dev.sh: gateway is up to date'
    gateway_up=1
else
    restart gateway
fi
if [[ -z $new_packages ]] && alive "$web_url/" && alive "$design_url/"; then
    echo 'dev.sh: Vite is up'
    web_up=1
else
    restart web
fi
until [[ $gateway_up && $web_up ]]; do
    if ! read -r -t "$start_limit" line <&3; then
        echo "dev.sh: no start in $start_limit s. Read $dev/gateway.err and $dev/web.err" >&2
        exit 1
    fi
    case $line in
        *"gateway listening on $gateway_url"*) gateway_up=1 ;;
        *Local:*15273*) web_up=1 ;;
    esac
done

curl --fail --silent --show-error --max-time 10 "$web_url/healthz"
echo
echo "Vis: $web_url"
curl --fail --silent --show-error --retry 4 --retry-connrefused --max-time 10 --output /dev/null "$design_url/"
echo "Design system: $design_url"
if [[ ${1-} == --open ]]; then
    tr -d '\n' <"$dev/home/.vis/token" | pbcopy
    echo 'dev.sh: the token is in the clipboard'
    open "$web_url" "$design_url"
else
    echo 'dev.sh: --open copies the token and opens both pages'
fi
