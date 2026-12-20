#!/bin/bash
# Run both experiments even when one fails its paired quality check.
set -eu
umask 077
cd "$(dirname "$0")"
: "${P:?set absolute Python path}" "${D:?set absolute lab root}" "${LIB:?set native archive directory}" "${MODEL:?set Q8 TSTT path}"
export VECLIB_MAXIMUM_THREADS=2
english="$D/nemo-probe/en.parquet"
"$P" corpus.py --root "$D"
out=$(mktemp -d "$D/pilot.XXXXXXXX")
echo "Private run $out"
status=0
run_arm() {
    local rc=0
    "$P" "$@" || rc=$?
    case $rc in
        0) echo "$1 passed paired checks" ;;
        3) echo "$1 rejected"; status=3 ;;
        *) exit "$rc" ;;
    esac
}
run_arm ctc.py "$LIB" "$MODEL" "$D" "$english" "$out/ctc" --limit "${LIMIT:-12}" --epochs "${EPOCHS:-40}"
run_arm student.py "$LIB" "$MODEL" "$D/clips.jsonl" "$english"
exit "$status"
