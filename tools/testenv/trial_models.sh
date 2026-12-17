#!/usr/bin/env bash
# Download only the selected backend. Only run it in the offline container.
set -euo pipefail

fetch() {
    curl --proto '=https' --proto-redir '=https' -fsSL --retry 3 "$1" -o "$2"
    echo "$3  $2" | sha256sum --check
}

case "$1:$2" in
    prepare:quint)
        fetch https://github.com/quint-co/quint/releases/download/v0.35.0/quint-linux-amd64 quint 97168714b661bda7383383f1104e1482d2fc5bda245ac8f49d292c17464c0b39
        chmod 755 quint
        ;;
    prepare:tamarin)
        fetch https://github.com/tamarin-prover/tamarin-prover/releases/download/1.12.0/tamarin-prover-1.12.0-linux64-ubuntu.tar.gz prover.tar.gz 201be06f469e47cff554df6ca93db8366fc2c69d70c61fcbd1370a1074b469c6
        fetch https://github.com/maude-lang/Maude/releases/download/Maude3.5.1/Maude-3.5.1-linux-x86_64.zip maude.zip 72ed1ca87e3b3d0dfc6ee1436baf154bf04c45ff97d521bec040c5e8dfc8f92c
        tar -xOf prover.tar.gz tamarin-prover > tamarin-prover
        unzip -p maude.zip maude > maude
        unzip -p maude.zip prelude.maude > prelude.maude
        chmod 755 tamarin-prover maude
        ;;
    run:quint)
        mkdir -p "$HOME"
        cat > boundary.qnt <<'MODEL'
module boundary {
  var x: int
  action init = x' = 0
  action step = x' = (x + 1) % 3
  val bounded = x < 3
  val tooSmall = x < 2
}
MODEL
        simulate() {
            /inputs/quint run boundary.qnt --backend=typescript --seed=42 \
                --max-samples=8 --max-steps=5 --invariant="$1"
        }
        simulate bounded | tee positive
        grep -F 'No violation found' positive
        status=0
        simulate tooSmall | tee negative || status=$?
        test "$status" = 1
        grep -F 'Found an issue' negative
        ;;
    run:tamarin)
        mkdir -p "$HOME"
        cat > Boundary.spthy <<'MODEL'
theory Boundary
begin
rule Emit:
  [ Fr(~n) ] --[ Emitted(~n) ]-> [ Out(~n) ]
lemma reachable: exists-trace
  "Ex n #i. Emitted(n) @ i"
lemma unreachable:
  "not (Ex n #i. Emitted(n) @ i)"
end
MODEL
        export MAUDE_LIB=/inputs
        /inputs/tamarin-prover --with-maude=/inputs/maude --prove Boundary.spthy | tee result
        grep -E '^ *reachable .*: verified' result
        grep -E '^ *unreachable .*: falsified - found trace' result
        ;;
    *) exit 2 ;;
esac
