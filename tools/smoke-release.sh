#!/usr/bin/env bash
# Checks that the pinned Incant installs each model incant-setup-models
# asks for from the packed release in $OUT (default out/), in a fresh
# directory.
set -euo pipefail
cd "$(dirname "$0")/.."
out=$(cd "${OUT:-out}" && pwd)
tools/deps.sh
incant=$(tools/incant-bin.sh)
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
export INCANT_CONFIG_DIR=$dir/config INCANT_DATA_DIR=$dir/data INCANT_CACHE_DIR=$dir/cache
models=$(sed -n 's/^(defconst incant--[a-z]*-model "\(sherpa-onnx-[^"]*\)".*/\1/p' incant-install.el)
[ "$(wc -w <<<"$models")" = 3 ] || { echo "not three models in incant-install.el: $models" >&2; exit 1; }
for m in $models; do
  "$incant" model add -yes -mirror "$out" "$m"
  [ -d "$INCANT_DATA_DIR/models/$m" ] || { echo "FAIL: $m is not installed"; exit 1; }
done
[ -f "$INCANT_DATA_DIR/models/silero_vad.onnx" ] || { echo "FAIL: no VAD"; exit 1; }
echo "the release's models install"
