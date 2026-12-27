#!/usr/bin/env bash
# Packs a release into $OUT (default out/): the models that
# incant-setup-models downloads, each checked against its hash below, with
# checksum.txt, which incant model add reads, and their licenses. A model
# comes from the last release, which cannot change, else from Sherpa-ONNX.
# To change a model, change it here, in incant-install.el and in
# release/MODELS.md.
set -euo pipefail
cd "$(dirname "$0")/.."
out=${OUT:-out}
version=$(sed -n 's/^(defconst incant-version "\(.*\)"$/\1/p' incant-install.el)
[ -n "$version" ] || { echo "no incant-version in incant-install.el" >&2; exit 1; }
last=https://github.com/Chris-Peralta/incant.el/releases/download/v$version
sherpa=https://github.com/k2-fsa/sherpa-onnx/releases/download
if command -v sha256sum >/dev/null; then sha256() { sha256sum "$@"; }; else sha256() { shasum -a 256 "$@"; }; fi
mkdir -p "$out"

# get SUM FILE URL...: fetches FILE from the first URL that has it as SUM.
get() {
  local sum=$1 file=$2 url; shift 2
  matches() { [ -f "$out/$file" ] && echo "$sum  $out/$file" | sha256 -c - >/dev/null 2>&1; }
  matches && return
  for url in "$@"; do
    echo "fetching $url"
    curl -sSfL --retry 3 --retry-delay 5 -o "$out/$file" "$url" && matches && return
  done
  rm -f "$out/$file"
  echo "no $file with SHA-256 $sum" >&2
  return 1
}

: >"$out/checksum.txt"
while read -r sum file release; do
  get "$sum" "$file" "$last/$file" "$sherpa/$release/$file"
  printf '%s\t%s\n' "$file" "$sum" >>"$out/checksum.txt"
done <<'FILES'
c3305c7f9ca024ede34c091dba69a2970152553af49c68035f72a942bbfbe645 sherpa-onnx-nemo-parakeet_tdt_ctc_110m-en-36000.tar.bz2 asr-models
32138e576b4f074155bb3c51f3a7c242c741948b5fce2c6e670cfbf43ccd4775 sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8.tar.bz2 asr-models
f170013b4716e41b62b9bfd809687c207cef798ef9bc6534d524e17af9b6561a sherpa-onnx-kws-zipformer-gigaspeech-3.3M-2024-01-01.tar.bz2 kws-models
9e2449e1087496d8d4caba907f23e0bd3f78d91fa552479bb9c23ac09cbb1fd6 silero_vad.onnx asr-models
FILES
get 9ba9550ad48438d0836ddab3da480b3b69ffa0aac7b7878b5a0039e7ab429411 cc-by-4.0-legalcode.txt \
  "$last/cc-by-4.0-legalcode.txt" https://creativecommons.org/licenses/by/4.0/legalcode.txt
get 2e63e9a38b6e8fc0c7bc37ce174caca1862870856c6daf5697cfb785e925520b silero-vad-LICENSE.txt \
  "$last/silero-vad-LICENSE.txt" https://raw.githubusercontent.com/snakers4/silero-vad/v6.2.3/LICENSE
get cfc7749b96f63bd31c3c42b5c471bf756814053e847c10f3eb003417bc523d30 apache-2.0-LICENSE.txt \
  "$last/apache-2.0-LICENSE.txt" https://raw.githubusercontent.com/k2-fsa/sherpa-onnx/v2.0.4/LICENSE
cp tools/release/MODELS.md "$out/"
ls -l "$out"
