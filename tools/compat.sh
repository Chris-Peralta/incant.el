#!/usr/bin/env bash
# incant.el against the Incant it pins (tools/incant-bin.sh): every ERT
# test, each typed word parsed by that Incant and checked against the
# record, test/parses.eld. With -record, writes the record instead.
set -euo pipefail
cd "$(dirname "$0")/.."
INCANT_ERT=check
[ "${1:-}" = -record ] && INCANT_ERT=record
export INCANT_ERT
tools/deps.sh
INCANT_PROGRAM=$(tools/incant-bin.sh)
export INCANT_PROGRAM
# The parser reads no Incant config of the user's.
INCANT_CONFIG_DIR=$(mktemp -d)
export INCANT_CONFIG_DIR
trap 'rm -rf "$INCANT_CONFIG_DIR"' EXIT
loads=(); for f in test/*-test.el; do loads+=(-l "$f"); done
tools/emacs.sh "${loads[@]}" -f ert-run-tests-batch-and-exit
