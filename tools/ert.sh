#!/usr/bin/env bash
# Runs incant.el's ERT suite, with no command set's files or dependencies.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
# Typed words are parsed by the Incant incant.el is checked against.
INCANT_PROGRAM=$(tools/incant-bin.sh)
export INCANT_PROGRAM
# The parser reads no Incant config of the user's.
INCANT_CONFIG_DIR=$(mktemp -d)
export INCANT_CONFIG_DIR
trap 'rm -rf "$INCANT_CONFIG_DIR"' EXIT
loads=(); for f in test/*-test.el; do loads+=(-l "$f"); done
tools/emacs.sh "${loads[@]}" -f ert-run-tests-batch-and-exit
