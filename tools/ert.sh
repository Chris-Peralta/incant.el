#!/usr/bin/env bash
# Runs incant.el's own ERT suite, with no command set's files or
# dependencies, and no Incant: typed words are parsed as the record,
# test/parses.eld, says Incant parsed them. Tests tagged `incant' start
# Incant and run in tools/compat.sh only.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
unset INCANT_ERT INCANT_PROGRAM
INCANT_CONFIG_DIR=$(mktemp -d)
export INCANT_CONFIG_DIR
trap 'rm -rf "$INCANT_CONFIG_DIR"' EXIT
loads=(); for f in test/*-test.el; do loads+=(-l "$f"); done
tools/emacs.sh "${loads[@]}" --eval '(ert-run-tests-batch-and-exit (quote (not (tag incant))))'
