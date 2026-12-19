#!/usr/bin/env bash
# Fails when incant.el's Elisp requires, or names a symbol of, a command
# set or leyline: it depends on neither.
set -euo pipefail
cd "$(dirname "$0")/.."
if grep -nE "[\`'](tome|leyline)\b|\b(tome|leyline)-[a-z-]+" incant*.el; then
  echo "incant.el's Elisp names Tome or leyline (above)" >&2
  exit 1
fi
