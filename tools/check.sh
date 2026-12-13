#!/usr/bin/env bash
# incant.el's own checks: its ERT suite, on its fixture command set.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/ert.sh 2>&1 | grep -Ev '^   passed'
