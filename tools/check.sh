#!/usr/bin/env bash
# incant.el's checks: its own ERT suite, which starts no Incant, then
# its compatibility with the Incant it pins.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/independent.sh
tools/ert.sh 2>&1 | grep -Ev '^   passed'
tools/compat.sh 2>&1 | grep -Ev '^   passed'
