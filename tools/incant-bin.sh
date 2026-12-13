#!/usr/bin/env bash
# Prints the path of the Incant binary incant.el is checked against,
# building it from Incant's source beside incant.el. Nothing else in
# incant.el's tools or tests names Incant's directory.
set -euo pipefail
incant=$(cd "$(dirname "$0")/../../incant" && pwd)
"$incant/tools/build-dist.sh" >&2
echo "$incant/dist/incant"
