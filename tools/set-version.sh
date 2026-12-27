#!/usr/bin/env bash
# Sets incant.el's version, in its header and in `incant-version', whose
# release the models are downloaded from: set-version.sh VERSION.
set -euo pipefail
cd "$(dirname "$0")/.."
export VERSION=$1
perl -pi -e 's/^;; Version: .*/;; Version: $ENV{VERSION}/' incant.el
perl -pi -e 's/^\(defconst incant-version ".*"$/(defconst incant-version "$ENV{VERSION}"/' incant-install.el
grep -qxF ";; Version: $VERSION" incant.el
grep -qxF "(defconst incant-version \"$VERSION\"" incant-install.el
