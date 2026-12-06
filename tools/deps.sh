#!/usr/bin/env bash
# Fetches the Elisp dependencies at pinned commits into .deps/ for tests.
set -euo pipefail
cd "$(dirname "$0")/.."
pin() {
  local name=$1 url=$2 rev=$3 dir=.deps/$1
  if [ ! -d "$dir/.git" ]; then git clone -q "$url" "$dir"; fi
  git -C "$dir" remote set-url origin "$url"
  if [ "$(git -C "$dir" rev-parse HEAD)" != "$rev" ]; then
    git -C "$dir" checkout -q -- . && git -C "$dir" clean -qfd
    git -C "$dir" fetch -q origin && git -C "$dir" checkout -q "$rev"
  fi
}
pin hatty.el https://github.com/ErikPrantare/hatty.el 65e3548e33e83ed2932733e708ad5f7ae3fe7b8a
pin cursorfree.el https://github.com/ErikPrantare/cursorfree.el 6029fed944fe99d4eec6660f69483d16ac0307c0
pin multiple-cursors.el https://github.com/magnars/multiple-cursors.el 6086e34e86cc9c305c693f440e648588335669c9
pin simulacrum.el https://github.com/ErikPrantare/simulacrum.el 38583c7e16e3099f027f6081441b689e3ec5baac
pin phony.el https://github.com/Chris-Peralta/phony.el bcc55e7778369a946e14d42393ad3caad3a7f44f
# Compiled, as a package manager installs them: phony's parser makes
# closures, which are slow interpreted.
revs=$(git -C .deps/phony.el rev-parse HEAD; git -C .deps/simulacrum.el rev-parse HEAD)
if [ "$(cat .deps/compiled 2>/dev/null)" != "$revs" ]; then
  "${EMACS:-emacs}" -Q -batch -L .deps/simulacrum.el -L .deps/phony.el -f batch-byte-compile \
    .deps/simulacrum.el/simulacrum.el $(ls .deps/phony.el/phony*.el) 2>/dev/null
  echo "$revs" > .deps/compiled
fi
