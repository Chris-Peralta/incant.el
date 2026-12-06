#!/usr/bin/env bash
# Fetches the Elisp dependencies at pinned commits into .deps/ for tests.
set -euo pipefail
cd "$(dirname "$0")/.."
pin() {
  local name=$1 url=$2 rev=$3 dir=.deps/$1
  if [ ! -d "$dir/.git" ]; then git clone -q "$url" "$dir"; fi
  if [ "$(git -C "$dir" rev-parse HEAD)" != "$rev" ]; then
    git -C "$dir" fetch -q origin && git -C "$dir" checkout -q "$rev"
  fi
}
pin hatty.el https://github.com/ErikPrantare/hatty.el 65e3548e33e83ed2932733e708ad5f7ae3fe7b8a
pin cursorfree.el https://github.com/ErikPrantare/cursorfree.el 6029fed944fe99d4eec6660f69483d16ac0307c0
pin multiple-cursors.el https://github.com/magnars/multiple-cursors.el 6086e34e86cc9c305c693f440e648588335669c9
pin simulacrum.el https://github.com/ErikPrantare/simulacrum.el 38583c7e16e3099f027f6081441b689e3ec5baac
# phony carries tools/phony.patch until upstream has it (tools/phony-patch.sh).
patch=$PWD/tools/phony.patch
if [ "$(cat .deps/phony.el.patched 2>/dev/null)" != "$(sha256sum < "$patch")" ]; then
  if [ -d .deps/phony.el/.git ]; then
    git -C .deps/phony.el checkout -q -- . && git -C .deps/phony.el clean -qfd
  fi
  pin phony.el https://github.com/ErikPrantare/phony.el 4810dd2aa29dfdda3f0fc92a3da71c8b8e570ed5
  git -C .deps/phony.el apply "$patch"
  # Compiled, as a package manager installs them: phony's parser makes
  # closures, which are slow interpreted.
  "${EMACS:-emacs}" -Q -batch -L .deps/simulacrum.el -L .deps/phony.el -f batch-byte-compile \
    .deps/simulacrum.el/simulacrum.el $(ls .deps/phony.el/phony*.el) 2>/dev/null
  sha256sum < "$patch" > .deps/phony.el.patched
fi
