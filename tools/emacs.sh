#!/usr/bin/env bash
# Runs a batch Emacs with incant.el and its dependencies on the load path,
# and none of a command set's.
dir=$(cd "$(dirname "$0")/.." && pwd)
exec "${EMACS:-emacs}" -Q -batch -L "$dir" -L "$dir/test" -L "$dir/.deps/phony.el" -L "$dir/.deps/simulacrum.el" "$@"
