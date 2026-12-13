#!/usr/bin/env bash
# Prints the path of the Incant binary incant.el is checked against: the
# release incant-install.el pins (`incant-helper-version'), installed into
# .deps/ by incant.el's own installer, or with INCANT_SOURCE set, a build
# of the Incant source there (a checkout beside incant.el, or Incant's
# main branch).
set -euo pipefail
cd "$(dirname "$0")/.."
if [ -n "${INCANT_SOURCE:-}" ]; then
  "$INCANT_SOURCE/tools/build-dist.sh" >&2
  echo "$(cd "$INCANT_SOURCE" && pwd)/dist/incant"
  exit
fi
version=$(sed -n 's/^(defconst incant-helper-version "\(.*\)"/\1/p' incant-install.el)
dir=$PWD/.deps/incant-$version
tools/emacs.sh -l incant-install --eval "
  (let* ((dir \"$dir/\")
         (helper (expand-file-name incant--helper-file (expand-file-name \"incant\" dir)))
         (result 'pending))
    (unless (file-executable-p helper)
      (incant--install (list (format \"incant-%s.tar.gz\" (incant--platform))) dir
                       (lambda (err) (setq result err)))
      (while (eq result 'pending) (accept-process-output nil 0.1))
      (when result (error \"Installing Incant %s: %s\" incant-helper-version result)))
    (princ (concat helper \"\\n\")))"
