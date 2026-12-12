#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
"${SBCL:-sbcl}" --noinform --no-userinit --no-sysinit --script "$root/tools/fuzz/driver.lisp" \
    "$root/" "$scratch/" "$@"
