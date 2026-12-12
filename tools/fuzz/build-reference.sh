#!/bin/sh
# Adapted from PostgreSQL pg-lisp's src/lisp/t/build-regex-support.sh.
set -eu
if [ "$#" -ne 2 ]; then
    echo "Usage: $0 POSTGRES_SOURCE OUTPUT" >&2
    exit 2
fi
src=$1/src
out=$2
inc=${PG_INCLUDE_DIR:-"$src/include"}
if [ ! -r "$src/lisp/port/regex-support.c" ]; then
    echo "Need a pg-lisp PostgreSQL checkout with src/lisp/port/regex-support.c in $1" >&2
    exit 1
fi
if [ ! -r "$inc/pg_config.h" ] || [ ! -r "$inc/catalog/pg_collation_d.h" ]; then
    echo "Missing configured PostgreSQL headers in $inc. Set PG_INCLUDE_DIR to the build's src/include." >&2
    exit 1
fi
case $(uname -s) in
    Darwin) set -- -dynamiclib -Wl,-undefined,error ;;
    *) set -- -D_GNU_SOURCE -shared -Wl,--no-undefined ;;
esac
exec "${CC:-cc}" -O2 -fPIC -fvisibility=hidden -pthread "$@" \
    -I "$inc" -I "$src/include" -I "$src/lisp/port" -o "$out" \
    "$(dirname "$0")/reference.c" \
    "$src/backend/regex/regcomp.c" "$src/backend/regex/regexec.c" \
    "$src/backend/regex/regfree.c" "$src/backend/regex/regerror.c" \
    "$src/backend/utils/mb/wstrncmp.c" "$src/port/qsort.c" \
    "$src/port/snprintf.c" "$src/port/strerror.c"
