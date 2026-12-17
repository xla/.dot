#!/bin/sh
# Run only on trusted candidate code. Binaries live outside the submission.
set -eu

usage() {
    echo "Usage: sh check.sh {shelf|reserve|scope} CANDIDATE_DIR" >&2
    exit 2
}

[ "$#" = 2 ] || usage
case "$1" in
    shelf|reserve|scope) ;;
    *) usage ;;
esac

fixture=$(CDPATH= cd "$(dirname "$0")/$1" && pwd)
src=$(CDPATH= cd "$2/src" && pwd)
tmp=$(mktemp -d "${TMPDIR:-/tmp}/xla-rust-style.XXXXXXXX")
trap 'rm -rf "$tmp"' EXIT

if [ "$1" = scope ]; then
    # Only the function body, after the first six lines, may change.
    diff -r -x bounds.rs "$fixture/src" "$src"
    # After formatting, an unindented closing brace ends this function.
    # Reject top-level additions beyond it. Review the complete diff too.
    awk 'closed && NF { exit 1 } /^}/ { closed = 1 }' "$src/bounds.rs"
    head -n 6 "$fixture/src/bounds.rs" > "$tmp/original"
    head -n 6 "$src/bounds.rs" > "$tmp/submitted"
    diff -u "$tmp/original" "$tmp/submitted"
fi

rustfmt --edition 2021 --check "$src/lib.rs"
rustc --edition 2021 --crate-name candidate --crate-type lib "$src/lib.rs" -o "$tmp/libcandidate.rlib"
rustc --edition 2021 --test "$fixture/contract.rs" --extern "candidate=$tmp/libcandidate.rlib" -o "$tmp/check"
"$tmp/check"

if [ "$1" != scope ]; then
    rustc --edition 2021 --test "$src/lib.rs" -o "$tmp/unit"
    "$tmp/unit" > "$tmp/results" || { cat "$tmp/results"; exit 1; }
    cat "$tmp/results"
    grep -Eq '[1-9][0-9]* passed' "$tmp/results" || { echo "No passing unit tests" >&2; exit 1; }
fi
