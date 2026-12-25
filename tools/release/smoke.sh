#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Smoke-test a release binary against the release's standard library.
#   usage: tools/release/smoke.sh BINARY STDLIB_DIR VERSION
# Runs in an empty directory with an empty HOME, so no other stdlib can be found.
set -euo pipefail
[[ $# -eq 3 ]] || { echo "usage: smoke.sh BINARY STDLIB_DIR VERSION" >&2; exit 2; }
die() { echo "FAIL: $1" >&2; exit 1; }
bin=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
AFFINESCRIPT_STDLIB=$(cd "$2" && pwd)
want=$3
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/run" "$work/home"
cd "$work/run"
export AFFINESCRIPT_STDLIB HOME="$work/home"

got=$("$bin" --version)
[[ "$got" = "$want" ]] || die "--version says '$got', expected '$want'"

cat >ok.affine <<'PROG'
use prelude::*;
use string::{length};

fn main() -> Int {
  println(int_to_string(length("abc") + 39));
  0
}
PROG
out=$("$bin" eval ok.affine) || die "eval failed on a valid program"
[[ "$out" = 42 ]] || die "eval printed '$out', expected 42"

# The check must be able to fail: a type error has to be rejected.
printf 'fn main() -> Int {\n  "not an int"\n}\n' >bad.affine
if "$bin" eval bad.affine >/dev/null 2>&1; then die "eval accepted a type error"; fi

# And the stdlib must come from STDLIB_DIR: without it the import must not resolve.
if AFFINESCRIPT_STDLIB="$work/absent" "$bin" eval ok.affine >/dev/null 2>&1; then
  die "eval found a stdlib other than the one under test"
fi
echo "smoke OK: $bin $got"
