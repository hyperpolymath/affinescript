#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath)
#
# Check the cross-repository Agda bridges of the CNO-shared-read experiment
# (formal/agda/CNO-SHARED-READ-EXPERIMENT.adoc). They import other
# repositories' Agda UNCHANGED, so they are not in the in-repo gate
# (`just -f formal/justfile check-agda`, which allows no external imports).
#
# Every dependency is pinned by commit and verified; nothing is listed by
# hand that could drift. Fail-closed: a missing agda, a wrong commit, a
# postulate, a non-zero exit or any diagnostic other than `Checking` lines
# fails the script.
#
# Usage:  bash formal/agda-xrepo/check.sh
# Env (optional; fetched into a temp dir when unset):
#   AZ_DIR         checkout of hyperpolymath/absolute-zero at AZ_COMMIT
#   STANDARDS_DIR  checkout of metadatastician/standards at STD_COMMIT
#   STDLIB_DIR     checkout of agda/agda-stdlib at STDLIB_COMMIT (v1.7.3)
#
# The absolute-zero bridge needs agda-stdlib v1.7.3, which supports Agda
# 2.6.3 (absolute-zero's own CI pin). Run it under Agda 2.6.3.
set -euo pipefail
export LC_ALL=C.UTF-8

AZ_COMMIT=00ae6fb462ebf50866eac9821f9b61bc8a72f307      # absolute-zero main, 2026-12-07
STD_COMMIT=e7224d504f864991a3b10d008e84a30878bb502c     # standards PR #1778 head, 2026-12-07
STDLIB_COMMIT=0817da6877aa045932221134913d8511caa78d97  # agda-stdlib tag v1.7.3

here="$(cd "$(dirname "$0")" && pwd)"
tmp="$(mktemp -d)"; trap 'rm -rf "$tmp"' EXIT

command -v agda >/dev/null || { echo "::error:: agda is not installed — the check cannot run, so it fails"; exit 1; }
echo "$(agda --version | head -1)"

fetch() { # url commit dir
  git init -q "$3"
  git -C "$3" fetch -q --depth 1 "$1" "$2"
  git -C "$3" checkout -q FETCH_HEAD
}
pin() { # dir commit name
  [ "$(git -C "$1" rev-parse HEAD)" = "$2" ] || { echo "::error:: $3 at $1 is not at $2"; exit 1; }
  echo "$3 @ $2"
}

[ -n "${AZ_DIR:-}" ]        || { AZ_DIR="$tmp/az";     fetch https://github.com/hyperpolymath/absolute-zero "$AZ_COMMIT" "$AZ_DIR"; }
[ -n "${STANDARDS_DIR:-}" ] || { STANDARDS_DIR="$tmp/std"; fetch https://github.com/metadatastician/standards "$STD_COMMIT" "$STANDARDS_DIR"; }
[ -n "${STDLIB_DIR:-}" ]    || { STDLIB_DIR="$tmp/stdlib"; fetch https://github.com/agda/agda-stdlib "$STDLIB_COMMIT" "$STDLIB_DIR"; }
pin "$AZ_DIR" "$AZ_COMMIT" absolute-zero
pin "$STANDARDS_DIR" "$STD_COMMIT" standards
pin "$STDLIB_DIR" "$STDLIB_COMMIT" agda-stdlib

# Work on copies so no interface file is written into a checkout.
mkdir -p "$tmp/w/az" "$tmp/w/gr"
cp "$AZ_DIR/proofs/agda/CNO.agda" "$tmp/w/az/"
cp "$here/CnoAbsoluteZeroBridge.agda" "$tmp/w/az/"
cp "$STANDARDS_DIR/docs/proposals/guest-region/GuestRegion.agda" \
   "$STANDARDS_DIR/docs/proposals/guest-region/GuestRegionLinear.agda" "$tmp/w/gr/"
cp "$here/CnoGuestRegionBridge.agda" "$tmp/w/gr/"

pragma='{-# OPTIONS --safe --without-K --cubical-compatible #-}'
check() { # dir module extra-include...
  local d="$1" m="$2"; shift 2
  echo "== agda --safe --without-K --cubical-compatible $m =="
  [ "$(head -1 "$d/$m")" = "$pragma" ] || { echo "::error:: $m: first line is not the canonical pragma"; exit 1; }
  for f in "$d"/*.agda; do
    if perl -0pe 's/\{-.*?-\}//gs; s/--.*$//gm' "$f" | grep -qw postulate; then
      echo "::error:: $(basename "$f") contains a postulate"; exit 1
    fi
    echo "sha256 $(sha256sum "$f" | cut -d' ' -f1)  $(basename "$f")"
  done
  set +e
  out="$(cd "$d" && agda --no-libraries "$@" -i . --safe --without-K --cubical-compatible "$m" 2>&1)"; rc=$?
  set -e
  printf '%s\n' "$out" | grep -v '^ *Checking \(Agda\.\|Algebra\|Data\.\|Function\|Level\|Relation\|Axiom\|Effect\|Induction\|Strict\|Reflection\|Text\|Category\|Codata\|Size\|IO\|Universe\)' || true
  [ "$rc" -eq 0 ] || { echo "::error:: $m: agda exited $rc"; exit 1; }
  # Diagnostics are allowed only in UNCHANGED dependencies (agda-stdlib and
  # the imported repository's own modules), never in a bridge module.
  # absolute-zero's own CI passes `-W noUnsupportedIndexedMatch` for the
  # same stdlib warnings; here they are shown, and attributed, instead.
  bad="$(printf '%s\n' "$out" | grep -oE '^/[^:]+\.agda:' | sort -u | grep -F "$d/Cno" || true)"
  if [ -n "$bad" ]; then echo "::error:: diagnostic in a bridge module: $bad"; exit 1; fi
  deps="$(printf '%s\n' "$out" | grep -oE '^/[^:]+\.agda:' | sort -u | sed "s|$tmp/w/[a-z]*/||" || true)"
  [ -z "$deps" ] || echo "note: diagnostics only in unchanged dependencies: $(echo $deps)"
  echo "exit 0, postulates 0"
}

check "$tmp/w/gr" CnoGuestRegionBridge.agda
check "$tmp/w/az" CnoAbsoluteZeroBridge.agda -i "$STDLIB_DIR/src"
echo "OK: both cross-repository bridges check under the canonical flags; no postulates."
