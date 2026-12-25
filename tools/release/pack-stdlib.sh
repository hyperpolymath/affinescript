#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Pack the standard library that belongs to a release binary (ADR-019 amendment).
# Deterministic for one GNU tar/gzip: fixed order, owners and times.
#   usage: tools/release/pack-stdlib.sh OUT.tar.gz     (from the repo root, GNU tar)
set -euo pipefail
[[ $# -eq 1 ]] || { echo "usage: pack-stdlib.sh OUT.tar.gz" >&2; exit 2; }
[[ -f stdlib/prelude.affine ]] || { echo "FAIL: run from the repository root" >&2; exit 1; }
tar --sort=name --mtime='@0' --owner=0 --group=0 --numeric-owner --format=gnu \
  -cf - stdlib LICENSE LICENSES | gzip -n -9 >"$1"
