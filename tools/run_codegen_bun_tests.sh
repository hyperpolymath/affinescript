#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Issue #734 — native Bun-ESM backend acceptance runner.
#
# Fail-late by design: every check runs and is reported, so one red check
# cannot hide the state of the checks behind it. Failures are echoed as
# `::error::` lines so they survive into CI annotations.
set -uo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
TEST_DIR="$ROOT_DIR/tests/codegen-bun"

if [[ -x "$ROOT_DIR/_build/default/bin/main.exe" ]]; then
  COMPILE_CMD=("$ROOT_DIR/_build/default/bin/main.exe" compile)
elif command -v affinescript >/dev/null 2>&1; then
  COMPILE_CMD=(affinescript compile)
else
  COMPILE_CMD=(dune exec affinescript -- compile)
fi

if ! command -v bun >/dev/null 2>&1; then
  echo "::error::Bun is required for the Bun-ESM acceptance tests" >&2
  exit 1
fi

failures=()
# Records a check failure and echoes it as a `::error::` annotation, without
# aborting the script, so later checks still run (fail-late).
fail() {
  failures+=("$1")
  echo "::error::$1" >&2
}

src="$TEST_DIR/host_profile.affine"
out="${src%.affine}.bun.js"

# 1. Compile, then scan the artefact for legacy runtime references.
compiled=1
if ! "${COMPILE_CMD[@]}" "$src" -o "$out" --bun-esm; then
  compiled=0
  fail "compile failed for $(basename "$src")"
elif grep -qi 'deno' "$out"; then
  fail "legacy runtime reference emitted in $(basename "$out")"
  grep -in 'deno' "$out" | head -4 | sed 's/^/    /' >&2
fi

if [ "$compiled" = 1 ]; then
  # 2. The emitted module must be syntactically valid Bun/JS.
  if ! bun --check "$out"; then
    fail "bun --check rejected $(basename "$out")"
  fi

  # 3. Emission must be byte-for-byte reproducible.
  second="$TEST_DIR/reproducibility.bun.js"
  if "${COMPILE_CMD[@]}" "$src" -o "$second" --bun-esm; then
    if ! cmp "$out" "$second"; then
      fail "Bun-ESM emission is not reproducible ($(basename "$out") vs $(basename "$second"))"
    fi
  else
    fail "reproducibility recompile failed for $(basename "$src")"
  fi
fi

# 4. The retired --deno-esm flag must be rejected with its explanation.
removed_log="$TEST_DIR/deno-removed.log"
if "${COMPILE_CMD[@]}" "$src" -o "$out" --deno-esm >"$removed_log" 2>&1; then
  fail "retired --deno-esm compiled successfully"
elif ! grep -q 'Deno-ESM was removed' "$removed_log"; then
  fail "retired --deno-esm rejection lacks 'Deno-ESM was removed'"
fi

# 5. The retired .deno.js output extension must be rejected as E0826.
removed_json="$TEST_DIR/deno-removed.json"
if "${COMPILE_CMD[@]}" "$src" -o "${out%.bun.js}.deno.js" --json >"$removed_json" 2>&1; then
  fail "retired .deno.js output compiled successfully"
else
  grep -q '"code":"E0826"' "$removed_json" ||
    fail "retired .deno.js rejection lacks error code E0826"
  grep -q '"success":false' "$removed_json" ||
    fail "retired .deno.js rejection lacks success:false"
fi

# 6. Native Bun harnesses.
harness_total=0
for js in "$TEST_DIR"/*.harness.mjs; do
  name="$(basename "$js")"
  harness_total=$((harness_total + 1))
  # Each harness imports <stem>.bun.js; compile its subject first (step 1
  # already compiled host_profile).
  subject_src="$TEST_DIR/${name%.harness.mjs}.affine"
  if [ "$subject_src" != "$src" ]; then
    if ! "${COMPILE_CMD[@]}" "$subject_src" -o "${subject_src%.affine}.bun.js" --bun-esm; then
      fail "compile failed for $(basename "$subject_src")"
      continue
    fi
  fi
  if ! (cd "$TEST_DIR" && AFFINESCRIPT_BUN_PROBE=estate bun "$name" alpha beta); then
    fail "bun harness failed: $name"
  fi
done

# 7. Unsupported host operations must not compile.
if "${COMPILE_CMD[@]}" "$TEST_DIR/unsupported_host.affine" \
    -o "$TEST_DIR/unsupported_host.bun.js" --bun-esm; then
  fail "unsupported Bun host operation compiled successfully"
fi

# 8. Two different top-level bindings of one name must not compile (#801):
#    Bun keeps the last of two same-named declarations without complaint, so
#    an emitted collision is a silent wrong call, not a load error.
collision_log="$TEST_DIR/binding_collision.log"
if "${COMPILE_CMD[@]}" "$TEST_DIR/binding_collision.affine" \
    -o "$TEST_DIR/binding_collision.bun.js" --bun-esm >"$collision_log" 2>&1; then
  fail "colliding top-level bindings compiled successfully (#801)"
elif ! grep -q '#801' "$collision_log"; then
  fail "binding_collision refusal lacks its #801 diagnostic"
  sed 's/^/    /' "$collision_log" >&2
fi

# 9. Two modules' different public declarations of one name that reach one
#    program transitively (main -> usea -> a::pick, main -> useb -> b::pick)
#    stay distinct: each is carried under its module-qualified name (#801), so
#    usea calls a::pick and useb calls b::pick. Last-wins used to rebind
#    usea's call to b::pick silently (viaA(1) returned 100, not 2).
collision_log="$TEST_DIR/collision/collision.log"
if ! "${COMPILE_CMD[@]}" "$TEST_DIR/collision/main.affine" \
    -o "$TEST_DIR/collision/main.bun.js" --bun-esm >"$collision_log" 2>&1; then
  fail "transitive same-named public functions did not compile"
  sed 's/^/    /' "$collision_log" >&2
elif ! (cd "$TEST_DIR/collision" && bun both.harness.mjs); then
  fail "transitive same-named public functions were not kept distinct"
fi

# 10. File/argv host surface end to end: compile a tiny file-rewriting CLI and
#     run it under Bun, checking read, write, argv and exit codes. A missing
#     source file must fail loudly (non-zero exit, host message on stderr).
cli_src="$TEST_DIR/host_io_cli.affine"
cli_js="${cli_src%.affine}.bun.js"
if ! "${COMPILE_CMD[@]}" "$cli_src" -o "$cli_js" --bun-esm; then
  fail "compile failed for $(basename "$cli_src")"
else
  io_dir="$(mktemp -d)"
  expect_rc() { # expect_rc WANT WHAT -- ARGS...
    local want="$1" what="$2"; shift 3
    bun "$cli_js" "$@" >"$io_dir/out" 2>"$io_dir/err"
    local got=$?
    [ "$got" = "$want" ] || fail "host_io_cli $what: exit $got, wanted $want"
  }
  printf 'h\xc3\xa9llo' >"$io_dir/src"
  expect_rc 0  "upper (read+write)" -- upper "$io_dir/src" "$io_dir/dst"
  [ "$(cat "$io_dir/dst")" = "$(printf 'H\xc3\x89LLO')" ] ||
    fail "host_io_cli upper: wrong UTF-8 output '$(cat "$io_dir/dst")'"
  expect_rc 0  "try-write ok"        -- put "$io_dir/p" "v1"
  [ "$(cat "$io_dir/p")" = "v1" ] || fail "host_io_cli put: file content wrong"
  expect_rc 3  "try-write failure"   -- put "$io_dir/no-such-dir/p" "v"
  expect_rc 0  "exists (present)"    -- has "$io_dir/p"
  expect_rc 4  "exists (absent)"     -- has "$io_dir/absent"
  expect_rc 64 "no arguments"        --
  expect_rc 64 "unknown command"     -- frobnicate
  expect_rc 0  "argv"                -- argc x y z
  [ "$(cat "$io_dir/out")" = "4" ] || fail "host_io_cli argv: expected 4 args, got '$(cat "$io_dir/out")'"
  expect_rc 1  "missing source throws" -- upper "$io_dir/absent" "$io_dir/dst2"
  grep -q 'ENOENT' "$io_dir/err" || fail "host_io_cli: missing-source error not surfaced on stderr"
  [ ! -e "$io_dir/dst2" ] || fail "host_io_cli: output written despite read failure"
  rm -rf "$io_dir"
fi

if [ "${#failures[@]}" -gt 0 ]; then
  echo ""
  echo "✗ ${#failures[@]} native Bun-ESM check(s) failed:"
  printf '  - %s\n' "${failures[@]}"
  exit 1
fi

echo ""
echo "All native Bun-ESM tests passed ($harness_total harnesses + host_io_cli)."
