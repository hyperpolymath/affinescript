#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# OCaml 4.14.2 for the macOS release builds, without Homebrew.
# ocaml/setup-ocaml installs darcs and mercurial through Homebrew on macOS. On
# Intel, Homebrew ships no prebuilt packages any more, so it compiled them (and
# GHC) until the job ran out of time. This build needs neither, so fetch a
# pinned opam binary instead. Like tools/ci/setup-ocaml.sh, it leaves a local
# opam switch in the current directory.
#   usage: tools/release/setup-ocaml-macos.sh     (from the repo root, on a runner)
set -euo pipefail
OPAM_VERSION=2.6.1
# SHA-256 of the release binaries, computed 2026-12-25; the same files matched
# the SHA-512 values in https://opam.ocaml.org/install.sh.
case "$(uname -m)" in
  x86_64) arch=x86_64 sha=c5bb19c813ae9a4317b5ff2845ba52a51c96648c08faa0ecc14900fb61b198c7 ;;
  arm64) arch=arm64 sha=3e7f67bda3ba0bf72f597917b17dc337ed5a1bd48224df8b747bb35ce05c569e ;;
  *) echo "FAIL: no pinned opam for $(uname -m)" >&2; exit 1 ;;
esac
bin="${RUNNER_TEMP:?}/opam-bin"
mkdir -p "$bin"
curl --proto '=https' --proto-redir '=https' --tlsv1.2 -fsSL --retry 3 -o "$bin/opam" \
  "https://github.com/ocaml/opam/releases/download/$OPAM_VERSION/opam-$OPAM_VERSION-$arch-macos"
echo "$sha  $bin/opam" | shasum -a 256 -c -
chmod +x "$bin/opam"
echo "$bin" >>"${GITHUB_PATH:?}"
export PATH="$bin:$PATH"
opam init --bare --disable-sandboxing --no-setup --yes
opam switch create . ocaml-base-compiler.4.14.2 --no-install --yes
