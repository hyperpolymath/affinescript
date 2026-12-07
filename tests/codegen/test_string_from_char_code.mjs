// SPDX-License-Identifier: MPL-2.0
//
// PHASE-F string-wall slice 2 — executable wasm-vs-interp parity check for
// string_from_char_code (the write-side of the [len][utf8] ABI).
//
// The fixture string_from_char_code.affine builds one-scalar strings (#831,
// ADR-0029: the scalar n, 1..4 UTF-8 octets; a non-scalar traps) and reads
// them back, returning one packed Int derived from the interp oracle:
//
//   a      = scca(sfcc(65), 0)       = 65
//   z      = scca(sfcc(90), 0)       = 90
//   two    = scca(sfcc(321), 0)      = 321     (U+0141; no masking)
//   astral = scca(sfcc(129436), 0)   = 129436  (U+1F99C)
//   len    = string_length(sfcc(0))  = 1
//   alen   = string_length(sfcc(129436)) = 1   (one scalar)
//   octets = utf8_byte_length(sfcc(129436)) = 4
//   oob    = scca(sfcc(65), 1)       = -1
//
//   packed = a + z*256 + two*65536   = 21060161
//   total  = packed + astral + len + alen + octets - oob = 21189604
//
// Equality of the wasm result with this oracle value is the parity gate;
// the same constants are pinned interp-side in test/test_e2e.ml
// (E2E String-wall slice 2).
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';

const buf = await readFile('./tests/codegen/string_from_char_code.wasm');

// The fixture performs no I/O; fd_write is declared defensively and never
// called, so a no-op stub suffices for instantiation.
const imports = { wasi_snapshot_preview1: { fd_write: () => 0 } };

const inst = (await WebAssembly.instantiate(buf, imports)).instance;
const result = inst.exports.main();

const a = 65, z = 90, two = 321, astral = 129436, len = 1, alen = 1, octets = 4, oob = -1;
const expected = a + z * 256 + two * 65536 + astral + len + alen + octets - oob; // 21189604

assert.equal(
  result,
  expected,
  `string_from_char_code parity: wasm main()=${result}, oracle=${expected}`
);
console.log('test_string_from_char_code.mjs OK');
