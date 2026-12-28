// SPDX-License-Identifier: MPL-2.0
// #927: an opaque enum compiles and matches like a plain enum in its module.
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';

const buf = await readFile('./tests/codegen/opaque_enum.wasm');
const imports = { wasi_snapshot_preview1: { fd_write: () => 0 } };
const inst = (await WebAssembly.instantiate(buf, imports)).instance;

const r = inst.exports.main();
assert.equal(r, 7123, `(0 + 7) * 1000 + 1 * 100 + 2 * 10 + 3 should be 7123, got ${r}`);
console.log('test_opaque_enum.mjs OK');
