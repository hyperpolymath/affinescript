// SPDX-License-Identifier: MPL-2.0
//
// #848: a write to a `mut` parameter must reach the caller's variable on
// core-WASM. Before the fix every caller saw its old value (early() was 5).
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';

const mod = await WebAssembly.compile(
  await readFile('./tests/codegen/mut_param_writeback.wasm'));
const imports = {};
for (const i of WebAssembly.Module.imports(mod)) {
  if (i.kind !== 'function') continue;
  imports[i.module] ??= {};
  imports[i.module][i.name] = () => 0;
}
const { exports: e } = await WebAssembly.instantiate(mod, imports);

const want = {
  early: 100,       // write, then explicit `return`
  twice: 706,       // x: 5 -> 6 -> 7; y = 6
  clamp_high: 101,  // write-back on the early `return` path
  clamp_low: 60,    // write-back at the fall-through end
  float_param: 4.5, // an f64 write-back global
  swapped: 21,      // two `mut` params, each to its own argument
  rvalue_arg: 42,   // an rvalue argument: nothing to write back
};
for (const [name, value] of Object.entries(want)) {
  const got = e[name]();
  assert.equal(got, value, `mut_param_writeback: ${name}()=${got}, want ${value}`);
}
console.log('test_mut_param_writeback.mjs OK');
