// SPDX-License-Identifier: MPL-2.0
// #900: `f(())` against a declared unit parameter and `k()` on a thunk both
// compile to a module that validates and computes 7 + 5.
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';

const buf = await readFile('./tests/codegen/unit_param_call.wasm');
assert.ok(WebAssembly.validate(buf), 'module validates');
const mod = await WebAssembly.compile(buf);
const imports = {};
for (const imp of WebAssembly.Module.imports(mod)) {
  imports[imp.module] ??= {};
  imports[imp.module][imp.name] = imp.kind === 'function' ? () => 0 : undefined;
}
const inst = await WebAssembly.instantiate(mod, imports);
assert.equal(inst.exports.main(), 12, 'f(()) + g(fn() => 5) = 12');
console.log('test_unit_param_call.mjs OK');
