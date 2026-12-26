// SPDX-License-Identifier: MPL-2.0
// The scalar-view cache keeps alternating scans linear. With a one-entry
// cache, same_at on two 20000-scalar strings rebuilds a 20000-entry view on
// each of its 40000 index calls (about 8e8 steps); with the cache it is a few
// milliseconds. The bound below is far from both, so load does not flake it.
import * as subject from "./scalar_view_alternating.bun.js";

const expect = (label, got, want) => {
  if (got !== want) throw new Error(`${label}: got ${JSON.stringify(got)}, want ${JSON.stringify(want)}`);
};
const n = 20000;
// "é" and an astral scalar, so UTF-16 offsets differ from scalar indexes.
const a = "aé😀b".repeat(n / 4);
const b = "aé😀c".repeat(n / 4);
const c = "xé😀b".repeat(n / 4);

let t = performance.now();
expect("same_at counts matching scalars", subject.same_at(a, b), (n / 4) * 3);
const two = performance.now() - t;
t = performance.now();
expect("all_three counts matching scalars", subject.all_three(a, b, c), (n / 4) * 2);
const three = performance.now() - t;
for (const [label, ms] of [["two strings", two], ["three strings", three]]) {
  if (ms > 3000) throw new Error(`${label}: alternating scan took ${ms.toFixed(0)} ms; the scalar-view cache is not holding`);
}
console.log(`scalar_view_alternating: ok (${two.toFixed(0)} ms, ${three.toFixed(0)} ms)`);
