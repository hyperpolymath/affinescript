// SPDX-License-Identifier: MPL-2.0
import * as subject from "./json_object_keys.bun.js";
// Reference JCS (RFC 8785): the algorithm the RFC specifies, written with the
// ECMAScript built-ins it is defined by. JSON.stringify gives the string
// escaping (3.2.2.2) and Number::toString (3.2.2.3); the default
// Array.prototype.sort compares UTF-16 code units (3.2.3). It shares no code
// with stdlib/json.affine, so it is an independent oracle.
function byCodeUnits(a, b) {
  if (a < b) return -1;
  if (a > b) return 1;
  return 0;
}
function canonicalize(v) {
  if (v === null || typeof v !== "object") return JSON.stringify(v);
  if (Array.isArray(v)) return "[" + v.map(canonicalize).join(",") + "]";
  return "{" + Object.keys(v).sort(byCodeUnits)
    .map((k) => JSON.stringify(k) + ":" + canonicalize(v[k])).join(",") + "}";
}

const expect = (label, got, want) => {
  const g = JSON.stringify(got), w = JSON.stringify(want);
  if (g !== w) throw new Error(`${label}: got ${g}, want ${w}`);
};
expect("flat object keys in order", subject.keys('{"b":1,"a":2,"c":3}'), ["b", "a", "c"]);
expect("nested object round-trip", subject.roundtrip('{"p":{"q":[1,{"r":null}],"s":"t"},"u":true}'),
  '{"p":{"q":[1,{"r":null}],"s":"t"},"u":true}');
expect("empty object", subject.roundtrip("{}"), "{}");
expect("escaped key", subject.roundtrip('{"a\\"b":1}'), '{"a\\"b":1}');
expect("length of object", subject.len_of('{"x":1,"y":2}'), 2);
expect("length of array is 0", subject.len_of("[1,2]"), 0);
expect("length of scalar is 0", subject.len_of("5"), 0);
expect("key out of range", subject.key_at('{"x":1}', 1), "<none>");
expect("negative index", subject.key_at('{"x":1}', -1), "<none>");
expect("key of non-object", subject.key_at("[1]", 0), "<none>");
expect("own keys only", subject.keys('{"__proto__":1,"constructor":2}'), ["__proto__", "constructor"]);
// stringify must emit valid JSON that reparses to the same value (escape_char
// used to return bare quote, backslash and control characters).
for (const v of ["q\"uote", "back\\slash", "nl\nx", "cr\rtab\t", "bs\bff\f", "c\u0001\u001f", "\u00e9 \u2028", ""]) {
  const src = JSON.stringify({ k: v, [v]: [v] });
  const out = subject.roundtrip(src);
  let back;
  try { back = JSON.parse(out); } catch (e) { throw new Error(`invalid JSON for ${JSON.stringify(v)}: ${out}`); }
  expect(`string escapes ${JSON.stringify(v)}`, canonicalize(back), canonicalize(JSON.parse(src)));
  expect(`JCS bytes ${JSON.stringify(v)}`, out, canonicalize(JSON.parse(src)));
}
// Inherited enumerable keys are not members.
Object.prototype.inheritedProbe = 1;
try { expect("inherited key excluded", subject.keys('{"a":1}'), ["a"]); }
finally { delete Object.prototype.inheritedProbe; }
// JSON has no Infinity: a number that parsed to one does not convert.
expect("non-finite member", subject.roundtrip('{"n":1e400}'), "<none>");
expect("non-finite element", subject.roundtrip("[1e400]"), "<none>");
expect("finite exponent", subject.roundtrip("[1e3]"), "[1000]");
// A key read agrees with the live object: after a member is deleted mid-walk,
// an index past the current keys is None, not the deleted name.
{
  const live = { a: 1, b: 2 };
  expect("live key 0", subject.key_of(live, 0), "a");
  delete live.b;
  expect("deleted key not served", subject.key_of(live, 1), "<none>");
  live.c = 3;
  expect("added key served", subject.key_of(live, 1), "c");
}
console.log("json_object_keys: ok");
