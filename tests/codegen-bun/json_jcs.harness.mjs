// SPDX-License-Identifier: MPL-2.0
import * as subject from "./json_jcs.bun.js";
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
  if (got !== want) throw new Error(`${label}: got ${JSON.stringify(got)}, want ${JSON.stringify(want)}`);
};
const agree = (label, src) => expect(label, subject.canon(src), canonicalize(JSON.parse(src)));

// RFC 8785 3.2.3: the sorting example (the RFC's own expected order).
expect("RFC 8785 3.2.3 order",
  subject.canon('{"\\u20ac":"Euro Sign","\\r":"Carriage Return","\\ufb33":"Hebrew Letter Dalet With Dagesh","1":"One","\\ud83d\\ude00":"Emoji: Grinning Face","\\u0080":"Control","\\u00f6":"Latin Small Letter O With Diaeresis"}'),
  '{"\\r":"Carriage Return","1":"One","\u0080":"Control","\u00f6":"Latin Small Letter O With Diaeresis","\u20ac":"Euro Sign","\ud83d\ude00":"Emoji: Grinning Face","\ufb33":"Hebrew Letter Dalet With Dagesh"}');
// The vectors that pin lib/jcs.ml (test/test_jcs.ml), as JSON text.
expect("RFC 8785 numbers + escaping",
  subject.canon('{"numbers":[333333333.33333329,1E30,4.50,2e-3,0.000000000000000000000000001],"string":"\\u20ac$\\u000F\\u000aA\'\\u0042\\u0022\\u005c\\\\\\"\\/","literals":[null,true,false]}'),
  '{"literals":[null,true,false],"numbers":[333333333.3333333,1e+30,4.5,0.002,1e-27],"string":"\u20ac$\\u000f\\nA\'B\\"\\\\\\\\\\"/"}');
expect("ES6 number placement",
  subject.canon("[0,-0,1e21,1e20,1e-7,1e-6,5e-324,1.7976931348623157e308,123456789012345680000,-2.5,0.1]"),
  "[0,0,1e+21,100000000000000000000,1e-7,0.000001,5e-324,1.7976931348623157e+308,123456789012345680000,-2.5,0.1]");
expect("astral key before U+E000",
  subject.canon('{"astral":1,"\\ud83d\\ude00":2,"\\ufffd":3,"\\ue000":4}'),
  '{"astral":1,"\ud83d\ude00":2,"\ue000":4,"\ufffd":3}');
agree("nested reshaping", '{"nested":{"k2":[true,"x"],"k1":{"z":1,"y":[null]}}}');
agree("integral beyond 2^53 is a double", "[9007199254740993, -1e300, 1e300]");

// compare_keys is UTF-16 order, the order Array.prototype.sort uses.
const keys = ["", "a", "A", "aa", "b", "\u0080", "\u00f6", "\u20ac", "\ud83d\ude00", "\ue000", "\ufb33", "\ufffd", "\uffff", "\u{10000}", "\u{10ffff}", "\r", "1"];
for (const a of keys) for (const b of keys) {
  const want = byCodeUnits(a, b);
  expect(`compare_keys(${JSON.stringify(a)}, ${JSON.stringify(b)})`, subject.cmp(a, b), want);
}

// Seeded random documents: the bytes must equal the reference.
let seed = 0x9e3779b9;
const rnd = () => { seed ^= seed << 13; seed ^= seed >>> 17; seed ^= seed << 5; return (seed >>> 0) / 4294967296; };
const pick = (xs) => xs[Math.floor(rnd() * xs.length)];
const chars = ["a", "Z", "0", " ", "\"", "\\", "/", "\n", "\t", "\u0000", "\u001f", "\u007f", "\u0080", "\u00e9", "\u2028", "\ud7ff", "\ue000", "\ufffd", "\u{1f600}", "\u{10000}", "\u{10fffd}"];
const str = () => { let s = ""; const n = Math.floor(rnd() * 6); for (let i = 0; i < n; i++) { s += pick(chars); } return s; };
const num = () => pick([
  () => Math.floor(rnd() * 2000) - 1000,
  () => (rnd() - 0.5) * 10 ** Math.floor(rnd() * 40 - 20),
  () => pick([0, -0, 1e21, 1e-7, 5e-324, Number.MAX_VALUE, Number.MAX_SAFE_INTEGER, -Number.MAX_SAFE_INTEGER, 2 ** 60]),
])();
const value = (depth) => {
  const k = depth > 3 ? Math.floor(rnd() * 4) : Math.floor(rnd() * 6);
  if (k === 0) return pick([null, true, false]);
  if (k === 1) return num();
  if (k === 2 || k === 3) return str();
  if (k === 4) return Array.from({ length: Math.floor(rnd() * 4) }, () => value(depth + 1));
  const o = {};
  for (let i = Math.floor(rnd() * 5); i > 0; i--) o[str()] = value(depth + 1);
  return o;
};
for (let i = 0; i < 2000; i++) {
  const v = value(0);
  const src = JSON.stringify(v);
  expect(`random #${i} ${src}`, subject.canon(src), canonicalize(v));
}

// Rejections: no value is ever built that has no canonical text.
const bad = (label, got, prefix) => {
  if (!got.startsWith("!" + prefix)) throw new Error(`${label}: got ${JSON.stringify(got)}, want an error starting ${prefix}`);
};
bad("lone surrogate string", subject.canon('["\\ud800"]'), "text is not");
bad("lone surrogate key", subject.canon('{"\\udc00":1}'), "text is not");
bad("number parsed to Infinity", subject.canon("[1e400]"), "NaN and Infinity");
bad("encode_string lone surrogate", subject.string_text("a\ud800"), "text is not");
bad("encode_float NaN", subject.float_text(Number.NaN), "NaN and Infinity");
bad("encode_float Infinity", subject.float_text(-Infinity), "NaN and Infinity");
bad("encode_int 2^53", subject.int_text(2 ** 53), "integer ");
bad("encode_int -2^53", subject.int_text(-(2 ** 53)), "integer ");
bad("duplicate key", subject.object2("k", "k"), "duplicate object key \"k\"");
bad("ill-formed key", subject.nested_key("\udfff"), "text is not");
expect("encode_int max", subject.int_text(Number.MAX_SAFE_INTEGER), "9007199254740991");
expect("encode_int min", subject.int_text(-Number.MAX_SAFE_INTEGER), "-9007199254740991");
expect("encode_float -0", subject.float_text(-0), "0");
expect("encode_object sorts", subject.object2("b", "a"), '{"a":null,"b":null}');
expect("encode_string escapes", subject.string_text("\u0001\"\\\u2028"), '"\\u0001\\"\\\\\u2028"');
expect("not JSON", subject.canon("{"), "?");
// Noncharacters (RFC 7493 2.1) are refused in strings and keys, from every
// entry point; their neighbours are not.
for (const c of ["\ufdd0", "\ufdef", "\ufffe", "\uffff", "\u{1fffe}", "\u{1ffff}", "\u{10fffe}", "\u{10ffff}"]) {
  const cp = c.codePointAt(0);
  bad(`string U+${cp.toString(16)}`, subject.string_text("x" + c), "text holds the Unicode noncharacter at code point " + cp);
  bad(`key U+${cp.toString(16)}`, subject.nested_key(c), "text holds the Unicode noncharacter");
  bad(`parsed U+${cp.toString(16)}`, subject.canon(JSON.stringify([c])), "text holds the Unicode noncharacter");
}
for (const c of ["\ufdcf", "\ufdf0", "\ufffd", "\u{1fffd}", "\u{20000}", "\u{10fffd}"]) {
  expect(`neighbour U+${c.codePointAt(0).toString(16)}`, subject.string_text(c), JSON.stringify(c));
}
// A Json is a value: mutating an array the caller holds does not change it.
expect("mutate the encoder input", subject.after_input_mutation(), '{"a":null}');
expect("mutate the decoded members", subject.after_decode_mutation(), '{"a":null,"b":null}');
console.log("json_jcs: ok");
