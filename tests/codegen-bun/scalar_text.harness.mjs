// SPDX-License-Identifier: MPL-2.0
// scalar_text on Bun-ESM: a lone surrogate from the host gives None (no
// throw), well-formed text gives Some and survives the round trip.
import * as subject from "./scalar_text.bun.js";

const expect = (label, got, want) => {
  if (got !== want) throw new Error(`${label}: got ${JSON.stringify(got)}, want ${JSON.stringify(want)}`);
};
expect("empty", subject.checked_len(""), 0);
expect("ASCII", subject.checked_len("abc"), 3);
expect("Latin-1, BMP, astral (scalars, not UTF-16 units)", subject.checked_len("aé中😀"), 4);
expect("lone high surrogate", subject.checked_len("a\ud800b"), -1);
expect("lone low surrogate", subject.checked_len("\udc00"), -1);
expect("high surrogate at the end", subject.checked_len("ab\ud83d"), -1);
expect("reversed pair", subject.checked_len("\ude00\ud83d"), -1);
expect("round trip", subject.round_trip("aé中😀"), "aé中😀");
expect("round trip refuses", subject.round_trip("x\ud800"), "");
console.log("scalar_text: ok");
