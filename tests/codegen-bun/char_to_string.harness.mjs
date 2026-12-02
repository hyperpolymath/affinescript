// SPDX-License-Identifier: MPL-2.0
import * as subject from "./char_to_string.bun.js";

const expect = (label, got, want) => {
  if (got !== want) throw new Error(`${label}: got ${JSON.stringify(got)}, want ${JSON.stringify(want)}`);
};
expect("ASCII", subject.one(65), "A");
expect("Latin-1 above 127", subject.one(233), "é");
expect("above 255 (string_from_char_code would truncate)", subject.one(0x4e2d), "中");
expect("astral code point", subject.one(0x1f600), "😀");
expect("concatenation", subject.spell(104, 105, 33), "hi!");
console.log("char_to_string: ok");
