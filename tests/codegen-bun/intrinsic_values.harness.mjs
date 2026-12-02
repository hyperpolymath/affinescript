// SPDX-License-Identifier: MPL-2.0
import * as subject from "./intrinsic_values.bun.js";

const expect = (label, got, want) => {
  if (got !== want) throw new Error(`${label}: got ${JSON.stringify(got)}, want ${JSON.stringify(want)}`);
};
expect("len passed as a value", subject.length_via_value("abcd"), 4);
expect("to_uppercase passed as a value", subject.upper_via_value("ab"), "AB");
expect("trim bound with let", subject.trim_via_let("  x "), "x");
expect("string_sub bound with let", subject.sub_via_let("abcd"), "bc");
expect("string_find bound with let", subject.find_via_let("abcd"), 2);
expect("int_to_string bound with let", subject.show_int_via_let(42), "42");
console.log("intrinsic_values: ok");
