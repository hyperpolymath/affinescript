// SPDX-License-Identifier: MPL-2.0
import * as subject from "./float_literals.bun.js";

const expect = (label, got, want) => {
  if (!Object.is(got, want)) throw new Error(`${label}: got ${got}, want ${want}`);
};
expect("2^53 - 1", subject.max_safe(), 9007199254740991);
expect("13 significant digits", subject.twelve_plus(), 0.1234567890123);
expect("smallest subnormal", subject.tiny(), 5e-324);
expect("largest double", subject.largest(), 1.7976931348623157e308);
console.log("float_literals: ok");
