// SPDX-License-Identifier: MPL-2.0
import * as subject from "./int_div_typed.bun.js";

const expect = (label, got, want) => {
  if (!Object.is(got, want)) throw new Error(`${label}: got ${got}, want ${want}`);
};
expect("struct field", subject.field(), 3);
expect("enum binder", subject.binder(), 3);
expect("tuple part", subject.tuple(), 3);
expect("lambda parameter", subject.lambda(), 4);
expect("truncates toward zero", subject.toward_zero(), -4);
expect("Float field stays Float", subject.float_field(), 3.5);
expect("imported Int division", subject.imported_int(), 4);
expect("imported Float division", subject.imported_float(), 3.5);
expect("Int /=", subject.compound_int(), 4);
expect("Float /=", subject.compound_float(), 4.5);
expect("Int /= on an index", subject.compound_index(), 4);
expect("place with an effect runs once", subject.compound_once(), 41);
expect("Float place with an effect runs once", subject.compound_once_float(), 5.5);
console.log("int_div_typed: ok");
