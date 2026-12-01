// SPDX-License-Identifier: MPL-2.0
import * as subject from "./let_rebind.bun.js";

const expect = (label, got, want) => {
  if (got !== want) throw new Error(`${label}: got ${JSON.stringify(got)}, want ${JSON.stringify(want)}`);
};
expect("let rebinds a parameter", subject.param_rebind(1), 20);
expect("nested let reads the outer binding", subject.nested(1), 3);
expect("nested let reads an outer callable of its own name", subject.outer_fn("ab"), 42);
expect("Int-returning lambda parameter divides as Int", subject.lambda_int("x"), 2);
expect("mutable rebind of a parameter", subject.mut_rebind(1), 6);
expect("destructuring rebind", subject.tuple_rebind(1), 203);
expect("lambda parameter shadows a renamed binding", subject.lambda_shadows_renamed(1), 32);
console.log("let_rebind: ok");
