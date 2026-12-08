(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #898: unification lowers type-variable levels (Rémy).

    [Unify.unify] bound a variable with [r := Link t] and never lowered the
    levels of the variables in [t]. A variable created inside a [let] and
    unified with one still in the environment (here a lambda parameter)
    kept its deep level, and [Typecheck.generalize] quantified it. The
    let-bound value became polymorphic in a type its scope had fixed: in
    the first case below `g(1) : Int` returned the Bool `y`, `check`
    passed, and `eval` failed with a runtime type mismatch on `n + 1`.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let expect_type_error name src =
  match check src with
  | Test_let_move_880.Type_error _ -> ()
  | v -> Alcotest.failf "%s: expected a type error, got %s" name (show v)

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let tests = [
  (* ---- the hole ---- *)
  Alcotest.test_case "a let-bound closure is not generalised over a captured parameter's type"
    `Quick (fun () ->
      expect_type_error "capture"
        "module P;\nfn main() -> Int {\n  let f = |y| {\n\
         \    let g = |z| { if true { y } else { z } };\n\
         \    let n: Int = g(1);\n    n + 1\n  };\n  f(true)\n}\n");
  Alcotest.test_case "the captured type cannot be used at two types" `Quick (fun () ->
    expect_type_error "two types"
      "module P;\nfn main() -> Int {\n  let f = |y| {\n\
       \    let g = |z| { if true { y } else { z } };\n\
       \    let a = g(1);\n    let b = g(true);\n    0\n  };\n  f(5)\n}\n");
  Alcotest.test_case "an equality with a captured parameter fixes its type" `Quick (fun () ->
    expect_type_error "eq"
      "module P;\nfn main() -> Int {\n  let f = |y| {\n\
       \    let g = |u| { if y == u { 1 } else { 0 } };\n\
       \    g(1) + g(true)\n  };\n  f(2)\n}\n");
  (* ---- controls: generalisation that is sound is kept ---- *)
  Alcotest.test_case "control: a let-bound identity closure is polymorphic" `Quick (fun () ->
    expect_passed "let id"
      "module P;\nfn main() -> Int {\n  let id = |x| x;\n\
       \  let a = id(1);\n  let b = id(true);\n  a\n}\n");
  Alcotest.test_case "control: a generic function using == stays generic" `Quick (fun () ->
    expect_passed "eq generic"
      "module P;\nfn eq<T>(a: T, b: T) -> Bool { a == b }\n\
       fn main() -> Int { if eq(1, 2) { 0 } else { if eq(\"a\", \"b\") { 1 } else { 2 } } }\n");
  Alcotest.test_case "control: a generic function destructuring a tuple stays generic" `Quick
    (fun () ->
      expect_passed "tuple generic"
        "module P;\nfn first<A, B>(p: (A, B)) -> A { let (a, b) = p; a }\n\
         fn main() -> Int { let x = first((1, true)); let s = first((\"s\", 2)); x }\n");
  Alcotest.test_case "control: a closure capturing a generic parameter" `Quick (fun () ->
    expect_passed "capture generic"
      "module P;\nfn wrap<T>(x: T) -> T { let k = |u| x; k(0) }\n\
       fn main() -> Int { let a = wrap(1); let b = wrap(true); a }\n");
  Alcotest.test_case "control: the captured type used at one type" `Quick (fun () ->
    expect_passed "one type"
      "module P;\nfn main() -> Int {\n  let f = |y| {\n\
       \    let g = |z| { if true { y } else { z } };\n    g(1)\n  };\n  f(5)\n}\n");
  Alcotest.test_case "control: a thunk passed through a generic function" `Quick (fun () ->
    (* level lowering walks the thunk's parameter type (#903 TNullary) *)
    expect_passed "generic thunk"
      "module P;\nfn id<T>(x: T) -> T { x }\n\
       fn main() -> Int { let k = id(fn() => 5); k() }\n");
]
