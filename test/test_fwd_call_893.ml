(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #893: a call to a function declared later in the module is checked
    against that function's signature.

    [check_program] binds each function to a fresh placeholder before
    checking bodies, so forward and mutual references resolve. A forward call
    unified only with that placeholder, and [check_fn_decl] then bound the
    real scheme without ever comparing the two: `f(1)` against
    `fn f(x: String)` declared later passed `check`.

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
  Alcotest.test_case "forward call with a wrong argument type is rejected" `Quick
    (fun () ->
      expect_type_error "arg"
        "module P;\nfn main() -> Int { let s = f(1); 0 }\n\
         fn f(x: String) -> String { x }\n");
  Alcotest.test_case "forward call with a wrong result type is rejected" `Quick
    (fun () ->
      expect_type_error "ret"
        "module P;\nfn main() -> Int { f(1) }\nfn f(x: Int) -> String { \"a\" }\n");
  Alcotest.test_case "forward call with a wrong arity is a type error" `Quick
    (fun () ->
      expect_type_error "arity"
        "module P;\nfn main() -> Int { f(1, 2) }\nfn f(x: Int) -> Int { x }\n");
  (* ---- controls ---- *)
  Alcotest.test_case "control: backward call with a wrong argument is rejected" `Quick
    (fun () ->
      expect_type_error "bwd"
        "module P;\nfn f(x: String) -> String { x }\n\
         fn main() -> Int { let s = f(1); 0 }\n");
  Alcotest.test_case "control: a correct forward call" `Quick (fun () ->
    expect_passed "fwd ok"
      "module P;\nfn main() -> Int { f(1) }\nfn f(x: Int) -> Int { x + 1 }\n");
  Alcotest.test_case "control: mutual recursion" `Quick (fun () ->
    expect_passed "mutual"
      "module P;\n\
       fn even(n: Int) -> Bool { if n == 0 { true } else { odd(n - 1) } }\n\
       fn odd(n: Int) -> Bool { if n == 0 { false } else { even(n - 1) } }\n\
       fn main() -> Int { if even(4) { 1 } else { 0 } }\n");
  Alcotest.test_case "control: self recursion" `Quick (fun () ->
    expect_passed "self"
      "module P;\nfn f(n: Int) -> Int { if n == 0 { 0 } else { f(n - 1) } }\n\
       fn main() -> Int { f(3) }\n");
  Alcotest.test_case "control: a forward call to a generic function" `Quick (fun () ->
    expect_passed "generic"
      "module P;\nfn main() -> Int { id(1) }\nfn id<T>(x: T) -> T { x }\n");
  Alcotest.test_case "forward call to a function without a return annotation is checked"
    `Quick (fun () ->
      expect_type_error "unannotated"
        "module P;\nfn main() -> Int { let s = f(1); 0 }\nfn f(x: String) = x;\n");
  Alcotest.test_case "control: two forward calls to a generic function at two types"
    `Quick (fun () ->
      expect_passed "generic twice"
        "module P;\nfn main() -> Int { let a = id(1); let b = id(true); a }\n\
         fn id<T>(x: T) -> T { x }\n");
  Alcotest.test_case "control: a generic calling a later generic stays polymorphic"
    `Quick (fun () ->
      expect_passed "wrap"
        "module P;\nfn wrap<T>(x: T) -> T { id(x) }\nfn id<T>(x: T) -> T { x }\n\
         fn main() -> Int { let a = wrap(1); let b = wrap(true); a }\n");
  Alcotest.test_case "control: forward calls to @linear and @erased parameters" `Quick
    (fun () ->
      expect_passed "linear"
        "module P;\nfn main() -> Int { f(1) + g(2) }\n\
         fn f(@linear x: Int) -> Int { x }\nfn g(@erased x: Int) -> Int { 0 }\n");
  Alcotest.test_case "control: an impl method sharing a later function's name" `Quick
    (fun () ->
      expect_passed "impl"
        "module P;\nfn main() -> Int { f(1) }\n\
         impl Int { fn f(x: String) -> String { x } }\nfn f(x: Int) -> Int { x }\n");
  Alcotest.test_case "unannotated generic caller of a later unannotated function is checked"
    `Quick (fun () ->
      expect_type_error "unannotated chain"
        "module P;\nfn wrap<T>(x: T) = id(x);\n\
         fn main() -> Int { let b = wrap(true); 0 }\nfn id(x: Int) = x;\n");
  Alcotest.test_case "control: an unannotated generic calling a later one stays polymorphic"
    `Quick (fun () ->
      expect_passed "unannotated wrap"
        "module P;\nfn wrap<T>(x: T) = id(x);\nfn id<T>(x: T) = x;\n\
         fn main() -> Int { let a = wrap(1); let b = wrap(true); a }\n");
  Alcotest.test_case "control: mutually recursive unannotated functions" `Quick (fun () ->
    expect_passed "mutual unannotated"
      "module P;\nfn main() -> Int { if even(4) { 1 } else { 0 } }\n\
       fn even(n: Int) = if n == 0 { true } else { odd(n - 1) };\n\
       fn odd(n: Int) = if n == 0 { false } else { even(n - 1) };\n");
]
