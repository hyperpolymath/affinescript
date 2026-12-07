(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #900: a zero-argument call [f()] calls only a function with no
    parameters (owner ruling: the arity rule, option A).

    The type checker used to accept [f()] against [fn f(u: ())] as an
    implicit [()], which no later pass knew about. The borrow checker
    crashed ([List.fold_left2]), the interpreter raised "Argument count
    mismatch", and the wasm backend emitted a module that does not
    validate. A declared [()] parameter is now passed explicitly as
    [f(())]. A [() -> T] thunk (a zero-parameter lambda) is still invoked
    as [k()].

    [check] is the same pipeline as `affinescript check` (see
    test_let_move_880.ml). [eval_result] runs the interpreter and reads the
    [result] constant. The wasm side is tests/codegen/unit_param_call.affine
    with its harness. *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let expect_type_error name src =
  match check src with
  | Test_let_move_880.Type_error msg ->
    if not (Test_e2e.contains_str "expects 1 arguments, got 0" msg) then
      Alcotest.failf "%s: expected an arity error, got %s" name msg
  | v -> Alcotest.failf "%s: expected a type error, got %s" name (show v)

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let eval_result name src expected =
  let prog = Parse_driver.parse_string ~file:"<900>" src in
  match Interp.eval_program prog with
  | Error e -> Alcotest.failf "%s: interpreter: %s" name (Value.show_eval_error e)
  | Ok env ->
    (match Value.lookup_env "result" env with
     | Ok (Value.VInt n) -> Alcotest.(check int) name expected n
     | Ok v -> Alcotest.failf "%s: result is %s" name (Value.show_value v)
     | Error e -> Alcotest.failf "%s: %s" name (Value.show_eval_error e))

let explicit_unit =
  "module P;\nfn f(u: ()) -> Int { 7 }\nfn main() -> Int { f(()) }\n\
   const result: Int = main();\n"

let thunk =
  "module P;\nfn g(k: () -> Int) -> Int { k() }\n\
   fn main() -> Int { g(fn() => 5) }\nconst result: Int = main();\n"

let tests = [
  (* ---- the crash: now an arity error ---- *)
  Alcotest.test_case "f() against a declared unit parameter is an arity error" `Quick
    (fun () ->
      expect_type_error "backward"
        "module P;\nfn f(u: ()) -> Int { 7 }\nfn main() -> Int { f() }\n");
  Alcotest.test_case "the same for a forward call" `Quick (fun () ->
    expect_type_error "forward"
      "module P;\nfn main() -> Int { f() }\nfn f(u: ()) -> Int { 7 }\n");
  Alcotest.test_case "the same for an extern fn" `Quick (fun () ->
    expect_type_error "extern"
      "module P;\nextern fn f(u: ()) -> Int;\nfn main() -> Int { f() }\n");
  (* ---- controls ---- *)
  Alcotest.test_case "control: f(()) checks and evaluates" `Quick (fun () ->
    expect_passed "explicit" explicit_unit;
    eval_result "explicit" explicit_unit 7);
  Alcotest.test_case "control: a zero-parameter function is called with ()" `Quick
    (fun () ->
      let src = "module P;\nfn z() -> Int { 4 }\nfn main() -> Int { z() }\n\
                 const result: Int = main();\n" in
      expect_passed "zero" src;
      eval_result "zero" src 4);
  Alcotest.test_case "control: a () -> T thunk is invoked as k()" `Quick (fun () ->
    expect_passed "thunk" thunk;
    eval_result "thunk" thunk 5);
  Alcotest.test_case "control: a local thunk shadowing a unit-parameter function" `Quick
    (fun () ->
      let src = "module P;\nfn f(u: ()) -> Int { 7 }\n\
                 fn main() -> Int { let f = fn() => 3; f() }\n\
                 const result: Int = main();\n" in
      expect_passed "shadow" src;
      eval_result "shadow" src 3);
]
