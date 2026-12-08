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

(** A module [unitm] on the loader path, for the import cases. *)
let with_unitm (k : string -> 'a) : 'a =
  let dir = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "affine900_%d" (Unix.getpid ())) in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let oc = open_out (Filename.concat dir "unitm.affine") in
  output_string oc
    "module unitm;\npub fn f(u: ()) -> Int { 7 }\npub fn z() -> Int { 4 }\n";
  close_out oc;
  k dir

let check_with_imports (src : string) : (unit, string) result =
  with_unitm (fun dir ->
    let prog = Parse_driver.parse_string ~file:"<900-import>" src in
    let config =
      { (Module_loader.default_config ()) with current_dir = dir; search_paths = [ dir ] }
    in
    let loader = Module_loader.create config in
    match Resolve.resolve_program_with_loader prog loader with
    | Error (e, _) -> Error ("resolve: " ^ Resolve.show_resolve_error e)
    | Ok (rctx, tctx) ->
      (match Typecheck.check_program ~import_types:tctx.Typecheck.name_types
               rctx.symbols prog with
       | Ok _ -> Ok ()
       | Error e -> Error (Typecheck.format_type_error e)))

let import_type_error name src =
  match check_with_imports src with
  | Error msg when Test_e2e.contains_str "expects 1 arguments, got 0" msg -> ()
  | Error msg -> Alcotest.failf "%s: expected an arity error, got %s" name msg
  | Ok () -> Alcotest.failf "%s: expected an arity error, got Ok" name

let import_passed name src =
  match check_with_imports src with
  | Ok () -> ()
  | Error msg -> Alcotest.failf "%s: must be accepted, got %s" name msg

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
  Alcotest.test_case "a recursive f() inside f is held to the arity" `Quick (fun () ->
    expect_type_error "recursive"
      "module P;\nfn f(u: ()) -> Int { f() }\nfn main() -> Int { f(()) }\n");
  Alcotest.test_case "control: a local of another arity shadowing a top-level function"
    `Quick (fun () ->
      let src = "module P;\nfn f(u: ()) -> Int { 0 }\n\
                 fn main() -> Int { let f = fn(a: Int, b: Int) => a + b; f(1, 2) }\n\
                 const result: Int = main();\n" in
      expect_passed "shadow2" src;
      eval_result "shadow2" src 3);
  Alcotest.test_case "an imported unit-parameter function is held to the arity" `Quick
    (fun () ->
      List.iter (fun (name, src) -> import_type_error name src) [
        ("named", "module P;\nuse unitm::{f};\nfn main() -> Int { f() }\n");
        ("aliased", "module P;\nuse unitm::{f as g};\nfn main() -> Int { g() }\n");
        ("glob", "module P;\nuse unitm::*;\nfn main() -> Int { f() }\n") ]);
  Alcotest.test_case "control: imported f(()) and a zero-parameter z()" `Quick (fun () ->
    import_passed "explicit" "module P;\nuse unitm::{f};\nfn main() -> Int { f(()) }\n";
    import_passed "zero" "module P;\nuse unitm::{z};\nfn main() -> Int { z() }\n");
  Alcotest.test_case "a partial application still moves an own argument" `Quick (fun () ->
    match check
            "module P;\nfn f(own a: String, b: Int) -> Int { 0 }\n\
             fn main() -> Int {\n  let s = \"x\";\n  let g = f(s);\n  let t = s;\n  0\n}\n"
    with
    | Test_let_move_880.Borrow_error (Borrow.UseAfterMove _) -> ()
    | v -> Alcotest.failf "partial: expected use-after-move, got %s" (show v));
  Alcotest.test_case "an over-application still moves an own argument" `Quick (fun () ->
    match check
            "module P;\nfn g(own a: String) -> Int -> Int { fn(x: Int) => x }\n\
             fn main() -> Int {\n  let s = \"x\";\n  let r = g(s, 1);\n  let t = s;\n  0\n}\n"
    with
    | Test_let_move_880.Borrow_error (Borrow.UseAfterMove _) -> ()
    | v -> Alcotest.failf "over: expected use-after-move, got %s" (show v));
]
