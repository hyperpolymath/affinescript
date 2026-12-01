(* SPDX-License-Identifier: MPL-2.0 *)
(* Copyright (c) 2026 Jonathan D.A. Jewell <jonathan.jewell@open.ac.uk> *)
(** A block's [let] bindings end with the block.

    The resolver already scoped them, but the type checker did not:
    [synth_block] left a block-local binding's type in [name_types], so it
    replaced the type of an outer binding of the same name for the rest of
    the function. [let x = "s"; if c { let x = 1; } x + 1] type-checked as
    an [Int] and returned the string "s1" at run time, on both Bun-ESM and
    Wasm. These tests plant that program and its relatives. *)

open Affinescript

(** parse -> resolve -> typecheck, as in [Test_generic_enum_kinds]. *)
let frontend (src : string) : (unit, string) result =
  let ( let* ) = Result.bind in
  let* prog =
    try Ok (Parse_driver.parse_string ~file:"<test_block_scope>" src)
    with
    | Parse_driver.Parse_error (m, sp) ->
      Error (Printf.sprintf "Parse error at %s: %s" (Span.show sp) m)
    | e -> Error (Printf.sprintf "Unexpected: %s" (Printexc.to_string e))
  in
  let dir = Sys.getcwd () in
  let config =
    { (Module_loader.default_config ()) with current_dir = dir; search_paths = [ dir ] }
  in
  let loader = Module_loader.create config in
  let* resolve_ctx, type_ctx =
    match Resolve.resolve_program_with_loader prog loader with
    | Ok (rc, tc) -> Ok (rc, tc)
    | Error (e, _) -> Error ("Resolution error: " ^ Resolve.show_resolve_error e)
  in
  match
    Typecheck.check_program ~import_types:type_ctx.Typecheck.name_types
      resolve_ctx.symbols prog
  with
  | Ok _ -> Ok ()
  | Error e -> Error ("Type error: " ^ Typecheck.format_type_error e)

let passes src =
  match frontend src with
  | Ok () -> ()
  | Error m -> Alcotest.failf "expected Ok, got: %s" m

let rejected src =
  match frontend src with
  | Ok () -> Alcotest.fail "expected a type error, got Ok"
  | Error m ->
    if not (String.length m >= 11 && String.sub m 0 11 = "Type error:") then
      Alcotest.failf "expected a type error, got: %s" m

(* The unsound program: the outer [x] is a String. *)
let if_block_shadow_does_not_leak () =
  rejected
    "pub fn f(c: Bool) -> Int {\n\
    \  let x = \"s\";\n\
    \  if c { let x = 1; }\n\
    \  x + 1\n\
     }\n"

let bare_block_shadow_does_not_leak () =
  rejected
    "pub fn f() -> Int {\n\
    \  let x = \"s\";\n\
    \  { let x = 1; };\n\
    \  x + 1\n\
     }\n"

let while_body_shadow_does_not_leak () =
  rejected
    "pub fn f(c: Bool) -> Int {\n\
    \  let x = \"s\";\n\
    \  while c { let x = 1; }\n\
    \  x + 1\n\
     }\n"

(* The converse, which used to be rejected: after the block the outer
   binding's type is back. *)
let outer_type_restored () =
  passes
    "pub fn f(c: Bool) -> Int {\n\
    \  let x = 1;\n\
    \  if c { let x = \"s\"; }\n\
    \  x + 1\n\
     }\n"

(* A builtin shadowed inside a block is the builtin again after it. *)
let builtin_visible_after_block () =
  passes
    "pub fn f(c: Bool) -> Int {\n\
    \  let mut n = 0;\n\
    \  if c { let len = 10; n = len; }\n\
    \  n + len(\"ab\")\n\
     }\n"

(* Inside the block, and in its tail, the inner binding still applies. *)
let inner_binding_in_scope () =
  passes
    "pub fn f() -> String {\n\
    \  let x = 1;\n\
    \  let y = { let x = \"s\"; x };\n\
    \  y\n\
     }\n"

let tests =
  [
    Alcotest.test_case "if-block shadow does not leak" `Quick
      if_block_shadow_does_not_leak;
    Alcotest.test_case "bare-block shadow does not leak" `Quick
      bare_block_shadow_does_not_leak;
    Alcotest.test_case "while-body shadow does not leak" `Quick
      while_body_shadow_does_not_leak;
    Alcotest.test_case "outer type restored after block" `Quick outer_type_restored;
    Alcotest.test_case "builtin visible after block" `Quick builtin_visible_after_block;
    Alcotest.test_case "inner binding in scope in the block" `Quick
      inner_binding_in_scope;
  ]
