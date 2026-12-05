(* SPDX-License-Identifier: MPL-2.0 *)
(* Copyright (c) 2026 Jonathan D.A. Jewell <jonathan.jewell@open.ac.uk> *)
(** Calling a value that is not a function: where, and why.

    E0104 used to carry no location, even with [check --json] (start line
    0, file "<dummy>"), so a program with one bad call gave no clue which
    line it was on. Its commonest cause is the documented #644 rule: a
    statement [if] or [match] followed on the next line by [(] continues
    the expression, so [if c { .. }] then [(a, b)] is a call on Unit.

    These tests pin three things: the error now carries the callee's
    location ([Typecheck.Located]); a continued [if]/[match] is reported
    as [StatementContinued], naming the rule and the remedy; and the
    remedy, a [;] after the [}], type-checks. They also pin the
    [char_to_string] builtin. *)

open Affinescript

let typecheck (src : string) : (unit, Typecheck.type_error) result =
  let prog = Parse_driver.parse_string ~file:"t.affine" src in
  let dir = Sys.getcwd () in
  let config =
    { (Module_loader.default_config ()) with current_dir = dir; search_paths = [ dir ] }
  in
  let loader = Module_loader.create config in
  match Resolve.resolve_program_with_loader prog loader with
  | Error (e, _) -> Alcotest.failf "resolution error: %s" (Resolve.show_resolve_error e)
  | Ok (rc, tc) ->
    (match Typecheck.check_program ~import_types:tc.Typecheck.name_types rc.symbols prog with
     | Ok _ -> Ok ()
     | Error e -> Error e)

let expect_error src =
  match typecheck src with
  | Ok () -> Alcotest.fail "expected a type error, got Ok"
  | Error e -> e

let line_of (e : Typecheck.type_error) =
  match e with
  | Typecheck.Located (_, s) -> s.Span.start_pos.line
  | _ -> Alcotest.failf "error has no location: %s" (Typecheck.format_type_error e)

(* Since #863 a statement `if`/`match` ends at its closing brace, so the #644
   shape (`if c { .. }` then `(u, 2)` on the next line, or the same line)
   type-checks. A statement whose head is a parenthesised `if`/`match` that
   is then called still reaches [StatementContinued]. *)
let continued_if_is_named_and_located () =
  let e = expect_error
      "pub fn f(c: Bool) -> Int {\n\
      \  (if c { () } else { () })(3);\n\
      \  0\n\
       }\n" in
  Alcotest.(check int) "line of the if" 2 (line_of e);
  match e with
  | Typecheck.Located (Typecheck.StatementContinued { kind = "if"; _ }, _) -> ()
  | _ -> Alcotest.failf "expected StatementContinued if, got %s" (Typecheck.format_type_error e)

let continued_match_is_named_and_located () =
  let e = expect_error
      "pub fn f(n: Int) -> Int {\n\
      \  (match n { 0 => (), _ => () })(3);\n\
      \  0\n\
       }\n" in
  Alcotest.(check int) "line of the match" 2 (line_of e);
  match e with
  | Typecheck.Located (Typecheck.StatementContinued { kind = "match"; _ }, _) -> ()
  | _ -> Alcotest.failf "expected StatementContinued match, got %s" (Typecheck.format_type_error e)

(* #863: the old #644 shapes are no longer calls. *)
let statement_if_then_tuple_typechecks () =
  List.iter (fun src ->
      match typecheck src with
      | Ok () -> ()
      | Error e -> Alcotest.failf "#863: a statement if/match ends at its brace: %s"
                     (Typecheck.format_type_error e))
    [ "pub fn f(t: Int) -> (Int, Int) {\n  let mut u = t;\n  if u > 0 { u = 1; }\n  (u, 2)\n}\n";
      "pub fn f(t: Int) -> (Int, Int) {\n  let mut u = t;\n  if u > 0 { u = 1; } (u, 2)\n}\n";
      "pub fn f(t: Int) -> (Int, Int) {\n  let mut u = t;\n  match u { 0 => { u = 1; }, _ => {} }\n  (u, 2)\n}\n" ]

(* A value-position `if` that is not Unit was not a continued statement:
   plain E0104, located, with no `;` advice (CodeRabbit review on #862). *)
let value_position_if_keeps_not_a_function () =
  let e = expect_error
      "pub fn f(c: Bool) -> Int {\n\
      \  let y = (if c { 1 } else { 2 })(3);\n\
      \  y\n\
       }\n" in
  match e with
  | Typecheck.Located (Typecheck.NotAFunction _, _) -> ()
  | _ -> Alcotest.failf "expected located NotAFunction, got %s" (Typecheck.format_type_error e)

(* Unit-valued value-position calls: Unit alone is not evidence of a
   continued statement; the call must also stand as a statement or a
   block's final expression (CodeRabbit follow-up on #862). *)
let unit_valued_value_position_keeps_not_a_function () =
  List.iter (fun src ->
      match expect_error src with
      | Typecheck.Located (Typecheck.NotAFunction _, _) -> ()
      | e -> Alcotest.failf "expected located NotAFunction, got %s" (Typecheck.format_type_error e))
    [ "pub fn f(c: Bool) -> Int {\n  let y = (if c { () } else { () })(3);\n  0\n}\n";
      "pub fn f(n: Int) -> Int {\n  let y = (match n { 0 => (), _ => () })(3);\n  0\n}\n" ]

let the_documented_remedy_typechecks () =
  match typecheck
          "pub fn f(t: Int) -> (Int, Int) {\n\
          \  let mut u = t;\n\
          \  if u > 0 { u = 1; };\n\
          \  (u, 2)\n\
           }\n" with
  | Ok () -> ()
  | Error e -> Alcotest.failf "the ; remedy should type-check: %s" (Typecheck.format_type_error e)

let plain_bad_call_is_located () =
  let e = expect_error "pub fn h(n: Int) -> Int {\n  n(1)\n}\n" in
  Alcotest.(check int) "line of the call" 2 (line_of e);
  match e with
  | Typecheck.Located (Typecheck.NotAFunction _, _) -> ()
  | _ -> Alcotest.failf "expected NotAFunction, got %s" (Typecheck.format_type_error e)

let text_and_json_carry_the_location () =
  let e = expect_error "pub fn h(n: Int) -> Int {\n  n(1)\n}\n" in
  let text = Typecheck.format_type_error e in
  Alcotest.(check bool) "text starts with t.affine:2:" true
    (String.length text > 11 && String.sub text 0 11 = "t.affine:2:");
  let d = Json_output.of_type_error e in
  Alcotest.(check string) "json code" "E0104" d.Json_output.code;
  Alcotest.(check int) "json start line" 2 d.Json_output.span.Span.start_pos.line;
  Alcotest.(check string) "json file" "t.affine" d.Json_output.span.Span.file

let char_to_string_types () =
  match typecheck
          "pub fn g(c: Int) -> String {\n\
          \  char_to_string(int_to_char(c)) ++ \"!\"\n\
           }\n" with
  | Ok () -> ()
  | Error e -> Alcotest.failf "char_to_string should type: %s" (Typecheck.format_type_error e)

let char_to_string_rejects_a_string () =
  ignore (expect_error "pub fn g(s: String) -> String {\n  char_to_string(s)\n}\n")

let tests = [
  Alcotest.test_case "continued if: named and located" `Quick continued_if_is_named_and_located;
  Alcotest.test_case "#863: statement if/match then tuple type-checks" `Quick statement_if_then_tuple_typechecks;
  Alcotest.test_case "continued match: named and located" `Quick continued_match_is_named_and_located;
  Alcotest.test_case "the ; remedy type-checks" `Quick the_documented_remedy_typechecks;
  Alcotest.test_case "value-position if keeps NotAFunction" `Quick value_position_if_keeps_not_a_function;
  Alcotest.test_case "Unit-valued value-position if/match keep NotAFunction" `Quick unit_valued_value_position_keeps_not_a_function;
  Alcotest.test_case "plain call on a non-function is located" `Quick plain_bad_call_is_located;
  Alcotest.test_case "text and JSON carry the location" `Quick text_and_json_carry_the_location;
  Alcotest.test_case "char_to_string : Char -> String" `Quick char_to_string_types;
  Alcotest.test_case "char_to_string rejects a String" `Quick char_to_string_rejects_a_string;
]
