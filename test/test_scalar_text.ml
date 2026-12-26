(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Checked scalar text (ADR-0029): [ScalarText], [scalar_text] and
    [scalar_text_to_string].

    A String is a sequence of Unicode scalar values on every backend, but a
    JS host can hand an export a string with a lone surrogate, and the String
    index ops then throw. [ScalarText] is a keyword type with no constructor,
    so [scalar_text] (a total check, giving [None] rather than throwing) is
    the only way to make one, and a function that takes a ScalarText knows
    its caller checked the text.

    Covered here:
    - the type cannot be forged: [ScalarText] is a keyword, so a program
      cannot declare a type of that name, and a String is not a ScalarText;
    - the builtins have the stated types;
    - the interpreter's check is strict UTF-8: valid text gives [Some],
      an encoded surrogate or an overlong form gives [None].

    The Bun-ESM side (lone UTF-16 surrogates from a JS caller) is
    tests/codegen-bun/scalar_text.harness.mjs. *)

open Affinescript

let prelude = "use prelude::{ Option, Some, None };\n"

let frontend src =
  let prog = Parse_driver.parse_string ~file:"<scalar_text>" src in
  let loader = Module_loader.create (Module_loader.default_config ()) in
  match Resolve.resolve_program_with_loader prog loader with
  | Error (e, _) -> Error ("resolve: " ^ Resolve.show_resolve_error e)
  | Ok (rctx, itc) ->
    match Typecheck.check_program ~import_types:itc.Typecheck.name_types
            rctx.symbols prog with
    | Error e -> Error ("typecheck: " ^ Typecheck.format_type_error e)
    | Ok _ -> Ok prog

let accepts label src =
  match frontend src with
  | Ok _ -> ()
  | Error m -> Alcotest.failf "%s: expected the program to check, got %s" label m

let type_error label src =
  match frontend src with
  | Ok _ -> Alcotest.failf "%s: expected a type error, the program checked" label
  | Error m ->
    if not (String.length m >= 9 && String.sub m 0 9 = "typecheck") then
      Alcotest.failf "%s: expected a type error, got %s" label m

let parse_error label src =
  match Parse_driver.parse_string ~file:"<scalar_text>" src with
  | exception _ -> ()
  | _ -> Alcotest.failf "%s: expected a parse error" label

(* Apply the interpreter's builtin to one string. *)
let interp_scalar_text (s : string) : Value.value =
  let env = Interp.create_initial_env () in
  match Value.lookup_env "scalar_text" env with
  | Ok (Value.VBuiltin (_, f)) ->
    (match f [ Value.VString s ] with
     | Ok v -> v
     | Error _ -> Alcotest.fail "scalar_text returned an error")
  | _ -> Alcotest.fail "scalar_text is not an interpreter builtin"

let expect_some label s =
  match interp_scalar_text s with
  | Value.VVariant ("Some", Some (Value.VString s')) ->
    Alcotest.(check string) (label ^ ": the text comes back unchanged") s s'
  | v -> Alcotest.failf "%s: expected Some, got %s" label (Value.show_value v)

let expect_none label s =
  match interp_scalar_text s with
  | Value.VVariant ("None", None) -> ()
  | v -> Alcotest.failf "%s: expected None, got %s" label (Value.show_value v)

let tests = [
  Alcotest.test_case "a checked value flows to a ScalarText parameter" `Quick (fun () ->
    accepts "flow"
      (prelude
       ^ "fn width(t: ScalarText) -> Int { len(scalar_text_to_string(t)) }\n\
          pub fn check(s: String) -> Int {\n\
         \  match scalar_text(s) { Some(t) => width(t), None => -1 } }\n"));
  Alcotest.test_case "a String is not a ScalarText" `Quick (fun () ->
    type_error "unchecked"
      "fn width(t: ScalarText) -> Int { len(scalar_text_to_string(t)) }\n\
       fn main() -> Int { width(\"x\") }\n");
  Alcotest.test_case "a ScalarText is not a String" `Quick (fun () ->
    type_error "unwrapped"
      (prelude
       ^ "fn f(s: String) -> Int { 0 }\n\
          fn main() -> Int { match scalar_text(\"x\") { Some(t) => f(t), None => 0 } }\n"));
  Alcotest.test_case "a program cannot declare a type named ScalarText" `Quick (fun () ->
    parse_error "forge (enum)" "type ScalarText = Forge(String)\nfn main() -> Int { 0 }\n";
    parse_error "forge (struct)" "struct ScalarText { s: String }\nfn main() -> Int { 0 }\n");
  Alcotest.test_case "scalar_text gives an Option, never a ScalarText directly" `Quick (fun () ->
    type_error "not unwrapped"
      "fn width(t: ScalarText) -> Int { 0 }\nfn main() -> Int { width(scalar_text(\"x\")) }\n");
  Alcotest.test_case "interp: valid UTF-8 is Some, unchanged" `Quick (fun () ->
    expect_some "empty" "";
    expect_some "ASCII" "abc";
    expect_some "Latin-1, BMP and astral" "a\xc3\xa9\xe4\xb8\xad\xf0\x9f\x98\x80");
  Alcotest.test_case "interp: an encoded surrogate or overlong form is None" `Quick (fun () ->
    expect_none "encoded high surrogate (CESU-8)" "a\xed\xa0\x80b";
    expect_none "encoded low surrogate" "\xed\xb0\x80";
    expect_none "overlong '/'" "\xc0\xaf";
    expect_none "truncated sequence" "\xe4\xb8";
    expect_none "above U+10FFFF" "\xf4\x90\x80\x80");
]
