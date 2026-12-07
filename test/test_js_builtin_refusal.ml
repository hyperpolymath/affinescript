(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell *)

(** #832: the JS-text backend ([Js_codegen]) refuses, at compile time and by
    name, a builtin its runtime prelude does not define.

    Before the fix such a program compiled and the emitted script stopped
    with [ReferenceError: int_to_string is not defined] when the call was
    reached.  These tests drive the real front end (parse, resolve,
    typecheck) into [Js_codegen.codegen_js] and check the refusal, the names
    it reports, and that a program binding of the same name is not refused. *)

open Affinescript

let compile_js = Test_int_div_js.compile_js
let contains = Test_int_div_js.contains

let refused ~names src =
  match compile_js src with
  | Ok _ ->
    Alcotest.failf
      "expected a compile-time refusal naming %s, but the JS backend emitted \
       a script (#832 has regressed)"
      (String.concat ", " names)
  | Error msg ->
    Alcotest.(check bool) ("is a JS codegen refusal: " ^ msg) true
      (contains ~needle:"JS codegen error" msg
       && contains ~needle:"not provided by the JS-text backend" msg
       && contains ~needle:"#832" msg);
    List.iter (fun n ->
        Alcotest.(check bool) ("refusal names `" ^ n ^ "`: " ^ msg) true
          (contains ~needle:("`" ^ n ^ "`") msg))
      names

let accepted src : string =
  match compile_js src with
  | Ok js -> js
  | Error msg -> Alcotest.failf "expected the JS backend to compile, got: %s" msg

(* 1. The program from the issue. Since #831 the backend provides `len`
   (and the rest of the String-index family), so only `int_to_string` is
   refused, and the refusal does not name `len`. *)
let issue_example () =
  let src = "fn main() -> () { println(int_to_string(len(\"abc\"))); }\n" in
  refused ~names:[ "int_to_string" ] src;
  match compile_js src with
  | Error msg ->
    Alcotest.(check bool) ("refusal does not name `len`: " ^ msg) false
      (contains ~needle:"`len`" msg)
  | Ok _ -> ()

(* 2. Each string builtin named in #832 that the backend still lacks is
   refused by its own name, and the refusal names nothing the program did
   not use. (The String-index family is provided since #831: see 2b.) *)
let string_builtins =
  [ ("to_lowercase", "fn f(s: String) -> String { to_lowercase(s) }");
    ("int_to_string", "fn f(n: Int) -> String { int_to_string(n) }");
    ("float_to_string", "fn f(x: Float) -> String { float_to_string(x) }");
    ("to_uppercase", "fn f(s: String) -> String { to_uppercase(s) }");
    ("trim", "fn f(s: String) -> String { trim(s) }") ]

let each_string_builtin () =
  List.iter (fun (name, src) ->
      refused ~names:[ name ] (src ^ "\n");
      (match compile_js (src ^ "\n") with
       | Error msg ->
         List.iter (fun (other, _) ->
             if other <> name then
               Alcotest.(check bool)
                 (Printf.sprintf "refusal of `%s` does not name `%s`" name other)
                 false (contains ~needle:("`" ^ other ^ "`") msg))
           string_builtins
       | Ok _ -> ()))
    string_builtins

(* 2b. #831 / ADR-0029: the String-index family is provided (counting
   Unicode scalar values; behaviour is checked against Unicode on every
   backend by test/test_unicode_octets.ml), so none of it is refused. *)
let index_builtins_provided () =
  List.iter (fun src -> ignore (accepted (src ^ "\n")))
    [ "fn f(s: String) -> Int { len(s) }";
      "fn f(s: String) -> Int { string_length(s) }";
      "fn f(s: String) -> Char { string_get(s, 0) }";
      "fn f(s: String) -> String { string_sub(s, 0, 1) }";
      "fn f(s: String) -> Int { string_find(s, \"a\") }";
      "fn f(s: String) -> Int { string_char_code_at(s, 0) }";
      "fn f(n: Int) -> String { string_from_char_code(n) }";
      "fn f(s: String) -> String { slice(s, 0, 1) }";
      "fn f(c: Char) -> Int { char_to_int(c) }";
      "fn f(n: Int) -> Char { int_to_char(n) }";
      "fn f(c: Char) -> String { char_to_string(c) }" ]

(* 3. Closed world: every name the resolver seeds as a builtin is either
   bound by the emitted runtime or refused.  A builtin added to the resolver
   later is covered without touching this test.  Parse only: the check must
   not depend on the type checker having run. *)
let prelude_binds name =
  List.exists (fun line ->
      let starts p =
        String.length line >= String.length p
        && String.sub line 0 (String.length p) = p in
      starts ("const " ^ name ^ " ") || starts ("let " ^ name ^ " "))
    (String.split_on_char '\n' Js_codegen.prelude)

let every_resolver_builtin_bound_or_refused () =
  let syms = Symbol.create () in
  Resolve.seed_builtins syms;
  let names =
    Hashtbl.fold (fun _ (s : Symbol.symbol) acc -> s.sym_name :: acc)
      syms.Symbol.all_symbols []
    |> List.sort_uniq compare
  in
  Alcotest.(check bool) "the resolver seeds builtins" true (List.length names > 40);
  let refused_n = ref 0 and bound_n = ref 0 in
  List.iter (fun name ->
      let prog =
        Parse_driver.parse_string ~file:"<closed-world>"
          (Printf.sprintf "fn probe() -> Int { let f = %s; 0 }\n" name)
      in
      match Js_codegen.codegen_js prog (Symbol.create ()) with
      | Error msg ->
        incr refused_n;
        Alcotest.(check bool) ("refusal names `" ^ name ^ "`") true
          (contains ~needle:("`" ^ name ^ "`") msg);
        Alcotest.(check bool)
          ("`" ^ name ^ "` is refused, so the prelude must not bind it") false
          (prelude_binds name)
      | Ok js ->
        incr bound_n;
        (* Accepted: the emitted script must bind the name at top level. *)
        Alcotest.(check bool)
          ("`" ^ name ^ "` is accepted, so the script must bind it") true
          (contains ~needle:("\nconst " ^ name ^ " ") js
           || contains ~needle:("\nlet " ^ name ^ " ") js))
    names;
  Alcotest.(check bool) "some builtins are refused" true (!refused_n > 0);
  Alcotest.(check bool) "print/println/read_line are bound" true (!bound_n >= 3)

(* 4. The prelude's own builtins still compile. *)
let provided_builtins_compile () =
  let js = accepted "fn main() -> () { print(\"a\"); println(\"b\"); let r = read_line(); }\n" in
  Alcotest.(check bool) "main is emitted" true (contains ~needle:"function main()" js)

(* 5. A program binding of the same name is not the builtin: no refusal. *)
let program_bindings_shadow () =
  ignore (accepted
    "fn len(s: String) -> Int { 7 }\n\
     fn main() -> Int { len(\"abc\") }\n");
  ignore (accepted "fn f(len: Int) -> Int { len + 1 }\n");
  ignore (accepted "fn f() -> Int { let trim = 3; trim + 1 }\n");
  ignore (accepted "fn f(xs: [Int]) -> Int { let mut t = 0; for len in xs { t = t + len; } t }\n");
  ignore (accepted "fn f() -> Int { let g = fn(len: Int) => len + 1; g(1) }\n");
  ignore (accepted
    "enum Box { Full(Int), Empty }\n\
     fn f(o: Box) -> Int { match o { Full(len) => len, Empty => 0 } }\n");
  ignore (accepted "const trim: Int = 4;\nfn f() -> Int { trim }\n")

(* 6. A binder hides the builtin only in its own scope. *)
let shadow_is_scoped () =
  refused ~names:[ "trim" ]
    "fn g(trim: Int) -> Int { trim }\n\
     fn f(s: String) -> String { trim(s) }\n";
  refused ~names:[ "trim" ]
    "fn f(s: String) -> Int { let n = trim(s); let trim = 3; trim }\n"

(* 7. The reference is found wherever it sits: lambda body, match arm,
   constant initialiser, loop body. *)
let nested_references () =
  refused ~names:[ "int_to_string" ]
    "fn f() -> String { let g = fn(n: Int) => int_to_string(n); g(1) }\n";
  refused ~names:[ "trim" ]
    "enum Box { Full(String), Empty }\n\
     fn f(o: Box) -> String { match o { Full(s) => trim(s), Empty => \"\" } }\n";
  refused ~names:[ "trim" ] "const N: String = trim(\"abc\");\n";
  refused ~names:[ "trim" ]
    "fn f(s: String) -> Int { let mut i = 0; while trim(s) == \"\" { i = i + 1; } i }\n"

(* 8. A program with no builtin reference is untouched. *)
let no_builtins_unaffected () =
  let js = accepted "fn add(a: Int, b: Int) -> Int { a + b }\n" in
  Alcotest.(check bool) "add is emitted" true (contains ~needle:"function add(a, b)" js)

let tests = [
  Alcotest.test_case "issue #832 example is refused by name" `Quick issue_example;
  Alcotest.test_case "each string builtin is refused by its own name" `Quick each_string_builtin;
  Alcotest.test_case "the #831 String-index builtins are provided" `Quick index_builtins_provided;
  Alcotest.test_case "every resolver builtin is bound or refused" `Quick every_resolver_builtin_bound_or_refused;
  Alcotest.test_case "prelude builtins still compile" `Quick provided_builtins_compile;
  Alcotest.test_case "a program binding shadows the builtin" `Quick program_bindings_shadow;
  Alcotest.test_case "shadowing is scoped" `Quick shadow_is_scoped;
  Alcotest.test_case "nested references are refused" `Quick nested_references;
  Alcotest.test_case "program without builtins is unaffected" `Quick no_builtins_unaffected;
]
