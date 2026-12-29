(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2025 hyperpolymath *)

(** STAGE-A closers (affinescript#128):

    - #136: stdlib-wide AOT compile-smoke gate — every [stdlib/*.affine]
      driven through resolve -> typecheck -> borrow -> codegen
      (Deno-ESM), so the AOT path cannot silently rot again.
    - #137: a multi-module integration program that [use]s several
      stdlib modules together in one compiled unit, proving cross-module
      resolution/typecheck/codegen works as a coherent set. *)

open Affinescript

(* Locate the stdlib directory from the test's runtime cwd
   (`_build/default/test`). The `(source_tree ../stdlib)` dep
   materialises it; fall back to a couple of plausible roots. *)
let stdlib_dir =
  let candidates =
    (match Sys.getenv_opt "AFFINESCRIPT_STDLIB" with
     | Some d -> [ d ] | None -> [])
    @ [ "../stdlib"; "stdlib"; "../../stdlib" ]
  in
  match
    List.find_opt
      (fun d -> Sys.file_exists (Filename.concat d "prelude.affine"))
      candidates
  with
  | Some d -> d
  | None -> failwith "test_stdlib_aot: cannot locate stdlib/ (no prelude.affine)"

let loader () =
  let cfg =
    { (Module_loader.default_config ()) with
      Module_loader.stdlib_path = stdlib_dir }
  in
  Module_loader.create cfg

(** Full AOT pipeline: resolve -> typecheck -> borrow -> Deno-ESM codegen.
    Returns [Ok js] (the emitted ES-module source) or [Error stage-msg]. *)
let pipeline_to_deno (prog : Ast.program) : (string, string) result =
  let ld = loader () in
  match Resolve.resolve_program_with_loader prog ld with
  | Error (e, sp) ->
    Error (Printf.sprintf "resolve: %s @ %s"
             (Resolve.show_resolve_error e) (Span.show sp))
  | Ok (rctx, itc) ->
    (match
       Typecheck.check_program
         ~import_types:itc.Typecheck.name_types rctx.symbols prog
     with
     | Error e ->
       Error (Printf.sprintf "typecheck: %s" (Typecheck.format_type_error e))
     | Ok _ ->
       (match Borrow.check_program rctx.symbols prog with
        | Error e ->
          Error (Printf.sprintf "borrow: %s" (Borrow.format_borrow_error e))
        | Ok () ->
          let flat =
            Module_loader.flatten_imports ld (Typecheck.elaborate_division prog) in
          (match Codegen_deno.codegen_deno flat rctx.symbols with
           | Error e -> Error (Printf.sprintf "deno-codegen: %s" e)
           | Ok js -> Ok js)))

(** Same pipeline, JS (non-ESM) backend. Shares the Some/None/Ok/Err runtime
    preamble with Deno-ESM, so it has the same duplicate-constructor surface. *)
let pipeline_to_js (prog : Ast.program) : (string, string) result =
  let ld = loader () in
  match Resolve.resolve_program_with_loader prog ld with
  | Error (e, sp) ->
    Error (Printf.sprintf "resolve: %s @ %s"
             (Resolve.show_resolve_error e) (Span.show sp))
  | Ok (rctx, itc) ->
    (match
       Typecheck.check_program
         ~import_types:itc.Typecheck.name_types rctx.symbols prog
     with
     | Error e ->
       Error (Printf.sprintf "typecheck: %s" (Typecheck.format_type_error e))
     | Ok _ ->
       (match Borrow.check_program rctx.symbols prog with
        | Error e ->
          Error (Printf.sprintf "borrow: %s" (Borrow.format_borrow_error e))
        | Ok () ->
          let flat =
            Module_loader.flatten_imports ld (Typecheck.elaborate_division prog) in
          (match Js_codegen.codegen_js flat rctx.symbols with
           | Error e -> Error (Printf.sprintf "js-codegen: %s" e)
           | Ok js -> Ok js)))

(** Full AOT pipeline to the core-Wasm backend: resolve -> typecheck ->
    borrow -> [Codegen.generate_module] (loader-aware). Mirrors
    [pipeline_to_deno] but targets the backend whose cross-module constructor
    linking (#138) the test below regression-locks. The Wasm path feeds the
    original (un-flattened) [prog] to codegen and resolves imported decls
    natively via [Codegen.gen_imports]. *)
let pipeline_to_wasm (prog : Ast.program) : (Wasm.wasm_module, string) result =
  let ld = loader () in
  match Resolve.resolve_program_with_loader prog ld with
  | Error (e, sp) ->
    Error (Printf.sprintf "resolve: %s @ %s"
             (Resolve.show_resolve_error e) (Span.show sp))
  | Ok (rctx, itc) ->
    (match
       Typecheck.check_program
         ~import_types:itc.Typecheck.name_types rctx.symbols prog
     with
     | Error e ->
       Error (Printf.sprintf "typecheck: %s" (Typecheck.format_type_error e))
     | Ok _ ->
       (match Borrow.check_program rctx.symbols prog with
        | Error e ->
          Error (Printf.sprintf "borrow: %s" (Borrow.format_borrow_error e))
        | Ok () ->
          let optimized = Opt.fold_constants_program prog in
          (match Codegen.generate_module ~loader:ld optimized with
           | Error e ->
             Error (Printf.sprintf "wasm-codegen: %s"
                      (Codegen.show_codegen_error e))
           | Ok m -> Ok m)))

let parse_file_safe path =
  try Ok (Parse_driver.parse_file path)
  with
  | Parse_driver.Parse_error (msg, span) ->
    Error (Printf.sprintf "parse: %s @ %s" msg (Span.show span))
  | e -> Error (Printf.sprintf "parse: %s" (Printexc.to_string e))

(* ---- #136: stdlib-wide AOT compile-smoke gate -------------------------- *)

let stdlib_files () =
  Sys.readdir stdlib_dir
  |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".affine")
  |> List.sort compare
  |> List.map (fun f -> Filename.concat stdlib_dir f)

(* Stdlib files the Bun-ESM backend must refuse, with the text the refusal
   must carry.  traits.affine has `impl Eq for Int` and `impl Eq for Bool`;
   impl methods are emitted as free functions under their own names (trait
   dispatch is not lowered on the non-Wasm backends), so both would be
   `function eq`, and Bun keeps the second without complaint: `Int`'s `eq`
   was silently `Bool`'s.  The emitter refuses that (#801); this pin flips
   when impl methods get distinct names. *)
let expected_refusals = [ ("traits.affine", "`eq`") ]

let check_one path () =
  let result =
    match parse_file_safe path with
    | Error m -> Error m
    | Ok prog -> pipeline_to_deno prog
  in
  match List.assoc_opt (Filename.basename path) expected_refusals, result with
  | Some needle, Ok _ ->
    Alcotest.failf "%s compiled, but it must be refused (two bindings named %s); \
                    if impl methods now have distinct names, drop the pin"
      (Filename.basename path) needle
  | Some needle, Error m ->
    Alcotest.(check bool)
      (Printf.sprintf "%s refused loudly: %s" (Filename.basename path) m)
      true
      (Str.string_match
         (Str.regexp (".*" ^ Str.quote needle ^ ".*#801")) m 0)
  | None, Ok js ->
    Alcotest.(check bool)
      (Printf.sprintf "%s emits a non-empty ES module" (Filename.basename path))
      true (String.length js > 0)
  | None, Error m ->
    Alcotest.failf "AOT pipeline failed for %s: %s"
      (Filename.basename path) m

let aot_smoke_tests =
  List.map
    (fun path ->
       Alcotest.test_case
         (Printf.sprintf "AOT %s" (Filename.basename path))
         `Quick (check_one path))
    (stdlib_files ())

(* ---- #137: multi-module integration ----------------------------------- *)

(* One compiled program that pulls in several stdlib modules together and
   actually uses a symbol from each, exercising cross-module
   resolution/typecheck/codegen as a coherent set (not file-by-file). *)
let integration_src = {|
use prelude::{ Option, Some, None };
use string::{ split, join };
use option::{ unwrap_or };
use collections::{ reverse };

fn pipeline(csv: String) -> String {
  let parts = split(csv, ",");
  let flipped = reverse(parts);
  join(flipped, "-")
}

fn first_or(xs: [String], dflt: String) -> String {
  let head: Option<String> = if len(xs) > 0 { Some(xs[0]) } else { None };
  unwrap_or(head, dflt)
}
|}

let test_multi_module_integration () =
  match Parse_driver.parse_string ~file:"<integration>" integration_src with
  | exception e ->
    Alcotest.failf "integration parse raised: %s" (Printexc.to_string e)
  | prog ->
    (match pipeline_to_deno prog with
     | Ok js ->
       Alcotest.(check bool)
         "multi-module program compiles to a non-empty ES module"
         true (String.length js > 0)
     | Error m ->
       Alcotest.failf "multi-module integration failed: %s" m)

let integration_tests =
  [ Alcotest.test_case "string+option+collections together" `Quick
      test_multi_module_integration ]

(* ---- #138: cross-module constructor linking on the core-Wasm backend ----

   A consumer that imports prelude's Option/Result and APPLIES their
   constructors must reach a runnable artifact. The front-end resolves
   `Some`/`None`/`Ok`/`Err` through the module path, so `check` passes; before
   the #138 codegen fix [Codegen.gen_imports] dropped the imported TYPE decls,
   so the Wasm backend had no variant tag for `Some` and raised
   [UnboundVariable "...Some"] at codegen. This feeds the imported-constructor
   decl shape to all three [variant_tags] consumers in [Codegen]: construction
   with an argument (`Some(x)`, `Ok`/`Err`), the zero-arg form (`None`), and
   constructor patterns (`match`). It is the Wasm counterpart to the #137
   Deno-path integration above. *)
let imported_ctors_src = {|
module xmod_ctors;
use prelude::{ Option, Some, None, Result, Ok, Err };

pub fn wrap(x: Int) -> Option<Int> { Some(x) }
pub fn empty() -> Option<Int> { None }

pub fn unwrap_or(o: Option<Int>, d: Int) -> Int {
  match o {
    Some(v) => v,
    None => d,
  }
}

pub fn divide(a: Int, b: Int) -> Result<Int, Int> {
  if b == 0 { Err(0) } else { Ok(a / b) }
}
|}

let test_imported_constructors_wasm () =
  match Parse_driver.parse_string ~file:"<xmod_ctors>" imported_ctors_src with
  | exception e ->
    Alcotest.failf "imported-ctors parse raised: %s" (Printexc.to_string e)
  | prog ->
    (match pipeline_to_wasm prog with
     | Ok m ->
       let names =
         List.map (fun (e : Wasm.export) -> e.Wasm.e_name) m.Wasm.exports in
       List.iter
         (fun fn ->
            Alcotest.(check bool)
              (Printf.sprintf "Wasm module exports %s" fn)
              true (List.mem fn names))
         [ "wrap"; "empty"; "unwrap_or"; "divide" ]
     | Error m ->
       Alcotest.failf
         "imported prelude constructors must codegen to Wasm (#138): %s" m)

let xmod_constructor_tests =
  [ Alcotest.test_case "imported Option/Result constructors -> Wasm" `Quick
      test_imported_constructors_wasm ]

(* ---- Deno-ESM: no duplicate Option/Result constructor declaration --------

   The Deno-ESM runtime preamble already declares Some/None/Ok/Err. A module
   that *declares* `type Option`/`type Result` (e.g. stdlib/prelude.affine)
   must not re-emit those consts, or the emitted module crashes under node
   with `SyntaxError: Identifier 'Some' has already been declared`. The #136
   AOT smoke never caught this (it only checks the output is non-empty, never
   runs it), so this asserts the foundational constructor is declared exactly
   once. Counterpart guard for the codegen-deno run-under-node CI step. *)
let local_option_src = {|
module localopt;
pub type Option<T> = Some(T) | None
pub fn wrap(x: Int) -> Option<Int> { Some(x) }
pub fn empty() -> Option<Int> { None }
|}

let count_substr (needle : string) (hay : string) : int =
  let re = Str.regexp_string needle in
  let rec loop pos acc =
    match Str.search_forward re hay pos with
    | exception Not_found -> acc
    | i -> loop (i + String.length needle) (acc + 1)
  in
  loop 0 0

let test_deno_no_duplicate_option_ctor () =
  match Parse_driver.parse_string ~file:"<localopt>" local_option_src with
  | exception e ->
    Alcotest.failf "local-option parse raised: %s" (Printexc.to_string e)
  | prog ->
    (match pipeline_to_deno prog with
     | Error m -> Alcotest.failf "deno codegen failed: %s" m
     | Ok js ->
       Alcotest.(check int)
         "`const Some` declared exactly once (preamble only, not re-emitted)"
         1 (count_substr "const Some" js))

let test_js_no_duplicate_option_ctor () =
  match Parse_driver.parse_string ~file:"<localopt>" local_option_src with
  | exception e ->
    Alcotest.failf "local-option parse raised: %s" (Printexc.to_string e)
  | prog ->
    (match pipeline_to_js prog with
     | Error m -> Alcotest.failf "js codegen failed: %s" m
     | Ok js ->
       Alcotest.(check int)
         "`const Some` declared exactly once (preamble only, not re-emitted)"
         1 (count_substr "const Some" js))

let dup_ctor_tests =
  [ Alcotest.test_case "declared Option does not duplicate preamble ctor (Deno)"
      `Quick test_deno_no_duplicate_option_ctor;
    Alcotest.test_case "declared Option does not duplicate preamble ctor (JS)"
      `Quick test_js_no_duplicate_option_ctor ]

(* ---- WASM: nested patterns inside a tuple pattern --------------------------

   The core-Wasm backend previously rejected any tuple sub-pattern that wasn't
   a plain variable or wildcard (`UnsupportedFeature "Only variable and
   wildcard patterns supported in tuple patterns"` — what stdlib/option.affine
   hit). gen_pattern now recurses per element, so literals/constructors/nested
   tuples work. This asserts such a program reaches a Wasm module; runtime
   correctness (correct arm selection + binding) is verified under node in the
   PR's manual check. *)
let nested_tuple_src = {|
module nested_tuple;
pub fn classify(a: Int, b: Int) -> Int {
  let t = (a, b);
  match t {
    (0, y) => y,
    (x, 0) => x + 100,
    (x, y) => x + y,
  }
}
|}

let test_nested_tuple_patterns_wasm () =
  match Parse_driver.parse_string ~file:"<nested_tuple>" nested_tuple_src with
  | exception e ->
    Alcotest.failf "nested-tuple parse raised: %s" (Printexc.to_string e)
  | prog ->
    (match pipeline_to_wasm prog with
     | Ok _ -> ()
     | Error m ->
       Alcotest.failf "nested tuple patterns must codegen to Wasm: %s" m)

let tuple_pattern_tests =
  [ Alcotest.test_case "nested (literal/var) tuple patterns -> Wasm" `Quick
      test_nested_tuple_patterns_wasm ]

(* ---- Nested CONSTRUCTOR patterns must be discriminated (#731) -------------

   Regression guard. gen_pattern_test discarded PatCon's sub-patterns, so arms
   differing only in a NESTED constructor emitted IDENTICAL guards:

       if (__scrut.tag === "Some")     <- Some(Circle(n))
       if (__scrut.tag === "Some")     <- Some(Square(n))   unreachable

   Every arm after the first was dead and the first arm's body ran for all of
   them. It type-checked; only the emitted code was wrong, so nothing in the
   compiler caught it -- and neither did this file, which had a nested-TUPLE
   pattern test but none for nested CONSTRUCTORS on the JS-family backends.

   Verified to fail without the fix: reverting the PatCon arm in
   codegen_deno.ml turns exactly this test red. *)
let nested_ctor_src = {|
module nestedctor;
use prelude::{ Option, Some, None };

pub type Shape = Circle(Int) | Square(Int)

pub fn describe(s: Option<Shape>) -> Int {
  match s {
    Some(Circle(n)) => n,
    Some(Square(n)) => n + 1000,
    None => -1,
  }
}
|}

let check_nested_ctor_guards (backend : string) (js : string) =
  (* The inner constructor must appear in a GUARD, not merely in a binding --
     bindings were already descending correctly, which is what made the bug
     invisible. *)
  Alcotest.(check bool)
    (backend ^ ": guard discriminates the inner Circle")
    true (count_substr "tag === \"Circle\"" js > 0
          || count_substr "tag == \"Circle\"" js > 0);
  Alcotest.(check bool)
    (backend ^ ": guard discriminates the inner Square")
    true (count_substr "tag === \"Square\"" js > 0
          || count_substr "tag == \"Square\"" js > 0)

let test_deno_nested_ctor_guards () =
  match Parse_driver.parse_string ~file:"<nestedctor>" nested_ctor_src with
  | exception e ->
    Alcotest.failf "nested-ctor parse raised: %s" (Printexc.to_string e)
  | prog ->
    (match pipeline_to_deno prog with
     | Error m -> Alcotest.failf "deno codegen failed: %s" m
     | Ok js -> check_nested_ctor_guards "Deno-ESM" js)

let test_js_nested_ctor_guards () =
  match Parse_driver.parse_string ~file:"<nestedctor>" nested_ctor_src with
  | exception e ->
    Alcotest.failf "nested-ctor parse raised: %s" (Printexc.to_string e)
  | prog ->
    (match pipeline_to_js prog with
     | Error m -> Alcotest.failf "js codegen failed: %s" m
     | Ok js -> check_nested_ctor_guards "JS" js)

let nested_ctor_tests =
  [ Alcotest.test_case "nested constructor patterns are discriminated (Deno)"
      `Quick test_deno_nested_ctor_guards;
    Alcotest.test_case "nested constructor patterns are discriminated (JS)"
      `Quick test_js_nested_ctor_guards ]

let tests =
  [ ("STAGE-A AOT smoke (#136)", aot_smoke_tests);
    ("STAGE-A multi-module integration (#137)", integration_tests);
    ("cross-module constructor linking, Wasm (#138)", xmod_constructor_tests);
    ("Deno-ESM / JS no duplicate Option/Result constructor", dup_ctor_tests);
    ("Wasm nested tuple patterns", tuple_pattern_tests);
    ("Nested constructor patterns discriminated (#731)", nested_ctor_tests) ]
