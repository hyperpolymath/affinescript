(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #848: a write through a [mut] parameter must reach the caller, or the
    backend must refuse the program by name (ADR-028's gate). It must never
    compile and quietly lose the write.

    Core-WASM writes through: the callee copies each [mut] parameter out to a
    write-back global on every return, and the caller stores it back into the
    argument variable. tests/codegen/mut_param_writeback.affine checks the
    values at runtime. This file pins the shapes that fail loudly:
    - on WASM, an [&mut] expression and a non-variable [mut] argument;
    - on Bun-ESM, an [&mut] expression and any reassignment of a [mut]
      parameter. *)

open Affinescript

let frontend src =
  let prog = Parse_driver.parse_string ~file:"<848>" src in
  let loader = Module_loader.create (Module_loader.default_config ()) in
  match Resolve.resolve_program_with_loader prog loader with
  | Error (e, _) -> Alcotest.failf "resolve: %s" (Resolve.show_resolve_error e)
  | Ok (ctx, _) ->
    (match Typecheck.check_program ctx.symbols prog with
     | Error e -> Alcotest.failf "typecheck: %s" (Typecheck.format_type_error e)
     | Ok _ -> (prog, ctx))

let wasm src =
  let prog, _ = frontend src in
  match Codegen.generate_module (Opt.fold_constants_program prog) with
  | Ok _ -> Ok ()
  | Error e -> Error (Codegen.show_codegen_error e)

let bun src =
  let prog, ctx = frontend src in
  match Codegen_deno.codegen_bun prog ctx.symbols with
  | Ok js -> Ok js
  | Error e -> Error e

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let expect_named what needle = function
  | Ok _ -> Alcotest.failf "%s: compiled, but the write would be lost" what
  | Error msg when contains msg needle && contains msg "#848" -> ()
  | Error msg -> Alcotest.failf "%s: expected a #848 error naming %S, got: %s" what needle msg

let set_src =
  "fn set(mut m: Int) -> Int { m = 100; return 0; }\n\
   pub fn main() -> Int { let mut x = 5; let _z = set(x); x }\n"

let mut_ref_src =
  "pub fn main() -> Int { let mut x = 5; let r = &mut x; *r = 100; x }\n"

let tests = [
  Alcotest.test_case "wasm: mut param write-through compiles" `Quick (fun () ->
    match wasm set_src with
    | Ok () -> ()
    | Error e -> Alcotest.failf "should compile: %s" e);
  Alcotest.test_case "wasm: &mut expression is a named error" `Quick (fun () ->
    (* The parse front door refuses `&mut` in v1 (ADR-028 option E, #553;
       see the next test). The backend fence stays as defence in depth, so
       it is exercised on the internal post-v1 route. *)
    expect_named "&mut on wasm" "&mut"
      (V1_surface.with_post_v1_references (fun () -> wasm mut_ref_src)));
  Alcotest.test_case "v1: &mut expression is refused at parse (option E, #553)" `Quick
    (fun () ->
      match Parse_driver.parse_string ~file:"<848>" mut_ref_src with
      | _ -> Alcotest.fail "&mut parsed: the v1 gate (ADR-028 option E) is off"
      | exception Parse_driver.Parse_error (msg, _) ->
        if not (contains msg "#553" && contains msg "v1") then
          Alcotest.failf "refusal does not name v1 and #553: %s" msg);
  Alcotest.test_case "wasm: a tuple element as a mut argument is a named error" `Quick
    (fun () ->
      expect_named "element argument" "only a variable"
        (wasm
           "fn set(mut m: Int) -> Int { m = 1; 0 }\n\
            pub fn main() -> Int { let t = (5, 6); let _z = set(t.0); 0 }\n"));
  Alcotest.test_case "bun: reassigning a mut param is a named error" `Quick (fun () ->
    expect_named "mut param on bun" "`mut` parameter `m`" (bun set_src));
  Alcotest.test_case "bun: compound assignment to a mut param is a named error" `Quick
    (fun () ->
      expect_named "m += on bun" "`mut` parameter `m`"
        (bun "fn bump(mut m: Int) -> Int { m += 1; m }\n\
              pub fn main() -> Int { let mut x = 5; bump(x) }\n"));
  (* stdlib/option.affine defines `take(mut opt)`; a program that never
     calls such a function must still compile, or the whole module would be
     unusable on Bun. *)
  Alcotest.test_case "bun: defining an uncalled mut-reassigning fn compiles" `Quick
    (fun () ->
      match bun "fn set(mut m: Int) -> Int { m = 100; 0 }\n\
                 pub fn main() -> Int { 7 }\n" with
      | Ok _ -> ()
      | Error e -> Alcotest.failf "nothing is lost until it is called: %s" e);
  Alcotest.test_case "bun: &mut expression is a named error" `Quick (fun () ->
    expect_named "&mut on bun" "&mut"
      (V1_surface.with_post_v1_references (fun () -> bun mut_ref_src)));
  Alcotest.test_case "bun: a mut param that is only read still compiles" `Quick (fun () ->
    match bun "fn peek(mut m: Int) -> Int { m + 1 }\n\
               pub fn main() -> Int { let mut x = 5; peek(x) }\n" with
    | Ok _ -> ()
    | Error e -> Alcotest.failf "a read-only mut param loses nothing: %s" e);
]
