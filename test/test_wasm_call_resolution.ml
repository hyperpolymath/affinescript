(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 hyperpolymath *)

(** Core-wasm call resolution: a local shadows a top-level function, and a
    closure call always names a signature present in the type section.

    Two holes, both found by the #829 thread on `main` `ee211d3`:

    - silent: the generic [ExprApp] arm of [Codegen.gen_expr] looked up
      [func_indices] before [ctx.locals], so in
      `fn call(helper: fn(String) -> Int) -> Int { helper("x") }` the call
      went to a top-level `fn helper` instead of the argument (wasm printed
      7; the interpreter and Bun-ESM print 9);
    - loud: the three [CallIndirect] sites looked a signature up in the type
      section without adding it, so a higher-order function compiled before
      any function of its closure signature got the next free index, which a
      later, different type then took — the module failed validation.

    The run tests use Bun's WASI and SKIP where `bun` is not installed. *)

open Affinescript

let compile src =
  let prog = Parse_driver.parse_string ~file:"<wasm_call_resolution>" src in
  let loader = Module_loader.create (Module_loader.default_config ()) in
  match Resolve.resolve_program_with_loader prog loader with
  | Error (e, _) -> Alcotest.failf "resolve: %s" (Resolve.show_resolve_error e)
  | Ok (rctx, itc) ->
    match Typecheck.check_program ~import_types:itc.Typecheck.name_types
            rctx.symbols prog with
    | Error e -> Alcotest.failf "typecheck: %s" (Typecheck.format_type_error e)
    | Ok _ ->
      let prog = Opt.fold_constants_program
          (Typecheck.elaborate_string_concat prog) in
      match Codegen.generate_module ~loader prog with
      | Ok m -> m
      | Error e -> Alcotest.failf "codegen: %s" (Codegen.show_codegen_error e)

let bun_available () = Sys.command "bun --version > /dev/null 2>&1" = 0

let run_wasm (m : Wasm.wasm_module) : string list * Unix.process_status =
  let file = Filename.temp_file "wasm_call_resolution" ".wasm" in
  Wasm_encode.write_module_to_file file m;
  let ic = Unix.open_process_in ("bun run " ^ Filename.quote file ^ " 2>&1") in
  let rec read acc =
    match input_line ic with
    | l -> read (l :: acc)
    | exception End_of_file -> List.rev acc
  in
  let lines = read [] in
  let st = Unix.close_process_in ic in
  (try Sys.remove file with Sys_error _ -> ());
  (lines, st)

let expect_output what src expected =
  if not (bun_available ()) then
    Printf.printf "SKIP %s: bun not installed\n%!" what
  else begin
    let lines, st = run_wasm (compile src) in
    Alcotest.(check (list string)) what expected lines;
    Alcotest.(check bool) (what ^ ": exit 0") true (st = Unix.WEXITED 0)
  end

(* Every closure call names a signature that is in the type section. *)
let call_indirect_types_present (m : Wasm.wasm_module) =
  let ntypes = List.length m.types in
  let rec ok = function
    | Wasm.CallIndirect t -> t < ntypes
    | Wasm.Block (_, b) | Wasm.Loop (_, b) -> List.for_all ok b
    | Wasm.If (_, a, b) -> List.for_all ok a && List.for_all ok b
    | _ -> true
  in
  List.for_all (fun (f : Wasm.func) -> List.for_all ok f.f_body) m.funcs

(* The #829 reproduction: a parameter shadows a top-level fn. *)
let param_shadow_src = {|fn helper(s: String) -> Int { 7 }
fn call(helper: fn(String) -> Int) -> Int { helper("x") }
fn main() -> () { println(int_to_string(call(|s| 9))); }
|}

let test_wasm_param_shadows_fn () =
  expect_output "a parameter shadows a same-named fn" param_shadow_src [ "9" ]

(* A let-bound closure shadows a top-level fn too. *)
let let_shadow_src = {|fn helper(s: String) -> Int { 7 }
fn main() -> () {
  let helper = |s: String| 9;
  println(int_to_string(helper("x")));
}
|}

let test_wasm_let_shadows_fn () =
  expect_output "a let-bound closure shadows a same-named fn" let_shadow_src [ "9" ]

(* Without shadowing, the top-level fn is still called directly. *)
let no_shadow_src = {|fn helper(s: String) -> Int { 7 }
fn call(f: fn(String) -> Int) -> Int { helper("x") + f("x") }
fn main() -> () { println(int_to_string(call(|s| 9))); }
|}

let test_wasm_unshadowed_fn_still_direct () =
  expect_output "an unshadowed fn is still called" no_shadow_src [ "16" ]

(* A higher-order fn compiled before any function of its closure signature:
   was invalid wasm (call_indirect named a type not yet in the section). *)
let hof_first_src = {|fn call(f: fn(String) -> Int) -> Int { f("x") }
fn main() -> () { println(int_to_string(call(|s| 9))); }
|}

let test_wasm_call_indirect_type_interned () =
  List.iter (fun (what, src) ->
      Alcotest.(check bool) (what ^ ": every call_indirect type is in the type section")
        true (call_indirect_types_present (compile src)))
    [ ("param shadow", param_shadow_src); ("hof first", hof_first_src) ];
  expect_output "higher-order fn declared before its lambda" hof_first_src [ "9" ]

let tests = [
  Alcotest.test_case "parameter shadows a same-named fn (bun)" `Quick
    test_wasm_param_shadows_fn;
  Alcotest.test_case "let-bound closure shadows a same-named fn (bun)" `Quick
    test_wasm_let_shadows_fn;
  Alcotest.test_case "unshadowed fn still called directly (bun)" `Quick
    test_wasm_unshadowed_fn_still_direct;
  Alcotest.test_case "call_indirect signature is interned" `Quick
    test_wasm_call_indirect_type_interned;
]
