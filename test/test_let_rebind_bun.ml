(* SPDX-License-Identifier: MPL-2.0 *)
(** Bun-ESM: a [let] that reads or shadows an enclosing name (#827).

    A JS [const x] is in its temporal dead zone for its whole block, so
    [const x = (x + 1)] threw [ReferenceError], and a [let] rebinding a
    parameter emitted [function p(x) { const x = ... }], a [SyntaxError]
    that stopped the module loading. The binder is now emitted under a
    fresh [x$N]. These tests check the emitted JS; the run-time behaviour
    is checked by [tests/codegen-bun/let_rebind]. *)

open Affinescript

let emit src =
  let prog = Parse_driver.parse_string ~file:"<let_rebind>" src in
  let loader = Module_loader.create (Module_loader.default_config ()) in
  let ctx = match Resolve.resolve_program_with_loader prog loader with
    | Ok (ctx, _) -> ctx
    | Error (e, _) -> Alcotest.fail (Resolve.show_resolve_error e)
  in
  (* #478: divisions are told apart by type, as the compiler does it. *)
  (match Typecheck.check_program ctx.symbols prog with
   | Ok _ -> ()
   | Error e -> Alcotest.fail (Typecheck.format_type_error e));
  let prog = Typecheck.elaborate_division prog in
  match Codegen_deno.codegen_bun prog ctx.symbols with
  | Error e -> Alcotest.fail e
  | Ok js -> js

let count needle js = Test_int_div_js.count_occurrences ~needle js

let absent what needle js =
  Alcotest.(check int) what 0 (count needle js)

let present what needle js =
  if count needle js = 0 then Alcotest.failf "%s: %S not in output" what needle

let tests = [
  Alcotest.test_case "let rebinding a parameter is renamed" `Quick (fun () ->
    let js = emit {|pub fn p(x: Int) -> Int { let x = x + 1; x * 10 }|} in
    absent "no second declaration of the parameter" "const x =" js;
    present "the rebinding is fresh" "const x$" js);
  Alcotest.test_case "nested let reading the outer name is renamed" `Quick (fun () ->
    let js = emit {|pub fn f(n: Int) -> Int {
      let x = n;
      let y = { let x = x + 1; x };
      y + x
    }|} in
    absent "no const reading itself" "const x = (x + 1)" js;
    present "the inner binding is fresh" "const x$" js);
  Alcotest.test_case "a fresh name is used by later references" `Quick (fun () ->
    let js = emit {|pub fn m(x: Int) -> Int { let mut x = x; x = x + 5; x }|} in
    absent "no second declaration" "let x =" js;
    present "assignment targets the fresh name" "= (x$" js);
  Alcotest.test_case "an unshadowed let keeps its name" `Quick (fun () ->
    let js = emit {|pub fn g(n: Int) -> Int { let total = n + 1; total }|} in
    present "plain binding" "const total = (n + 1)" js;
    absent "no rename" "total$" js);
  Alcotest.test_case "Int-returning lambda parameter truncates" `Quick (fun () ->
    let js = emit {|pub fn f(s: String) -> Int {
      let g = fn(len: String -> Int) => len(s) / 2;
      g(fn(t: String) => 5)
    }|} in
    Alcotest.(check int) "len(s) / 2 truncates" 1 (count "Math.trunc(" js));
  Alcotest.test_case "Float lambda parameter shadows an outer Int" `Quick (fun () ->
    let js = emit {|pub fn f(x: Int, y: Int) -> Float {
      let g = fn(x: Float, y: Float) => x / y;
      g(5.0, 2.0)
    }|} in
    Alcotest.(check int) "x / y does not truncate" 0 (count "Math.trunc(" js));
]
