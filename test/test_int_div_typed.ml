(* SPDX-License-Identifier: MPL-2.0 *)
(** Division follows types (#478).

    JS has one number type, so the Bun, Deno, JS and userscript backends
    cannot tell [7 / 2] on Int (3) from [7.0 / 2.0] on Float (3.5). The type
    checker can: {!Typecheck.elaborate_division} marks every Float division,
    and the backends truncate every other one. These tests pin the three
    parts of that rule:

    - compound assignment is checked as the binary operation it abbreviates,
      so its operands have the types that operation needs;
    - the plain JS and userscript backends divide as the interpreter does in
      the cases the old syntactic classifier missed (the Bun backend is
      pinned by [tests/codegen-bun/int_div_typed] and the interpreter
      agreement test);
    - a program whose divisions were not elaborated is refused, by
      [elaborate_division] itself and by every backend, never lowered with a
      guess. *)

open Affinescript

let parse src = Parse_driver.parse_string ~file:"<int_div_typed>" src

let resolve prog =
  let loader = Module_loader.create (Module_loader.default_config ()) in
  match Resolve.resolve_program_with_loader prog loader with
  | Ok (ctx, tctx) -> (ctx, tctx, loader)
  | Error (e, _) -> Alcotest.fail (Resolve.show_resolve_error e)

let check src =
  let prog = parse src in
  let ctx, tctx, loader = resolve prog in
  let result =
    Typecheck.check_program ~import_types:tctx.Typecheck.name_types
      ctx.symbols prog
  in
  (prog, ctx, loader, result)

(* ---- compound assignment is typed as its binary operation ------------- *)

let accepts what src () =
  let _, _, _, r = check src in
  match r with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "%s: %s" what (Typecheck.format_type_error e)

let rejects what src () =
  let _, _, _, r = check src in
  match r with
  | Ok _ -> Alcotest.failf "%s was accepted" what
  | Error _ -> ()

let fn_body body = "pub fn f() -> () { " ^ body ^ " }\n"

let typing_cases = [
  ("Int /= Int", accepts, "let mut n = 9; n /= 2;");
  ("Float /= Float", accepts, "let mut x = 9.0; x /= 2.0;");
  ("Int += Int", accepts, "let mut n = 1; n += 2;");
  ("String -= String", rejects, {|let mut s = "a"; s -= "b";|});
  ("String += String", rejects, {|let mut s = "a"; s += "b";|});
  ("Bool /= Bool", rejects, "let mut b = true; b /= false;");
  ("Int /= Float", rejects, "let mut n = 9; n /= 2.0;");
  ("Float /= Int", rejects, "let mut x = 9.0; x /= 2;");
]

(* ---- the JS and userscript backends divide as the interpreter does ---- *)

(* Each Int case is one the syntactic classifier could not prove Int. *)
let program = {|
use prelude::{Some, None};
struct P { x: Int, y: Int }
enum Box { B(Int) }
fn apply(f: fn(Int) -> Int, n: Int) -> Int { f(n) }
pub fn field() -> Int { let p: P = #{ x: 7, y: 2 }; p.x / p.y }
pub fn binder() -> Int { match B(7) { B(n) => n / 2 } }
pub fn tuple() -> Int { let t = (7, 2); t.0 / t.1 }
pub fn lambda() -> Int { apply(fn(n: Int) => n / 2, 9) }
pub fn toward_zero() -> Int { match Some(0 - 9) { Some(n) => n / 2, None => 0 } }
pub fn compound() -> Int { let mut n = 9; n /= 2; n }
pub fn fdiv() -> Float { 7.0 / 2.0 }
pub fn fcompound() -> Float { let mut x = 9.0; x /= 2.0; x }
pub fn main() -> () {
  field(); binder(); tuple(); lambda();
  toward_zero(); compound(); fdiv(); fcompound();
}
|}

(* The value of each function, in the order [driver] prints them. *)
let expected = [ "3"; "3"; "3"; "4"; "-4"; "4"; "3.5"; "4.5" ]

(* Neither the JS-text nor the userscript target lowers [int_to_string] or
   [println] (#832), so the program returns values and a driver prints them. *)
let driver =
  "\nconsole.log([field(), binder(), tuple(), lambda(), toward_zero(), \
   compound(), fdiv(), fcompound()].join(\"\\n\"));\n"

let bun_available () = Sys.command "bun --version > /dev/null 2>&1" = 0

let run_js js =
  let file = Filename.temp_file "int_div_typed" ".mjs" in
  Out_channel.with_open_bin file (fun oc -> output_string oc js);
  let ic = Unix.open_process_in ("bun " ^ Filename.quote file ^ " 2>&1") in
  let out = In_channel.input_all ic in
  let st = Unix.close_process_in ic in
  (try Sys.remove file with Sys_error _ -> ());
  if st <> Unix.WEXITED 0 then Alcotest.failf "bun failed:\n%s" out;
  List.filter (( <> ) "") (String.split_on_char '\n' out)

(* The checked, elaborated, flattened program, as the CLI builds it. *)
let typed_flat_of src =
  let prog, ctx, loader, r = check src in
  (match r with
   | Ok _ -> ()
   | Error e -> Alcotest.fail (Typecheck.format_type_error e));
  (Module_loader.flatten_imports loader (Typecheck.elaborate_division prog),
   ctx.symbols)

let typed_flat () = typed_flat_of program

let runs_like_interp what emit () =
  if not (bun_available ()) then
    Printf.printf "SKIP %s: bun not installed\n%!" what
  else begin
    let flat, symbols = typed_flat () in
    match emit flat symbols with
    | Error e -> Alcotest.failf "%s: %s" what e
    | Ok js -> Alcotest.(check (list string)) what expected (run_js js)
  end

let js_text flat symbols =
  Result.map (fun js -> js ^ driver) (Js_codegen.codegen_js flat symbols)

(* A userscript runs in a page and its functions are private to it, so this
   reads the emitted divisions: the six Int ones truncate and the two Float
   ones do not. *)
let userscript_divides_by_type () =
  let flat, symbols = typed_flat () in
  match Codegen_userscript.codegen_userscript flat symbols with
  | Error e -> Alcotest.fail e
  | Ok js ->
    Alcotest.(check int) "six Int divisions truncate" 6
      (Test_int_div_js.count_occurrences ~needle:"Math.trunc(" js);
    Alcotest.(check int) "two Float divisions stay Float" 2
      (Test_int_div_js.count_occurrences ~needle:" / 2.0)" js)

(* ---- elaboration keeps what the backends rely on --------------------- *)

(* A `return` inside a Float division is refused as one inside an Int
   division is. [Ast.expr_contains_return] did not look inside an
   [ExprFloatBinary], so the Bun backend lowered the return into an IIFE and
   [f] returned 1.0. *)
let return_in_division_refused what src () =
  let flat, symbols = typed_flat_of src in
  match Codegen_deno.codegen_bun flat symbols with
  | Ok _ -> Alcotest.failf "%s: a return inside a division was lowered" what
  | Error msg ->
    Alcotest.(check bool) (what ^ ": " ^ msg) true
      (Test_int_div_js.contains ~needle:"return" msg)

(* A place's base is read before its index runs, as JS reads it: here the
   index replaces `rows[0]`, and the division must land in the row it
   replaced, leaving the new row's 20 (the interpreter gives 20). Binding
   only the impure index read the new row and gave 10. *)
let place_order = {|
fn replace_first(mut rows: [[Float]]) -> Int { rows[0] = [20.0]; 0 }
fn replace_first_int(mut rows: [[Int]]) -> Int { rows[0] = [20]; 0 }
pub fn g() -> Float {
  let mut rows = [[9.0]];
  rows[0][replace_first(rows)] /= 2.0;
  rows[0][0]
}
pub fn h() -> Int {
  let mut rows = [[9]];
  rows[0][replace_first_int(rows)] /= 2;
  rows[0][0]
}
|}

let base_read_before_index () =
  if not (bun_available ()) then
    Printf.printf "SKIP base_read_before_index: bun not installed\n%!"
  else begin
    let flat, symbols = typed_flat_of place_order in
    match Codegen_deno.codegen_bun flat symbols with
    | Error e -> Alcotest.fail e
    | Ok js ->
      Alcotest.(check (list string)) "g() h()" [ "20 20" ]
        (run_js (js ^ "\nconsole.log(g(), h());\n"))
  end

(* ---- an unelaborated program is refused ------------------------------- *)

let unchecked src =
  let prog = parse src in
  let ctx, _, loader = resolve prog in
  (Module_loader.flatten_imports loader prog, ctx.symbols)

let refuses what emit src () =
  let flat, symbols = unchecked src in
  match emit flat symbols with
  | Ok _ -> Alcotest.failf "%s lowered a division it was not told the type of" what
  | Error msg ->
    Alcotest.(check bool) (what ^ " names #478: " ^ msg) true
      (Test_int_div_js.contains ~needle:"#478" msg)

let division = "pub fn f(a: Int, b: Int) -> Int { a / b }\n"
let compound_division = "pub fn f() -> Int { let mut n = 9; n /= 2; n }\n"
let no_division = "pub fn f(a: Int, b: Int) -> Int { a * b }\n"

let backends = [
  ("Bun-ESM", Codegen_deno.codegen_bun);
  ("Deno-ESM", Codegen_deno.codegen_deno);
  ("JS", Js_codegen.codegen_js);
  ("userscript", fun p s -> Codegen_userscript.codegen_userscript p s);
]

let elaborate_refuses_unchecked () =
  match Typecheck.elaborate_division (parse division) with
  | _ -> Alcotest.fail "elaborate_division accepted a program it never checked"
  | exception Invalid_argument msg ->
    Alcotest.(check bool) msg true (Test_int_div_js.contains ~needle:"#478" msg)

let elaborate_refuses_rebuilt () =
  let prog, _, _, r = check division in
  (match r with Ok _ -> () | Error e -> Alcotest.fail (Typecheck.format_type_error e));
  let rebuilt = { prog with Ast.prog_decls = List.map Fun.id prog.prog_decls } in
  match Typecheck.elaborate_division rebuilt with
  | _ -> Alcotest.fail "elaborate_division accepted a rebuilt program"
  | exception Invalid_argument _ -> ()

let tests =
  List.map (fun (what, expect, body) ->
      Alcotest.test_case what `Quick (expect what (fn_body body)))
    typing_cases
  @ [ Alcotest.test_case "JS divides as the interpreter does" `Quick
        (runs_like_interp "JS" js_text);
      Alcotest.test_case "userscript divides by type" `Quick
        userscript_divides_by_type;
      Alcotest.test_case "elaborate_division refuses an unchecked program" `Quick
        elaborate_refuses_unchecked;
      Alcotest.test_case "elaborate_division refuses a rebuilt program" `Quick
        elaborate_refuses_rebuilt;
      Alcotest.test_case "a return inside a Float division is refused" `Quick
        (return_in_division_refused "Float"
           "pub fn f() -> Float { let _ = { 8.0 / { return 6.0; 2.0 } }; 1.0 }\n");
      Alcotest.test_case "a return inside an Int division is refused" `Quick
        (return_in_division_refused "Int"
           "pub fn f() -> Int { let _ = { 8 / { return 6; 2 } }; 1 }\n");
      Alcotest.test_case "a place's base is read before its index runs" `Quick
        base_read_before_index ]
  @ List.concat_map (fun (name, emit) ->
      [ Alcotest.test_case (name ^ " refuses an unelaborated /") `Quick
          (refuses name emit division);
        Alcotest.test_case (name ^ " refuses an unelaborated /=") `Quick
          (refuses name emit compound_division);
        Alcotest.test_case (name ^ " still compiles a program with no /") `Quick
          (fun () ->
             let flat, symbols = unchecked no_division in
             match emit flat symbols with
             | Ok _ -> ()
             | Error e -> Alcotest.failf "%s: %s" name e) ])
    backends
