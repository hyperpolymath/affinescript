(* SPDX-License-Identifier: MPL-2.0 *)
(** The Lua backend's Int arithmetic and indexing match the interpreter.

    Three lowerings were wrong. Lua's `%` rounds down, so [7 % (0 - 2)] was
    -1 where the interpreter gives 1; it is now [math.fmod], which
    truncates. `x += y`, `-=` and `*=` were emitted as `x = y`, dropping the
    operator; they are now `x = x op y`, with the impure parts of the place
    bound first so they run once, as elaboration does for `/=`. And array
    indexing did not add 1 for Lua's 1-based tables, so [xs[0]] was [nil].

    The run test executes the output with Lua 5.3+ ([lua] on the PATH or
    [AFFINESCRIPT_LUA]) and prints a SKIP line when it is not installed; the
    text tests need nothing. *)

open Affinescript
module B = Test_int_div_backends

let program = {|
fn bump(mut c: [Int]) -> Int { c[0] = c[0] + 1; c[0] }
pub fn m1() -> Int { 7 % (0 - 2) }
pub fn m2() -> Int { (0 - 7) % 2 }
pub fn c1() -> Int { let mut n = 5; n += 3; n -= 1; n *= 2; n }
pub fn i1() -> Int { let xs = [10, 20, 30]; xs[0] + xs[2] }
pub fn i2() -> Int { let mut xs = [10, 20, 30]; xs[1] = 5; xs[1] }
pub fn i3() -> Int { let mut xs = [10, 20, 30]; xs[2] += 1; xs[2] }
pub fn i4() -> Int {
  let mut c = [0];
  let mut xs = [1, 2, 3];
  xs[bump(c)] *= 10;
  xs[1] * 100 + c[0]
}
|}

let names = [ "m1"; "m2"; "c1"; "i1"; "i2"; "i3"; "i4" ]

(* [i4] is 2001: the write lands in xs[1] (20, so 2000) and [bump] ran once
   (the 1). *)
let expected = [ "1"; "-1"; "14"; "40"; "5"; "31"; "2001" ]

let interp_agrees () =
  let prog, _, _, r = Test_int_div_typed.check program in
  (match r with Ok _ -> () | Error e -> Alcotest.fail (Typecheck.format_type_error e));
  match Interp.eval_program prog with
  | Error e -> Alcotest.fail (Value.show_eval_error e)
  | Ok env ->
    let shown = List.map (fun n ->
        match Value.lookup_env n env with
        | Ok f ->
          (match Interp.apply_function f [] with
           | Ok (Value.VInt i) -> string_of_int i
           | Ok v -> Alcotest.failf "%s: %s" n (Value.show_value v)
           | Error e -> Alcotest.failf "%s: %s" n (Value.show_eval_error e))
        | Error _ -> Alcotest.failf "no `%s`" n) names
    in
    Alcotest.(check (list string)) "the interpreter's values" expected shown

let lua_code () =
  let flat, symbols = B.typed_flat program in
  B.ok "Lua" (Lua_codegen.codegen_lua flat symbols)

let lua_runs () =
  match B.tool "lua" "AFFINESCRIPT_LUA" with
  | None -> print_endline "SKIP lua_arith: lua not installed"
  | Some lua ->
    let code = lua_code () in
    B.in_temp_dir (fun dir ->
        let file = B.write dir "arith.lua"
            (code ^ String.concat "" (List.map (Printf.sprintf "print(%s())\n") names)) in
        match B.run (Filename.quote lua ^ " " ^ Filename.quote file) with
        | Unix.WEXITED 0, out ->
          Alcotest.(check (list string)) "Lua computes as the interpreter does"
            expected (B.lines out)
        | _, out -> Alcotest.failf "lua failed:\n%s" out)

let contains = Test_int_div_js.contains
let count = Test_int_div_js.count_occurrences

(* The emitted text, for when Lua is not installed. *)
let modulo_text () =
  let code = lua_code () in
  (* Two uses, and the binding in the prelude. *)
  Alcotest.(check int) "both % are fmod" 3 (count ~needle:"__div_fmod" code);
  let at = Str.search_forward (Str.regexp_string Lua_codegen.prelude) code 0 in
  let from = at + String.length Lua_codegen.prelude in
  let body = String.sub code from (String.length code - from) in
  Alcotest.(check bool) "no bare % outside the prelude" false
    (contains ~needle:" % " body)

let compound_text () =
  let code = lua_code () in
  List.iter (fun s ->
      Alcotest.(check bool) s true (contains ~needle:s code))
    [ "n = (n + 3)"; "n = (n - 1)"; "n = (n * 2)" ]

let index_text () =
  let code = lua_code () in
  Alcotest.(check bool) "xs[0] reads the first element" true
    (contains ~needle:"xs[0 + 1]" code);
  Alcotest.(check bool) "the call in a compound place is bound once" true
    (try ignore (Str.search_forward (Str.regexp "local __div_[0-9]+ = bump(c)") code 0); true
     with Not_found -> false);
  Alcotest.(check int) "and called only there" 1 (count ~needle:"= bump(c)" code)

(* A renamed Lua keyword does not collide with a source name: `end` and
   `end_` stay two parameters (the interpreter gives 5). *)
let keyword_distinct () =
  let flat, symbols =
    B.typed_flat "pub fn f(end: Int, end_: Int) -> Int { end + end_ }\n" in
  let code = B.ok "Lua" (Lua_codegen.codegen_lua flat symbols) in
  Alcotest.(check bool) "two distinct parameters" true
    (contains ~needle:"function f(__div_end, end_)" code);
  match B.tool "lua" "AFFINESCRIPT_LUA" with
  | None -> print_endline "SKIP keyword_distinct: lua not installed"
  | Some lua ->
    B.in_temp_dir (fun dir ->
        let file = B.write dir "kw.lua" (code ^ "print(f(2, 3))\n") in
        match B.run (Filename.quote lua ^ " " ^ Filename.quote file) with
        | Unix.WEXITED 0, out ->
          Alcotest.(check (list string)) "f(2, 3)" [ "5" ] (B.lines out)
        | _, out -> Alcotest.failf "lua failed:\n%s" out)

let tests = [
  Alcotest.test_case "the interpreter gives the expected values" `Quick interp_agrees;
  Alcotest.test_case "Lua computes as the interpreter does" `Quick lua_runs;
  Alcotest.test_case "Int % truncates (math.fmod)" `Quick modulo_text;
  Alcotest.test_case "+=, -= and *= keep their operator" `Quick compound_text;
  Alcotest.test_case "array indices are shifted to 1-based" `Quick index_text;
  Alcotest.test_case "a renamed keyword stays distinct from source names" `Quick
    keyword_distinct;
]
