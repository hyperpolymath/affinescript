(* SPDX-License-Identifier: MPL-2.0 *)
(** #833 — the tree-walking interpreter must run every program the type
    checker accepts, and agree with the compiled backends on the result.

    Each case below was refused or miscomputed by [Interp] before the fix:

    - a function that calls itself ([Unbound variable: g]);
    - a function that calls one declared after it, and mutual recursion;
    - a private recursive function inside an imported module;
    - `let mut` / `const mut` assignment, compound assignment, and assignment
      to an array element, a record field and a tuple component
      ([Expected mutable reference]);
    - an early `return`, which evaluated its operand and then carried on
      (a silently wrong value: `if c { return 1; } 2` yielded 2);
    - an imported `Some` / `None` / `Ok` / `Err`, and so `string::char_at`
      ([Unbound variable: Some]);
    - `println` of a String, which printed a quoted, escaped literal.

    Every program goes through the whole frontend that `check` and `compile`
    use (resolve, [Typecheck.check_program], borrow, quantity), so a case can
    only pass on a program the language accepts. Its interpreter output is
    compared with the expected lines and, when [bun] is installed, with the
    output of the same program compiled by the Bun-ESM backend. *)

open Affinescript

let fresh_dir tag =
  let dir = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "as_interp_%s_%d" tag (Unix.getpid ())) in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  dir

let write_file dir rel body =
  let oc = open_out (Filename.concat dir rel) in
  output_string oc body;
  close_out oc

(** Parse and check [src] as `check` / `compile` do. Returns the program,
    its symbols and the loader that holds its imports. Modules in [files]
    are written next to it. *)
let frontend ?(files = []) what src =
  let dir = fresh_dir "prog" in
  List.iter (fun (rel, body) -> write_file dir rel body) files;
  let prog =
    try Parse_driver.parse_string ~file:("<" ^ what ^ ">") src
    with Parse_driver.Parse_error (m, sp) ->
      Alcotest.failf "%s: parse error at %s: %s" what (Span.show sp) m
  in
  let loader = Module_loader.create
      { (Module_loader.default_config ()) with current_dir = dir } in
  match Resolve.resolve_program_with_loader prog loader with
  | Error (e, _) ->
    Alcotest.failf "%s: resolve: %s" what (Resolve.show_resolve_error e)
  | Ok (rctx, tctx) ->
    (match Typecheck.check_program ~import_types:tctx.Typecheck.name_types
             rctx.symbols prog with
     | Error e ->
       Alcotest.failf "%s: typecheck: %s" what (Typecheck.format_type_error e)
     | Ok _ -> ());
    (match Borrow.check_program rctx.symbols prog with
     | Error e ->
       Alcotest.failf "%s: borrow: %s" what (Borrow.show_borrow_error e)
     | Ok () -> ());
    (match Quantity.check_program_quantities prog with
     | Error _ -> Alcotest.failf "%s: quantity error" what
     | Ok () -> ());
    (prog, rctx.symbols, loader)

let lines_of s =
  match List.rev (String.split_on_char '\n' s) with
  | "" :: rest -> List.rev rest
  | all -> List.rev all

(** Run [f] with the process's standard output redirected to a file, and
    return what was written. The interpreter's `println` writes to the real
    stdout, so this is the only way to see it. *)
let capture_stdout f =
  let file = Filename.temp_file "as_interp_out" ".txt" in
  flush stdout;
  let saved = Unix.dup Unix.stdout in
  let fd = Unix.openfile file [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
  Unix.dup2 fd Unix.stdout;
  Unix.close fd;
  let restore () =
    flush stdout;
    Unix.dup2 saved Unix.stdout;
    Unix.close saved
  in
  let result = try f () with e -> restore (); raise e in
  restore ();
  let out = In_channel.with_open_bin file In_channel.input_all in
  (try Sys.remove file with Sys_error _ -> ());
  (result, out)

(** Run the program's `main` on the interpreter; return its stdout lines. *)
let interp_lines what (prog, _symbols, loader) =
  let flat = Module_loader.flatten_imports loader prog in
  let result, out = capture_stdout (fun () ->
      match Interp.eval_program flat with
      | Error e -> Error ("eval: " ^ Value.show_eval_error e)
      | Ok env ->
        (match Value.lookup_env "main" env with
         | Error _ -> Error "no `main`"
         | Ok f ->
           (match Interp.apply_function f [] with
            | Ok _ -> Ok ()
            | Error e -> Error ("main: " ^ Value.show_eval_error e))))
  in
  match result with
  | Ok () -> lines_of out
  | Error m -> Alcotest.failf "%s: interpreter: %s" what m

let bun_available () = Sys.command "bun --version > /dev/null 2>&1" = 0

(** Compile the program with the Bun-ESM backend and run it; return its
    stdout lines. *)
let bun_lines what (prog, symbols, loader) =
  let flat =
    Module_loader.flatten_imports loader (Typecheck.elaborate_division prog) in
  match Codegen_deno.codegen_bun flat symbols with
  | Error e -> Alcotest.failf "%s: Bun-ESM codegen: %s" what e
  | Ok js ->
    let dir = fresh_dir "bun" in
    let file = Filename.concat dir "prog.bun.js" in
    write_file dir "prog.bun.js" js;
    let ic = Unix.open_process_in ("bun " ^ Filename.quote file ^ " 2>&1") in
    let out = In_channel.input_all ic in
    let st = Unix.close_process_in ic in
    if st <> Unix.WEXITED 0 then
      Alcotest.failf "%s: bun exited abnormally:\n%s" what out;
    lines_of out

(** The interpreter prints [expected], and so does Bun-ESM. *)
let agrees ?files what expected src () =
  let checked = frontend ?files what src in
  Alcotest.(check (list string)) (what ^ ": interpreter") expected
    (interp_lines what checked);
  if bun_available () then
    Alcotest.(check (list string)) (what ^ ": Bun-ESM") expected
      (bun_lines what checked)
  else
    Printf.printf "SKIP %s (Bun-ESM comparison): bun not installed\n%!" what

(* ---- recursion and declaration order ------------------------------------ *)

let self_recursion = agrees "self-recursion" [ "6"; "3628800"; "610" ] {|
fn g(x: Int) -> Int { if x <= 0 { 0 } else { g(x - 1) + 2 } }
fn fact(n: Int) -> Int { if n <= 1 { 1 } else { n * fact(n - 1) } }
fn fib(n: Int) -> Int { if n < 2 { return n; } return fib(n - 1) + fib(n - 2); }
pub fn main() -> () {
  println(int_to_string(g(3)));
  println(int_to_string(fact(10)));
  println(int_to_string(fib(15)));
}
|}

let forward_reference = agrees "forward reference" [ "3" ] {|
pub fn main() -> () { println(int_to_string(helper())); }
fn helper() -> Int { 3 }
|}

let mutual_recursion = agrees "mutual recursion" [ "even"; "odd" ] {|
fn is_even(n: Int) -> Bool { if n == 0 { true } else { is_odd(n - 1) } }
fn is_odd(n: Int) -> Bool { if n == 0 { false } else { is_even(n - 1) } }
fn say(n: Int) -> () { if is_even(n) { println("even"); } else { println("odd"); } }
pub fn main() -> () { say(10); say(7); }
|}

(* A constant's initialiser may call a function declared after it; a
   function may read a constant declared after it. *)
let const_and_fn_order = agrees "const / fn order" [ "44" ] {|
const mut counter: Int = 0;
const K: Int = base() + 1;
fn bump() -> Int { counter = counter + 1; counter }
fn base() -> Int { 40 }
pub fn main() -> () { bump(); bump(); bump(); println(int_to_string(counter + K)); }
|}

(* The first shape #833 reports for imports: a private, recursive function
   (and a mutually recursive pair) inside an imported module. *)
let imported_recursion =
  agrees "recursion in an imported module" [ "8"; "-6" ]
    ~files:[ ("recmod.affine", {|module recmod;
fn g(x: Int) -> Int { if x <= 0 { 0 } else { g(x - 1) + 2 } }
fn is_even(n: Int) -> Bool { if n == 0 { true } else { is_odd(n - 1) } }
fn is_odd(n: Int) -> Bool { if n == 0 { false } else { is_even(n - 1) } }
pub fn twice(x: Int) -> Int { if is_even(x) { g(x) } else { 0 - g(x) } }
|}) ]
    {|
use recmod::{twice};
pub fn main() -> () {
  println(int_to_string(twice(4)));
  println(int_to_string(twice(3)));
}
|}

(* ---- mutable bindings --------------------------------------------------- *)

let let_mut_while = agrees "let mut + while" [ "3" ] {|
pub fn main() -> () {
  let mut k = 0;
  while k < 3 { k = k + 1; }
  println(int_to_string(k));
}
|}

let let_mut_for = agrees "let mut + for" [ "6"; "2" ] {|
fn count(xs: [Int]) -> Int {
  let mut n = 0;
  for x in xs { if x > 1 { n = n + 1; } }
  n
}
pub fn main() -> () {
  let mut s = 0;
  for x in [1, 2, 3] { s = s + x; }
  println(int_to_string(s));
  println(int_to_string(count([1, 2, 3])));
}
|}

(* The operator of a compound assignment was ignored: `a += 5` stored 5. *)
let compound_assignment = agrees "compound assignment" [ "9"; "6" ] {|
pub fn main() -> () {
  let mut a = 10; a += 5; a -= 3; a *= 4; a /= 5;
  println(int_to_string(a));
  let mut s = 0;
  for x in [1, 2, 3] { s += x; }
  println(int_to_string(s));
}
|}

(* #478: the interpreter and Bun-ESM divide alike wherever the operands come
   from, including an imported module and a place whose index has an effect.
   Before the fix, Bun-ESM printed 3.5 for every Int case but the last two. *)
let division_by_type =
  agrees "division follows types (#478)"
    [ "3"; "3"; "3"; "4"; "-4"; "4"; "4"; "41"; "3.5"; "3.5"; "4.5"; "5.5" ]
    ~files:[ ("divmod.affine", {|module divmod;
pub fn half(n: Int) -> Int { n / 2 }
pub fn ratio(a: Float, b: Float) -> Float { a / b }
|}) ]
    {|
use prelude::{Some, None};
use divmod::{half, ratio};
struct P { x: Int, y: Int }
enum Box { B(Int) }
fn apply(f: fn(Int) -> Int, n: Int) -> Int { f(n) }
fn bump(mut c: [Int]) -> Int { c[0] = c[0] + 1; 0 }
pub fn main() -> () {
  let p: P = #{ x: 7, y: 2 };
  println(int_to_string(p.x / p.y));
  println(int_to_string(match B(7) { B(n) => n / 2 }));
  let t = (7, 2);
  println(int_to_string(t.0 / t.1));
  println(int_to_string(apply(fn(n: Int) => n / 2, 9)));
  println(int_to_string(match Some(0 - 9) { Some(n) => n / 2, None => 0 }));
  println(int_to_string(half(9)));
  let mut n = 9; n /= 2;
  println(int_to_string(n));
  let mut c = [0]; let mut xs = [9, 8]; xs[bump(c)] /= 2;
  println(int_to_string(xs[0] * 10 + c[0]));
  println(float_to_string(7.0 / 2.0));
  println(float_to_string(ratio(7.0, 2.0)));
  let mut x = 9.0; x /= 2.0;
  println(float_to_string(x));
  let mut d = [0]; let mut ys = [9.0]; ys[bump(d)] /= 2.0;
  println(float_to_string(ys[0] + float(d[0])));
}
|}

let aggregate_assignment =
  agrees "array / record / tuple assignment" [ "23"; "17"; "9" ] {|
pub fn main() -> () {
  let mut a = [1, 2, 3];
  a[1] = 9;
  a[2] += 10;
  println(int_to_string(a[0] + a[1] + a[2]));
  let mut r = #{x: 1, y: 2};
  r.x = 5;
  r.y += 10;
  println(int_to_string(r.x + r.y));
  let mut t = (1, 2);
  t.0 = 7;
  println(int_to_string(t.0 + t.1));
}
|}

(* A block's `let mut` shadows, and does not disturb, an enclosing one. *)
let shadowed_mut = agrees "shadowed let mut" [ "5"; "1" ] {|
pub fn main() -> () {
  let mut n = 1;
  { let mut n = 4; n = n + 1; println(int_to_string(n)); };
  println(int_to_string(n));
}
|}

(* ---- early return ------------------------------------------------------- *)

let early_return = agrees "early return" [ "300"; "-1"; "1"; "2"; "2"; "-1" ] {|
fn f(n: Int) -> Int {
  let mut i = 0;
  while i < 10 { if i == n { return i * 100; } i = i + 1; }
  return 0 - 1;
}
fn h(n: Int) -> Int { if n > 0 { return 1; } 2 }
fn find(xs: [Int], want: Int) -> Int {
  let mut i = 0;
  for x in xs { if x == want { return i; } i = i + 1; }
  0 - 1
}
pub fn main() -> () {
  println(int_to_string(f(3)));
  println(int_to_string(f(20)));
  println(int_to_string(h(5)));
  println(int_to_string(h(0)));
  println(int_to_string(find([4, 5, 6], 6)));
  println(int_to_string(find([4, 5, 6], 7)));
}
|}

(* `return` in a lambda leaves the lambda, not the function around it. *)
let return_in_lambda = agrees "return in a lambda" [ "11"; "12" ] {|
fn f(n: Int) -> Int {
  let g = |x: Int| -> Int { if x > 0 { return 1; } 2 };
  let a = g(n);
  a + 10
}
pub fn main() -> () { println(int_to_string(f(5))); println(int_to_string(f(0))); }
|}

(* ---- preamble constructors, println ------------------------------------- *)

let option_result_ctors =
  agrees "imported Some / None / Ok / Err" [ "7"; "none"; "1"; "no" ] {|
use prelude::{Option, Some, None, Result, Ok, Err};
fn pick(b: Bool) -> Option<Int> { if b { Some(7) } else { None } }
fn res(b: Bool) -> Result<Int, String> { if b { Ok(1) } else { Err("no") } }
pub fn main() -> () {
  match pick(true) { Some(x) => println(int_to_string(x)), None => println("none") }
  match pick(false) { Some(x) => println(int_to_string(x)), None => println("none") }
  match res(true) { Ok(x) => println(int_to_string(x)), Err(e) => println(e) }
  match res(false) { Ok(x) => println(int_to_string(x)), Err(e) => println(e) }
}
|}

let string_char_at = agrees "string::char_at" [ "some"; "none" ] {|
use prelude::{Option, Some, None};
use string::{char_at};
fn probe(i: Int) -> () {
  match char_at("abc", i) { Some(c) => println("some"), None => println("none") }
}
pub fn main() -> () { probe(1); probe(9); }
|}

let println_raw_string = agrees "println writes the string itself"
    [ "plain"; "a \"quoted\" word"; "tab\there" ] {|
pub fn main() -> () {
  println("plain");
  println("a \"quoted\" word");
  println("tab\there");
}
|}

(* ---- still loud --------------------------------------------------------- *)

(* The borrow checker rejects an assignment to a binding that is not `mut`.
   [Interp] can be handed a program that skipped it; it must then stop, not
   invent a cell. *)
let immutable_assignment_fails () =
  let prog = Parse_driver.parse_string ~file:"<imm>"
      "fn main() -> Int { let k = 0; k = k + 1; k }" in
  let outcome =
    match Interp.eval_program prog with
    | Error e -> Error (Value.show_eval_error e)
    | Ok env ->
      (match Value.lookup_env "main" env with
       | Error e -> Error (Value.show_eval_error e)
       | Ok f ->
         (match Interp.apply_function f [] with
          | Ok v -> Ok (Value.show_value v)
          | Error e -> Error (Value.show_eval_error e)))
  in
  Alcotest.(check (result string string)) "assignment to an immutable binding"
    (Error "Type mismatch: Cannot assign to `k`: it is not declared `mut`")
    outcome

(* A mutable binding's cell never becomes a value: a copy taken before an
   assignment keeps the old content. *)
let cell_does_not_escape = agrees "a read of a let mut is a value" [ "1"; "2" ] {|
pub fn main() -> () {
  let mut n = 1;
  let before = n;
  n = n + 1;
  println(int_to_string(before));
  println(int_to_string(n));
}
|}

(* ---- the CLI: `eval` uses the checker `compile` uses -------------------- *)

(* The compiler binary, built next to this test (a dependency in test/dune);
   found from the test executable so that the working directory is free. *)
let cli =
  Filename.concat (Filename.dirname Sys.executable_name)
    (Filename.concat Filename.parent_dir_name (Filename.concat "bin" "main.exe"))

let run_cli args file =
  let ic = Unix.open_process_in
      (Printf.sprintf "%s %s %s 2>&1" (Filename.quote cli) args
         (Filename.quote file)) in
  let out = In_channel.input_all ic in
  (lines_of out, Unix.close_process_in ic)

(* `affinescript eval` folded [Typecheck.check_decl] itself and so rejected
   these two with a type error ([Unbound variable: helper]). *)
let cli_eval_forward_and_mutual () =
  let dir = fresh_dir "cli" in
  write_file dir "fwd.affine"
    "pub fn main() -> () { println(int_to_string(helper())); }\n\
     fn helper() -> Int { 3 }\n";
  write_file dir "mutual.affine"
    "fn is_even(n: Int) -> Bool { if n == 0 { true } else { is_odd(n - 1) } }\n\
     fn is_odd(n: Int) -> Bool { if n == 0 { false } else { is_even(n - 1) } }\n\
     pub fn main() -> () { if is_even(10) { println(\"even\"); } else { println(\"odd\"); } }\n";
  let check what args file expected =
    let lines, st = run_cli args (Filename.concat dir file) in
    Alcotest.(check (list string)) what expected lines;
    Alcotest.(check bool) (what ^ ": exit 0") true (st = Unix.WEXITED 0)
  in
  check "eval: forward reference" "eval" "fwd.affine" [ "3" ];
  check "eval: mutual recursion" "eval" "mutual.affine" [ "even" ];
  check "eval --json: mutual recursion" "eval --json" "mutual.affine"
    [ "even"; {|{"diagnostics":[],"success":true,"version":1}|} ]

let tests = [
  Alcotest.test_case "self-recursion" `Quick self_recursion;
  Alcotest.test_case "forward reference" `Quick forward_reference;
  Alcotest.test_case "mutual recursion" `Quick mutual_recursion;
  Alcotest.test_case "const and fn in either order" `Quick const_and_fn_order;
  Alcotest.test_case "recursion in an imported module" `Quick imported_recursion;
  Alcotest.test_case "let mut in a while loop" `Quick let_mut_while;
  Alcotest.test_case "let mut in a for loop" `Quick let_mut_for;
  Alcotest.test_case "compound assignment" `Quick compound_assignment;
  Alcotest.test_case "division follows types (#478)" `Quick division_by_type;
  Alcotest.test_case "array / record / tuple assignment" `Quick aggregate_assignment;
  Alcotest.test_case "shadowed let mut" `Quick shadowed_mut;
  Alcotest.test_case "a read of a let mut is a value" `Quick cell_does_not_escape;
  Alcotest.test_case "early return" `Quick early_return;
  Alcotest.test_case "return in a lambda" `Quick return_in_lambda;
  Alcotest.test_case "imported Some / None / Ok / Err" `Quick option_result_ctors;
  Alcotest.test_case "string::char_at" `Quick string_char_at;
  Alcotest.test_case "println writes the string itself" `Quick println_raw_string;
  Alcotest.test_case "assignment to an immutable binding fails" `Quick
    immutable_assignment_fails;
  Alcotest.test_case "CLI eval: forward and mutual references" `Quick
    cli_eval_forward_and_mutual;
]
