(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #935: two variables that share a name are two variables to the borrow
    checker.

    It finds a variable by name, so an inner binding used to share the outer
    one's record. A move of either made the other moved (a valid program was
    refused), and an assignment to the inner one revived the outer one (a use
    after move was accepted: H1 and H3). [Borrow.separate_names] now gives each
    binding a name of its own before the check.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let prelude =
  "module P;\n\
   struct P { s: String }\n\
   enum Opt { No, Yes(P) }\n\
   fn eat(own p: P) -> Int = 1;\n\
   fn look(ref p: P) -> Int = 1;\n\
   fn mk() -> P = P #{ s: \"n\" };\n\
   fn take(f: String -> P) -> Int = 1;\n"

let main body = prelude ^ "pub fn main() -> Int {\n" ^ body ^ "\n}\n"

(* The message must name the variable as the source spells it. *)
let expect_use_after_move name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.UseAfterMove (p, _, _)) ->
    Alcotest.(check string) (name ^ ": variable named") "v" (Borrow.format_place p)
  | v -> Alcotest.failf "%s: expected use-after-move, got %s" name (show v)

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let refuse (name, src) =
  Alcotest.test_case name `Quick (fun () -> expect_use_after_move name src)

let accept (name, src) =
  Alcotest.test_case name `Quick (fun () -> expect_passed name src)

let v = "let v = mk(); "

(* `v` is moved, an inner `v` lives and dies, `v` is used again. *)
let reused inner = main (v ^ "let a = eat(v); " ^ inner ^ " let c = eat(v); a + c")

let holes = [
  "H1: assigning to a block's own v does not revive the outer v",
  reused "let z = { let mut v = mk(); v = mk(); 0 };";
  "H2: nor does assigning to a closure's own v",
  reused "let f = fn(n: Int) => { let mut v = mk(); v = mk(); n };";
  "H3: nor to a loop body's own v",
  reused "for n in [1, 2] { let mut v = mk(); v = mk(); }";
  "H4: nor to a match arm's own v",
  reused "let z = match No { No => { let mut v = mk(); v = mk(); 0 }, Yes(_) => 1 };";
]

let still_refused = [
  "R1: an inner block binds v", reused "let z = { let v = 2; v };";
  "R2: a closure parameter is v", reused "let z = take(fn(v) => P #{ s: v });";
  "R3: a loop variable is v", reused "for v in [1, 2] { let q = v; }";
  "R4: a match binds v",
  reused "let z = match Yes(mk()) { Yes(v) => eat(v), No => 0 };";
  "R5: the inner v itself is used twice",
  main "let v = 1; { let v = mk(); let a = eat(v); let b = eat(v); a + b }";
]

let accepted = [
  "A1: two closures with a parameter of one name",
  main "let a = take(fn(v) => P #{ s: v }); let b = take(fn(v) => P #{ s: v }); a + b";
  "A2: a closure's parameter, then a variable of that name",
  main (Printf.sprintf "let a = take(fn(v) => P #{ s: v }); %sa + eat(v)" v);
  "A3: a variable, then a closure's parameter of that name",
  main (v ^ "let a = take(fn(v) => P #{ s: v }); a + eat(v)");
  "A4: a block's v after the outer v is moved",
  main (v ^ "let a = eat(v); let z = { let v = 2; v }; a + z");
  "A5: a loop variable after the outer v is moved",
  main (v ^ "let mut a = eat(v); for v in [1, 2] { a = a + v; } a");
  "A6: a match binder after the outer v is moved",
  main (v ^ "let a = eat(v); a + match Yes(mk()) { Yes(v) => eat(v), No => 0 }");
  "A7: a block's v may be moved where the outer v is a ref parameter",
  prelude ^ "fn g(ref v: P) -> Int { let z = { let v = mk(); eat(v) }; z + look(v) }\n\
             pub fn main() -> Int = g(mk());\n";
  "A8: a closure in a loop condition, which is checked twice",
  main "let mut n = 0; while take(fn(v) => P #{ s: v }) + n < 3 { n = n + 1; } n";
  "A9: a record shorthand uses the nearest variable",
  main "let s = mk(); let a = eat(s); let q = { let s = \"y\"; P #{ s } }; a + eat(q)";
  "A10: a closure may reassign and return its own variable",
  main "let f = fn(v: Int) => { let mut w = v; w = 1; w }; f(2)";
]

(* The renaming itself: every binder form, and a program without a repeated
   name is left exactly as it was. *)
let binders_of src =
  let prog = Parse_driver.parse_string ~file:"<935>" src in
  List.concat_map (function
    | Ast.TopFn ({ fd_body = Ast.FnBlock b; _ } as fd) ->
      let fd', _ = Ast.unique_binders ~taken:(fun _ -> false) fd in
      let b' = match fd'.fd_body with Ast.FnBlock b' -> b' | _ -> b in
      let params = List.map (fun (p : Ast.param) -> p.p_name.name) fd'.fd_params in
      [ (fd, fd', params @ List.map fst (Borrow.binders_in_block [] b')) ]
    | _ -> []) prog.Ast.prog_decls

let renaming = [
  Alcotest.test_case "after renaming, no two binders share a name" `Quick (fun () ->
    let src =
      "module P;\n\
       fn f(v: Int) -> Int {\n\
      \  let (v1, w) = { let (v, w) = (1, 2); (v, w) };\n\
      \  for v in [1] { let w = v; }\n\
      \  let g = fn(v: Int) => match (v, 1) { (v, w) => v + w };\n\
      \  g(v)\n}\n" in
    List.iter (fun (_, _, names) ->
      Alcotest.(check int) "binders" 11 (List.length names);
      Alcotest.(check int) "distinct names" (List.length names)
        (List.length (List.sort_uniq compare names))) (binders_of src));
  Alcotest.test_case "a function without a repeated name is unchanged" `Quick (fun () ->
    List.iter (fun (fd, fd', _) ->
      Alcotest.(check bool) "unchanged" true (Ast.equal_fn_decl fd fd'))
      (binders_of "module P;\nfn f(a: Int) -> Int { let b = a; { let c = b; c } }\n"));
]

let tests =
  List.map refuse (holes @ still_refused) @ List.map accept accepted @ renaming
