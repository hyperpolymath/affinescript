(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #858: a [@linear] binding is used exactly once on every path.

    The quantity checker took the maximum use over the branches, so a value
    dropped on one path was accepted, and it walked a loop body twice but
    joined the two walks, so a use per iteration counted as one use.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check src =
  Test_let_move_880.check
    ("fn consume(@linear r: Int) -> Int = r + 1;\n" ^ src ^ "\n")

let show = Test_let_move_880.show

let quantity_error_of name src =
  match check src with
  | Test_let_move_880.Quantity_error m -> m
  (* `check_program` runs the quantity checker and wraps its error. *)
  | Test_let_move_880.Type_error m
    when String.starts_with ~prefix:"Quantity error: " m -> m
  | v -> Alcotest.failf "%s: expected a quantity error, got %s" name (show v)

let expect_message fragment name src () =
  let m = quantity_error_of name src in
  let found =
    try ignore (Str.search_forward (Str.regexp_string fragment) m 0); true
    with Not_found -> false
  in
  if not found then Alcotest.failf "%s: unexpected message: %s" name m

let used_many = expect_message "used multiple times"
let dropped = expect_message "one path does not use it"
let unused = expect_message "never used"

let accepted name src () =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let case expect name src = Alcotest.test_case name `Quick (expect name src)

(* Every face has its own text for the error; none may lack one. *)
let test_faces () =
  let id = { Ast.name = "x"; span = Span.dummy } in
  let err = Quantity.LinearVariableUnusedOnPath id in
  List.iter (fun face ->
    let m = Face.format_quantity_error face err in
    if not (String.contains m 'x') then Alcotest.failf "no name in: %s" m
  ) [ Face.Canonical; Face.Python; Face.Js; Face.Pseudocode; Face.Lucid;
      Face.Cafe ];
  let d = Json_output.of_quantity_error (err, Span.dummy) in
  Alcotest.(check string) "JSON code" "E0304" d.Json_output.code

let tests = [
  (* ---- hole 2: loops ---- *)
  case used_many "while body"
    "fn f(@linear x: Int, n: Int) -> Int {\n\
     let mut i = 0; while i < n { consume(x); i = i + 1; } 0 }";
  case used_many "while condition"
    "fn f(@linear x: Int) -> Int { while consume(x) < 0 { } 0 }";
  case used_many "for body"
    "fn f(@linear x: Int) -> Int { for i in [1, 2, 3] { consume(x); } 0 }";
  (* ---- hole 3: branches ---- *)
  case dropped "if with else"
    "fn f(@linear x: Int, c: Bool) -> Int { if c { consume(x) } else { 0 } }";
  case dropped "if without else"
    "fn f(@linear x: Int, c: Bool) -> Int { if c { consume(x); } 0 }";
  case dropped "match arm"
    "fn f(@linear x: Int, c: Bool) -> Int { match c { true => consume(x), _ => 0 } }";
  case dropped "first match arm"
    "fn f(@linear x: Int, c: Bool) -> Int { match c { true => 0, _ => consume(x) } }";
  case dropped "right operand of &&"
    "fn f(@linear x: Int, c: Bool) -> Bool { c && consume(x) > 0 }";
  case dropped "right operand of ||"
    "fn f(@linear x: Int, c: Bool) -> Bool { c || consume(x) > 0 }";
  case dropped "early return before the use"
    "fn f(@linear x: Int, c: Bool) -> Int { if c { return 0; } consume(x) }";
  case used_many "guard, then a later arm"
    "fn f(@linear x: Int, c: Bool) -> Int {\n\
     match c { b if consume(x) > 0 => 0, _ => consume(x) } }";
  case unused "a pattern variable of the same name is not the parameter"
    "enum Opt { Got(Int), Nil }\n\
     fn f(@linear x: Int, o: Opt) -> Int { match o { Got(x) => x, Nil => 0 } }";
  (* ---- controls: straight line ---- *)
  case used_many "two uses" "fn f(@linear x: Int) -> Int { consume(x); consume(x) }";
  case unused "no use" "fn f(@linear x: Int) -> Int { 0 }";
  (* ---- controls: accepted ---- *)
  case accepted "used in both branches"
    "fn f(@linear x: Int, c: Bool) -> Int { if c { consume(x) } else { consume(x) + 1 } }";
  case accepted "used in every arm"
    "fn f(@linear x: Int, c: Bool) -> Int { match c { true => consume(x), _ => consume(x) } }";
  case accepted "used in the condition"
    "fn f(@linear x: Int) -> Int { if consume(x) > 0 { 1 } else { 0 } }";
  case accepted "used once around a branch and a loop"
    "fn f(@linear x: Int, c: Bool) -> Int {\n\
     let mut n = 0; if c { n = 1; } while n > 0 { n = n - 1; } consume(x) }";
  case accepted "used before an early return and on the way out"
    "fn f(@linear x: Int, c: Bool) -> Int { if c { return consume(x); } consume(x) }";
  case accepted "an unrestricted parameter may be used on one path or in a loop"
    "fn g(x: Int) -> Int = x;\n\
     fn f(x: Int, c: Bool) -> Int {\n\
     if c { g(x); } while x < 0 { g(x); } 0 }";
  Alcotest.test_case "every face and the JSON output report it" `Quick test_faces;
]
