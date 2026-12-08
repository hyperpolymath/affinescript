(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Option A (owner ruling, 7 Dec 2026): the callee "consumes parameter i"
    summary, closing #880's residuals.

    - A by-value argument moves only when the callee may consume that
      parameter (computed to a least fixpoint over the program).
    - An aggregate (tuple, array, record, punned field, spread, constructor
      argument) stores its non-Copy elements: they move.
    - A non-Copy field right-hand side (`let b = s.h`) moves that field; moves
      are tracked by path, so a sibling field stays usable.
    - Precision needed by the stricter rule: a loop body's own bindings are
      fresh each iteration; a branch that always returns does not reach the
      join; an arm's or block's binders go out of scope; `match (a, b)` does
      not move [a] and [b]; a `for` iterator is evaluated once.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let pre =
  "module P;\n\
   struct Point { x: Int, tag: String }\n\
   struct Pair { a: Point, b: Point }\n\
   enum Hold { Full(Point), Empty }\n\
   extern type Region;\n\
   extern fn mk_region() -> Region;\n\
   extern fn free(own r: Region) -> Bool;\n\
   fn consume(own p: Point) -> Int { p.x }\n\
   fn mk() -> Point { #{ x: 1, tag: \"t\" } }\n"

let prog body = pre ^ body ^ "\n"

let expect_use_after_move name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.UseAfterMove _) -> ()
  | v -> Alcotest.failf "%s: expected use-after-move, got %s" name (show v)

let expect_rejected name src =
  match check src with
  | Test_let_move_880.Passed -> Alcotest.failf "%s: accepted, must be rejected" name
  | _ -> ()

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let tests = [
  (* ---- holes: accepted on main ---- *)
  Alcotest.test_case "by-value arg to a consuming parameter moves" `Quick (fun () ->
    expect_use_after_move "byval"
      (prog "fn val(p: Point) -> Int { consume(p) }\n\
             fn main() -> Int { let q = mk(); let a = val(q); a + consume(q) }"));
  Alcotest.test_case "returning a by-value parameter consumes it" `Quick (fun () ->
    expect_use_after_move "ret"
      (prog "fn id(p: Point) -> Point { p }\n\
             fn main() -> Int { let q = mk(); let r = id(q); consume(r) + consume(q) }"));
  Alcotest.test_case "consumption is transitive" `Quick (fun () ->
    expect_use_after_move "trans"
      (prog "fn val(p: Point) -> Int { consume(p) }\nfn mid(p: Point) -> Int { val(p) }\n\
             fn main() -> Int { let q = mk(); let a = mid(q); a + consume(q) }"));
  Alcotest.test_case "a ref parameter cannot be laundered through a consumer" `Quick
    (fun () ->
      match check (prog "fn val(p: Point) -> Int { consume(p) }\n\
                         fn peek(ref p: Point) -> Int { val(p) }\n\
                         fn main() -> Int { let q = mk(); let a = peek(q); a + consume(q) }") with
      | Test_let_move_880.Borrow_error (Borrow.CannotMoveOutOfBorrow _) -> ()
      | v -> Alcotest.failf "launder: expected CannotMoveOutOfBorrow, got %s" (show v));
  Alcotest.test_case "a tuple stores its element" `Quick (fun () ->
    expect_use_after_move "tuple"
      (prog "fn main() -> Int { let q = mk(); let t = (q, 0); consume(q) + consume(t.0) }"));
  Alcotest.test_case "a record stores its field" `Quick (fun () ->
    expect_use_after_move "record"
      (prog "fn main() -> Int { let q = mk(); let b = #{ a: q, b: mk() }; consume(q) + consume(b.a) }"));
  Alcotest.test_case "a punned record field stores the variable" `Quick (fun () ->
    expect_use_after_move "punned"
      (prog "fn main() -> Int { let a = mk(); let b = #{ a, b: mk() }; consume(a) + consume(b.a) }"));
  Alcotest.test_case "a constructor stores its argument" `Quick (fun () ->
    expect_use_after_move "ctor"
      (prog "fn main() -> Int { let q = mk(); let o = Full(q); \
             consume(q) + match o { Full(p) => consume(p), Empty => 0 } }"));
  Alcotest.test_case "a non-Copy field right-hand side moves the field" `Quick (fun () ->
    expect_use_after_move "field rhs"
      (prog "fn main() -> Int { let p = #{ a: mk(), b: mk() }; let k = p.a; consume(k) + consume(p.a) }"));
  Alcotest.test_case "the whole value is unusable after a field moved" `Quick (fun () ->
    expect_use_after_move "partial whole"
      (prog "fn take(own p: Pair) -> Int { 0 }\n\
             fn main() -> Int { let p = #{ a: mk(), b: mk() }; let k = p.a; consume(k) + take(p) }"));
  Alcotest.test_case "a generic function that hands elements to a callback consumes them"
    `Quick (fun () ->
      expect_use_after_move "hof"
        (prog "fn any_of<T>(pred: T -> Bool, xs: [T]) -> Bool { for x in xs { if pred(x) { return true; } } false }\n\
               fn main() -> Int { let rs = [mk_region()]; let a = any_of(fn(r1) => free(r1), rs); \
               let b = any_of(fn(r2) => free(r2), rs); 0 }"));
  Alcotest.test_case "a function that applies a callback to its argument consumes it"
    `Quick (fun () ->
      expect_use_after_move "apply"
        (prog "fn app(g: Region -> Bool, x: Region) -> Bool { g(x) }\n\
               fn main() -> Int { let q = mk_region(); let a = app(fn(p) => free(p), q); let b = free(q); 0 }"));
  (* ---- controls: accepted ---- *)
  Alcotest.test_case "control: a read-only by-value parameter is a read" `Quick (fun () ->
    expect_passed "read"
      (prog "fn rd(p: Point) -> Int { p.x }\n\
             fn main() -> Int { let q = mk(); let a = rd(q); a + consume(q) }"));
  Alcotest.test_case "control: recursion through a read stays a read" `Quick (fun () ->
    expect_passed "rec"
      (prog "fn rd(p: Point, n: Int) -> Int { if n == 0 { p.x } else { rd(p, n - 1) } }\n\
             fn main() -> Int { let q = mk(); let a = rd(q, 3); a + consume(q) }"));
  Alcotest.test_case "control: a Copy field is read, not moved" `Quick (fun () ->
    expect_passed "copy field"
      (prog "fn main() -> Int { let q = mk(); let k = q.x; k + consume(q) }"));
  Alcotest.test_case "control: moving one field leaves a sibling usable" `Quick (fun () ->
    expect_passed "sibling"
      (prog "fn main() -> Int { let p = #{ a: mk(), b: mk() }; let k = p.a; consume(k) + consume(p.b) }"));
  Alcotest.test_case "control: an inner binding's move ends with its block" `Quick (fun () ->
    expect_passed "block scope"
      (prog "fn main() -> Int { let a = { let x = mk(); consume(x) }; let x = mk(); a + consume(x) }"));
  Alcotest.test_case "control: a branch that returns does not reach the join" `Quick
    (fun () ->
      expect_passed "return branch"
        (prog "fn f(c: Bool) -> Int { let q = mk(); if c { let a = consume(q); return a; } consume(q) }\n\
               fn main() -> Int { f(true) }"));
  Alcotest.test_case "control: match on a tuple does not move its elements" `Quick
    (fun () ->
      expect_passed "tuple scrutinee"
        (prog "fn main() -> Int { let a = mk(); let b = mk(); \
               let n = match (a, b) { _ => 1 }; n + consume(a) + consume(b) }"));
  Alcotest.test_case "control: a for iterator is evaluated once" `Quick (fun () ->
    expect_passed "iterator"
      (prog "fn items(p: Point) -> [Int] { [p.x] }\n\
             fn main() -> Int { let q = mk(); let mut s = 0; for i in items(q) { s = s + i; } s }"));
  (* ---- controls: still rejected ---- *)
  Alcotest.test_case "control: a move before `continue` reaches the next iteration"
    `Quick (fun () ->
      expect_rejected "continue"
        (prog "fn main() -> Int { let q = mk(); let mut i = 0; while i < 2 { i = i + 1; \
               if i == 1 { let a = consume(q); continue; } } 0 }"));
  Alcotest.test_case "control: shadowing in a loop does not hide a real move" `Quick
    (fun () ->
      expect_rejected "loop shadow"
        (prog "fn main() -> Int { let x = mk(); let mut i = 0; \
               while i < 2 { let a = consume(x); let x = mk(); i = i + 1; } 0 }"));
]
