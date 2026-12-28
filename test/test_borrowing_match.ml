(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Borrowing match: binding modes for [match] arm patterns.

    A binder binds its component by value or by shared borrow. [ref x] and
    [own x] say which; a plain binder takes the default, which is a borrow
    when the scrutinee is a place behind a [ref] and by value otherwise.

    The hole this closes is the other side of #888 (see
    test_match_move_888.ml): a function could not read a non-Copy payload of
    its own [ref] parameter at all, because any binder moved it. The rules
    that keep it sound are the #888 ones: a borrowed binder is a loan, so it
    can be read and lent on but never moved.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let prelude =
  "module P;\n\
   struct Point { x: Int, y: Int, tag: String }\n\
   enum Box { Full(Point), Empty }\n\
   struct Wrap { inner: Box, n: Int }\n\
   enum Tree { Leaf(String), Node(Array[Tree]) }\n\
   fn consume(own p: Point) -> Int { p.x }\n\
   fn px(ref p: Point) -> Int { p.x }\n\
   fn eat(own b: Box) -> Int { 0 }\n"

let mk = "Full(#{ x: 1, y: 2, tag: \"t\" })"

(* String-payload helpers for the #924 cases. *)
let sprelude =
  "fn sid(ref x: String) -> String { x }\n\
   fn eat_s(own s: String) -> Int { 0 }\n\
   enum SBox { SFull(String), SEmpty }\n\
   fn eat_b(own b: SBox) -> Int { 0 }\n\
   enum SMany { SM(Array[String]), SN }\n"

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let expect_move_out name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.CannotMoveOutOfBorrow _) -> ()
  | v -> Alcotest.failf "%s: expected CannotMoveOutOfBorrow, got %s" name (show v)

let expect_use_after_move name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.UseAfterMove _) -> ()
  | v -> Alcotest.failf "%s: expected UseAfterMove, got %s" name (show v)

let expect_move_while_borrowed name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.MoveWhileBorrowed _) -> ()
  | v -> Alcotest.failf "%s: expected MoveWhileBorrowed, got %s" name (show v)

let expect_mode_outside name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.BindingModeOutsideMatch _) -> ()
  | v -> Alcotest.failf "%s: expected BindingModeOutsideMatch, got %s" name (show v)

let expect_scoped_capture name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.ScopedBinderCaptured _) -> ()
  | v -> Alcotest.failf "%s: expected ScopedBinderCaptured, got %s" name (show v)

let tests = [
  (* ---- default mode: a place behind a ref is matched by borrow ---- *)
  Alcotest.test_case "b1: read a non-Copy payload of a ref parameter; caller keeps it"
    `Quick (fun () ->
      expect_passed "b1"
        (prelude
         ^ "fn tag_x(ref b: Box) -> Int { match b { Full(p) => p.x, Empty => 0 } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; tag_x(q) + tag_x(q) + eat(q) }\n"));
  Alcotest.test_case "b2: lend a borrowed binder to a ref parameter" `Quick (fun () ->
    expect_passed "b2"
      (prelude
       ^ "fn f(ref b: Box) -> Int { match b { Full(p) => px(p) + px(p), Empty => 0 } }\n\
          fn main() -> Int { let q = " ^ mk ^ "; f(q) + f(q) }\n"));
  Alcotest.test_case "b3: a recursive reader over a borrowed tree (JSON-shaped)"
    `Quick (fun () ->
      expect_passed "b3"
        (prelude
         ^ "fn size(ref t: Tree) -> Int {\n\
              match t { Leaf(s) => len(s), Node(kids) => {\n\
                let mut n = 0; for k in kids { n = n + size(k); } n } } }\n\
            fn main() -> Int { let t = Node([Leaf(\"a\"), Leaf(\"bc\")]); size(t) + size(t) }\n"));
  Alcotest.test_case "b4: a field of a ref parameter is matched by borrow" `Quick (fun () ->
    expect_passed "b4"
      (prelude
       ^ "fn g(ref w: Wrap) -> Int { match w.inner { Full(p) => p.x + w.n, Empty => w.n } }\n\
          fn main() -> Int { let w = #{ inner: " ^ mk ^ ", n: 3 }; g(w) + g(w) }\n"));
  Alcotest.test_case "b5: a tuple of ref parameters, element by element" `Quick (fun () ->
    expect_passed "b5"
      (prelude
       ^ "fn both(ref a: Box, ref b: Box) -> Int {\n\
            match (a, b) { (Full(p), Full(r)) => p.x + r.x, _ => 0 } }\n\
          fn main() -> Int { let q = " ^ mk ^ "; let r = " ^ mk ^ ";\n\
            both(q, r) + both(q, r) + eat(q) + eat(r) }\n"));
  Alcotest.test_case "b6: a borrowed binder matched again stays borrowed" `Quick (fun () ->
    expect_passed "b6"
      (prelude
       ^ "enum Two { Pair(Box, Box) }\n\
          fn h(ref t: Two) -> Int {\n\
            match t { Pair(a, b) => match a { Full(p) => p.x, Empty => 0 } } }\n\
          fn main() -> Int { let t = Pair(" ^ mk ^ ", Empty); h(t) + h(t) }\n"));
  (* ---- explicit modes ---- *)
  Alcotest.test_case "b7: `ref p` on an owned value leaves it owned" `Quick (fun () ->
    expect_passed "b7"
      (prelude
       ^ "fn main() -> Int { let q = " ^ mk ^ ";\n\
          let a = match q { Full(ref p) => p.x, Empty => 0 };\n\
          a + eat(q) }\n"));
  Alcotest.test_case "b8: `own p` on an owned value moves it, as the default does"
    `Quick (fun () ->
      expect_passed "b8"
        (prelude
         ^ "fn main() -> Int { let q = " ^ mk ^ ";\n\
            match q { Full(own p) => consume(p), Empty => 0 } }\n"));
  Alcotest.test_case "b9: `own p` then reuse of the owned value is rejected" `Quick
    (fun () ->
      expect_use_after_move "b9"
        (prelude
         ^ "fn main() -> Int { let q = " ^ mk ^ ";\n\
            let a = match q { Full(own p) => consume(p), Empty => 0 };\n\
            a + eat(q) }\n"));
  (* ---- a borrowed binder is never moved ---- *)
  Alcotest.test_case "n1: returning a borrowed binder by value is rejected" `Quick
    (fun () ->
      expect_move_out "n1"
        (prelude
         ^ "fn get(ref b: Box) -> Point {\n\
              match b { Full(p) => p, Empty => #{ x: 0, y: 0, tag: \"\" } } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; px(get(q)) }\n"));
  Alcotest.test_case "n2: let-binding a borrowed binder is rejected" `Quick (fun () ->
    expect_move_out "n2"
      (prelude
       ^ "fn f(ref b: Box) -> Int { match b { Full(p) => { let k = p; k.x }, Empty => 0 } }\n\
          fn main() -> Int { let q = " ^ mk ^ "; f(q) }\n"));
  Alcotest.test_case "n3: consuming a borrowed binder is rejected" `Quick (fun () ->
    expect_move_out "n3"
      (prelude
       ^ "fn f(ref b: Box) -> Int { match b { Full(p) => consume(p), Empty => 0 } }\n\
          fn main() -> Int { let q = " ^ mk ^ "; f(q) }\n"));
  Alcotest.test_case "n4: storing a borrowed binder in an aggregate is rejected" `Quick
    (fun () ->
      expect_move_out "n4"
        (prelude
         ^ "fn f(ref b: Box) -> Int { match b { Full(p) => len([p]), Empty => 0 } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; f(q) }\n"));
  Alcotest.test_case "n5: `own p` against a ref parameter is rejected" `Quick (fun () ->
    expect_move_out "n5"
      (prelude
       ^ "fn f(ref b: Box) -> Int { match b { Full(own p) => consume(p), Empty => 0 } }\n\
          fn main() -> Int { let q = " ^ mk ^ "; f(q) }\n"));
  Alcotest.test_case "n6: consuming an explicit `ref p` is rejected" `Quick (fun () ->
    expect_move_out "n6"
      (prelude
       ^ "fn main() -> Int { let q = " ^ mk ^ ";\n\
          match q { Full(ref p) => consume(p), Empty => 0 } }\n"));
  Alcotest.test_case "n7: moving the scrutinee while `ref p` is live is rejected" `Quick
    (fun () ->
      expect_move_while_borrowed "n7"
        (prelude
         ^ "fn main() -> Int { let q = " ^ mk ^ ";\n\
            match q { Full(ref p) => { let n = eat(q); n + p.x }, Empty => 0 } }\n"));
  Alcotest.test_case "n9: assigning the scrutinee while `ref p` is live is rejected"
    `Quick (fun () ->
      expect_move_while_borrowed "n9"
        (prelude
         ^ "fn main() -> Int { let mut q = " ^ mk ^ ";\n\
            match q { Full(ref p) => { q = Empty; p.x }, Empty => 0 } }\n"));
  Alcotest.test_case "n8: a move through a tuple pattern is recorded" `Quick (fun () ->
    expect_use_after_move "n8"
      (prelude
       ^ "fn main() -> Int { let q = " ^ mk ^ "; let r = Empty;\n\
          let a = match (q, r) { (Full(p), _) => consume(p), _ => 0 };\n\
          a + eat(q) }\n"));
  (* ---- modes belong to match arms ---- *)
  (* ---- review of #919: loans that must not leak past the arm ---- *)
  Alcotest.test_case "n10: a closure capturing an arm-scoped `ref p` is rejected"
    `Quick (fun () ->
      expect_scoped_capture "n10"
        (prelude
         ^ "fn main() -> Int { let q = " ^ mk ^ "; let f = match q { Full(ref p) => \
            fn(u: Int) => p.x, Empty => fn(u: Int) => 0 }; let n = eat(q); n + f(0) }\n"));
  Alcotest.test_case "n11: the same closure through a let in the arm is rejected"
    `Quick (fun () ->
      expect_scoped_capture "n11"
        (prelude
         ^ "fn main() -> Int { let q = " ^ mk ^ "; let f = match q { Full(ref p) => \
            { let g = fn(u: Int) => p.x; g }, Empty => fn(u: Int) => 0 }; \
            let n = eat(q); n + f(0) }\n"));
  Alcotest.test_case "b13: a closure over a binder of a ref parameter is accepted"
    `Quick (fun () ->
      expect_passed "b13"
        (prelude
         ^ "fn f(ref b: Box) -> Int { match b { Full(p) => { let g = fn(u: Int) => \
            p.x + u; g(1) }, Empty => 0 } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; f(q) + eat(q) }\n"));
  Alcotest.test_case "n12: returning a non-Copy element of a borrowed binder is rejected"
    `Quick (fun () ->
      expect_move_out "n12"
        (prelude
         ^ "fn first(ref t: Tree) -> Tree { match t { Node(kids) => kids[0], \
            Leaf(_) => Leaf(\"\") } }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "n13: let-binding then consuming a borrowed element is rejected"
    `Quick (fun () ->
      expect_move_out "n13"
        (prelude
         ^ "fn eat_tree(own x: Tree) -> Int { 0 }\n\
            fn f(ref t: Tree) -> Int { match t { Node(kids) => { let k = kids[0]; \
            eat_tree(k) }, Leaf(_) => 0 } }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "n14: consuming loop elements of a borrowed binder is rejected"
    `Quick (fun () ->
      expect_move_out "n14"
        (prelude
         ^ "fn eat_tree(own x: Tree) -> Int { 0 }\n\
            fn drain(ref t: Tree) -> Int { match t { Node(kids) => { for k in kids \
            { eat_tree(k); } 0 }, Leaf(_) => 0 } }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "n15: consuming loop elements of a ref parameter is rejected"
    `Quick (fun () ->
      expect_move_out "n15"
        (prelude
         ^ "fn eat_tree(own x: Tree) -> Int { 0 }\n\
            fn drain(ref ks: Array[Tree]) -> Int { for k in ks { eat_tree(k); } 0 }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "b14: reading loop elements of a borrowed binder is accepted"
    `Quick (fun () ->
      expect_passed "b14"
        (prelude
         ^ "fn count(ref t: Tree) -> Int { match t { Node(kids) => { let mut n = 0; \
            for k in kids { match k { Leaf(s) => { n = n + len(s); }, Node(_) => {} } } \
            n }, Leaf(_) => 0 } }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "b15: Copy elements of a ref parameter stay usable" `Quick (fun () ->
    expect_passed "b15"
      (prelude
       ^ "fn sum(ref xs: Array[Int]) -> Int { let a = xs[0]; let mut s = 0; \
          for x in xs { s = s + x; } a + s }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "b16: consuming loop elements of an owned tree is accepted"
    `Quick (fun () ->
      expect_passed "b16"
        (prelude
         ^ "fn eat_tree(own x: Tree) -> Int { 0 }\n\
            fn burn(own t: Tree) -> Int { match t { Node(kids) => { let mut n = 0; \
            for k in kids { n = n + eat_tree(k); } n }, Leaf(_) => 0 } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "n16: returning a non-Copy tuple component of a borrowed binder is rejected"
    `Quick (fun () ->
      expect_move_out "n16"
        (prelude
         ^ "enum Wrap { Item((String, Int)) }\n\
            fn take(ref w: Wrap) -> String { match w { Item(p) => p.0 } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "n17: consuming a tuple component of a borrowed binder is rejected"
    `Quick (fun () ->
      expect_move_out "n17"
        (prelude
         ^ "enum Wrap { Item((String, Int)) }\nfn eat_s(own s: String) -> Int { 0 }\n\
            fn take(ref w: Wrap) -> Int { match w { Item(p) => eat_s(p.0) } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "n18: a field under a tuple component escaping the arm is rejected"
    `Quick (fun () ->
      expect_move_out "n18"
        (prelude
         ^ "enum Deep { D((Point, Int)) }\n\
            fn take(ref w: Deep) -> String { match w { D(p) => p.0.tag } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "n19: consuming a tuple component of a ref parameter is rejected"
    `Quick (fun () ->
      expect_move_out "n19"
        (prelude
         ^ "fn eat_s(own s: String) -> Int { 0 }\n\
            fn tup(ref t: (String, Int)) -> Int { eat_s(t.0) }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "b17: reading tuple components of a borrowed binder is accepted"
    `Quick (fun () ->
      expect_passed "b17"
        (prelude
         ^ "enum Wrap { Item((String, Int)) }\n\
            fn take(ref w: Wrap) -> Int { match w { Item(p) => p.1 + len(p.0) } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "b18: reading tuple loop elements of a borrowed binder is accepted"
    `Quick (fun () ->
      expect_passed "b18"
        (prelude
         ^ "enum Many { M(Array[(String, Int)]) }\n\
            fn take(ref w: Many) -> Int { match w { M(xs) => { let mut n = 0; \
            for x in xs { n = n + x.1 + len(x.0); } n } } }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "n20: a borrowed binder escaping through a try body is rejected"
    `Quick (fun () ->
      expect_move_out "n20"
        (prelude
         ^ "enum SBox { SFull(String), SEmpty }\n\
            fn take(ref b: SBox) -> String { match b { SFull(s) => try { s } catch { _ => \"\" }, SEmpty => \"\" } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "n21: a nested match on a tuple component keeps the loan"
    `Quick (fun () ->
      expect_move_out "n21"
        (prelude
         ^ "enum SBox { SFull(String), SEmpty }\nenum W { Item((SBox, Int)) }\n\
            fn take(ref w: W) -> String { match w { Item(t) => match t.0 { SFull(s) => s, SEmpty => \"\" } } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "n22: a borrow of a ref binder carried out of the arm keeps the scrutinee borrowed"
    `Quick (fun () ->
      expect_move_while_borrowed "n22"
        (prelude
         ^ "fn tagof(ref p: Point) -> String { p.tag }\n\
            fn main() -> Int { let q = " ^ mk ^ "; \
            let r = match q { Full(ref p) => tagof(p), Empty => \"\" }; \
            let n = eat(q); n + len(r) }\n"));
  Alcotest.test_case "n23: a function returning a call over a borrowed binder borrows its ref parameter"
    `Quick (fun () ->
      expect_move_while_borrowed "n23"
        (prelude
         ^ "fn tagof(ref p: Point) -> String { p.tag }\n\
            fn take(ref b: Box) -> String { match b { Full(p) => tagof(p), Empty => \"\" } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; let r = take(q); \
            let n = eat(q); n + len(r) }\n"));
  Alcotest.test_case "n24: a function returning a call over a projection borrows its ref parameter"
    `Quick (fun () ->
      expect_move_while_borrowed "n24"
        (prelude
         ^ "fn sid(ref x: String) -> String { x }\n\
            fn eat_t(own t: (String, Int)) -> Int { 0 }\n\
            fn f(ref t: (String, Int)) -> String { sid(t.0) }\n\
            fn main() -> Int { let p = (\"a\", 1); let r = f(p); \
            let n = eat_t(p); n + len(r) }\n"));
  Alcotest.test_case "b19: the returned borrow ends at its last use"
    `Quick (fun () ->
      expect_passed "b19"
        (prelude
         ^ "fn tagof(ref p: Point) -> String { p.tag }\n\
            fn take(ref b: Box) -> String { match b { Full(p) => tagof(p), Empty => \"\" } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; let r = take(q); \
            let n = len(r); n + eat(q) }\n"));
  Alcotest.test_case "b20: a call over a borrowed binder that returns a fresh value is accepted"
    `Quick (fun () ->
      expect_passed "b20"
        (prelude
         ^ "fn take(ref b: Box) -> Int { match b { Full(p) => px(p), Empty => 0 } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; let n = take(q); n + eat(q) }\n"));
  Alcotest.test_case "n25: a borrowed binder bound through a block is rejected"
    `Quick (fun () ->
      expect_move_out "n25"
        (prelude
         ^ "enum SBox { SFull(String), SEmpty }\n\
            fn take(ref b: SBox) -> String { match b { SFull(s) => { let k = { s }; k }, SEmpty => \"\" } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "n26: a reborrow through a tuple component keeps the scrutinee borrowed"
    `Quick (fun () ->
      expect_move_while_borrowed "n26"
        (prelude
         ^ "enum W { Item((String, Int)) }\nfn sid(ref x: String) -> String { x }\n\
            fn eatw(own w: W) -> Int { 0 }\n\
            fn main() -> Int { let q = Item((\"a\", 1)); \
            let r = match q { Item(ref p) => sid(p.0) }; let n = eatw(q); n + len(r) }\n"));
  Alcotest.test_case "n27: a match result bound to a local keeps its return-borrow origins"
    `Quick (fun () ->
      expect_move_while_borrowed "n27"
        (prelude
         ^ "fn tagof(ref p: Point) -> String { p.tag }\n\
            fn take(ref b: Box) -> String { let r = match b { Full(p) => tagof(p), Empty => \"\" }; r }\n\
            fn main() -> Int { let q = " ^ mk ^ "; let r = take(q); \
            let n = eat(q); n + len(r) }\n"));
  Alcotest.test_case "b21: a nested binder shadowing the scrutinee terminates and is accepted"
    `Quick (fun () ->
      expect_passed "b21"
        (prelude
         ^ "enum Inner { I(String) }\nenum Outer { O(Inner) }\n\
            fn size(ref s: String) -> Int { len(s) }\n\
            fn main() -> Int { let q = O(I(\"x\")); \
            match q { O(ref p) => match p { I(ref q) => size(q) } } }\n"));
  Alcotest.test_case "n28: moving the scrutinee under a shadowing nested binder is rejected"
    `Quick (fun () ->
      expect_move_while_borrowed "n28"
        (prelude
         ^ "enum Inner { I(String) }\nenum Outer { O(Inner) }\n\
            fn size(ref s: String) -> Int { len(s) }\nfn eato(own o: Outer) -> Int { 0 }\n\
            fn main() -> Int { let q = O(I(\"x\")); match q { O(ref p) => { \
            let n = eato(q); n + match p { I(ref q) => size(q) } } } }\n"));
  Alcotest.test_case "n29: binders of a tuple scrutinee keep their ref parameters' origins"
    `Quick (fun () ->
      expect_move_while_borrowed "n29"
        (prelude
         ^ "fn tagof(ref p: Point) -> String { p.tag }\n\
            fn take(ref a: Box, ref b: Box) -> String { match (a, b) { (Full(p), _) => tagof(p), _ => \"\" } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; let r = " ^ mk ^ "; \
            let s = take(q, r); let n = eat(q); n + len(s) }\n"));
  Alcotest.test_case "n30: a record spread of a borrowed binder through a block is rejected"
    `Quick (fun () ->
      expect_move_out "n30"
        (prelude
         ^ "fn take(ref b: Box) -> Point { match b { Full(p) => #{ ..{ p } }, \
            Empty => #{ x: 0, y: 0, tag: \"\" } } }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "n31: a returned closure over a borrowed binder borrows the ref parameter"
    `Quick (fun () ->
      expect_move_while_borrowed "n31"
        (prelude
         ^ "fn reader(ref b: Box) -> (Int) -> Int { match b { Full(p) => |u: Int| { p.x + u }, \
            Empty => |u: Int| { 0 } } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; let f = reader(q); \
            let n = eat(q); n + f(0) }\n"));
  Alcotest.test_case "n32: a returned closure over a ref parameter borrows it"
    `Quick (fun () ->
      expect_move_while_borrowed "n32"
        (prelude
         ^ "fn reader(ref p: Point) -> (Int) -> Int { |u: Int| { p.x + u } }\n\
            fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; let f = reader(q); \
            let n = consume(q); n + f(0) }\n"));
  Alcotest.test_case "b22: a returned closure's borrow ends at its last use"
    `Quick (fun () ->
      expect_passed "b22"
        (prelude
         ^ "fn reader(ref p: Point) -> (Int) -> Int { |u: Int| { p.x + u } }\n\
            fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; let f = reader(q); \
            let k = f(0); k + consume(q) }\n"));
  Alcotest.test_case "n33: an arm binder shadowing a ref parameter does not hide it in another arm"
    `Quick (fun () ->
      expect_move_while_borrowed "n33"
        (prelude
         ^ "fn tagof(ref p: Point) -> String { p.tag }\n\
            fn take(ref b: Box, own other: Box) -> String { match other { Full(b) => \"\", \
            Empty => match b { Full(p) => tagof(p), Empty => \"\" } } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; let r = take(q, Empty); \
            let n = eat(q); n + len(r) }\n"));
  Alcotest.test_case "n34: a borrowed binder in a compound scrutinee is rejected"
    `Quick (fun () ->
      expect_move_out "n34"
        (prelude
         ^ "enum SBox { SFull(String), SEmpty }\n\
            fn take(ref b: SBox) -> String { match b { SFull(s) => match { s } { k => k }, SEmpty => \"\" } }\n\
            fn main() -> Int { 0 }\n"));
  Alcotest.test_case "n35: loop binders of a borrowed array keep the ref parameter's origins"
    `Quick (fun () ->
      expect_move_while_borrowed "n35"
        (prelude
         ^ "fn tagof(ref p: Point) -> String { p.tag }\n\
            enum Many { M(Array[Point]), N }\nfn eatm(own m: Many) -> Int { 0 }\n\
            fn first(ref b: Many) -> String { match b { M(xs) => { for x in xs { return tagof(x); } \"\" }, \
            N => \"\" } }\n\
            fn main() -> Int { let q = M([#{ x: 1, y: 2, tag: \"t\" }]); let r = first(q); \
            let n = eatm(q); n + len(r) }\n"));
  Alcotest.test_case "n36: a borrow returned inside a tuple keeps the argument borrowed"
    `Quick (fun () ->
      expect_move_while_borrowed "n36"
        (prelude
         ^ "fn tagof(ref p: Point) -> String { p.tag }\n\
            fn pair(ref p: Point) -> (String, Int) { (tagof(p), 1) }\n\
            fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; let r = pair(q); \
            let n = consume(q); n + len(r.0) }\n"));
  Alcotest.test_case "n37: a borrow returned inside a constructor keeps the argument borrowed"
    `Quick (fun () ->
      expect_move_while_borrowed "n37"
        (prelude
         ^ "enum Opt { Has(String), No }\nfn tagof(ref p: Point) -> String { p.tag }\n\
            fn wrap(ref p: Point) -> Opt { Has(tagof(p)) }\n\
            fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; let r = wrap(q); \
            let n = consume(q); match r { Has(t) => n + len(t), No => n } }\n"));
  Alcotest.test_case "b23: a constructor result that is not used after the move is accepted"
    `Quick (fun () ->
      expect_passed "b23"
        (prelude
         ^ "enum Opt { Has(String), No }\nfn tagof(ref p: Point) -> String { p.tag }\n\
            fn wrap(ref p: Point) -> Opt { Has(tagof(p)) }\n\
            fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; let r = wrap(q); \
            let k = match r { Has(t) => len(t), No => 0 }; k + consume(q) }\n"));
  (* #924: a block, [if] or [match] passes its value through, so the site's
     mode applies to the places the value is made of; and the return-borrow
     summary keeps what an assignment gives a name bound outside the scope
     the assignment is in. *)
  Alcotest.test_case "n38: an assignment in a block keeps an outer local's borrow"
    `Quick (fun () ->
      expect_move_while_borrowed "n38"
        (prelude ^ sprelude
         ^ "fn f(ref x: String) -> String { let mut r = \"\"; if true { r = sid(x); } r }\n\
            fn main() -> Int { let q = \"x\"; let r = f(q); let n = eat_s(q); n + len(r) }\n"));
  Alcotest.test_case "n39: an assignment in a match arm keeps an outer local's borrow"
    `Quick (fun () ->
      expect_move_while_borrowed "n39"
        (prelude ^ sprelude
         ^ "fn f(ref x: String) -> String { let mut r = \"\"; match 1 { _ => { r = sid(x); } } r }\n\
            fn main() -> Int { let q = \"x\"; let r = f(q); let n = eat_s(q); n + len(r) }\n"));
  Alcotest.test_case "n40: a borrow assigned in a later loop iteration reaches an earlier statement"
    `Quick (fun () ->
      expect_move_while_borrowed "n40"
        (prelude ^ sprelude
         ^ "fn f(ref x: String) -> String { let mut r = \"\"; let mut out = \"\"; let mut i = 0; \
            while i < 2 { out = r; r = sid(x); i = i + 1; } out }\n\
            fn main() -> Int { let q = \"x\"; let r = f(q); let n = eat_s(q); n + len(r) }\n"));
  Alcotest.test_case "b24: a binder of an inner scope does not leak into the summary"
    `Quick (fun () ->
      expect_passed "b24"
        (prelude ^ sprelude
         ^ "fn f(ref x: String) -> String { let r = \"\"; if true { let r = sid(x); } r }\n\
            fn main() -> Int { let q = \"x\"; let r = f(q); let n = eat_s(q); n + len(r) }\n"));
  Alcotest.test_case "n41: a borrowed binder passed to ref inside a block keeps the scrutinee borrowed"
    `Quick (fun () ->
      expect_move_while_borrowed "n41"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = SFull(\"x\"); \
            let r = match q { SFull(ref s) => sid({ s }), SEmpty => \"\" }; \
            let n = eat_b(q); n + len(r) }\n"));
  Alcotest.test_case "n42: an owned value passed to ref inside a block stays borrowed"
    `Quick (fun () ->
      expect_move_while_borrowed "n42"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = \"x\"; let r = sid({ q }); let n = eat_s(q); n + len(r) }\n"));
  Alcotest.test_case "n43: an if passed to ref borrows each branch's place"
    `Quick (fun () ->
      expect_move_while_borrowed "n43"
        (prelude ^ sprelude
         ^ "fn pick(ref a: String, ref b: String) -> String { a }\n\
            fn main() -> Int { let q = \"x\"; let w = \"y\"; \
            let r = pick(if true { w } else { q }, w); let n = eat_s(q); n + len(r) }\n"));
  Alcotest.test_case "b25: a block passed to ref is borrowed only while its result lives"
    `Quick (fun () ->
      expect_passed "b25"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = \"x\"; let k = len({ q }); let r = sid({ q }); \
            let j = len(r); let n = eat_s(q); n + k + j }\n"));
  Alcotest.test_case "n44: a block iterator over a borrowed array gives borrowed loop binders"
    `Quick (fun () ->
      expect_move_out "n44"
        (prelude ^ sprelude
         ^ "fn rd(ref b: SMany) -> Int { match b { SM(xs) => { for x in { xs } { let k = eat_s(x); } 0 }, \
            SN => 0 } }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "b26: a block iterator over a borrowed array may be read"
    `Quick (fun () ->
      expect_passed "b26"
        (prelude ^ sprelude
         ^ "fn rd(ref b: SMany) -> Int { match b { SM(xs) => { let mut n = 0; \
            for x in { xs } { n = n + len(x); } n }, SN => 0 } }\nfn main() -> Int { 0 }\n"));
  Alcotest.test_case "n45: a let of a block moves the block's place"
    `Quick (fun () ->
      expect_use_after_move "n45"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = \"x\"; let t = { q }; let n = eat_s(q); n + len(t) }\n"));
  Alcotest.test_case "n46: a block passed to own moves its place"
    `Quick (fun () ->
      expect_use_after_move "n46"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = \"x\"; let n = eat_s({ q }); let m = eat_s(q); n + m }\n"));
  Alcotest.test_case "n47: a let of an if moves each branch's place"
    `Quick (fun () ->
      expect_use_after_move "n47"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = \"x\"; let w = \"y\"; let t = if true { w } else { q }; \
            let n = eat_s(q); n + len(t) }\n"));
  Alcotest.test_case "b27: a Copy component taken through a block moves nothing"
    `Quick (fun () ->
      expect_passed "b27"
        (prelude
         ^ "fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; let k = { q.x }; k + consume(q) }\n"));
  Alcotest.test_case "n48: a match on a block moves the block's place through a by-value binder"
    `Quick (fun () ->
      expect_use_after_move "n48"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = SFull(\"x\"); let n = match { q } { SFull(p) => eat_s(p), \
            SEmpty => 0 }; let m = eat_b(q); n + m }\n"));
  Alcotest.test_case "n49: a match on a block keeps the block's place borrowed through a ref binder"
    `Quick (fun () ->
      expect_move_while_borrowed "n49"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = SFull(\"x\"); let r = match { q } { SFull(ref p) => sid(p), \
            SEmpty => \"\" }; let m = eat_b(q); m + len(r) }\n"));
  Alcotest.test_case "n50: an assignment on one path keeps the borrow of the other"
    `Quick (fun () ->
      expect_move_while_borrowed "n50"
        (prelude ^ sprelude
         ^ "fn f(ref x: String) -> String { let mut r = sid(x); if true { r = \"z\"; } r }\n\
            fn main() -> Int { let q = \"x\"; let r = f(q); let n = eat_s(q); n + len(r) }\n"));
  Alcotest.test_case "n51: a block passed to ref after a move is a use after move"
    `Quick (fun () ->
      expect_use_after_move "n51"
        (prelude ^ sprelude
         ^ "fn main() -> Int { let q = \"x\"; let n = eat_s(q); let r = sid({ q }); n + len(r) }\n"));
  Alcotest.test_case "b28: a scalar result lends the caller nothing"
    `Quick (fun () ->
      expect_passed "b28"
        (prelude
         ^ "fn f(mut m: Int) -> Int { m }\n\
            fn main() -> Int { let mut x = 5; let y = f(x); let w = f(x); x + y + w }\n"));
  Alcotest.test_case "e1: `ref` in a let pattern is rejected" `Quick (fun () ->
    expect_mode_outside "e1"
      (prelude
       ^ "fn main() -> Int { let p = #{ x: 1, y: 2, tag: \"t\" }; let ref k = p; 0 }\n"));
  Alcotest.test_case "e2: `own` in a for pattern is rejected" `Quick (fun () ->
    expect_mode_outside "e2"
      (prelude
       ^ "fn main() -> Int { let mut n = 0; for own k in [1, 2] { n = n + k; } n }\n"));
  (* ---- parse: the mode is kept in the tree ---- *)
  Alcotest.test_case "p1: `ref x` and `own x` parse to PatBind" `Quick (fun () ->
    let prog =
      Parse_driver.parse_string ~file:"<p1>"
        "fn f(own b: Box) -> Int { match b { Full(ref p) => 0, Pair(own a, c) => 1 } }"
    in
    let rec pats acc (e : Ast.expr) = match e with
      | Ast.ExprSpan (e, _) -> pats acc e
      | Ast.ExprMatch em -> List.map (fun (a : Ast.match_arm) -> a.ma_pat) em.em_arms @ acc
      | _ -> acc
    in
    let arms = List.concat_map (function
      | Ast.TopFn { fd_body = Ast.FnBlock { blk_expr = Some e; _ }; _ } -> pats [] e
      | Ast.TopFn { fd_body = Ast.FnExpr e; _ } -> pats [] e
      | _ -> []) prog.Ast.prog_decls in
    let rec modes (p : Ast.pattern) = match p with
      | Ast.PatBind (Ast.Ref, id) -> [ "ref " ^ id.name ]
      | Ast.PatBind (Ast.Own, id) -> [ "own " ^ id.name ]
      | Ast.PatBind (Ast.Mut, id) -> [ "mut " ^ id.name ]
      | Ast.PatVar id -> [ id.name ]
      | Ast.PatCon (_, ps) -> List.concat_map modes ps
      | _ -> [ "?" ]
    in
    Alcotest.(check (list string)) "binders"
      [ "ref p"; "own a"; "c" ] (List.concat_map modes arms));
]
