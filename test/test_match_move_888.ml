(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #880 / #888 residual: a move through a pattern match.

    An arm whose pattern binds a non-Copy component by value moves it out of
    the scrutinee. A [match] used to record no move, so the component could be
    consumed in the arm and the scrutinee consumed again afterwards, and a
    function could move out of its [ref] parameter through a pattern.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let prelude =
  "module P;\n\
   struct Point { x: Int, y: Int, tag: String }\n\
   enum Box { Full(Point), Empty }\n\
   enum IBox { IFull(Int), IEmpty }\n\
   fn consume(own p: Point) -> Int { p.x }\n"

let mk = "Full(#{ x: 1, y: 2, tag: \"t\" })"

let expect_move_out name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.CannotMoveOutOfBorrow _) -> ()
  | v -> Alcotest.failf "%s: expected CannotMoveOutOfBorrow, got %s" name (show v)

let expect_use_after_move name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.UseAfterMove _) -> ()
  | v -> Alcotest.failf "%s: expected UseAfterMove, got %s" name (show v)

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let tests = [
  (* ---- the hole ---- *)
  Alcotest.test_case "m1: a ref parameter moved out of through a pattern is rejected"
    `Quick (fun () ->
      expect_move_out "m1"
        (prelude
         ^ "fn steal(ref b: Box) -> Int { match b { Full(p) => consume(p), Empty => 0 } }\n\
            fn main() -> Int { let q = " ^ mk ^ "; steal(q) }\n"));
  Alcotest.test_case "m2: matching an owned value twice, consuming each time, is rejected"
    `Quick (fun () ->
      expect_use_after_move "m2"
        (prelude
         ^ "fn main() -> Int { let q = " ^ mk ^ ";\n\
            let a = match q { Full(p) => consume(p), Empty => 0 };\n\
            match q { Full(p) => a + consume(p), Empty => a } }\n"));
  Alcotest.test_case "m3: an own argument after a moving match is rejected" `Quick
    (fun () ->
      expect_use_after_move "m3"
        (prelude
         ^ "fn eat(own b: Box) -> Int { 0 }\n\
            fn main() -> Int { let q = " ^ mk ^ ";\n\
            let a = match q { Full(p) => consume(p), Empty => 0 };\n\
            a + eat(q) }\n"));
  (* ---- controls ---- *)
  Alcotest.test_case "control: one moving match of an owned value" `Quick (fun () ->
    expect_passed "once"
      (prelude
       ^ "fn main() -> Int { let q = " ^ mk ^ ";\n\
          match q { Full(p) => consume(p), Empty => 0 } }\n"));
  Alcotest.test_case "control: a Copy binder out of a ref parameter" `Quick (fun () ->
    expect_passed "copy-binder"
      (prelude
       ^ "fn peek(ref b: IBox) -> Int { match b { IFull(n) => n, IEmpty => 0 } }\n\
          fn main() -> Int { let q = IFull(3); peek(q) + peek(q) }\n"));
  Alcotest.test_case "control: a pattern with no binder does not move" `Quick (fun () ->
    expect_passed "no-binder"
      (prelude
       ^ "fn full(ref b: Box) -> Int { match b { Full(_) => 1, Empty => 0 } }\n\
          fn eat(own b: Box) -> Int { 0 }\n\
          fn main() -> Int { let q = " ^ mk ^ "; let a = full(q);\n\
          let c = match q { Full(_) => 1, Empty => 0 }; a + c + eat(q) }\n"));
]
