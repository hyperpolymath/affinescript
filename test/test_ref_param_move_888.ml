(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #888: a function may not move out of its [ref] parameter.

    The caller still owns a [ref] argument, so a callee that consumes it
    (`fn steal(ref p: Point) -> Int = consume(p)`) let the caller consume the
    same value again. A [mut] parameter is copied in and out (#848): it may be
    moved out of only if it is re-assigned before every return, as
    stdlib/option.affine's [take] does.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let point =
  "module P;\n\
   struct Point { x: Int, y: Int, tag: String }\n\
   fn consume(own p: Point) -> Int { p.x }\n"

let main_twice =
  "fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; let a = steal(q); a + consume(q) }\n"

let expect_move_out name src =
  match check src with
  | Test_let_move_880.Borrow_error (Borrow.CannotMoveOutOfBorrow _) -> ()
  | v -> Alcotest.failf "%s: expected CannotMoveOutOfBorrow, got %s" name (show v)

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let tests = [
  (* ---- the hole ---- *)
  Alcotest.test_case "p14: consume(p) of a ref parameter is rejected" `Quick
    (fun () ->
      expect_move_out "p14"
        (point ^ "fn steal(ref p: Point) -> Int = consume(p);\n" ^ main_twice));
  Alcotest.test_case "p15: @linear let k = p of a ref parameter is rejected" `Quick
    (fun () ->
      expect_move_out "p15"
        (point ^ "fn steal(ref p: Point) -> Int { @linear let k = p; consume(k) }\n"
         ^ main_twice));
  Alcotest.test_case "p15b: let k = p of a ref parameter is rejected" `Quick
    (fun () ->
      expect_move_out "p15b"
        (point ^ "fn steal(ref p: Point) -> Int { let k = p; consume(k) }\n"
         ^ main_twice));
  Alcotest.test_case "mut parameter moved and never restored is rejected" `Quick
    (fun () ->
      expect_move_out "mut"
        (point ^ "fn steal(mut p: Point) -> Int { let k = p; consume(k) }\n\
                  fn main() -> Int { let mut q = #{ x: 1, y: 2, tag: \"t\" }; steal(q) }\n"));
  Alcotest.test_case "mut parameter restored on one branch only is rejected" `Quick
    (fun () ->
      expect_move_out "branch"
        (point ^ "fn bad(mut p: Point, c: Bool) -> Int { let r = p; \
                  if c { p = #{ x: 0, y: 0, tag: \"t\" }; } consume(r) }\n\
                  fn main() -> Int { let mut q = #{ x: 1, y: 2, tag: \"t\" }; bad(q, true) }\n"));
  Alcotest.test_case "mut parameter not restored before an early return is rejected"
    `Quick (fun () ->
      expect_move_out "early return"
        (point ^ "fn bad(mut p: Point, c: Bool) -> Int { let r = p; \
                  if c { return 0; } p = #{ x: 0, y: 0, tag: \"t\" }; consume(r) }\n\
                  fn main() -> Int { let mut q = #{ x: 1, y: 2, tag: \"t\" }; bad(q, true) }\n"));
  (* ---- controls ---- *)
  Alcotest.test_case "control: consume(q) twice is still rejected" `Quick (fun () ->
    match check (point ^ "fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; \
                          consume(q) + consume(q) }\n") with
    | Test_let_move_880.Borrow_error (Borrow.UseAfterMove _) -> ()
    | v -> Alcotest.failf "double consume: expected use-after-move, got %s" (show v));
  Alcotest.test_case "control: reading a ref parameter" `Quick (fun () ->
    expect_passed "read"
      (point ^ "fn rd(ref p: Point) -> Int { p.x + p.y }\n\
                fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; let a = rd(q); \
                a + consume(q) }\n"));
  Alcotest.test_case "control: passing a ref parameter on to a ref parameter" `Quick
    (fun () ->
      expect_passed "ref to ref"
        (point ^ "fn rd(ref p: Point) -> Int { p.x }\n\
                  fn outer(ref p: Point) -> Int { rd(p) }\n\
                  fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; outer(q) }\n"));
  Alcotest.test_case "control: a Copy field of a ref parameter" `Quick (fun () ->
    expect_passed "field"
      (point ^ "fn fx(ref p: Point) -> Int { let k = p.x; k }\n\
                fn main() -> Int { let q = #{ x: 1, y: 2, tag: \"t\" }; fx(q) }\n"));
  Alcotest.test_case "control: a Copy record (all-Int fields) copied out of a ref parameter"
    `Quick (fun () ->
      expect_passed "copy record"
        "module P;\nstruct C { x: Int, y: Int }\n\
         fn rd(ref c: C) -> Int { let k = c; k.x + c.y }\n\
         fn main() -> Int { let q = #{ x: 1, y: 2 }; rd(q) + q.x }\n");
  Alcotest.test_case "control: an Int ref parameter copied by let" `Quick (fun () ->
    expect_passed "int"
      "module P;\nfn rd(ref n: Int) -> Int { let m = n; m + n }\n\
       fn main() -> Int { let q = 3; rd(q) }\n");
  Alcotest.test_case "control: take-shaped mut parameter (moved, then restored)"
    `Quick (fun () ->
      expect_passed "take"
        (point ^ "fn take(mut p: Point) -> Point { let r = p; \
                  p = #{ x: 0, y: 0, tag: \"t\" }; r }\n\
                  fn main() -> Int { let mut q = #{ x: 1, y: 2, tag: \"t\" }; \
                  let a = take(q); consume(a) }\n"));
]
