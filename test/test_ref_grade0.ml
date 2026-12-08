(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Grade 0 for certified [ref] arguments (owner ruling, 7 Dec 2026; #884's
    [peek-safe]).

    A bare variable passed to a [ref]-mode parameter of a function with a
    body counts as zero uses in [lib/quantity.ml], so a [@linear] value can be
    read and then consumed (p05 / p06). It is safe only with all three of
    #884's conditions:
    - QTT count: the value is still used exactly once in total;
    - certificate: the callee cannot consume its [ref] parameter, which the
      borrow checker establishes (#888, and option A for a [ref] parameter
      passed on by value);
    - liveness: no read after the move, which the borrow checker rejects.
    An extern callee is not certified (no body), and a call through a local
    that shadows the function name is not a certified call.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let pre =
  "module P;\n\
   struct Point { x: Int, tag: String }\n\
   fn consume(own p: Point) -> Int { p.x }\n\
   fn read_x(ref p: Point) -> Int { p.x }\n\
   extern fn ext_read(ref p: Point) -> Int;\n"

let prog body = pre ^ body ^ "\n"

let q = "@linear let q = #{ x: 1, tag: \"t\" };"

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let expect_quantity name src =
  let mentions_quantity m =
    let n = String.length "Quantity" and h = String.length m in
    let rec go i = i + n <= h && (String.sub m i n = "Quantity" || go (i + 1)) in
    go 0
  in
  match check src with
  | Test_let_move_880.Quantity_error _ -> ()
  | Test_let_move_880.Type_error m when mentions_quantity m -> ()
  | v -> Alcotest.failf "%s: expected a quantity error, got %s" name (show v)

let tests = [
  (* ---- the non-consuming read (accepted now; rejected on #896) ---- *)
  Alcotest.test_case "p05/p06: read a @linear value through ref, then consume it" `Quick
    (fun () ->
      expect_passed "p06"
        (prog ("fn main() -> Int { " ^ q ^ " let a = read_x(q); a + consume(q) }")));
  Alcotest.test_case "two certified reads, then one consume" `Quick (fun () ->
    expect_passed "peek twice"
      (prog ("fn main() -> Int { " ^ q
             ^ " let a = read_x(q); let b = read_x(q); a + b + consume(q) }")));
  Alcotest.test_case "a let initializer can call the reader it shadows" `Quick (fun () ->
    expect_passed "initializer"
      (prog ("fn main() -> Int { " ^ q ^ " let read_x = read_x(q); read_x + consume(q) }")));
  Alcotest.test_case "a nested block does not shadow a later reader call" `Quick (fun () ->
    expect_quantity "read only after block"
      (prog ("fn main() -> Int { " ^ q ^ " let k = { let read_x = 0; read_x }; k + read_x(q) }")));
  Alcotest.test_case "reading through ref still uses an erased parameter at runtime" `Quick
    (fun () -> expect_quantity "erased read"
      (prog "fn erased_read(@erased p: Point) -> Int { read_x(p) }"));
  (* ---- the three conditions still hold ---- *)
  Alcotest.test_case "QTT count: a value only read is unused" `Quick (fun () ->
    expect_quantity "peek only"
      (prog ("fn main() -> Int { " ^ q ^ " read_x(q) }")));
  Alcotest.test_case "QTT count: two consumes after a read are still two" `Quick (fun () ->
    expect_quantity "twice"
      (prog ("fn main() -> Int { " ^ q
             ^ " let a = read_x(q); a + consume(q) + consume(q) }")));
  Alcotest.test_case "certificate: a ref callee that launders its parameter" `Quick
    (fun () ->
      match check (prog ("fn val(p: Point) -> Int { consume(p) }\n\
                          fn peek(ref p: Point) -> Int { val(p) }\n\
                          fn main() -> Int { " ^ q ^ " let a = peek(q); a + consume(q) }")) with
      | Test_let_move_880.Borrow_error (Borrow.CannotMoveOutOfBorrow _) -> ()
      | v -> Alcotest.failf "launder: expected CannotMoveOutOfBorrow, got %s" (show v));
  Alcotest.test_case "certificate: an extern ref reader is not certified" `Quick (fun () ->
    expect_quantity "extern"
      (prog ("fn main() -> Int { " ^ q ^ " let a = ext_read(q); a + consume(q) }")));
  Alcotest.test_case "certificate: a local shadowing the callee is not certified" `Quick
    (fun () ->
      expect_quantity "shadow"
        (prog ("fn main() -> Int { " ^ q
               ^ " let read_x = fn(p: Point) -> Int { consume(p) }; \
                  let a = read_x(q); a + consume(q) }")));
]
