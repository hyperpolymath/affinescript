(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #881 (KindSound): `&mut e` is an exclusive borrow, typed `mut T`.

    It used to type exactly like `&e` (`ref T`), so no signature could demand
    exclusivity: a `mut T` parameter accepted no argument, and a writer had
    to take `ref T`, which two live `&a` can both reach (CE-5).

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let region =
  "module P;\n\
   extern type Region;\n\
   extern fn region_new(size: Int, align: Int) -> Region;\n\
   extern fn region_free(own r: Region) -> ();\n\
   extern fn region_write(r: mut Region, off: Int, v: Int) -> ();\n\
   extern fn region_read(r: ref Region, off: Int) -> Int;\n"

let with_region body = region ^ body ^ "\n"

let expect_type_error name src =
  match check src with
  | Test_let_move_880.Type_error _ -> ()
  | v -> Alcotest.failf "%s: expected a type error, got %s" name (show v)

let expect_borrow_error name src =
  match check src with
  | Test_let_move_880.Borrow_error _ -> ()
  | v -> Alcotest.failf "%s: expected a borrow error, got %s" name (show v)

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let tests = [
  (* ---- CE-5: an exclusive signature cannot be met by shared borrows ---- *)
  Alcotest.test_case "CE-5: two &a into a `mut Region` writer are rejected" `Quick
    (fun () ->
      expect_type_error "CE-5"
        (with_region
           "fn main() -> () { let a = region_new(16, 8); let ra = &a; let rb = &a; \
            region_write(ra, 0, 1); region_write(rb, 0, 2); region_free(a); }"));
  Alcotest.test_case "CE-5: two live &mut a are rejected" `Quick (fun () ->
    expect_borrow_error "two &mut"
      (with_region
         "fn main() -> () { let mut a = region_new(16, 8); let ra = &mut a; \
          let rb = &mut a; region_write(ra, 0, 1); region_write(rb, 0, 2); \
          region_free(a); }"));
  Alcotest.test_case "an owned value is not a `mut` reference" `Quick (fun () ->
    expect_type_error "by value"
      (with_region
         "fn main() -> () { let a = region_new(16, 8); region_write(a, 0, 1); \
          region_free(a); }"));
  Alcotest.test_case "&mut e has type `mut T`, not `ref T`" `Quick (fun () ->
    expect_type_error "kind"
      "module P;\nfn main() -> Int { let mut x = 5; let r: ref Int = &mut x; *r }\n");
  (* ---- U-G1 (#847): an exclusive reference is not Copy (ADR-028 R4) ---- *)
  Alcotest.test_case "U-G1: copying a &mut binder moves it" `Quick (fun () ->
    match check
            "module P;\nfn main() -> Int { let mut x = 5; let r = &mut x; \
             let r2 = r; *r2 = 99; *r = 100; *r2 }\n"
    with
    | Test_let_move_880.Borrow_error (Borrow.UseAfterMove _) -> ()
    | v -> Alcotest.failf "U-G1: expected use-after-move of r, got %s" (show v));
  (* ---- D-01 (#857): a reference binder passed to a `ref` parameter passes
     the loan it holds, so the result keeps the owner borrowed ---- *)
  Alcotest.test_case "D-01: pass(r) keeps `a` borrowed through the result" `Quick
    (fun () ->
      expect_borrow_error "D-01"
        "module P;\nfn consume(own v: Int) -> Int { return v; }\n\
         fn pass(r: ref Int) -> ref Int { return r; }\n\
         fn main() -> Int { let a = 5; let r = &a; let s = pass(r); \
         consume(a); *s }\n");
  (* ---- controls that must be accepted ---- *)
  Alcotest.test_case "control: sequential &mut a into a `mut` writer" `Quick
    (fun () ->
      expect_passed "sequential"
        (with_region
           "fn main() -> () { let mut a = region_new(16, 8); \
            region_write(&mut a, 0, 1); region_write(&mut a, 0, 2); \
            region_free(a); }"));
  Alcotest.test_case "control: a &mut binder passed to a `mut` writer" `Quick
    (fun () ->
      expect_passed "binder"
        (with_region
           "fn main() -> () { let mut a = region_new(16, 8); let r = &mut a; \
            region_write(r, 0, 1); region_free(a); }"));
  Alcotest.test_case "control: a shared reader takes &a" `Quick (fun () ->
    expect_passed "reader"
      (with_region
         "fn main() -> Int { let a = region_new(16, 8); let r = &a; \
          let v = region_read(r, 0); region_free(a); v }"));
  Alcotest.test_case "control: bump(&mut x) twice" `Quick (fun () ->
    expect_passed "bump"
      "module P;\nfn bump(r: mut Int) -> () { *r = *r + 1; }\n\
       pub fn main() -> Int { let mut x = 5; bump(&mut x); bump(&mut x); x }\n");
  Alcotest.test_case "control: write through a local &mut" `Quick (fun () ->
    expect_passed "local"
      "module P;\nfn main() -> Int { let mut x = 5; let r = &mut x; *r = 100; 0 }\n");
]
