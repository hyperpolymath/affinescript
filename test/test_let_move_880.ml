(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #880 (ISO-1): `let b = a` of a non-Copy value is a move of `a`.

    The borrow checker recorded no move for a [let] (or an assignment), so a
    copy of an owned handle left both binders usable and
    `let b = a; region_free(a); region_free(b)` — a double free — passed
    `affinescript check`. Copy-ness now comes from the type checker's
    inferred type for the right-hand variable.

    Every program here runs the same pipeline as `affinescript check`:
    resolve, type check, borrow check, quantity check. *)

open Affinescript

type verdict =
  | Passed
  | Type_error of string
  | Borrow_error of Borrow.borrow_error
  | Quantity_error of string

let show = function
  | Passed -> "passed"
  | Type_error m -> "type error: " ^ m
  | Borrow_error e -> "borrow error: " ^ Borrow.format_borrow_error e
  | Quantity_error m -> "quantity error: " ^ m

let check src =
  let prog = Parse_driver.parse_string ~file:"<880>" src in
  let loader = Module_loader.create (Module_loader.default_config ()) in
  match Resolve.resolve_program_with_loader prog loader with
  | Error (e, _) -> Alcotest.failf "resolve: %s" (Resolve.show_resolve_error e)
  | Ok (rctx, tctx) ->
    (match
       Typecheck.check_program ~import_types:tctx.Typecheck.name_types
         rctx.symbols prog
     with
     | Error e -> Type_error (Typecheck.format_type_error e)
     | Ok _ ->
       (match Borrow.check_program rctx.symbols prog with
        | Error e -> Borrow_error e
        | Ok () ->
          (match Quantity.check_program_quantities prog with
           | Error (e, _) -> Quantity_error (Quantity.format_quantity_error e)
           | Ok () -> Passed)))

let region =
  "module P;\n\
   extern type Region;\n\
   extern fn region_new(size: Int, align: Int) -> Region;\n\
   extern fn region_free(own r: Region) -> ();\n"

let with_region body = region ^ body ^ "\n"

let expect_use_after_move name src =
  match check src with
  | Borrow_error (Borrow.UseAfterMove _) -> ()
  | v -> Alcotest.failf "%s: expected use-after-move, got %s" name (show v)

let expect_rejected name src =
  match check src with
  | Passed -> Alcotest.failf "%s: accepted, but must be rejected" name
  | _ -> ()

let expect_passed name src =
  match check src with
  | Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let tests = [
  (* ---- the hole ---- *)
  Alcotest.test_case "ISO-1: let b = a; free(a); free(b) is rejected" `Quick
    (fun () ->
      expect_use_after_move "ISO-1"
        (with_region
           "fn main() -> () { let a = region_new(16, 8); let b = a; \
            region_free(a); region_free(b); }"));
  Alcotest.test_case "ISO-1 with an annotated let is rejected" `Quick (fun () ->
    expect_use_after_move "annotated"
      (with_region
         "fn main() -> () { let a: Region = region_new(16, 8); let b: Region = a; \
          region_free(a); region_free(b); }"));
  Alcotest.test_case "ISO-1 through an own parameter is rejected" `Quick (fun () ->
    expect_use_after_move "own param"
      (with_region
         "fn f(own x: Region) -> () { let y = x; region_free(x); region_free(y); }\n\
          fn main() -> () { f(region_new(1, 1)); }"));
  Alcotest.test_case "ISO-1 on a type parameter is rejected (no Copy bound)" `Quick
    (fun () ->
      expect_use_after_move "generic"
        (with_region
           "fn dup<T>(x: T) -> (T, T) { let y = x; (x, y) }\n\
            fn main() -> () { let a = region_new(16, 8); let p = dup(a); \
            region_free(p.0); region_free(p.1); }"));
  Alcotest.test_case "ISO-1 by assignment (b = a) is rejected" `Quick (fun () ->
    expect_use_after_move "assign"
      (with_region
         "fn main() -> () { let a = region_new(16, 8); let mut b = region_new(1, 1); \
          region_free(b); b = a; region_free(a); region_free(b); }"));
  Alcotest.test_case "CE-2: @linear let b = a is rejected" `Quick (fun () ->
    expect_rejected "CE-2"
      (with_region
         "fn main() -> () { @linear let a = region_new(16, 8); @linear let b = a; \
          region_free(a); region_free(b); }"));
  (* ---- controls that must stay rejected ---- *)
  Alcotest.test_case "control: use after an own-call move (K-8) is rejected" `Quick
    (fun () ->
      expect_use_after_move "K-8"
        "module P;\nfn consume(own v: Int) -> Int { return v; }\n\
         fn main() -> Int { let a: Int = 7; let _g = consume(a); return a; }\n");
  Alcotest.test_case "control: moving an outer value inside a for loop is rejected"
    `Quick (fun () ->
      expect_use_after_move "loop outer"
        "module P;\nfn consume_t(own t: (Int, String)) -> Int { 0 }\n\
         fn main() -> Int { let xs = [1, 2]; let o = (1, \"a\"); let mut n = 0; \
         for e in xs { n = n + consume_t(o) + e; } n }\n");
  (* ---- controls that must stay accepted ---- *)
  Alcotest.test_case "control: move then use only the new binder" `Quick (fun () ->
    expect_passed "move ok"
      (with_region
         "fn main() -> () { let a = region_new(16, 8); let b = a; region_free(b); }"));
  Alcotest.test_case "control: Int is Copy" `Quick (fun () ->
    expect_passed "int" "module P;\nfn main() -> Int { let x = 5; let y = x; x + y }\n");
  Alcotest.test_case "control: a tuple of Copy types is Copy" `Quick (fun () ->
    expect_passed "tuple"
      "module P;\nfn main() -> Int { let p = (1, true); let q = p; p.0 + q.0 }\n");
  (* `&` and `*` are withdrawn in v1 (ADR-028 option E, #553, #886), so the
     front door refuses this program. It pins lib/borrow.ml's Copy set for
     the post-v1 checker, so it runs on the internal post-v1 route, like the
     other borrow-checker regression suites. *)
  Alcotest.test_case "control: a shared reference is Copy (post-v1 route)" `Quick
    (fun () ->
      V1_surface.with_post_v1_references (fun () ->
        expect_passed "ref"
          "module P;\nfn main() -> Int { let a = 5; let r = &a; let r2 = r; *r + *r2 }\n"));
  Alcotest.test_case "control: self-assignment x = x is accepted" `Quick (fun () ->
    expect_passed "self assign"
      "module P;\nfn main() -> Int { let mut x = (1, \"a\"); x = x; x.0 }\n");
  Alcotest.test_case "control: a for-loop variable can be moved every iteration"
    `Quick (fun () ->
      expect_passed "loop var"
        "module P;\nfn consume_t(own t: (Int, String)) -> Int { 0 }\n\
         fn main() -> Int { let xs = [(1, \"a\"), (2, \"b\")]; let mut n = 0; \
         for e in xs { let (k, s) = e; n = n + consume_t((k, s)); } n }\n");
  (* ---- CE-1: not a checker hole ---- *)
  (* Two calls to a constructor are two values to any type system. If the
     constructor names guest cells by address, the aliasing is an API
     problem (a raw constructor forges a handle), not something the checker
     can see. Pinned as accepted so a change here is noticed, not silent. *)
  Alcotest.test_case "CE-1: two constructor calls are two values (API-level)" `Quick
    (fun () ->
      expect_passed "CE-1"
        (with_region
           "fn main() -> () { @linear let a = region_new(16, 8); \
            @linear let b = region_new(16, 8); region_free(a); region_free(b); }"));
]
