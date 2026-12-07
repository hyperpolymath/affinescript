(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Copy (owner ruling A1, 7 Dec 2026): what may be duplicated by a plain
    copy.

    - scalars, shared references, functions; no new base types ([String]
      moves);
    - tuples, closed records and enums whose components are all Copy
      (structural; recursive types are not Copy);
    - [extern type X: copy] (an ASSUMED trusted-base contract);
    - a generic parameter bounded [where T: Copy]. A call that instantiates
      it with a non-Copy type is a type error ([NotCopy]), including through
      a forward call (#893) and through another generic function, which must
      itself be bounded.

    Same pipeline as `affinescript check` (see test_let_move_880.ml). *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let rep = "fn rep<T>(v: T, n: Int) -> [T] where T: Copy { [v, v] }\n"

let expect_not_copy name src =
  match check src with
  | Test_let_move_880.Type_error m when
      (let n = String.length "is not Copy" and h = String.length m in
       let rec go i = i + n <= h && (String.sub m i n = "is not Copy" || go (i + 1)) in
       go 0) -> ()
  | v -> Alcotest.failf "%s: expected a NotCopy error, got %s" name (show v)

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let prog body = "module P;\n" ^ body ^ "\n"

let tests = [
  (* ---- the bound rejects a non-Copy instantiation ---- *)
  Alcotest.test_case "where T: Copy rejects String" `Quick (fun () ->
    expect_not_copy "string"
      (prog (rep ^ "fn main() -> Int { let xs = rep(\"a\", 2); 0 }")));
  Alcotest.test_case "where T: Copy rejects a record with a String field" `Quick
    (fun () ->
      expect_not_copy "record"
        (prog ("struct P { x: Int, s: String }\n" ^ rep
               ^ "fn main() -> Int { let xs = rep(#{ x: 1, s: \"a\" }, 2); 0 }")));
  Alcotest.test_case "where T: Copy rejects an enum with a String field" `Quick
    (fun () ->
      expect_not_copy "enum"
        (prog ("enum E { A(String), B }\n" ^ rep
               ^ "fn main() -> Int { let xs = rep(A(\"x\"), 2); 0 }")));
  Alcotest.test_case "where T: Copy rejects a recursive enum" `Quick (fun () ->
    expect_not_copy "recursive"
      (prog ("enum L { Cons(Int, L), Nil }\n" ^ rep
             ^ "fn main() -> Int { let xs = rep(Nil, 2); 0 }")));
  Alcotest.test_case "where T: Copy rejects an unmarked extern handle" `Quick
    (fun () ->
      expect_not_copy "extern"
        (prog ("extern type Region;\nextern fn mk() -> Region;\n" ^ rep
               ^ "fn main() -> Int { let xs = rep(mk(), 2); 0 }")));
  Alcotest.test_case "where T: Copy is enforced on a forward call (#893)" `Quick
    (fun () ->
      expect_not_copy "forward"
        (prog ("fn main() -> Int { let xs = rep(\"a\", 2); 0 }\n" ^ rep)));
  Alcotest.test_case "the bound survives unifying T with a local in the body" `Quick
    (fun () ->
      expect_not_copy "linked"
        (prog ("fn rep2<T>(v: T, n: Int) -> [T] where T: Copy \
                { let mut r = []; r = r ++ [v]; r = r ++ [v]; r }\n\
                fn main() -> Int { let xs = rep2(\"a\", 2); 0 }")));
  Alcotest.test_case "an unbounded generic cannot pass its T to a Copy-bounded one"
    `Quick (fun () ->
      expect_not_copy "generic"
        (prog (rep ^ "fn wrap<U>(u: U) -> [U] { rep(u, 2) }\nfn main() -> Int { 0 }")));
  (* ---- Copy types are accepted ---- *)
  Alcotest.test_case "control: Int" `Quick (fun () ->
    expect_passed "int" (prog (rep ^ "fn main() -> Int { let xs = rep(1, 2); 0 }")));
  Alcotest.test_case "control: a record of Copy fields" `Quick (fun () ->
    expect_passed "record"
      (prog ("struct P { x: Int, y: Int }\n" ^ rep
             ^ "fn main() -> Int { let xs = rep(#{ x: 1, y: 2 }, 2); 0 }")));
  Alcotest.test_case "control: an enum of Copy fields" `Quick (fun () ->
    expect_passed "enum"
      (prog ("enum E { A(Int), B }\n" ^ rep
             ^ "fn main() -> Int { let xs = rep(A(1), 2); 0 }")));
  Alcotest.test_case "control: extern type X: copy" `Quick (fun () ->
    expect_passed "extern copy"
      (prog ("extern type Node: copy;\nextern fn mk() -> Node;\n" ^ rep
             ^ "fn main() -> Int { let xs = rep(mk(), 2); 0 }")));
  Alcotest.test_case "control: a bounded generic passes its T on" `Quick (fun () ->
    expect_passed "bounded generic"
      (prog (rep ^ "fn wrap<U>(u: U) -> [U] where U: Copy { rep(u, 2) }\n\
                    fn main() -> Int { let a = wrap(3); 0 }")));
  Alcotest.test_case "control: a Copy record is copied, not moved, by let" `Quick
    (fun () ->
      expect_passed "let copy"
        (prog "struct P { x: Int, y: Int }\n\
               fn main() -> Int { let a = #{ x: 1, y: 2 }; let b = a; a.x + b.y }"));
  Alcotest.test_case "control: a record with a String field still moves" `Quick
    (fun () ->
      match check (prog "struct P { x: Int, s: String }\n\
                         fn take(own p: P) -> Int { p.x }\n\
                         fn main() -> Int { let a = #{ x: 1, s: \"a\" }; let b = a; \
                         take(a) + take(b) }") with
      | Test_let_move_880.Borrow_error (Borrow.UseAfterMove _) -> ()
      | v -> Alcotest.failf "record with String: expected use-after-move, got %s" (show v));
  (* ---- syntax ---- *)
  Alcotest.test_case "extern type X: <not copy> is a parse error" `Quick (fun () ->
    match Parse_driver.parse_string ~file:"<copy>"
            "module P;\nextern type Node: clone;\nfn main() -> Int { 0 }\n" with
    | exception Parse_driver.Parse_error (m, _) ->
      if not (String.length m > 0) then Alcotest.fail "empty parse error"
    | _ -> Alcotest.fail "`: clone` was accepted");
]
