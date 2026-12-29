(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Opaque (abstract) types, #927.

    [pub opaque enum T { .. }] and [pub opaque type T = | A | B] export the
    name [T], while the constructors of [T] stay private to the module that
    declares it. So outside that module a [T] can be named, passed and
    returned, but only the module's own functions can build one or open one.
    That is what lets a module keep an invariant on every value of a type
    it exports (a sorted, duplicate-free JSON object, say).

    Each case writes a module [abs] and a client into a fresh directory
    and runs the same pipeline as `affinescript check`: parse, resolve
    with the module loader, then type-check against the imported types.
    The cases cover every route by which a constructor could escape:
    an import list, a glob, a qualified path, `T::C`, a pattern, a nullary
    constructor named bare, and a local function named like a constructor. *)

open Affinescript

let abs_module =
  "module abs;\n\
   pub opaque enum Nat2 { MkNat(Int) }\n\
   pub opaque type Sign = | Neg | Zero | Pos\n\
   pub enum Open { MkOpen(Int) }\n\
   pub enum Mode { On, Off }\n\
   pub opaque enum Secret { Make(Int) }\n\
   pub enum Open4 { Make(Int) }\n\
   pub fn reveal(s: Secret) -> Int { match s { Make(n) => n } }\n\
   pub fn nat(n: Int) -> Nat2 { if n < 0 { MkNat(0) } else { MkNat(n) } }\n\
   pub fn get(x: Nat2) -> Int { match x { MkNat(n) => n } }\n\
   pub fn sign(n: Int) -> Sign { if n < 0 { Neg } else { Pos } }\n\
   pub fn sign_int(s: Sign) -> Int { match s { Neg => -1, Zero => 0, Pos => 1 } }\n"

type outcome = Passed | Parse_failed | Resolve_failed of string | Type_failed of string

let show = function
  | Passed -> "passed"
  | Parse_failed -> "parse error"
  | Resolve_failed m -> "resolve error: " ^ m
  | Type_failed m -> "type error: " ^ m

let counter = ref 0

(** Check [client] (a module named [c]) next to [abs_module]. *)
let check (client : string) : outcome =
  incr counter;
  let dir = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "affine_opaque_%d_%d" (Unix.getpid ()) !counter) in
  (try Unix.mkdir dir 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let write name text =
    let oc = open_out (Filename.concat dir name) in
    output_string oc text; close_out oc in
  write "abs.affine" abs_module;
  write "c.affine" client;
  let loader = Module_loader.create {
      Module_loader.stdlib_path = "stdlib"; search_paths = []; current_dir = dir } in
  match Parse_driver.parse_file (Filename.concat dir "c.affine") with
  | exception _ -> Parse_failed
  | prog ->
    (* As `affinescript check` does (bin/main.ml): lower `abs.f` first. *)
    let prog = Resolve.lower_qualified_value_paths prog in
    match Resolve.resolve_program_with_loader prog loader with
    | Error (e, _) -> Resolve_failed (Resolve.show_resolve_error e)
    | Ok (rctx, ictx) ->
      match Typecheck.check_program ~import_types:ictx.Typecheck.name_types
              rctx.symbols prog with
      | Error e -> Type_failed (Typecheck.format_type_error e)
      | Ok _ -> Passed

let client body = "module c;\n" ^ body ^ "\n"

let passes name src () =
  match check (client src) with
  | Passed -> ()
  | o -> Alcotest.failf "%s: expected to pass, got %s" name (show o)

(** [src] must be rejected (at any stage after parsing), and the message
    must mention [ctor]. *)
let rejects name ctor src () =
  match check (client src) with
  | Passed -> Alcotest.failf "%s: expected a rejection, but it passed" name
  | Parse_failed -> Alcotest.failf "%s: expected a resolve/type error, got a parse error" name
  | Resolve_failed m | Type_failed m ->
    let contains s sub =
      let n = String.length sub in
      let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
      go 0 in
    if not (contains m ctor) then
      Alcotest.failf "%s: rejected, but the message does not name %s: %s" name ctor m

let fails_to_parse name src () =
  match check (client src) with
  | Parse_failed -> ()
  | o -> Alcotest.failf "%s: expected a parse error, got %s" name (show o)

let tests = [
  Alcotest.test_case "the type is usable through the module's functions" `Quick
    (passes "uses"
       "use abs::{ Nat2, Sign, nat, get, sign, sign_int };\n\
        pub fn keep(x: Nat2) -> Nat2 { x }\n\
        pub fn main() -> Int { get(keep(nat(-5))) + sign_int(sign(3)) }");
  Alcotest.test_case "a plain pub enum still exports its constructors" `Quick
    (passes "open"
       "use abs::{ Open, MkOpen };\n\
        pub fn main() -> Int { match MkOpen(2) { MkOpen(n) => n } }");
  Alcotest.test_case "importing an opaque constructor is refused" `Quick
    (rejects "import" "MkNat"
       "use abs::{ MkNat };\npub fn main() -> Int { 0 }");
  Alcotest.test_case "a glob import does not bring opaque constructors" `Quick
    (rejects "glob" "MkNat"
       "use abs::*;\npub fn main() -> Int { get(MkNat(-5)) }");
  Alcotest.test_case "a qualified path cannot reach an opaque constructor" `Quick
    (rejects "qualified" "MkNat"
       "use abs;\npub fn main() -> Int { abs.get(abs.MkNat(-5)) }");
  Alcotest.test_case "a pattern cannot open an opaque value" `Quick
    (rejects "pattern" "MkNat"
       "use abs::*;\npub fn main() -> Int { match nat(3) { MkNat(n) => n } }");
  Alcotest.test_case "a nullary opaque constructor cannot be named" `Quick
    (rejects "nullary" "Pos"
       "use abs::*;\npub fn main() -> Int { sign_int(Pos) }");
  Alcotest.test_case "a nullary pattern cannot open an opaque value (Codex P2)" `Quick
    (rejects "nullary pattern" "Neg"
       "use abs::*;\npub fn main() -> Int { match sign(3) { Neg => -1, Zero => 0, Pos => 1 } }");
  Alcotest.test_case "Type::Variant cannot build a nullary opaque value (Codex P1)" `Quick
    (rejects "qualified nullary" "Zero"
       "use abs::{ Sign, sign_int };\npub fn main() -> Int { sign_int(Sign::Zero) }");
  Alcotest.test_case "Type::Variant cannot build an opaque value with a payload" `Quick
    (rejects "qualified payload" "MkNat"
       "use abs::{ Nat2, get };\npub fn main() -> Int { get(Nat2::MkNat(-5)) }");
  Alcotest.test_case "Type::Variant still builds a public enum" `Quick
    (passes "qualified open"
       "use abs::{ Open, MkOpen };\npub fn main() -> Int { match Open::MkOpen(2) { MkOpen(n) => n } }");
  Alcotest.test_case "Type::Variant reaches a public constructor through the type alone" `Quick
    (passes "type-only import"
       "use abs::{ Open };\npub fn f() -> Open { Open::MkOpen(1) }\npub fn main() -> Int { 0 }");
  Alcotest.test_case "Type::Variant is typed by the constructor (no fresh variable)" `Quick
    (rejects "ill-typed payload" "String"
       "use abs::{ Open };\npub fn f() -> Open { Open::MkOpen(\"s\") }\npub fn main() -> Int { 0 }");
  Alcotest.test_case "a local function named like a hidden constructor cannot build one (Codex P1)" `Quick
    (rejects "fn as T::C" "MkNat"
       "use abs::{ Nat2, nat, get };\nfn MkNat(n: Int) -> Nat2 { nat(n) }\npub fn main() -> Int { get(Nat2::MkNat(-5)) }");
  Alcotest.test_case "a local function named like a hidden constructor cannot open one" `Quick
    (rejects "fn as pattern" "MkNat"
       "use abs::{ Nat2, nat };\nfn MkNat(n: Int) -> Nat2 { nat(n) }\npub fn main() -> Int { match nat(3) { MkNat(n) => n } }");
  Alcotest.test_case "a qualified pattern works through an import of the type alone (Codex P2)" `Quick
    (passes "qualified pattern"
       "use abs::{ Mode };\npub fn flag(x: Mode) -> Int { match x { Mode::On => 1, Mode::Off => 0 } }\npub fn main() -> Int { 0 }");
  Alcotest.test_case "a bare pattern works through an import of the type alone" `Quick
    (passes "bare pattern"
       "use abs::{ Mode };\npub fn flag(x: Mode) -> Int { match x { On => 1, Off => 0 } }\npub fn main() -> Int { 0 }");
  Alcotest.test_case "a glob brings public constructors for T::C and patterns" `Quick
    (passes "glob qualified"
       "use abs::*;\npub fn f() -> Mode { Mode::On }\npub fn g(x: Mode) -> Int { match x { Mode::On => 1, Mode::Off => 0 } }\npub fn main() -> Int { g(f()) }");
  Alcotest.test_case "publicness comes from the constructor's own enum (Codex P1, shared name)" `Quick
    (rejects "shared ctor name" "Make"
       "use abs::{ Secret, reveal };\npub fn forge() -> Secret { Secret::Make(-5) }\npub fn main() -> Int { reveal(forge()) }");
  Alcotest.test_case "the public twin of a shared constructor name still works" `Quick
    (passes "public twin"
       "use abs::{ Open4 };\npub fn f() -> Open4 { Open4::Make(1) }\npub fn g(x: Open4) -> Int { match x { Make(n) => n } }\npub fn main() -> Int { g(f()) }");
  Alcotest.test_case "patterns work through an aliased type import (Codex P2)" `Quick
    (passes "aliased type"
       "use abs::{ Mode as Switch };\npub fn flag(x: Switch) -> Int { match x { Switch::On => 1, Switch::Off => 0 } }\npub fn main() -> Int { 0 }");
  Alcotest.test_case "a pattern naming no constructor is rejected" `Quick
    (rejects "unknown pattern" "Nope" "pub fn main() -> Int { match 3 { Nope => 1 } }");
  Alcotest.test_case "a variant of no type is rejected" `Quick
    (rejects "unknown variant" "Thing" "pub fn main() -> Int { let v = Bogus::Thing; 0 }");
  Alcotest.test_case "opaque remains usable as a variable and pattern name" `Quick
    (passes "variable"
       "pub fn main() -> Int { let opaque = 4; match opaque { opaque => opaque + 1 } }");
  Alcotest.test_case "opaque on a struct does not parse" `Quick
    (fails_to_parse "struct" "pub opaque struct P { x: Int }\npub fn main() -> Int { 0 }");
  Alcotest.test_case "opaque on a type alias does not parse" `Quick
    (fails_to_parse "alias" "pub opaque type T = Int\npub fn main() -> Int { 0 }");
  Alcotest.test_case "a single unpiped opaque variant is not read as an alias" `Quick
    (fails_to_parse "single" "pub opaque type T = Foo\npub fn main() -> Int { 0 }");
  Alcotest.test_case "a single opaque variant parses with a leading pipe" `Quick
    (passes "piped" "pub opaque type T = | Foo\npub fn main() -> Int { match Foo { Foo => 1 } }");
]

(** Lint L005: `pub` on a struct field has no effect (#927). *)
let l005_count (src : string) : int =
  let prog = Parse_driver.parse_string ~file:"<test_opaque_types>" src in
  Linter.lint_program (Symbol.create ()) prog
  |> List.filter (fun (d : Linter.diagnostic) -> d.code = "L005")
  |> List.length

let lint_tests = [
  Alcotest.test_case "L005 warns on each pub struct field" `Quick (fun () ->
    Alcotest.(check int) "two pub fields" 2
      (l005_count "pub struct Box { pub n: Int, tag: Int, pub(crate) m: Int }"));
  Alcotest.test_case "L005 is silent on a struct without pub fields" `Quick (fun () ->
    Alcotest.(check int) "none" 0
      (l005_count "pub struct Box { n: Int, tag: Int }\npub opaque enum T { MkT(Box) }"));
]

let tests = tests @ lint_tests
