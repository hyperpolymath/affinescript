(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Type identity by module path, #929.

    A nominal type (an enum or an extern type) declared in a module is
    [path::T], not [T]. Before this, every nominal type was its bare name,
    so two modules' types of the same name unified, and a program could
    build a value of another module's [opaque] type by declaring a
    look-alike enum with the same constructor (the forging route left open
    by #927). The root program and the prelude keep bare names; a root type
    that takes a builtin-owned name ([ScalarText], [Int], ...) is moved to
    the [<root>] path so it cannot stand in for the builtin.

    Signatures are implicit in [pub] (owner ruling on #929): [pub enum],
    [pub type] (an alias) and [pub struct] export their definitions
    (transparent), and [pub opaque] exports the type alone (abstract). The
    passing cases check that transparency survives path identity: an alias
    stays equal to what it names, a generic enum and an extern type keep
    one identity across every import form, and an aliased import names the
    same type.

    Each case writes modules [abs] and [abs2] and a client into a fresh
    directory and runs the pipeline of `affinescript check`. *)

open Affinescript

let abs_module =
  "module abs;\n\
   pub opaque enum Nat2 { MkNat(Int) }\n\
   pub enum Mode { On, Off }\n\
   pub enum Box<T> { MkBox(T) }\n\
   pub type Id = Int\n\
   pub extern type Handle;\n\
   pub extern fn open_handle() -> Handle;\n\
   pub extern fn handle_fd(h: Handle) -> Int;\n\
   pub fn nat(n: Int) -> Nat2 { if n < 0 { MkNat(0) } else { MkNat(n) } }\n\
   pub fn get(x: Nat2) -> Int { match x { MkNat(n) => n } }\n\
   pub fn mode_int(m: Mode) -> Int { match m { On => 1, Off => 0 } }\n\
   pub fn unbox<T>(b: Box<T>) -> T { match b { MkBox(v) => v } }\n\
   pub fn next_id(x: Id) -> Id { x + 1 }\n"

(* A second module with a type of the same name as one in [abs]. *)
let abs2_module =
  "module abs2;\n\
   use abs::{ Box, MkBox };\n\
   pub fn box1() -> Box<Int> { MkBox(1) }\n\
   pub enum Mode { On, Off }\n\
   pub fn mode2() -> Mode { On }\n\
   pub enum T { V }\n\
   pub enum Shadow<T> { S(T) }\n\
   pub fn make_t() -> T { V }\n"

type outcome = Passed | Parse_failed | Resolve_failed of string | Type_failed of string

let show = function
  | Passed -> "passed"
  | Parse_failed -> "parse error"
  | Resolve_failed m -> "resolve error: " ^ m
  | Type_failed m -> "type error: " ^ m

let counter = ref 0

(** Check [client] (a module named [c]) next to [abs] and [abs2]. *)
let check (client : string) : outcome =
  incr counter;
  let dir = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "affine_typeid_%d_%d" (Unix.getpid ()) !counter) in
  (try Unix.mkdir dir 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let write name text =
    let oc = open_out (Filename.concat dir name) in
    output_string oc text; close_out oc in
  write "abs.affine" abs_module;
  write "abs2.affine" abs2_module;
  write "c.affine" client;
  let loader = Module_loader.create {
      Module_loader.stdlib_path = "stdlib"; search_paths = []; current_dir = dir } in
  match Parse_driver.parse_file (Filename.concat dir "c.affine") with
  | exception _ -> Parse_failed
  | prog ->
    let prog = Resolve.lower_qualified_value_paths prog in
    match Resolve.resolve_program_with_loader prog loader with
    | Error (e, _) -> Resolve_failed (Resolve.show_resolve_error e)
    | Ok (rctx, ictx) ->
      match Typecheck.check_program ~import_types:ictx.Typecheck.name_types
              rctx.symbols prog with
      | Error e -> Type_failed (Typecheck.format_type_error e)
      | Ok _ -> Passed

let client body = "module c;\n" ^ body ^ "\n"

let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

let passes name src () =
  match check (client src) with
  | Passed -> ()
  | o -> Alcotest.failf "%s: expected to pass, got %s" name (show o)

(** [src] must be rejected by the type checker with a message naming
    [what] (the qualified identity it tripped over). *)
let rejects name what src () =
  match check (client src) with
  | Type_failed m ->
    if not (contains m what) then
      Alcotest.failf "%s: rejected, but the message does not name %s: %s" name what m
  | o -> Alcotest.failf "%s: expected a type error naming %s, got %s" name what (show o)

let tests = [
  (* The forging route of #927: a local enum with the same name and
     constructor as abs's opaque Nat2. *)
  Alcotest.test_case "a look-alike enum cannot forge an opaque type" `Quick
    (rejects "forge" "abs::Nat2"
       "use abs::{ get };\n\
        enum Nat2 { MkNat(Int) }\n\
        pub fn main() -> Int { get(MkNat(-5)) }");
  Alcotest.test_case "a look-alike extern type is a different type" `Quick
    (rejects "extern forge" "abs::Handle"
       "use abs::{ handle_fd };\n\
        extern type Handle;\n\
        extern fn mine() -> Handle;\n\
        pub fn main() -> Int { handle_fd(mine()) }");
  Alcotest.test_case "two modules' same-named enums do not unify" `Quick
    (rejects "two modules" "abs::Mode"
       "use abs::{ mode_int };\n\
        use abs2::{ mode2 };\n\
        pub fn main() -> Int { mode_int(mode2()) }");
  Alcotest.test_case "a type the client never imported is not the module's type" `Quick
    (rejects "unimported" "abs::Mode"
       "use abs::{ mode_int, On };\n\
        pub fn f(m: Mode) -> Int { mode_int(m) }\n\
        pub fn main() -> Int { f(On) }");
  (* A root type that takes a builtin-owned name must not stand in for the
     builtin. Int, String, ScalarText and the other keyword types cannot be
     declared at all; these three can, and each forge type-checked before
     #929 (an Int indexed as an array, a String as Unit, a user value as
     the linear builtin Cmd). *)
  Alcotest.test_case "a root enum named Array cannot forge an array" `Quick
    (rejects "array" "<root>::Array"
       "enum Array<T> { Fake(Int) }\n\
        pub fn first(a: [Int]) -> Int { a[0] }\n\
        pub fn main() -> Int { first(Fake(7)) }");
  Alcotest.test_case "a root enum named Unit cannot forge Unit" `Quick
    (rejects "unit" "<root>::Unit"
       "enum Unit { Fake(String) }\n\
        pub fn main() -> Unit { Fake(\"x\") }");
  Alcotest.test_case "a root enum named Cmd is not the builtin Cmd" `Quick
    (rejects "cmd" "<root>::Cmd"
       "enum Cmd<M> { Fake(M) }\n\
        pub fn run(c: Cmd<Int>) -> Int { match c { Fake(n) => n } }\n\
        pub fn main() -> Int { run(cmd_none) }");

  (* Transparent exports keep working under path identity. *)
  Alcotest.test_case "the module's own type passes through its functions" `Quick
    (passes "opaque use"
       "use abs::{ Nat2, nat, get };\n\
        pub fn keep(x: Nat2) -> Nat2 { x }\n\
        pub fn main() -> Int { get(keep(nat(4))) }");
  Alcotest.test_case "a pub alias stays equal to what it names" `Quick
    (passes "alias"
       "use abs::{ Id, next_id };\n\
        pub fn bump(x: Id) -> Int { next_id(x) + 1 }\n\
        pub fn main() -> Int { bump(3) }");
  Alcotest.test_case "a generic enum keeps one identity through an import list" `Quick
    (passes "generic list"
       "use abs::{ Box, MkBox, unbox };\n\
        pub fn open(b: Box<Int>) -> Int { match b { MkBox(n) => n } }\n\
        pub fn main() -> Int { open(MkBox(2)) + unbox(MkBox(3)) }");
  Alcotest.test_case "a generic enum keeps one identity through a glob" `Quick
    (passes "generic glob"
       "use abs::*;\n\
        pub fn open(b: Box<Int>) -> Int { match b { MkBox(n) => n } }\n\
        pub fn main() -> Int { open(MkBox(2)) + unbox(MkBox(3)) + mode_int(On) }");
  Alcotest.test_case "a type imported under an alias is the same type" `Quick
    (passes "aliased"
       "use abs::{ Mode as Switch, On, mode_int };\n\
        pub fn f(m: Switch) -> Int { match m { Switch::On => 1, _ => 0 } }\n\
        pub fn main() -> Int { f(On) + mode_int(Switch::On) }");
  Alcotest.test_case "an extern type keeps one identity across imports" `Quick
    (passes "extern"
       "use abs::{ Handle, open_handle, handle_fd };\n\
        pub fn fd(h: Handle) -> Int { handle_fd(h) }\n\
        pub fn main() -> Int { fd(open_handle()) }");
  Alcotest.test_case "each module's type works with its own functions" `Quick
    (passes "both modes"
       "use abs::{ mode_int, On };\n\
        use abs2::{ mode2 };\n\
        pub fn main() -> Int { match mode2() { _ => mode_int(On) } }");
  Alcotest.test_case "a root type with an ordinary name stays usable" `Quick
    (passes "root"
       "enum Colour { Red, Green }\n\
        pub fn f(c: Colour) -> Int { match c { Red => 1, Green => 2 } }\n\
        pub fn main() -> Int { f(Green) }");
  Alcotest.test_case "an enum parameter named like a declared type keeps its identity" `Quick
    (passes "shadowed param"
       "use abs2::{ T, V, make_t };\n\
        pub fn main() -> Int { match make_t() { V => 1 } }");
  Alcotest.test_case "a type passed on by an importing module keeps its identity" `Quick
    (passes "re-exported"
       "use abs2::{ Box, box1 };\n\
        use abs::{ unbox };\n\
        pub fn main() -> Int { let b: Box<Int> = box1(); unbox(b) }");
]
