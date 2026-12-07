(* No SPDX header: licence and SPDX lines are owner-only (no automated
   licence edits). The owner adds the standard header when signing. *)

(** ADR-028 option E for v1 (#553): the reference surface is withdrawn.

    The lexical borrow checker accepts 19 known unsound programs, every one
    of which needs a reference expression: #847's 15 (classes A–E, kit in
    ADR-028 appendix A.4 and issues-drafts/10), [U-G1] (ADR-028 §2.4) and
    #857's [D-01] / [D-06] / [D-19]. Option E removes [&e], [&mut e], [*e]
    and [ref T] / [mut T] outside parameter modes, refused at the parse
    front door ([V1_surface], run by [Parse_driver]).

    This suite pins:
    - each of the 19 is refused, naming v1 and #553, through the library
      front door and through the real CLI on every path (check, eval, and
      compile to core Wasm, Wasm-GC, Bun-ESM and JS text);
    - each still parses on the internal post-v1 route, so the refusal is the
      gate's and not an accident of the grammar;
    - the kept surface: own/ref/mut parameter modes (both spellings), move
      checking (a use after move is still a borrow error), and borrow-free
      programs compile and run on interp, Bun-ESM, JS and core Wasm;
    - the withdrawn type positions and the REPL / legacy parser entry points.

    The mutation check (switch [V1_surface.check_program] to [Ok ()]) makes
    every refusal test here fail. *)

open Affinescript

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

(* ---- the 19 known unsound programs ----------------------------------- *)

(* Kit header, verbatim from ADR-028 appendix A.4. *)
let kit_header =
  "fn pick(ref x: Int) -> ref Int { return &x; }\n\
   fn consume(own v: Int) -> Int { return v; }\n"

let whole body = "module P;\n" ^ kit_header ^ body ^ "\n"
let in_main body = whole ("fn main() -> Int { " ^ body ^ " }")

(* (id, source). #847's 15 are the kit's U programs; the other four are
   ADR-028 §2.4 (U-G1) and #857 (D-01, D-06, D-19). *)
let unsound_programs = [
  ("U-A1", in_main "let a: Int = 7; let r = pick(a); let t = (r, 0); let _g = consume(a); let v = *(t.0); return v;");
  ("U-A2", in_main "let a: Int = 7; let r = &a; let t = (r, 0); let _g = consume(a); let v = *(t.0); return v;");
  ("U-A3", in_main "let a: Int = 7; let r = &a; let xs = [r]; let _g = consume(a); let v = *(xs[0]); return v;");
  ("U-A4", in_main "let mut a: Int = 7; let r = &a; let t = (r, 0); a = 9; return *(t.0);");
  ("U-A5", in_main "let mut x = 5; let r = &mut x; let t = (r, 0); let s = &mut x; *s = 1; *(t.0)");
  ("U-A6", whole "fn leak() -> ref Int { let x: Int = 5; let t = (&x, 0); return t.0; }\n\
                  fn main() -> Int { let r = leak(); return *r; }");
  ("U-B1", in_main "let a: Int = 7; let b: Int = 8; let mut r = &a; let mut i = 0; while i < 1 { r = &b; i = i + 1; } let _g = consume(b); let v = *r; return v;");
  ("U-B2", in_main "let a: Int = 7; let b: Int = 8; let c = true; let mut r = pick(a); if c { r = pick(b); } let _g = consume(b); let v = *r; return v;");
  ("U-B3", in_main "let a: Int = 7; let b: Int = 8; let mut r = &a; match 1 { 1 => { r = &b; }, _ => { } } let _g = consume(b); return *r;");
  ("U-C1", in_main "let a: Int = 7; let r = &a; let f = fn() -> Int { *r }; let _g = consume(a); return f();");
  ("U-D1", whole "fn wrap(ref x: Int) -> ref Int { return (&x, 0).0; }\n\
                  fn main() -> Int { let a: Int = 7; let r = wrap(a); let _g = consume(a); return *r; }");
  ("U-D2", whole "fn wrap(ref x: Int) -> (ref Int, Int) { return (&x, 0); }\n\
                  fn main() -> Int { let a: Int = 7; let t = wrap(a); let _g = consume(a); return *(t.0); }");
  ("U-E1", in_main "let mut x = 5; let r = &mut x; let r2 = &mut *r; *r2 = 99; *r = 100; *r2");
  ("U-E2", in_main "let mut x = 5; let r = &mut x; let r2 = &mut *r; let gone = consume(x); *r2 + gone");
  ("U-E3", in_main "let x = 5; let r = &x; let r2 = &*r; let gone = consume(x); *r2 + gone");
  ("U-G1", in_main "let mut x = 5; let r = &mut x; let r2 = r; *r2 = 99; *r = 100; *r2");
  ("D-01", whole "fn pass(r: ref Int) -> ref Int { return r; }\n\
                  fn main() -> Int { let a: Int = 7; let r = &a; let s = pass(r); let _g = consume(a); return *s; }");
  ("D-06", in_main "let a: Int = 7; let r = &a; let s = pick(*r); let _g = consume(a); return *s;");
  ("D-19", whole "fn f(ref x: Int, c: Bool) -> ref Int { let r = if c { &x } else { &x }; return r; }\n\
                  fn main() -> Int { let a: Int = 7; let r = f(a, true); let _g = consume(a); return *r; }");
]

(* Each refusal must be loud and name the decision. *)
let expect_v1_refusal what src =
  match Parse_driver.parse_string ~file:(what ^ ".affine") src with
  | _ -> Alcotest.failf "%s: parsed — the v1 reference gate (ADR-028 option E) is off" what
  | exception Parse_driver.Parse_error (msg, span) ->
    if not (contains msg "v1" && contains msg "#553") then
      Alcotest.failf "%s: refusal does not name v1 and #553: %s" what msg;
    if span.Span.start_pos.line < 1 then
      Alcotest.failf "%s: refusal has no source position" what

let unsound_front_door =
  List.map (fun (id, src) ->
      Alcotest.test_case (id ^ " refused at the front door") `Quick
        (fun () -> expect_v1_refusal id src)) unsound_programs

(* The refusal is the gate's: lifting it (the internal post-v1 route) lets
   the same text parse. Without this, a grammar change that broke `&` would
   pass the refusal tests for the wrong reason. *)
let unsound_post_v1_parses =
  List.map (fun (id, src) ->
      Alcotest.test_case (id ^ " parses on the post-v1 route") `Quick (fun () ->
          match V1_surface.with_post_v1_references (fun () ->
              Parse_driver.parse_string ~file:(id ^ ".affine") src) with
          | _ -> ()
          | exception Parse_driver.Parse_error (msg, _) ->
            Alcotest.failf "%s: does not parse even with the gate lifted: %s" id msg))
    unsound_programs

(* ---- the real CLI, every path ---------------------------------------- *)

let compiler =
  let candidates =
    (match Sys.getenv_opt "AFFINESCRIPT_COMPILER" with Some c -> [ c ] | None -> [])
    @ [ "../bin/main.exe"; "_build/default/bin/main.exe" ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p
  | None -> failwith "test_v1_surface: cannot locate the affinescript binary"

let stdlib_dir =
  match List.find_opt (fun d -> Sys.file_exists (Filename.concat d "traits.affine"))
          [ "../stdlib"; "stdlib"; "../../stdlib" ] with
  | Some d -> if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d else d
  | None -> failwith "test_v1_surface: cannot locate stdlib/"

let workdir =
  let d = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "as-v1-surface-%d" (Unix.getpid ())) in
  if not (Sys.file_exists d) then Unix.mkdir d 0o755;
  d

let write path s = let oc = open_out_bin path in output_string oc s; close_out oc
let read path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic; s

let run cmd =
  let out = Filename.concat workdir "out.txt"
  and err = Filename.concat workdir "err.txt" in
  let code =
    Sys.command
      (Printf.sprintf "AFFINESCRIPT_STDLIB=%s %s > %s 2> %s"
         (Filename.quote stdlib_dir) cmd (Filename.quote out) (Filename.quote err))
  in
  (code, read out, read err)

let have cmd = Sys.command (cmd ^ " --version > /dev/null 2>&1") = 0

(* (path name, CLI arguments after the source file). [None] output: no -o. *)
let cli_paths = [
  ("check", "check", None);
  ("eval", "eval", None);
  ("compile wasm", "compile", Some ("wasm", ""));
  ("compile wasm-gc", "compile", Some ("wasm", " --wasm-gc"));
  ("compile bun-esm", "compile", Some ("bun.js", " --bun-esm"));
  ("compile js", "compile", Some ("js", ""));
]

let cli_refusal id src =
  let file = Filename.concat workdir (id ^ ".affine") in
  write file src;
  let q = Filename.quote in
  List.iter (fun (path, cmd, out) ->
      let tail = match out with
        | None -> ""
        | Some (ext, extra) ->
          let o = Filename.concat workdir (id ^ "." ^ ext) in
          (try Sys.remove o with Sys_error _ -> ());
          Printf.sprintf " -o %s%s" (q o) extra
      in
      let (code, stdout, stderr) =
        run (Printf.sprintf "%s %s %s%s" (q compiler) cmd (q file) tail) in
      if code = 0 then
        Alcotest.failf "%s [%s]: accepted (exit 0): %s" id path stdout;
      if not (contains stderr "#553" && contains stderr "v1") then
        Alcotest.failf "%s [%s]: exit %d without naming v1 / #553: %s%s"
          id path code stdout stderr;
      (match out with
       | Some (ext, _) when Sys.file_exists (Filename.concat workdir (id ^ "." ^ ext)) ->
         Alcotest.failf "%s [%s]: refused, but an output file was written" id path
       | _ -> ())) cli_paths

let unsound_cli =
  List.map (fun (id, src) ->
      Alcotest.test_case (id ^ " refused by the CLI on every path") `Quick
        (fun () -> cli_refusal id src)) unsound_programs

(* ---- the kept surface ------------------------------------------------- *)

let expect_parses what src =
  match Parse_driver.parse_string ~file:(what ^ ".affine") src with
  | _ -> ()
  | exception Parse_driver.Parse_error (msg, _) ->
    Alcotest.failf "%s: refused, but option E keeps it: %s" what msg

let kept_surface = [
  ("ref x: T mode", "fn f(ref x: Int) -> Int { return x; }");
  ("mut x: T mode", "fn f(mut x: Int) -> Int { return x; }");
  ("own x: T mode", "fn f(own x: Int) -> Int { return x; }");
  ("x: ref T spelling", "fn f(x: ref Int) -> Int { return 0; }");
  ("x: mut T spelling", "fn f(x: mut Int) -> Int { return 0; }");
  ("own T in a let annotation", "fn f() -> Int { let x: own Int = 1; return x; }");
  ("ref self / mut self", "type S = { v: Int }\nimpl S { fn get(ref self) -> Int { return 0; } fn put(mut self) -> Int { return 0; } }");
  ("lambda with a ref param", "fn f() -> Int { let g = fn(x: ref Int) -> Int { 0 }; return 0; }");
  ("fn type with a ref param", "fn apply(g: fn(ref Int) -> Int) -> Int { return 0; }");
  ("multiplication is not a deref", "fn f(a: Int, b: Int) -> Int { return a * b; }");
  ("bitwise and is not a borrow", "fn f(a: Int, b: Int) -> Int { return a & b; }");
]

let kept_tests =
  List.map (fun (what, src) ->
      Alcotest.test_case ("kept: " ^ what) `Quick (fun () -> expect_parses what src))
    kept_surface

let withdrawn_surface = [
  ("&e", "fn f() -> Int { let x = 1; let r = &x; return 0; }");
  ("&mut e", "fn f() -> Int { let mut x = 1; let r = &mut x; return 0; }");
  ("*e on a local", "fn f() -> Int { let x = 1; return *x; }");
  ("*p on a ref parameter", "fn f(ref p: Int) -> Int { return *p; }");
  ("*p = v on a mut parameter", "fn f(mut p: Int) -> Int { *p = 3; return 0; }");
  ("-> ref T", "fn f(ref x: Int) -> ref Int { return x; }");
  ("-> mut T", "fn f(mut x: Int) -> mut Int { return x; }");
  ("-> (ref T, T)", "fn f(ref x: Int) -> (ref Int, Int) { return (x, 0); }");
  ("let r: ref T", "fn f(ref x: Int) -> Int { let r: ref Int = x; return 0; }");
  ("struct field ref T", "struct S { r: ref Int }");
  ("enum payload ref T", "enum E { A(ref Int) }");
  ("type alias ref T", "type R = ref Int;");
  ("ref T under a mode", "fn f(ref x: ref Int) -> Int { return 0; }");
  ("ref ref T param", "fn f(x: ref ref Int) -> Int { return 0; }");
  ("ref T in a tuple param", "fn f(x: (ref Int, Int)) -> Int { return 0; }");
  ("ref T as a type argument", "fn f(x: Option[ref Int]) -> Int { return 0; }");
  ("closure returning ref T", "fn f() -> Int { let g = fn(x: ref Int) -> ref Int { x }; return 0; }");
  ("fn type returning ref T", "fn apply(g: fn(Int) -> ref Int) -> Int { return 0; }");
  ("extern fn returning ref T", "extern fn f(ref x: Int) -> ref Int;");
]

let withdrawn_tests =
  List.map (fun (what, src) ->
      Alcotest.test_case ("withdrawn: " ^ what) `Quick
        (fun () -> expect_v1_refusal what src))
    withdrawn_surface

let other_entry_points = [
  Alcotest.test_case "REPL expression entry point refuses &e" `Quick (fun () ->
      match Parse_driver.parse_expr ~file:"<repl>" "&x" with
      | _ -> Alcotest.fail "&x parsed as a REPL expression"
      | exception Parse_driver.Parse_error (msg, _) ->
        if not (contains msg "#553") then Alcotest.failf "unnamed refusal: %s" msg);
  Alcotest.test_case "legacy Parse.parse_string refuses &e" `Quick (fun () ->
      match Parse.parse_string ~file:"<legacy>" "fn f() -> Int { let x = 1; let r = &x; 0 }" with
      | Ok _ -> Alcotest.fail "the legacy parser accepted &x"
      | Error (msg, _) ->
        if not (contains msg "#553") then Alcotest.failf "unnamed refusal: %s" msg);
  Alcotest.test_case "legacy Parse.parse_expr refuses *e" `Quick (fun () ->
      match Parse.parse_expr ~file:"<legacy>" "*x" with
      | Ok _ -> Alcotest.fail "the legacy parser accepted *x"
      | Error (msg, _) ->
        if not (contains msg "#553") then Alcotest.failf "unnamed refusal: %s" msg);
  Alcotest.test_case "the refusal points at the borrowed operand" `Quick (fun () ->
      match Parse_driver.parse_string ~file:"<span>"
              "fn f() -> Int {\n  let x = 1;\n  let r = &x;\n  0\n}\n" with
      | _ -> Alcotest.fail "&x parsed"
      | exception Parse_driver.Parse_error (_, span) ->
        Alcotest.(check int) "line of `&x`" 3 span.Span.start_pos.line);
  Alcotest.test_case "with_post_v1_references restores the gate" `Quick (fun () ->
      (try V1_surface.with_post_v1_references (fun () -> failwith "boom")
       with Failure _ -> ());
      expect_v1_refusal "after-exception" "fn f() -> Int { let x = 1; let r = &x; 0 }");
]

(* ---- move checking is kept: the nearest borrow-free controls --------- *)

let kit_k8 =
  "module P;\nfn consume(own v: Int) -> Int { return v; }\n\
   fn main() -> Int { let a: Int = 7; let _g = consume(a); return a; }\n"

let move_checking = [
  Alcotest.test_case "K-8 (use after move, no borrow) is still a borrow error" `Quick
    (fun () ->
       let file = Filename.concat workdir "K-8.affine" in
       write file kit_k8;
       let (code, _, err) =
         run (Printf.sprintf "%s check %s" (Filename.quote compiler) (Filename.quote file)) in
       if code = 0 then Alcotest.fail "K-8 accepted: move checking is off";
       if not (contains err "Borrow error") then
         Alcotest.failf "K-8 rejected, but not by the borrow checker: %s" err);
]

(* ---- borrow-free controls run on every backend ----------------------- *)

(* Parameter modes read by name, moves, a closure, a record and a loop. No
   write through a mut parameter (that is #848's ground) and no
   int_to_string (the plain-JS backend has none). Tail expressions, not
   `return e;`: the plain-JS backend discards the value of a trailing
   `return` in a function body on main (pre-existing, unrelated to E). *)
let control_program = {|
fn add(own a: Int, own b: Int) -> Int { a + b }
fn peek(ref p: Int) -> Int { p + 1 }
fn look(mut m: Int) -> Int { m * 2 }
fn twice(x: Int) -> Int { let y = x; y + y }

pub fn main() -> () {
  let a = 20;
  let mut b = peek(a);
  let c = look(b);
  let d = add(c, 0);
  if d == 42 { println("modes_ok"); } else { println("FAIL modes"); }
  if twice(21) == 42 { println("move_ok"); } else { println("FAIL move"); }
  let k = 2;
  let f = fn(x: Int) -> Int { x * k };
  if f(21) == 42 { println("closure_ok"); } else { println("FAIL closure"); }
  let r = #{ x: 40, y: 2 };
  if r.x + r.y == 42 { println("record_ok"); } else { println("FAIL record"); }
  let mut i = 0;
  let mut s = 0;
  while i < 7 { s = s + 6; i = i + 1; }
  if s == 42 { println("loop_ok"); } else { println("FAIL loop"); }
}
|}

let control_labels = [ "modes_ok"; "move_ok"; "closure_ok"; "record_ok"; "loop_ok" ]

let lines s =
  String.split_on_char '\n' s |> List.map String.trim |> List.filter (( <> ) "")

let control_on (name, host, out, extra, runner) =
  Alcotest.test_case ("borrow-free control runs on " ^ name) `Quick (fun () ->
      match host with
      | Some h when not (have h) ->
        Printf.printf "SKIP [%s] borrow-free control: %s not on PATH\n%!" name h
      | _ ->
        let file = Filename.concat workdir "control.affine" in
        write file control_program;
        let q = Filename.quote in
        let (code, stdout, stderr) =
          match out with
          | None -> run (Printf.sprintf "%s eval %s" (q compiler) (q file))
          | Some ext ->
            let o = Filename.concat workdir ("control." ^ ext) in
            let (c, _, e) =
              run (Printf.sprintf "%s compile %s -o %s%s" (q compiler) (q file) (q o) extra) in
            if c <> 0 then Alcotest.failf "%s: does not compile: %s" name e;
            run (runner o)
        in
        if code <> 0 then Alcotest.failf "%s: exit %d: %s%s" name code stdout stderr;
        Alcotest.(check (list string)) (name ^ " output") control_labels (lines stdout))

let controls =
  List.map control_on [
    ("interp", None, None, "", (fun _ -> ""));
    ("bun-esm", Some "bun", Some "bun.js", " --bun-esm", (fun o -> "bun " ^ Filename.quote o));
    ("js", Some "node", Some "js", "", (fun o -> "node " ^ Filename.quote o));
    ("wasm", Some "bun", Some "wasm", "", (fun o -> "bun run " ^ Filename.quote o));
  ]

(* The two codegen fixtures that used `&` / `*` were moved to
   tests/v1-withdrawn/; each must stay refused. *)
let withdrawn_fixtures =
  let dir =
    match List.find_opt Sys.file_exists
            [ "../tests/v1-withdrawn"; "tests/v1-withdrawn"; "../../tests/v1-withdrawn" ] with
    | Some d -> d
    | None -> failwith "test_v1_surface: cannot locate tests/v1-withdrawn"
  in
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.filter (fun f -> Filename.check_suffix f ".affine")
  |> List.map (fun f ->
      Alcotest.test_case ("fixture tests/v1-withdrawn/" ^ f ^ " refused") `Quick (fun () ->
          match Parse_driver.parse_file (Filename.concat dir f) with
          | _ -> Alcotest.failf "%s parsed" f
          | exception Parse_driver.Parse_error (msg, _) ->
            if not (contains msg "#553") then Alcotest.failf "unnamed refusal: %s" msg))

let tests =
  unsound_front_door @ unsound_post_v1_parses @ unsound_cli
  @ kept_tests @ withdrawn_tests @ other_entry_points @ move_checking
  @ controls @ withdrawn_fixtures
