(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #937: an [extern fn] that only shares its name with a builtin is refused
    on Bun-ESM, not silently replaced by the builtin.

    `extern fn log(message: String)` compiled to `Math.log("hello")`: the host's
    `log` was never called, and nothing said so. The backend finds a builtin by
    name in the whole flattened program, where other modules may call the
    builtin itself, so the extern cannot simply win.

    A declaration whose parameters fit the builtin is how a program reaches it,
    and still compiles. Core wasm imports the extern as declared, and the
    userscript target already refuses it. *)

open Affinescript

let contains needle hay =
  try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true
  with Not_found -> false

let compile decl =
  let what = "extern fn " ^ decl in
  let prog, symbols, loader =
    Test_interp_eval.frontend what
      (what ^ ";\ntype Num = Float;\neffect Ask;\npub fn main() -> Int { 0 }\n") in
  Codegen_deno.codegen_bun
    (Module_loader.flatten_imports loader (Typecheck.elaborate_division prog))
    symbols

let refused (decl, takes) =
  Alcotest.test_case ("refused: " ^ decl) `Quick (fun () ->
    match compile decl with
    | Ok _ -> Alcotest.failf "%s: compiled, so calls run the builtin" decl
    | Error m ->
      List.iter (fun w ->
          if not (contains w m) then
            Alcotest.failf "%s: the message lacks `%s`: %s" decl w m)
        [ "#937"; "which are " ^ takes; "another name" ])

let accepted decl =
  Alcotest.test_case ("accepted: " ^ decl) `Quick (fun () ->
    match compile decl with
    | Ok _ -> ()
    | Error m -> Alcotest.failf "%s: %s" decl m)

let tests =
  List.map refused [
    "log(message: String) -> ()", "(Float)";
    "string_length(n: Int) -> Int", "(String)";
    "string_from_code_points(s: String) -> String", "([Int])";
    "show(x: Int, y: Int) -> Int", "(_)";
    "string_length(u: ()) -> Int", "(String)";
    "string_from_code_points(cps: [String]) -> String", "([Int])";
    "len() -> Int", "(_)";
    (* From the runtime, not the builtin table. *)
    "println(n: Int) -> ()", "(String)";
    "print(a: String, b: String) -> ()", "(String)";
  ]
  @ List.map accepted [
    "log(x: Float) -> Float";
    (* The result type and ownership do not say which function is meant. *)
    "floor(x: Float) -> Float";
    "string_length(ref s: String) -> Int";
    "len(xs: [Int]) -> Int";
    "string_from_code_points(cps: [Int]) -> String";
    (* An alias may be the builtin's type: not certainly different. *)
    "sqrt(x: Num) -> Float";
    (* A type variable of the builtin may be Unit, or a function with an effect
       the program declares. *)
    "show(x: Unit) -> String";
    "show(f: () -{Ask}-> Int) -> String";
    (* A builtin that takes nothing, declared both ways. *)
    "read_line() -> Int";
    "read_line(u: ()) -> Int";
    (* No builtin of this name. *)
    "logg(message: String) -> ()";
  ]
