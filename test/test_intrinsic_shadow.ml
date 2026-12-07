(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 hyperpolymath *)

(** #836: a function the program defines is called, even when it is named
    like a compiler intrinsic.

    The intrinsic arms of [Codegen.gen_expr]'s [ExprApp] dispatch matched the
    callee by spelling, before asking whether the program binds that name. On
    core wasm `fn string_sub(..) -> Int { 7 }` was therefore never called:
    the intrinsic ran and the program printed a heap pointer (1024) where the
    interpreter and Bun-ESM print 7. A silent wrong value.

    Every name-matched arm is covered here, in two classes:

    - (a) pure language intrinsics (string and conversion primitives, print);
    - (b) WASI lowerings (clock, env/args, files, sockets).

    In both classes a definition *with a body* wins. A name that is only
    *declared* (`extern fn`) keeps its lowering: that is what the class-(b)
    arms are for, and why the guard is not "is the name in [func_indices]".

    The expected value is the one the program's own function returns, checked
    on each backend separately (not one backend against another):

      interp   Interp.eval_program, then apply `probe`
      bun-esm  Codegen_deno.codegen_bun, then `bun`
      wasm     Codegen.generate_module, then `bun run` (Bun's WASI)

    The interpreter always runs. The two Bun-hosted backends SKIP loudly where
    `bun` is not installed. No hand-written JS: the hosts run compiler output. *)

open Affinescript

let frontend ?loader src =
  let prog = Parse_driver.parse_string ~file:"<intrinsic_shadow>" src in
  let loader = match loader with
    | Some l -> l
    | None -> Module_loader.create (Module_loader.default_config ()) in
  match Resolve.resolve_program_with_loader prog loader with
  | Error (e, _) -> Alcotest.failf "resolve: %s" (Resolve.show_resolve_error e)
  | Ok (rctx, itc) ->
    match Typecheck.check_program ~import_types:itc.Typecheck.name_types
            rctx.symbols prog with
    | Error e -> Alcotest.failf "typecheck: %s" (Typecheck.format_type_error e)
    | Ok _ -> (prog, rctx, loader)

let compile_wasm ?loader src : Wasm.wasm_module =
  let (prog, _, loader) = frontend ?loader src in
  let prog = Opt.fold_constants_program (Typecheck.elaborate_string_concat prog) in
  match Codegen.generate_module ~loader prog with
  | Ok m -> m
  | Error e -> Alcotest.failf "wasm codegen: %s" (Codegen.show_codegen_error e)

let compile_bun src : (string, string) result =
  let (prog, rctx, _) = frontend src in
  Codegen_deno.codegen_bun prog rctx.symbols

let bun_available = lazy (Sys.command "bun --version > /dev/null 2>&1" = 0)

let skip backend what =
  Printf.printf "SKIP [%s] %s: bun not installed\n%!" backend what

(* Run [cmd file], returning its combined output lines and exit status. *)
let run_file ~suffix ~write cmd : string list * Unix.process_status =
  let file = Filename.temp_file "intrinsic_shadow" suffix in
  write file;
  let ic = Unix.open_process_in (cmd ^ " " ^ Filename.quote file ^ " 2>&1") in
  let rec read acc =
    match input_line ic with
    | l -> read (l :: acc)
    | exception End_of_file -> List.rev acc
  in
  let lines = read [] in
  let st = Unix.close_process_in ic in
  (try Sys.remove file with Sys_error _ -> ());
  (lines, st)

let run_wasm (m : Wasm.wasm_module) =
  run_file ~suffix:".wasm" "bun run"
    ~write:(fun f -> Wasm_encode.write_module_to_file f m)

let run_bun (js : string) =
  run_file ~suffix:".bun.js" "bun"
    ~write:(fun f -> let oc = open_out_bin f in output_string oc js; close_out oc)

let interp_probe src : string =
  let (prog, _, _) = frontend src in
  match Interp.eval_program prog with
  | Error e -> Alcotest.failf "interp: %s" (Value.show_eval_error e)
  | Ok env ->
    match Value.lookup_env "probe" env with
    | Error _ -> Alcotest.fail "interp: no `probe`"
    | Ok f ->
      match Interp.apply_function f [] with
      | Ok (Value.VInt n) -> string_of_int n
      | Ok (Value.VString s) -> s
      | Ok _ -> Alcotest.fail "interp: `probe` returned neither Int nor String"
      | Error e -> Alcotest.failf "interp: %s" (Value.show_eval_error e)

(* ---- the shadowing cases ---------------------------------------------- *)

type cls = Pure | Wasi

(* How `main` reports `probe()`. [Println_int] is the ordinary route; a case
   that shadows `println` or `print` itself reports through `file_fd_write`
   (core wasm only: the interpreter does not bind it, and Bun-ESM refuses a
   user `print`/`println` loudly, #801). *)
type report = Println_int | Println_str | Fd_write_int

type case = {
  cls : cls;
  name : string;       (* the intrinsic's spelling *)
  label : string;
  decl : string;       (* the program's own definition of [name] *)
  call : string;       (* a call of it, as an expression *)
  ret : string;        (* `probe`'s return type *)
  expect : string;     (* what the program's own function returns *)
  report : report;
  bun_refuses : bool;  (* Bun-ESM refuses the program at compile time (#801) *)
}

let int_case ?(report = Println_int) ?(bun_refuses = false) ?label cls name
    params args =
  { cls; name; label = Option.value label ~default:name;
    decl = Printf.sprintf "fn %s(%s) -> Int { 7 }" name params;
    call = Printf.sprintf "%s(%s)" name args;
    ret = "Int"; expect = "7"; report; bun_refuses }

let cases = [
  (* (a) pure language intrinsics *)
  int_case Pure "print" "x: Int" "1" ~report:Fd_write_int ~bun_refuses:true;
  int_case Pure "println" "" "" ~label:"println/0"
    ~report:Fd_write_int ~bun_refuses:true;
  int_case Pure "println" "s: String" {|"hijacked"|} ~label:"println/1"
    ~report:Fd_write_int ~bun_refuses:true;
  int_case Pure "string_length" "s: String" {|"abc"|};
  int_case Pure "len" "s: String" {|"abc"|};
  int_case Pure "string_char_code_at" "s: String, i: Int" {|"abc", 0|};
  int_case Pure "char_to_int" "c: Char" "'a'";
  int_case Pure "string_from_char_code" "n: Int" "65";
  int_case Pure "string_slice" "s: String, a: Int, b: Int" {|"abc", 0, 1|};
  int_case Pure "string_sub" "s: String, a: Int, b: Int" {|"abc", 0, 1|};
  (* #831 / ADR-0029: string_get, int_to_char and char_to_string became
     name-matched wasm arms when String indices moved to code points. *)
  int_case Pure "string_get" "s: String, i: Int" {|"abc", 0|};
  int_case Pure "int_to_char" "n: Int" "65";
  int_case Pure "char_to_string" "c: Char" "'a'";
  int_case Pure "to_lowercase" "s: String" {|"ABC"|};
  int_case Pure "to_uppercase" "s: String" {|"abc"|};
  int_case Pure "trim" "s: String" {|" a "|};
  int_case Pure "string_find" "a: String, b: String" {|"abc", "b"|};
  { cls = Pure; name = "int_to_string"; label = "int_to_string";
    decl = {|fn int_to_string(n: Int) -> String { "seven" }|};
    call = "int_to_string(1)"; ret = "String"; expect = "seven";
    report = Println_str; bun_refuses = false };
  int_case Pure "float_to_string" "x: Float" "1.5";
  (* Unicode / UTF-8 octet primitives (#829, docs/UNICODE-STRINGS.adoc) *)
  int_case Pure "utf8_byte_length" "s: String" {|"é"|};
  int_case Pure "code_points" "s: String" {|"é"|};
  int_case Pure "string_from_code_points" "cps: [Int]" "[233]";
  (* (b) WASI lowerings *)
  int_case Wasi "clock_now_ms" "c: Int" "1";
  int_case Wasi "net_shutdown" "a: Int, b: Int" "1, 2";
  int_case Wasi "file_open" "a: String, b: Int" {|"p", 2|};
  int_case Wasi "file_fd_write" "a: Int, b: String" {|1, "d"|};
  int_case Wasi "file_read" "a: Int, b: Int" "1, 2";
  int_case Wasi "file_close" "a: Int" "1";
  int_case Wasi "net_recv" "a: Int, b: Int" "1, 2";
  int_case Wasi "net_send" "a: Int, b: String" {|1, "d"|};
  int_case Wasi "net_accept" "a: Int" "1";
  int_case Wasi "env_count" "a: Int" "1";
  int_case Wasi "arg_count" "a: Int" "1";
  int_case Wasi "env_at" "i: Int" "0";
  int_case Wasi "arg_at" "i: Int" "0";
]

let program (c : case) : string =
  let report = match c.report with
    | Println_int -> "println(int_to_string(probe()));"
    | Println_str -> "println(probe());"
    | Fd_write_int -> "file_fd_write(1, int_to_string(probe()));"
  in
  Printf.sprintf "%s\npub fn probe() -> %s { %s }\npub fn main() -> () { %s }\n"
    c.decl c.ret c.call report

(* Every name the wasm dispatch matches by spelling has a case here. The list
   is read out of lib/codegen.ml's own arms, so an arm added without a case
   fails this test. `__`-prefixed names cannot be written in source. *)
let intrinsic_arm_names () : string list =
  let path =
    List.find Sys.file_exists
      [ "../lib/codegen.ml"; "lib/codegen.ml"; "../../lib/codegen.ml" ] in
  let ic = open_in_bin path in
  let src = really_input_string ic (in_channel_length ic) in
  close_in ic;
  let arm = Str.regexp {|^      | Some id, _ when|} in
  (* Digits included: an intrinsic such as `utf8_byte_length` (#829) must be
     seen as an arm, or it would escape this coverage check. *)
  let nm = Str.regexp {|id\.name = "\([a-z0-9_]+\)"|} in
  let rec arms pos acc =
    match Str.search_forward arm src pos with
    | exception Not_found -> List.rev acc
    | start ->
      let stop = Str.search_forward (Str.regexp_string "->") src start in
      let head = String.sub src start (stop - start) in
      let rec names p acc =
        match Str.search_forward nm head p with
        | exception Not_found -> acc
        | _ -> names (Str.match_end ()) (Str.matched_group 1 head :: acc)
      in
      arms stop (names 0 acc)
  in
  List.sort_uniq compare (arms 0 [])

let test_every_arm_has_a_case () =
  let arms = intrinsic_arm_names () in
  Alcotest.(check bool) "the arms were found" true (List.length arms >= 27);
  let covered = List.sort_uniq compare (List.map (fun c -> c.name) cases) in
  (* `string_slice` is no longer an arm (only `__builtin:string_slice` is),
     but keeps its case: a program may define that name. *)
  Alcotest.(check (list string)) "every name-matched arm has a shadowing case"
    arms (List.filter (fun n -> n <> "string_slice") covered)

let test_interp (c : case) () =
  Alcotest.(check string) (c.label ^ " on the interpreter") c.expect
    (interp_probe (program c))

let test_bun (c : case) () =
  match compile_bun (program c) with
  | Error e when c.bun_refuses ->
    Alcotest.(check bool) (c.label ^ ": Bun-ESM refuses loudly (#801)") true
      (Test_int_div_js.count_occurrences ~needle:"#801" e > 0)
  | Error e -> Alcotest.failf "%s: Bun-ESM codegen: %s" c.label e
  | Ok _ when c.bun_refuses ->
    Alcotest.failf "%s: Bun-ESM now compiles a user `%s`; run it here and \
                    expect %s" c.label c.name c.expect
  | Ok js ->
    if not (Lazy.force bun_available) then skip "bun-esm" c.label
    else begin
      let lines, st = run_bun js in
      Alcotest.(check (list string)) (c.label ^ " on Bun-ESM") [ c.expect ] lines;
      Alcotest.(check bool) (c.label ^ ": exit 0") true (st = Unix.WEXITED 0)
    end

let test_wasm (c : case) () =
  let m = compile_wasm (program c) in
  if not (Lazy.force bun_available) then skip "wasm" c.label
  else begin
    let lines, st = run_wasm m in
    Alcotest.(check (list string)) (c.label ^ " on core wasm") [ c.expect ] lines;
    Alcotest.(check bool) (c.label ^ ": exit 0") true (st = Unix.WEXITED 0)
  end

(* ---- wasm structure helpers ------------------------------------------- *)

let func_imports (m : Wasm.wasm_module) : (string * string) list =
  List.filter_map (fun (i : Wasm.import) ->
      match i.i_desc with
      | Wasm.ImportFunc _ -> Some (i.i_module, i.i_name)
      | _ -> None) m.imports

let import_index m key : int option =
  let rec go k = function
    | [] -> None
    | x :: _ when x = key -> Some k
    | _ :: r -> go (k + 1) r
  in
  go 0 (func_imports m)

let calls (m : Wasm.wasm_module) (idx : int) : bool =
  let rec has = function
    | Wasm.Call k -> k = idx
    | Wasm.Block (_, b) | Wasm.Loop (_, b) -> List.exists has b
    | Wasm.If (_, a, b) -> List.exists has a || List.exists has b
    | _ -> false
  in
  List.exists (fun (f : Wasm.func) -> List.exists has f.f_body) m.funcs

(* A program that defines a WASI-lowered name does not import the WASI
   function it would otherwise have lowered to. *)
let test_wasm_no_unused_wasi_import () =
  let m = compile_wasm
      "fn clock_now_ms(c: Int) -> Int { 7 }\n\
       pub fn main() -> Int { clock_now_ms(1) }\n" in
  Alcotest.(check bool) "no clock_time_get import" true
    (import_index m ("wasi_snapshot_preview1", "clock_time_get") = None)

(* ---- class (b): the lowerings still work ------------------------------- *)

(* With no declaration in scope each WASI name still lowers to its import. *)
let test_wasi_lowering_kept () =
  List.iter (fun (call, wasi) ->
      let m = compile_wasm
          (Printf.sprintf "pub fn main() -> () { let r = %s; }\n" call) in
      match import_index m ("wasi_snapshot_preview1", wasi) with
      | None -> Alcotest.failf "%s: no %s import" call wasi
      | Some idx ->
        Alcotest.(check bool) (call ^ " calls " ^ wasi) true (calls m idx))
    [ ("clock_now_ms(1)", "clock_time_get");
      ("net_shutdown(3, 2)", "sock_shutdown");
      ({|file_open("p", 0)|}, "path_open");
      ({|file_fd_write(1, "d")|}, "fd_write");
      ("file_read(3, 8)", "fd_read");
      ("file_close(3)", "fd_close");
      ("net_recv(3, 8)", "sock_recv");
      ({|net_send(3, "d")|}, "sock_send");
      ("net_accept(3)", "sock_accept");
      ("env_count(())", "environ_sizes_get");
      ("arg_count(())", "args_sizes_get");
      ("env_at(0)", "environ_get");
      ("arg_at(0)", "args_get") ]

(* An `extern fn` of the name in scope is a declaration, not a definition:
   the call keeps its lowering and never goes to the `env` import. This is
   the case a guard on [func_indices] would break. *)
let test_extern_keeps_lowering () =
  List.iter (fun (name, decl, call, wasi) ->
      let m = compile_wasm
          (Printf.sprintf "%s\npub fn main() -> () { let r = %s; }\n" decl call) in
      (match import_index m ("env", name) with
       | None -> Alcotest.failf "%s: the extern's own import is missing" name
       | Some idx ->
         Alcotest.(check bool) (name ^ ": the extern's `env` import is not called")
           false (calls m idx));
      match wasi with
      | None -> ()
      | Some w ->
        (match import_index m ("wasi_snapshot_preview1", w) with
         | None -> Alcotest.failf "%s: no %s import" name w
         | Some idx ->
           Alcotest.(check bool) (name ^ " still calls " ^ w) true (calls m idx)))
    [ ("clock_now_ms", "extern fn clock_now_ms(c: Int) -> Int;",
       "clock_now_ms(1)", Some "clock_time_get");
      ("file_close", "extern fn file_close(fd: Int) -> Int;",
       "file_close(3)", Some "fd_close");
      ("net_accept", "extern fn net_accept(fd: Int) -> Int;",
       "net_accept(3)", Some "sock_accept");
      ("arg_at", "extern fn arg_at(i: Int) -> String;",
       "arg_at(0)", Some "args_get");
      (* declared `extern fn` in stdlib/effects.affine *)
      ("string_length", "extern fn string_length(s: String) -> Int;",
       {|string_length("abcd")|}, None);
      ("int_to_string", "extern fn int_to_string(n: Int) -> String;",
       "int_to_string(4)", None) ]

(* The lowerings run: Bun's WASI serves the clock, argv, environ and stdout. *)
let test_wasi_lowering_runs () =
  let src = {|pub fn main() -> () {
  if clock_now_ms(1) >= 0 { println("clock"); } else { println("FAIL clock"); }
  if arg_count(()) >= 0 { println("args"); } else { println("FAIL args"); }
  if env_count(()) >= 0 { println("env"); } else { println("FAIL env"); }
  if file_fd_write(1, "fd_write") == 0 { println(""); } else { println("FAIL fd_write"); }
  println(int_to_string(string_length(trim("  abcd  "))));
}
|} in
  let m = compile_wasm src in
  if not (Lazy.force bun_available) then skip "wasm" "WASI lowerings run"
  else begin
    let lines, st = run_wasm m in
    Alcotest.(check (list string)) "unshadowed intrinsics still lower"
      [ "clock"; "args"; "env"; "fd_write"; "4" ] lines;
    Alcotest.(check bool) "exit 0" true (st = Unix.WEXITED 0)
  end

(* ---- neighbours of the fix --------------------------------------------- *)

(* `show` on Int and `slice` on a String are elaborated to intrinsic calls.
   A program's own `int_to_string` / `string_slice` must not capture them. *)
let hygiene_src = {|fn int_to_string(n: Int) -> String { "seven" }
fn string_slice(s: String, a: Int, b: Int) -> String { "mine" }
pub fn main() -> () {
  println(show(5));
  println(slice("hello", 1, 3));
  println(int_to_string(5));
  println(string_slice("hello", 1, 3));
}
|}

let test_elaborated_calls_not_captured () =
  let m = compile_wasm hygiene_src in
  if not (Lazy.force bun_available) then skip "wasm" "show/slice hygiene"
  else begin
    let lines, st = run_wasm m in
    Alcotest.(check (list string)) "show/slice keep their meaning"
      [ "5"; "el"; "seven"; "mine" ] lines;
    Alcotest.(check bool) "exit 0" true (st = Unix.WEXITED 0)
  end

(* A local (let-bound closure, parameter) named like an intrinsic is called. *)
let local_src = {|fn call(trim: fn(String) -> Int) -> Int { trim(" a ") }
pub fn main() -> () {
  let string_sub = |s: String, a: Int, b: Int| 9;
  println(int_to_string(string_sub("x", 0, 1)));
  println(int_to_string(call(|s| 8)));
}
|}

let test_local_shadows_intrinsic () =
  let m = compile_wasm local_src in
  if not (Lazy.force bun_available) then skip "wasm" "local shadows intrinsic"
  else begin
    let lines, st = run_wasm m in
    Alcotest.(check (list string)) "a local named like an intrinsic is called"
      [ "9"; "8" ] lines;
    Alcotest.(check bool) "exit 0" true (st = Unix.WEXITED 0)
  end

(* A function with a body imported from another module is the program's own
   too: the call goes to the module import, not to the intrinsic. *)
let test_imported_definition_wins () =
  let dir = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "as_intrinsic_shadow_%d" (Unix.getpid ())) in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let file = Filename.concat dir "ShadowLib.affine" in
  let oc = open_out file in
  output_string oc "module ShadowLib;\npub fn trim(s: String) -> Int { 7 }\n";
  close_out oc;
  let cfg = Module_loader.default_config () in
  let loader = Module_loader.create
      { cfg with search_paths = dir :: cfg.search_paths } in
  let m = compile_wasm ~loader
      "use ShadowLib::{trim};\npub fn main() -> Int { trim(\" a \") }\n" in
  (try Sys.remove file; Unix.rmdir dir with Sys_error _ | Unix.Unix_error _ -> ());
  match import_index m ("ShadowLib", "trim") with
  | None -> Alcotest.fail "no ShadowLib.trim import"
  | Some idx ->
    Alcotest.(check bool) "main calls the imported trim" true (calls m idx)

let tests =
  let per backend f =
    List.map (fun c ->
        Alcotest.test_case (Printf.sprintf "user `%s` wins (%s)" c.label backend)
          `Quick (f c))
      cases
  in
  [ Alcotest.test_case "every name-matched arm has a case" `Quick
      test_every_arm_has_a_case ]
  @ per "interp" test_interp
  @ per "bun-esm" test_bun
  @ per "wasm" test_wasm
  @ [
    Alcotest.test_case "no WASI import for a user-defined name" `Quick
      test_wasm_no_unused_wasi_import;
    Alcotest.test_case "class (b): WASI names still lower" `Quick
      test_wasi_lowering_kept;
    Alcotest.test_case "class (b): an extern in scope keeps the lowering" `Quick
      test_extern_keeps_lowering;
    Alcotest.test_case "class (b): the lowerings run (bun)" `Quick
      test_wasi_lowering_runs;
    Alcotest.test_case "show/slice are not captured by user fns (bun)" `Quick
      test_elaborated_calls_not_captured;
    Alcotest.test_case "a local shadows an intrinsic (bun)" `Quick
      test_local_shadows_intrinsic;
    Alcotest.test_case "an imported definition wins" `Quick
      test_imported_definition_wins;
  ]
