(* SPDX-License-Identifier: MPL-2.0 *)
(** Division follows types on Julia, Lua and Nickel (#478).

    None of these targets has AffineScript's Int division natively. Julia's
    `/` on two Int64s is Float64 division, Lua's `/` is float division and
    its `//` rounds down, and Nickel's numbers are exact rationals, so
    [7 / 2] is 7/2. The program they get is the elaborated one
    ({!Typecheck.elaborate_division}): a Float `/` is an [ExprFloatBinary],
    and every other `/` is an Int division, which they truncate toward zero
    as the interpreter does ([div], [__div_trunc], [std.number.truncate]).

    The run tests execute the output with the real interpreter, found as
    [julia], [lua] and [nickel] on the PATH or through [AFFINESCRIPT_JULIA],
    [AFFINESCRIPT_LUA] and [AFFINESCRIPT_NICKEL]; each one prints a SKIP line
    when its interpreter is not installed. The text and refusal tests need
    nothing. *)

open Affinescript

let typed_flat src =
  let prog, ctx, loader, r = Test_int_div_typed.check src in
  (match r with
   | Ok _ -> ()
   | Error e -> Alcotest.fail (Typecheck.format_type_error e));
  (Module_loader.flatten_imports loader (Typecheck.elaborate_division prog),
   ctx.symbols)

(* Int divisions whose operands are negative, through a call, a binder and a
   compound assignment, and two Float divisions that must stay Float. The
   interpreter gives the values in [expected]. *)
let program_lets = {|
fn half(n: Int) -> Int { n / 2 }
fn fhalf(x: Float) -> Float { x / 2.0 }
pub fn a() -> Int { 7 / 2 }
pub fn b() -> Int { (0 - 7) / 2 }
pub fn c() -> Int { 7 / (0 - 2) }
pub fn d() -> Int { half(9) + half(0 - 9) }
pub fn e() -> Float { 7.0 / 2.0 }
pub fn f() -> Float { fhalf(9.0) }
pub fn g() -> Int { let n = 9; let m = n / 2; m }
|}

let program = program_lets ^ "pub fn h() -> Int { let mut n = 9; n /= 2; n }\n"

let names_lets = [ "a"; "b"; "c"; "d"; "e"; "f"; "g" ]
let names = names_lets @ [ "h" ]
let expected_lets = [ "3"; "-3"; "-3"; "0"; "3.5"; "4.5"; "4" ]
let expected = expected_lets @ [ "4" ]

(* Nickel has no assignment, so it gets the program without [h]. *)
let interp_agrees () =
  let prog, _, _, r = Test_int_div_typed.check program in
  (match r with Ok _ -> () | Error e -> Alcotest.fail (Typecheck.format_type_error e));
  match Interp.eval_program prog with
  | Error e -> Alcotest.fail (Value.show_eval_error e)
  | Ok env ->
    let shown = List.map (fun n ->
        match Value.lookup_env n env with
        | Ok f ->
          (match Interp.apply_function f [] with
           | Ok (Value.VInt i) -> string_of_int i
           | Ok (Value.VFloat x) -> Printf.sprintf "%g" x
           | Ok v -> Alcotest.failf "%s: %s" n (Value.show_value v)
           | Error e -> Alcotest.failf "%s: %s" n (Value.show_eval_error e))
        | Error _ -> Alcotest.failf "no `%s`" n) names
    in
    Alcotest.(check (list string)) "the interpreter's values" expected shown

(* ---- running the output --------------------------------------------- *)

let tool name env =
  let cmd = match Sys.getenv_opt env with Some c when c <> "" -> c | _ -> name in
  if Sys.command (Filename.quote cmd ^ " --version > /dev/null 2>&1") = 0
     || Sys.command (Filename.quote cmd ^ " -v > /dev/null 2>&1") = 0
  then Some cmd else None

let run cmd =
  let ic = Unix.open_process_in (cmd ^ " 2>&1") in
  let out = In_channel.input_all ic in
  (Unix.close_process_in ic, out)

let lines out = List.filter (( <> ) "") (String.split_on_char '\n' out)

let in_temp_dir f =
  let dir = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "int_div_backends_%d_%d" (Unix.getpid ()) (Random.bits ())) in
  Unix.mkdir dir 0o700;
  Fun.protect (fun () -> f dir)
    ~finally:(fun () ->
        Array.iter (fun n -> Sys.remove (Filename.concat dir n)) (Sys.readdir dir);
        Unix.rmdir dir)

let write dir name text =
  let path = Filename.concat dir name in
  Out_channel.with_open_bin path (fun oc -> output_string oc text);
  path

let ok what = function
  | Ok s -> s
  | Error e -> Alcotest.failf "%s: %s" what e

let julia_runs () =
  match tool "julia" "AFFINESCRIPT_JULIA" with
  | None -> print_endline "SKIP julia_runs: julia not installed"
  | Some julia ->
    let flat, symbols = typed_flat program in
    let code = ok "Julia" (Julia_codegen.codegen_julia flat symbols) in
    in_temp_dir (fun dir ->
        let lib = write dir "div.jl" code in
        let main = write dir "main.jl"
            (Printf.sprintf "include(%S)\n%s" lib
               (String.concat "" (List.map (Printf.sprintf "println(%s())\n") names))) in
        match run (Printf.sprintf "%s --startup-file=no %s"
                     (Filename.quote julia) (Filename.quote main)) with
        | Unix.WEXITED 0, out ->
          Alcotest.(check (list string)) "Julia divides as the interpreter does"
            expected (lines out)
        | _, out -> Alcotest.failf "julia failed:\n%s" out)

let lua_runs () =
  match tool "lua" "AFFINESCRIPT_LUA" with
  | None -> print_endline "SKIP lua_runs: lua not installed"
  | Some lua ->
    let flat, symbols = typed_flat program in
    let code = ok "Lua" (Lua_codegen.codegen_lua flat symbols) in
    in_temp_dir (fun dir ->
        let file = write dir "div.lua"
            (code ^ String.concat "" (List.map (Printf.sprintf "print(%s())\n") names)) in
        match run (Filename.quote lua ^ " " ^ Filename.quote file) with
        | Unix.WEXITED 0, out ->
          Alcotest.(check (list string)) "Lua divides as the interpreter does"
            expected (lines out)
        | _, out -> Alcotest.failf "lua failed:\n%s" out)

let nickel_runs () =
  match tool "nickel" "AFFINESCRIPT_NICKEL" with
  | None -> print_endline "SKIP nickel_runs: nickel not installed"
  | Some nickel ->
    let flat, symbols = typed_flat program_lets in
    let code = ok "Nickel" (Nickel_codegen.codegen_nickel flat symbols) in
    in_temp_dir (fun dir ->
        let _ = write dir "div.ncl" code in
        let main = write dir "main.ncl"
            (Printf.sprintf "let m = import \"div.ncl\" in [%s]\n"
               (String.concat ", " (List.map (( ^ ) "m.") names_lets))) in
        match run (Printf.sprintf "%s export --format json %s"
                     (Filename.quote nickel) (Filename.quote main)) with
        | Unix.WEXITED 0, out ->
          let values =
            String.split_on_char ','
              (String.concat ""
                 (String.split_on_char ' '
                    (String.concat "" (lines out))))
            |> List.map (fun s ->
                String.concat "" (String.split_on_char '[' s)
                |> String.split_on_char ']' |> String.concat "")
          in
          Alcotest.(check (list string)) "Nickel divides as the interpreter does"
            expected_lets values
        | _, out -> Alcotest.failf "nickel failed:\n%s" out)

(* An Int division by zero fails, as it does in the interpreter, rather than
   returning a value. *)
let by_zero = "pub fn z(n: Int) -> Int { 7 / n }\n"

let fails_loudly what tool_name env emit runner () =
  match tool tool_name env with
  | None -> Printf.printf "SKIP %s: %s not installed\n" what tool_name
  | Some cmd ->
    let flat, symbols = typed_flat by_zero in
    let code = ok what (emit flat symbols) in
    in_temp_dir (fun dir ->
        match run (runner cmd dir code) with
        | Unix.WEXITED 0, out -> Alcotest.failf "%s divided by zero: %s" what out
        | _ -> ())

let julia_by_zero julia dir code =
  let lib = write dir "z.jl" code in
  let main = write dir "main.jl" (Printf.sprintf "include(%S)\nprintln(z(0))\n" lib) in
  Printf.sprintf "%s --startup-file=no %s" (Filename.quote julia) (Filename.quote main)

let lua_by_zero lua dir code =
  Filename.quote lua ^ " "
  ^ Filename.quote (write dir "z.lua" (code ^ "print(z(0))\n"))

let nickel_by_zero nickel dir code =
  let _ = write dir "z.ncl" code in
  let main = write dir "main.ncl" "(import \"z.ncl\").z 0\n" in
  Printf.sprintf "%s export %s" (Filename.quote nickel) (Filename.quote main)

(* ---- the emitted divisions ----------------------------------------------- *)

let count = Test_int_div_js.count_occurrences

(* Six Int divisions in [program]: [half], [a], [b], [c], [g] and the
   compound one in [h]; two Float ones, in [fhalf] and [e]. *)
let julia_text () =
  let flat, symbols = typed_flat program in
  let code = ok "Julia" (Julia_codegen.codegen_julia flat symbols) in
  Alcotest.(check int) "six Int divisions are __div_div" 6 (count ~needle:"__div_div(" code);
  Alcotest.(check int) "bound once, to Base.div" 1
    (count ~needle:"const __div_div = Base.div" code);
  Alcotest.(check int) "two Float divisions stay /" 2 (count ~needle:" / 2.0)" code)

let lua_text () =
  let flat, symbols = typed_flat program in
  let code = ok "Lua" (Lua_codegen.codegen_lua flat symbols) in
  (* One more for the helper's own definition in the prelude. *)
  Alcotest.(check int) "six Int divisions truncate" 7 (count ~needle:"__div_trunc(" code);
  Alcotest.(check int) "two Float divisions stay /" 2 (count ~needle:" / 2.0)" code)

let nickel_text () =
  let flat, symbols = typed_flat program_lets in
  let code = ok "Nickel" (Nickel_codegen.codegen_nickel flat symbols) in
  Alcotest.(check int) "five Int divisions truncate" 5
    (count ~needle:"std.number.truncate" code);
  Alcotest.(check int) "two Float divisions stay /" 2 (count ~needle:" / 2.0)" code)

(* ---- an unelaborated program is refused -------------------------------- *)

let backends = [
  ("Julia", Julia_codegen.codegen_julia);
  ("Lua", Lua_codegen.codegen_lua);
  ("Nickel", Nickel_codegen.codegen_nickel);
]

(* A user function named like the name an Int division lowers to does not
   capture it: Julia binds `Base.div` under a reserved name, and Nickel
   renames a top-level `std`
   (the interpreter gives 17 and 3). *)
let julia_user_div () =
  match tool "julia" "AFFINESCRIPT_JULIA" with
  | None -> print_endline "SKIP julia_user_div: julia not installed"
  | Some julia ->
    let flat, symbols =
      typed_flat "fn div(a: Int, b: Int) -> Int { a * b }\npub fn r() -> Int { div(7, 2) + 7 / 2 }\n" in
    let code = ok "Julia" (Julia_codegen.codegen_julia flat symbols) in
    in_temp_dir (fun dir ->
        let lib = write dir "r.jl" code in
        let main = write dir "main.jl" (Printf.sprintf "include(%S)\nprintln(r())\n" lib) in
        match run (Printf.sprintf "%s --startup-file=no %s"
                     (Filename.quote julia) (Filename.quote main)) with
        | Unix.WEXITED 0, out ->
          Alcotest.(check (list string)) "r()" [ "17" ] (lines out)
        | _, out -> Alcotest.failf "julia failed:\n%s" out)

(* A parameter named `Base` does not capture Julia's `Base.div` (the
   interpreter gives 4). *)
let julia_param_base () =
  let flat, symbols =
    typed_flat "pub fn f(Base: Int) -> Int { Base / 2 }\npub fn r() -> Int { f(8) }\n" in
  let code = ok "Julia" (Julia_codegen.codegen_julia flat symbols) in
  Alcotest.(check bool) "the division does not name Base" false
    (Test_int_div_js.contains ~needle:"Base.div(" code);
  match tool "julia" "AFFINESCRIPT_JULIA" with
  | None -> print_endline "SKIP julia_param_base: julia not installed"
  | Some julia ->
    in_temp_dir (fun dir ->
        let lib = write dir "r.jl" code in
        let main = write dir "main.jl" (Printf.sprintf "include(%S)\nprintln(r())\n" lib) in
        match run (Printf.sprintf "%s --startup-file=no %s"
                     (Filename.quote julia) (Filename.quote main)) with
        | Unix.WEXITED 0, out ->
          Alcotest.(check (list string)) "r()" [ "4" ] (lines out)
        | _, out -> Alcotest.failf "julia failed:\n%s" out)

let nickel_user_std () =
  match tool "nickel" "AFFINESCRIPT_NICKEL" with
  | None -> print_endline "SKIP nickel_user_std: nickel not installed"
  | Some nickel ->
    let flat, symbols =
      typed_flat "fn std(n: Int) -> Int { n }\npub fn r() -> Int { std(7) / 2 }\n" in
    let code = ok "Nickel" (Nickel_codegen.codegen_nickel flat symbols) in
    in_temp_dir (fun dir ->
        let _ = write dir "r.ncl" code in
        let main = write dir "main.ncl" "(import \"r.ncl\").r\n" in
        match run (Printf.sprintf "%s export %s"
                     (Filename.quote nickel) (Filename.quote main)) with
        | Unix.WEXITED 0, out ->
          Alcotest.(check (list string)) "r" [ "3" ] (lines out)
        | _, out -> Alcotest.failf "nickel failed:\n%s" out)

(* A renamed reserved word does not collide with a source name: `std` and
   `std_` stay two parameters (the interpreter gives 5). *)
let std_collision = "pub fn f(std: Int, std_: Int) -> Int { std + std_ }\npub fn r() -> Int { f(2, 3) }\n"

let nickel_std_distinct () =
  let flat, symbols = typed_flat std_collision in
  let code = ok "Nickel" (Nickel_codegen.codegen_nickel flat symbols) in
  Alcotest.(check bool) "two distinct parameters" true
    (Test_int_div_js.contains ~needle:"fun __div_std => fun std_ =>" code);
  match tool "nickel" "AFFINESCRIPT_NICKEL" with
  | None -> print_endline "SKIP nickel_std_distinct: nickel not installed"
  | Some nickel ->
    in_temp_dir (fun dir ->
        let _ = write dir "r.ncl" code in
        let main = write dir "main.ncl" "(import \"r.ncl\").r\n" in
        match run (Printf.sprintf "%s export %s"
                     (Filename.quote nickel) (Filename.quote main)) with
        | Unix.WEXITED 0, out ->
          Alcotest.(check (list string)) "r" [ "5" ] (lines out)
        | _, out -> Alcotest.failf "nickel failed:\n%s" out)

let reserved_prefix () =
  match Parse_driver.parse_string ~file:"<r>" "fn f() -> Int { let __div_1 = 2; __div_1 }\n" with
  | _ -> Alcotest.fail "an identifier starting with `__div_` must be refused"
  | exception e ->
    let msg = Printexc.to_string e in
    Alcotest.(check bool) msg true (Test_int_div_js.contains ~needle:"__div_" msg)

let tests =
  [ Alcotest.test_case "the interpreter gives the expected values" `Quick interp_agrees;
    Alcotest.test_case "Julia runs as the interpreter does" `Quick julia_runs;
    Alcotest.test_case "Lua runs as the interpreter does" `Quick lua_runs;
    Alcotest.test_case "Nickel runs as the interpreter does" `Quick nickel_runs;
    Alcotest.test_case "Julia: an Int division by zero fails" `Quick
      (fails_loudly "Julia" "julia" "AFFINESCRIPT_JULIA" Julia_codegen.codegen_julia
         julia_by_zero);
    Alcotest.test_case "Lua: an Int division by zero fails" `Quick
      (fails_loudly "Lua" "lua" "AFFINESCRIPT_LUA" Lua_codegen.codegen_lua lua_by_zero);
    Alcotest.test_case "Nickel: an Int division by zero fails" `Quick
      (fails_loudly "Nickel" "nickel" "AFFINESCRIPT_NICKEL"
         Nickel_codegen.codegen_nickel nickel_by_zero);
    Alcotest.test_case "Julia emits div for Int division" `Quick julia_text;
    Alcotest.test_case "Lua emits __div_trunc for Int division" `Quick lua_text;
    Alcotest.test_case "Nickel truncates Int division" `Quick nickel_text;
    Alcotest.test_case "a user function named div does not capture Julia's" `Quick
      julia_user_div;
    Alcotest.test_case "a parameter named Base does not capture Julia's div" `Quick
      julia_param_base;
    Alcotest.test_case "a user function named std does not capture Nickel's" `Quick
      nickel_user_std;
    Alcotest.test_case "Nickel keeps std and std_ distinct" `Quick nickel_std_distinct;
    Alcotest.test_case "the __div_ prefix is reserved" `Quick reserved_prefix ]
  @ List.concat_map (fun (name, emit) ->
      [ Alcotest.test_case (name ^ " refuses an unelaborated /") `Quick
          (Test_int_div_typed.refuses name emit Test_int_div_typed.division);
        Alcotest.test_case (name ^ " refuses an unelaborated /=") `Quick
          (Test_int_div_typed.refuses name emit Test_int_div_typed.compound_division);
        Alcotest.test_case (name ^ " still compiles a program with no /") `Quick
          (fun () ->
             let flat, symbols = Test_int_div_typed.unchecked Test_int_div_typed.no_division in
             match emit flat symbols with
             | Ok _ -> ()
             | Error e -> Alcotest.failf "%s: %s" name e) ])
    backends
