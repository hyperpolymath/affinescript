(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 hyperpolymath *)

(** Core-wasm linear-memory layout: no heap allocation may overlap a
    static data segment.

    The hole: the heap-pointer global started at a fixed 1024 while
    string literals were laid out from a fixed 2048, so a program that
    bump-allocated more than ~1 KiB overwrote its own literals. Sixty
    `println("label_number_N" ++ " ok")` calls printed 21 correct lines,
    then `label_number_22abe`, then trapped out of bounds; the
    interpreter printed all sixty. Found by the Unicode thread (#829).

    The fix ([Codegen.memory_layout_of_datas] / [check_memory_layout]):
    the heap base is computed after code generation as the aligned end
    of the last data segment, and the module is refused if the
    invariant does not hold.

    Three kinds of test:
    - layout: the check refuses the old layout and accepts the new one;
    - static: every compiled fixture satisfies heap base >= data end;
    - run: the compiled wasm runs under Bun's WASI and every literal is
      printed intact after heavy allocation. These SKIP (pass, with a
      message) where `bun` is not installed, as CI's coverage job is. *)

open Affinescript

(* The CLI's wasm pipeline: resolve, typecheck (which records String `++`
   sites), elaborate them to byte concatenation, fold, generate. *)
let compile src =
  let prog = Parse_driver.parse_string ~file:"<wasm_heap_layout>" src in
  let loader = Module_loader.create (Module_loader.default_config ()) in
  match Resolve.resolve_program_with_loader prog loader with
  | Error (e, _) -> Alcotest.failf "resolve: %s" (Resolve.show_resolve_error e)
  | Ok (rctx, itc) ->
    match Typecheck.check_program ~import_types:itc.Typecheck.name_types
            rctx.symbols prog with
    | Error e -> Alcotest.failf "typecheck: %s" (Typecheck.format_type_error e)
    | Ok _ ->
      let prog = Opt.fold_constants_program
          (Typecheck.elaborate_string_concat prog) in
      match Codegen.generate_module ~loader prog with
      | Ok m -> m
      | Error e -> Alcotest.failf "codegen: %s" (Codegen.show_codegen_error e)

let seg offset len : Wasm.data =
  { Wasm.d_data = Bytes.make len 'x'; d_offset = offset }

let i32_global n : Wasm.global =
  { Wasm.g_type = Wasm.I32; g_mutable = true; g_init = [Wasm.I32Const (Int32.of_int n)] }

let module_with ~heap_init ~datas : Wasm.wasm_module =
  { (Wasm.empty_module ()) with
    Wasm.globals = [i32_global heap_init];
    mems = [{ Wasm.mem_type = { Wasm.lim_min = 1; lim_max = None } }];
    datas }

let data_end (m : Wasm.wasm_module) =
  List.fold_left (fun acc (d : Wasm.data) ->
      max acc (d.d_offset + Bytes.length d.d_data)) 0 m.datas

(* The sixty-line reproduction from #829. *)
let repro_src =
  let b = Buffer.create 4096 in
  Buffer.add_string b "fn main() -> () {\n";
  for i = 1 to 60 do
    Buffer.add_string b
      (Printf.sprintf "  println(\"label_number_%d\" ++ \" ok\");\n" i)
  done;
  Buffer.add_string b "}\n";
  Buffer.contents b

let repro_expected =
  List.init 60 (fun i -> Printf.sprintf "label_number_%d ok" (i + 1))

(* Allocates ~40 KiB (100 growing concatenations), well past 1 KiB but
   inside the module's one page, then prints every literal again. *)
let alloc_src iterations = Printf.sprintf {|fn main() -> () {
  println("before_alpha");
  let mut i = 0;
  let mut acc = "";
  while i < %d {
    acc = acc ++ "abcdefgh";
    i = i + 1;
  }
  println(int_to_string(len(acc)));
  println("after_beta");
  println("after_gamma_with_a_longer_literal_body");
  println("before_alpha");
}
|} iterations

let alloc_expected =
  [ "before_alpha"; "800"; "after_beta";
    "after_gamma_with_a_longer_literal_body"; "before_alpha" ]

(* ---- layout ---------------------------------------------------------- *)

(* The check itself: it must refuse the old layout (heap at 1024, a
   literal at 2048) and accept a heap placed after the data. *)
let test_wasm_heap_base_below_data_end_refused () =
  let old_layout = module_with ~heap_init:1024 ~datas:[seg 2048 64] in
  (match Codegen.check_memory_layout ~heap_global:0 old_layout with
   | Error _ -> ()
   | Ok () -> Alcotest.fail "heap base 1024 below data end 2112 was accepted");
  let fixed = module_with ~heap_init:2112 ~datas:[seg 2048 64] in
  (match Codegen.check_memory_layout ~heap_global:0 fixed with
   | Ok () -> ()
   | Error e -> Alcotest.failf "a heap after the data was refused: %s"
                  (Codegen.show_codegen_error e));
  (* Overlapping segments and segments in the scratch region are refused. *)
  (match Codegen.memory_layout_of_datas [seg 1024 16; seg 1030 4] with
   | Error _ -> ()
   | Ok _ -> Alcotest.fail "overlapping data segments were accepted");
  (match Codegen.memory_layout_of_datas [seg 16 4] with
   | Error _ -> ()
   | Ok _ -> Alcotest.fail "a data segment in the scratch region was accepted");
  (* Static data larger than a page is covered by the initial memory. *)
  match Codegen.memory_layout_of_datas [seg 1024 70000] with
  | Error e -> Alcotest.failf "layout: %s" (Codegen.show_codegen_error e)
  | Ok l ->
    Alcotest.(check bool) "heap base >= data end" true (l.ml_heap_base >= l.ml_data_end);
    Alcotest.(check int) "heap base is 8-aligned" 0 (l.ml_heap_base mod 8);
    Alcotest.(check bool) "pages cover the heap base" true
      (l.ml_min_pages * 65536 >= l.ml_heap_base)

(* ---- static ---------------------------------------------------------- *)

(* Every compiled program satisfies the invariant: one global starts at
   the computed heap base, none starts inside the static data region, and
   the initial memory holds all of it. *)
let test_wasm_heap_after_literals_static () =
  List.iter (fun (what, src) ->
      let m = compile src in
      let dend = data_end m in
      Alcotest.(check bool) (what ^ ": has literals past 1 KiB") true (dend > 1024);
      match Codegen.memory_layout_of_datas m.datas with
      | Error e -> Alcotest.failf "%s: %s" what (Codegen.show_codegen_error e)
      | Ok l ->
        let inits = List.filter_map (fun (g : Wasm.global) ->
            match g.g_init with
            | [Wasm.I32Const n] when g.g_mutable -> Some (Int32.to_int n)
            | _ -> None) m.globals in
        Alcotest.(check bool) (what ^ ": heap global starts at the heap base")
          true (List.mem l.ml_heap_base inits);
        Alcotest.(check bool) (what ^ ": no mutable global starts inside static data")
          false (List.exists (fun n -> n >= Codegen.static_data_base && n < dend) inits);
        (match m.mems with
         | [{ Wasm.mem_type = { lim_min; _ } }] ->
           Alcotest.(check bool) (what ^ ": memory covers static data") true
             (lim_min * 65536 >= dend)
         | _ -> Alcotest.failf "%s: expected one memory" what))
    [ ("repro", repro_src); ("alloc", alloc_src 100) ]

(* ---- run under Bun's WASI --------------------------------------------- *)

let bun_available () = Sys.command "bun --version > /dev/null 2>&1" = 0

let run_wasm (m : Wasm.wasm_module) : string list * Unix.process_status =
  let file = Filename.temp_file "wasm_heap_layout" ".wasm" in
  Wasm_encode.write_module_to_file file m;
  let ic = Unix.open_process_in
      ("bun run " ^ Filename.quote file ^ " 2>/dev/null") in
  let rec read acc =
    match input_line ic with
    | l -> read (l :: acc)
    | exception End_of_file -> List.rev acc
  in
  let lines = read [] in
  let st = Unix.close_process_in ic in
  (try Sys.remove file with Sys_error _ -> ());
  (lines, st)

let skip_without_bun name f () =
  if bun_available () then f ()
  else Printf.printf "SKIP %s: bun not installed\n%!" name

(* The #829 reproduction prints all sixty lines, exactly as the
   interpreter does, and exits 0. *)
let test_wasm_heap_repro_runs () =
  let lines, st = run_wasm (compile repro_src) in
  Alcotest.(check (list string)) "all sixty literals intact" repro_expected lines;
  Alcotest.(check bool) "exit 0" true (st = Unix.WEXITED 0)

(* ~40 KiB of allocation, then every literal is printed intact. *)
let test_wasm_heap_literals_intact_after_alloc () =
  let lines, st = run_wasm (compile (alloc_src 100)) in
  Alcotest.(check (list string)) "literals intact after allocation"
    alloc_expected lines;
  Alcotest.(check bool) "exit 0" true (st = Unix.WEXITED 0)

(* Past the module's single page there is no memory.grow: exhaustion is
   a loud out-of-bounds trap, never a write into the literal region. The
   literal printed before the loop is intact and nothing after it is
   printed. If a growth path is added, this test changes to expect the
   full output. *)
let test_wasm_heap_exhaustion_traps () =
  let lines, st = run_wasm (compile (alloc_src 400)) in
  Alcotest.(check (list string)) "only the pre-loop literal, intact"
    [ "before_alpha" ] lines;
  Alcotest.(check bool) "non-zero exit (trap)" true (st <> Unix.WEXITED 0)

let tests = [
  Alcotest.test_case "heap base below data end is refused" `Quick
    test_wasm_heap_base_below_data_end_refused;
  Alcotest.test_case "compiled heap starts after literals" `Quick
    test_wasm_heap_after_literals_static;
  Alcotest.test_case "#829 repro: 60 literals intact (bun)" `Quick
    (skip_without_bun "repro" test_wasm_heap_repro_runs);
  Alcotest.test_case "literals intact after 40 KiB of allocation (bun)" `Quick
    (skip_without_bun "alloc" test_wasm_heap_literals_intact_after_alloc);
  Alcotest.test_case "heap exhaustion traps loudly (bun)" `Quick
    (skip_without_bun "exhaustion" test_wasm_heap_exhaustion_traps);
]
