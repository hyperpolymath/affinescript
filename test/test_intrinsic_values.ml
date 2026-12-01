(* SPDX-License-Identifier: MPL-2.0 *)
(* Copyright (c) 2026 Jonathan D.A. Jewell <jonathan.jewell@open.ac.uk> *)
(** Intrinsics as values on Bun-ESM (owner ruling 2026-12-01: first-class
    wrappers for every intrinsic).

    An intrinsic such as [len] used as a value, not called, was emitted as a
    bare name with no JS binding, so calling it failed with a ReferenceError.
    Declared externs were already wrapped (#818); non-extern intrinsics now
    are too, at the arity their type gives in the type checker's builtin
    table ([Codegen_deno.builtin_arity]).

    This suite pins coverage: every Bun builtin the type checker types gets
    a wrapper, so a builtin added later cannot silently fall back to a bare
    name. Behaviour is pinned by tests/codegen-bun/intrinsic_values. *)

open Affinescript

let every_typed_bun_builtin_is_wrapped () =
  let arities = Lazy.force Codegen_deno.builtin_arity in
  let unwrapped = ref [] and wrapped = ref 0 in
  Hashtbl.iter (fun name lower ->
      match Hashtbl.find_opt arities name with
      | Some k when k > 0 ->
        (match Codegen_deno.wrap_builtin_value lower k with
         | Some js ->
           incr wrapped;
           if not (String.length js > 2 && String.sub js 0 2 = "((") then
             unwrapped := (name ^ " (malformed: " ^ js ^ ")") :: !unwrapped
         | None -> unwrapped := (name ^ " (awaits)") :: !unwrapped)
      | _ -> ())
    Codegen_deno.bun_builtins;
  if !unwrapped <> [] then
    Alcotest.failf "typed Bun builtins with no value wrapper: %s"
      (String.concat ", " (List.sort compare !unwrapped));
  Alcotest.(check bool) "at least the string/number intrinsics are wrapped" true (!wrapped >= 30)

let arity_comes_from_the_type () =
  let arities = Lazy.force Codegen_deno.builtin_arity in
  List.iter (fun (name, k) ->
      Alcotest.(check (option int)) name (Some k) (Hashtbl.find_opt arities name))
    [ ("len", 1); ("string_sub", 3); ("string_find", 2); ("int_to_string", 1) ]

let wrapper_text () =
  let lower = Hashtbl.find Codegen_deno.bun_builtins "string_sub" in
  Alcotest.(check (option string)) "string_sub wrapper"
    (Some "((__a0, __a1, __a2) => __as_strSub(__a0, __a1, __a2))")
    (Codegen_deno.wrap_builtin_value lower 3)

let tests = [
  Alcotest.test_case "every typed Bun builtin is wrapped as a value" `Quick every_typed_bun_builtin_is_wrapped;
  Alcotest.test_case "arity comes from the builtin's type" `Quick arity_comes_from_the_type;
  Alcotest.test_case "wrapper text" `Quick wrapper_text;
]
