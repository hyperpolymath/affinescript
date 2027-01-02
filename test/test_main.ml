(* SPDX-License-Identifier: MPL-2.0 *)
(* Copyright (c) 2024-2026 Jonathan D.A. Jewell <jonathan.jewell@open.ac.uk> *)

(** Main test runner for AffineScript *)

(* [PROVEN_REPORT=FILE]: write a Proven-Tests run report for the lexer suite
   instead of running Alcotest (tools/ci/proven/proven-report.sh). *)
let () =
  match Sys.getenv_opt "PROVEN_REPORT" with
  | Some path when path <> "" ->
    let bad =
      Proven_report.write ~suite:"affinescript-lexer"
        ~module_path:"test/test_lexer.ml" ~path Test_lexer.tests
    in
    exit (if bad = 0 then 0 else 1)
  | _ -> ()

let () =
  Alcotest.run "AffineScript"
    ([
      ("Lexer", Test_lexer.tests);
      ("JCS canonical JSON (RFC 7493 + 8785)", Test_jcs.tests);
      (* ("Parser", Test_parser.tests); *)  (* TODO: Re-enable when test_parser is implemented *)
      ("Golden", Test_golden.tests);
      ("Examples", Test_golden.example_tests);
      ("Effects (#59)", Test_effects.tests);
      ("Effect-sites (#234, ADR-016)", Test_effect_sites.tests);
      ("TW L13 isolation (#10)", Test_tw_isolation.tests);
      ("Qualified paths (#228, ADR-014)", Test_qualified_paths.tests);
      ("Generic enum kinds", Test_generic_enum_kinds.tests);
      ("Block-scoped let in the type checker", Test_block_scope.tests);
      ("Call diagnostics: location, continued statements, char_to_string", Test_call_diagnostics.tests);
      ("Intrinsics as values on Bun-ESM", Test_intrinsic_values.tests);
      ("Module search path ($AFFINESCRIPT_PATH)", Test_module_search_path.tests);
      ("Module root, decl match, flattening, interp binops, Bun-ESM return-in-arm", Test_module_root_flatten.tests);
      ("Record update + imported types", Test_records_and_imports.tests);
      ("Module mut (#548)", Test_module_mut.tests);
      ("Interpreter runs what the checker accepts (#833)", Test_interp_eval.tests);
      ("Int-div on JS-text backend (#478)", Test_int_div_js.tests);
      ("Division follows types (#478)", Test_int_div_typed.tests);
      ("Division follows types on Julia, Lua, Nickel (#478)",
       Test_int_div_backends.tests);
      ("Lua backend arithmetic and indexing", Test_lua_arith.tests);
      ("JS-text backend refuses unprovided builtins (#832)", Test_js_builtin_refusal.tests);
      ("an extern is not mistaken for a builtin (#937)", Test_extern_builtin_937.tests);
      ("Bun-ESM let rebinding (#827)", Test_let_rebind_bun.tests);
      ("Deno builtins ↔ stdlib decls consistency", Test_deno_builtins_consistency.tests);
      ("Bun integer block scope", Test_int_scope_bun.tests);
      ("mut parameter write-through or loud failure (#848)", Test_mut_param_848.tests);
      ("program names never hide a JS global (#936)", Test_js_globals_936.tests);
      ("let of a non-Copy value is a move (#880 ISO-1)", Test_let_move_880.tests);
      ("variables that share a name are separate (#935)", Test_scoped_names_935.tests);
      ("unify lowers type-variable levels (#898)", Test_unify_levels_898.tests);
      ("forward calls are checked against the signature (#893)", Test_fwd_call_893.tests);
      ("Copy: structural, extern copy marker, where T: Copy (A1)", Test_copy_marker.tests);
      ("option A: the consumes-parameter summary (#880)", Test_consumes_summary.tests);
      ("@linear is used once on every path (#858)", Test_linear_paths_858.tests);
      ("grade 0 for certified ref arguments (#884 peek-safe)", Test_ref_grade0.tests);
      ("f() calls only zero-parameter functions (#900)", Test_unit_arity_900.tests);
      ("a thunk is not a unit-argument function (#903)", Test_thunk_split_903.tests);
      ("no move out of a ref parameter (#888)", Test_ref_param_move_888.tests);
      ("no move through a pattern match (#880/#888)", Test_match_move_888.tests);
      ("borrowing match: ref / own binding modes", Test_borrowing_match.tests);
      ("opaque types: hidden constructors (#927)", Test_opaque_types.tests);
      ("type identity by module path (#929)", Test_type_identity.tests);
      ("stdlib json is JCS on the interpreter", Test_json_jcs.tests);
    ("float literals in emitted source", Test_float_lit.tests);
      ("Unicode strings / UTF-8 octets, cross-backend", Test_unicode_octets.tests);
      ("V1 reference surface withdrawn (ADR-028 option E, #553)", Test_v1_surface.tests);
      ("Extern ref-parameter contract (assumed, #884 p03)", Test_extern_ref_contract.tests);
      ("Same cube: faces compile alike (#601)", Test_same_cube.tests);
      ("float_to_string format (#643)", Test_float_format.tests);
      ("Wasm call resolution", Test_wasm_call_resolution.tests);
      ("User fn named like an intrinsic (#836)", Test_intrinsic_shadow.tests);
      ("Checked scalar text: ScalarText (ADR-0029)", Test_scalar_text.tests);
      ("Wasm heap/literal layout", Test_wasm_heap_layout.tests);
      ("ESM runtime pruning", Test_runtime_prune.tests);
      ("Stdlib algebraic laws (batch 1)", Test_stdlib_laws.tests);
      ("Solo CESK (VM M1, ADR-0025)", Test_solo_cesk.tests);
      ("Polonius solver (ADR-022 M3)", Test_borrow_polonius.tests);
    ] @ Test_e2e.tests @ Test_stdlib_aot.tests)
