(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #903: a thunk [() -> T] and a unit-argument function [(()) -> T] are
    distinct types (owner ruling).

    A function declared [fn f(u: ())] used to have the same type as a
    zero-parameter thunk, so [g(f)] with [fn g(k: () -> Int)] type-checked
    and [k()] then called [f] with no argument ("Argument count mismatch" in
    the interpreter). The thunk's parameter is now its own type constructor
    ([Types.TNullary]), which never unifies with [Unit]: [g(f)] is a type
    error, and the caller adapts with [fn() => f(())]. The tests are written
    against the public pipeline (and structural checks) so that each also
    compiles, and fails, against the #902 library. *)

open Affinescript

let check = Test_let_move_880.check
let show = Test_let_move_880.show

let expect_type_error name src =
  match check src with
  | Test_let_move_880.Type_error _ -> ()
  | v -> Alcotest.failf "%s: expected a type error, got %s" name (show v)

let expect_passed name src =
  match check src with
  | Test_let_move_880.Passed -> ()
  | v -> Alcotest.failf "%s: must be accepted, got %s" name (show v)

let eval_result name src expected =
  let prog = Parse_driver.parse_string ~file:"<903>" src in
  match Interp.eval_program prog with
  | Error e -> Alcotest.failf "%s: interpreter: %s" name (Value.show_eval_error e)
  | Ok env ->
    (match Value.lookup_env "result" env with
     | Ok (Value.VInt n) -> Alcotest.(check int) name expected n
     | Ok v -> Alcotest.failf "%s: result is %s" name (Value.show_value v)
     | Error e -> Alcotest.failf "%s: %s" name (Value.show_eval_error e))

let f_decl = "fn f(u: ()) -> Int { 7 }\n"

(* The lowered parameter of a type expression [te] = [P -> Int]. *)
let arrow_param (te : Ast.type_expr) : Types.ty =
  let ctx = Typecheck.create_context (Symbol.create ()) in
  match Types.repr (Typecheck.lower_type_expr ctx te) with
  | Types.TArrow (p, _, _, _) -> Types.repr p
  | t -> Alcotest.failf "not an arrow: %s" (Types.show_ty t)

let parse_type (src : string) : Ast.type_expr =
  let prog = Parse_driver.parse_string ~file:"<903-ty>"
      ("module P;\ntype T = " ^ src ^ ";\n") in
  match prog.Ast.prog_decls with
  | [ Ast.TopType { td_body = Ast.TyAlias te; _ } ] -> te
  | _ -> Alcotest.failf "could not parse type %s" src

let tests = [
  (* ---- the hole ---- *)
  Alcotest.test_case "a unit-parameter function is not a () -> T thunk" `Quick (fun () ->
    expect_type_error "g(f)"
      ("module P;\n" ^ f_decl ^
       "fn g(k: () -> Int) -> Int { k() }\nfn main() -> Int { g(f) }\n"));
  Alcotest.test_case "a thunk is not a unit-argument function" `Quick (fun () ->
    expect_type_error "h(thunk)"
      "module P;\nfn h(k: (()) -> Int) -> Int { k(()) }\n\
       fn main() -> Int { h(fn() => 5) }\n");
  Alcotest.test_case "a thunk is not called with ()" `Quick (fun () ->
    expect_type_error "k(())"
      "module P;\nfn main() -> Int { let k = fn() => 5; k(()) }\n");
  (* ---- controls ---- *)
  Alcotest.test_case "control: adapting with fn() => f(())" `Quick (fun () ->
    let src = "module P;\n" ^ f_decl ^
              "fn g(k: () -> Int) -> Int { k() }\n\
               fn main() -> Int { g(fn() => f(())) }\nconst result: Int = main();\n" in
    expect_passed "adapt" src;
    eval_result "adapt" src 7);
  Alcotest.test_case "control: (()) -> T takes a unit-parameter function" `Quick
    (fun () ->
      let src = "module P;\n" ^ f_decl ^
                "fn h(k: (()) -> Int) -> Int { k(()) }\n\
                 fn main() -> Int { h(f) }\nconst result: Int = main();\n" in
      expect_passed "unit-arg" src;
      eval_result "unit-arg" src 7);
  Alcotest.test_case "control: thunks, fn() -> T and k()" `Quick (fun () ->
    let src = "module P;\nfn g(k: fn() -> Int) -> Int { k() }\n\
               fn main() -> Int { let t = fn() => 5; t() + g(fn() => 1) }\n\
               const result: Int = main();\n" in
    expect_passed "thunks" src;
    eval_result "thunks" src 6);
  (* ---- the effect-slash and effect-arrow fn-type forms ---- *)
  Alcotest.test_case "fn(()) -> T / {E} takes a unit argument" `Quick (fun () ->
    expect_passed "slash braced"
      ("module P;\n" ^ f_decl ^
       "fn h(k: fn(()) -> Int / {IO}) -> Int / {IO} { k(()) }\n\
        fn main() -> Int / {IO} { h(f) }\n");
    expect_type_error "slash braced, thunk"
      "module P;\nfn h(k: fn(()) -> Int / {IO}) -> Int / {IO} { k(()) }\n\
       fn main() -> Int / {IO} { h(fn() => 5) }\n");
  Alcotest.test_case "fn(()) -> T / E takes a unit argument" `Quick (fun () ->
    expect_passed "slash single"
      ("module P;\n" ^ f_decl ^
       "fn h(k: fn(()) -> Int / IO) -> Int / IO { k(()) }\n\
        fn main() -> Int / IO { h(f) }\n");
    expect_type_error "slash single, thunk"
      "module P;\nfn h(k: fn(()) -> Int / IO) -> Int / IO { k(()) }\n\
       fn main() -> Int / IO { h(fn() => 5) }\n");
  Alcotest.test_case "fn(()) -{E}-> T takes a unit argument" `Quick (fun () ->
    expect_passed "effect arrow"
      ("module P;\n" ^ f_decl ^
       "fn h(k: fn(()) -{IO}-> Int) -> Int / {IO} { k(()) }\n\
        fn main() -> Int / {IO} { h(f) }\n");
    expect_type_error "effect arrow, thunk"
      "module P;\nfn h(k: fn(()) -{IO}-> Int) -> Int / {IO} { k(()) }\n\
       fn main() -> Int / {IO} { h(fn() => 5) }\n");
  (* ---- trait method signatures ---- *)
  Alcotest.test_case "trait method types keep () -> T and (()) -> T apart" `Quick
    (fun () ->
      let prog = Parse_driver.parse_string ~file:"<903-trait>"
          "module P;\ntrait T {\n  fn mk() -> () -> Int;\n  fn mk2() -> (()) -> Int;\n}\n" in
      let td = match prog.Ast.prog_decls with
        | [ Ast.TopTrait td ] -> td
        | _ -> Alcotest.fail "expected one trait" in
      let reg = Trait.create_registry () in
      Trait.register_trait reg td;
      let ret name =
        match Hashtbl.find_opt reg.Trait.traits "T" with
        | None -> Alcotest.fail "trait T not registered"
        | Some t ->
          (match List.find_opt (fun m -> m.Trait.tm_name = name) t.Trait.td_methods with
           | Some { Trait.tm_ret_ty = Some ty; _ } -> ty
           | _ -> Alcotest.failf "no return type for %s" name)
      in
      let param = function
        | Types.TArrow (p, _, _, _) -> p
        | t -> Alcotest.failf "not an arrow: %s" (Types.show_ty t) in
      if param (ret "mk") = param (ret "mk2") then
        Alcotest.failf "thunk and unit-argument method types coincide: %s"
          (Types.show_ty (ret "mk")));
  (* ---- the thunk parameter is its own constructor ---- *)
  Alcotest.test_case "a thunk's parameter is not a named type" `Quick (fun () ->
    (match arrow_param (parse_type "() -> Int") with
     | Types.TCon c ->
       Alcotest.failf "thunk parameter lowers to the named type %S" c
     | _ -> ());
    match arrow_param (parse_type "(()) -> Int") with
    | Types.TCon "Unit" -> ()
    | t -> Alcotest.failf "(()) -> Int parameter is %s, not Unit" (Types.show_ty t));
]
