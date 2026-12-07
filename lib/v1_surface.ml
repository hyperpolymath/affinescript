(* No SPDX header: licence and SPDX lines are owner-only (no automated
   licence edits). The owner adds the standard header when signing. *)

(** The v1 reference-surface gate: ADR-028 option E (#553).

    The owner chose option E for v1 (#553, decision of 2026-12-07): the
    first-class reference surface is withdrawn, because the lexical borrow
    checker accepts at least 19 unsound programs that use it (#847's 15,
    [U-G1], and #857's [D-01] / [D-06] / [D-19]), and references have no
    working run-time semantics on any backend (core Wasm copies the operand
    into a fresh cell). The same pattern as #558: a surface that is neither
    soundly checked nor implemented is removed rather than left to mislead.

    What is withdrawn, each refused loudly at the parse front door:

    - [&e]      — a shared reference expression;
    - [&mut e]  — an exclusive reference expression;
    - [ref T] / [mut T] in any type position other than the outermost type
      of a parameter (or the parameter side of a function type): return
      types (reference-returning functions), [let] annotations, struct
      fields, enum payloads, tuple/record/array components, type arguments,
      aliases, constants, [impl] self types, and a reference nested inside
      a parameter type;
    - [*e] — every dereference. With [&] gone there are no reference values
      to dereference; a [ref] / [mut] parameter is read by its name. [*p] on
      a [ref]-mode parameter was not an identity anyway: core Wasm compiled
      it as a memory load at the parameter's value (returning [0] for
      [p = 42]) and the interpreter stopped with "Expected reference type".
      [stdlib/traits.affine] read [*self] / [*other] and now reads
      [self] / [other].

    What is kept: [own] / [ref] / [mut] parameter modes (both the
    [ref x: T] and the [x: ref T] spelling), [own T] anywhere, and move
    checking. The run-time semantics of a [mut] parameter (#848) are a
    separate fix; this gate does not touch them.

    Placement: [Parse_driver] (and the legacy [Parse]) run this pass on
    every program and expression they produce, so every path — [check],
    [eval], [compile] to every backend, the REPL, the LSP, the module
    loader and every face — sees the same refusal, as a [Parse_error].
    It deliberately does not live in [lib/borrow.ml].

    Post-v1 route: [with_post_v1_references] lifts the gate for the
    duration of a callback. It has no CLI flag and no environment variable;
    it exists only so the OCaml regression suite for [lib/borrow.ml] (the
    checker that ADR-022 / option D will build on after v1) keeps running.
    Nothing in [bin/] calls it. *)

open Ast

(** The message every refusal carries, so a reader can find the decision. *)
let v1_note =
  "withdrawn in AffineScript v1 (ADR-028 option E, #553); \
   use an own/ref/mut parameter mode or pass the value itself"

let post_v1 = ref false

(** Run [f] with the reference surface allowed. Internal: the borrow-checker
    regression tests use it; no user-facing path does. Restores the previous
    setting on exit, including on an exception. *)
let with_post_v1_references (f : unit -> 'a) : 'a =
  let saved = !post_v1 in
  post_v1 := true;
  Fun.protect ~finally:(fun () -> post_v1 := saved) f

exception Withdrawn of string * Span.t

(* ---------------------------------------------------------------- spans *)

(* The AST carries no span on unary expressions or on most type nodes, so a
   refusal points at the first source position found inside the offending
   node: the operand's identifier or literal. [fallback] is the nearest
   enclosing declaration's name. *)

let literal_span = function
  | LitInt (_, s) | LitFloat (_, s) | LitBool (_, s) | LitChar (_, s)
  | LitString (_, s) | LitUnit s -> s

let rec type_span (t : type_expr) : Span.t option =
  match t with
  | TyVar id | TyCon id -> Some id.span
  | TyApp (id, _) -> Some id.span
  | TyArrow (a, _, b, _) ->
    (match type_span a with Some s -> Some s | None -> type_span b)
  | TyTuple ts -> List.find_map type_span ts
  | TyRecord (fs, _) -> List.find_map (fun f -> Some f.rf_name.span) fs
  | TyOwn t | TyRef (_, t) | TyMut (_, t) -> type_span t
  | TyHole -> None

let rec expr_span (e : expr) : Span.t option =
  match e with
  | ExprLit l -> Some (literal_span l)
  | ExprVar id -> Some id.span
  | ExprSpan (_, s) -> Some s
  | ExprUnary (_, x) -> expr_span x
  | ExprField (x, id) ->
    (match expr_span x with Some s -> Some s | None -> Some id.span)
  | ExprTupleIndex (x, _) -> expr_span x
  | ExprIndex (a, b) | ExprBinary (a, _, b) | ExprStringConcat (a, b) ->
    (match expr_span a with Some s -> Some s | None -> expr_span b)
  | ExprApp (f, args) ->
    (match expr_span f with Some s -> Some s | None -> List.find_map expr_span args)
  | ExprTuple es | ExprArray es -> List.find_map expr_span es
  | ExprVariant (a, _) -> Some a.span
  | ExprBreak s | ExprContinue s -> Some s
  | ExprBlock b ->
    (match b.blk_expr with Some x -> expr_span x | None -> None)
  | ExprIf { ei_cond; _ } -> expr_span ei_cond
  | _ -> None

(* ---------------------------------------------------------------- types *)

let reject_ref_type ~(where : string) ~(fallback : Span.t) (t : type_expr) =
  let kw = match t with TyMut _ -> "mut" | _ -> "ref" in
  let span = Option.value (type_span t) ~default:fallback in
  raise (Withdrawn
           (Printf.sprintf
              "reference type `%s T` in %s is %s"
              kw where v1_note, span))

(** Check a type in a non-parameter position: no [ref] / [mut] anywhere,
    except on the parameter side of a function type. *)
let rec check_type ~where ~fallback (t : type_expr) : unit =
  match t with
  | TyRef _ | TyMut _ -> reject_ref_type ~where ~fallback t
  | TyVar _ | TyCon _ | TyHole -> ()
  | TyApp (_, args) ->
    List.iter (fun (TyArg a) -> check_type ~where:"a type argument" ~fallback a) args
  | TyArrow (dom, _, cod, eff) ->
    (* The domain of a function type is a parameter position. *)
    check_param_type ~fallback dom;
    check_type ~where:"a function's return type" ~fallback cod;
    Option.iter (check_effect ~fallback) eff
  | TyTuple ts -> List.iter (check_type ~where:"a tuple type" ~fallback) ts
  | TyRecord (fs, _) ->
    List.iter (fun f -> check_type ~where:"a record field type" ~fallback f.rf_ty) fs
  | TyOwn t -> check_type ~where ~fallback t

(** A parameter's type: [ref T] / [mut T] is allowed as the outermost
    constructor (it is the parameter mode), but not below it. *)
and check_param_type ~fallback (t : type_expr) : unit =
  match t with
  | TyRef (_, inner) | TyMut (_, inner) ->
    check_type ~where:"the type under a parameter mode" ~fallback inner
  | _ -> check_type ~where:"a parameter type" ~fallback t

and check_effect ~fallback (e : effect_expr) : unit =
  match e with
  | EffVar _ -> ()
  | EffCon (_, args) ->
    List.iter (fun (TyArg a) -> check_type ~where:"an effect argument" ~fallback a) args
  | EffUnion (a, b) -> check_effect ~fallback a; check_effect ~fallback b

let check_param ~fallback:_ (p : param) : unit =
  match p.p_ownership, p.p_ty with
  | Some _, (TyRef _ | TyMut _) ->
    (* `ref x: ref T` — a mode over a reference type: a reference to a
       reference. *)
    check_type ~where:"the type under a parameter mode" ~fallback:p.p_name.span p.p_ty
  | _ -> check_param_type ~fallback:p.p_name.span p.p_ty

(* ---------------------------------------------------------------- exprs *)

let rec check_expr ~fallback (e : expr) : unit =
  let ce = check_expr ~fallback in
  let span_of x = Option.value (expr_span x) ~default:fallback in
  match e with
  | ExprUnary (OpRef, x) ->
    raise (Withdrawn
             ("reference expression `&e` is " ^ v1_note, span_of x))
  | ExprUnary (OpMutRef, x) ->
    raise (Withdrawn
             ("exclusive reference expression `&mut e` is " ^ v1_note, span_of x))
  | ExprUnary (OpDeref, x) ->
    raise (Withdrawn
             ("dereference `*e` is " ^ v1_note
              ^ " (a ref/mut parameter is read by its name)", span_of x))
  | ExprUnary (_, x) -> ce x
  | ExprLit _ | ExprVar _ | ExprVariant _ | ExprBreak _ | ExprContinue _ -> ()
  | ExprLet { el_ty; el_value; el_body; _ } ->
    Option.iter (check_type ~where:"a `let` annotation" ~fallback:(span_of el_value)) el_ty;
    ce el_value;
    Option.iter ce el_body
  | ExprIf { ei_cond; ei_then; ei_else } ->
    ce ei_cond; ce ei_then; Option.iter ce ei_else
  | ExprMatch { em_scrutinee; em_arms } ->
    ce em_scrutinee; List.iter (check_arm ~fallback) em_arms
  | ExprLambda { elam_params; elam_ret_ty; elam_body } ->
    List.iter (check_param ~fallback) elam_params;
    Option.iter (check_type ~where:"a closure's return type" ~fallback) elam_ret_ty;
    check_expr ~fallback elam_body
  | ExprApp (f, args) -> ce f; List.iter ce args
  | ExprField (x, _) | ExprTupleIndex (x, _) | ExprRowRestrict (x, _) -> ce x
  | ExprIndex (a, b) | ExprBinary (a, _, b) | ExprStringConcat (a, b)
  | ExprStringEq (a, b, _) | ExprStringRel (a, b, _) | ExprFloatBinary (a, _, b)
  | ExprFloatIndex (a, b) -> ce a; ce b
  | ExprTuple es | ExprArray es | ExprFloatArray es -> List.iter ce es
  | ExprCellTuple es -> List.iter (fun (x, _) -> ce x) es
  | ExprCellTupleIndex (x, _, _) | ExprCellField (x, _, _) -> ce x
  | ExprCellRecord fs -> List.iter (fun (_, x, _) -> ce x) fs
  | ExprRecord { er_fields; er_spread } ->
    List.iter (fun (_, x) -> Option.iter ce x) er_fields;
    Option.iter ce er_spread
  | ExprBlock b -> check_block ~fallback b
  | ExprReturn x | ExprResume x -> Option.iter ce x
  | ExprTry { et_body; et_catch; et_finally } ->
    check_block ~fallback et_body;
    Option.iter (List.iter (check_arm ~fallback)) et_catch;
    Option.iter (check_block ~fallback) et_finally
  | ExprHandle { eh_body; eh_handlers } ->
    ce eh_body;
    List.iter (function
        | HandlerReturn (_, x) -> ce x
        | HandlerOp (_, _, x) -> ce x) eh_handlers
  | ExprUnsafe ops ->
    List.iter (function
        | UnsafeRead x | UnsafeForget x -> ce x
        | UnsafeWrite (a, b) | UnsafeOffset (a, b) -> ce a; ce b
        | UnsafeTransmute (t1, t2, x) ->
          check_type ~where:"a transmute type" ~fallback t1;
          check_type ~where:"a transmute type" ~fallback t2;
          ce x) ops
  | ExprSpan (x, s) -> check_expr ~fallback:s x

and check_arm ~fallback (a : match_arm) : unit =
  Option.iter (check_expr ~fallback) a.ma_guard;
  check_expr ~fallback a.ma_body

and check_block ~fallback (b : block) : unit =
  List.iter (check_stmt ~fallback) b.blk_stmts;
  Option.iter (check_expr ~fallback) b.blk_expr

and check_stmt ~fallback (s : stmt) : unit =
  let ce = check_expr ~fallback in
  match s with
  | StmtLet { sl_ty; sl_value; _ } ->
    Option.iter (check_type ~where:"a `let` annotation"
                   ~fallback:(Option.value (expr_span sl_value) ~default:fallback)) sl_ty;
    ce sl_value
  | StmtExpr x -> ce x
  | StmtAssign (a, _, b) -> ce a; ce b
  | StmtWhile (c, b) -> ce c; check_block ~fallback b
  | StmtFor (_, x, b) -> ce x; check_block ~fallback b

(* ---------------------------------------------------------- declarations *)

let check_ret ~fallback = function
  | None -> ()
  | Some t ->
    (match t with
     | TyRef _ | TyMut _ ->
       reject_ref_type ~where:"a return type (a reference-returning function)"
         ~fallback t
     | _ -> check_type ~where:"a return type" ~fallback t)

let check_fn_decl (fd : fn_decl) : unit =
  let fallback = fd.fd_name.span in
  List.iter (check_param ~fallback) fd.fd_params;
  check_ret ~fallback fd.fd_ret_ty;
  Option.iter (check_effect ~fallback) fd.fd_eff;
  match fd.fd_body with
  | FnBlock b -> check_block ~fallback b
  | FnExpr e -> check_expr ~fallback e
  | FnExtern -> ()

let check_fn_sig (fs : fn_sig) : unit =
  let fallback = fs.fs_name.span in
  List.iter (check_param ~fallback) fs.fs_params;
  check_ret ~fallback fs.fs_ret_ty;
  Option.iter (check_effect ~fallback) fs.fs_eff

let check_top (d : top_level) : unit =
  match d with
  | TopFn fd -> check_fn_decl fd
  | TopType td ->
    let fallback = td.td_name.span in
    (match td.td_body with
     | TyAlias t -> check_type ~where:"a type alias" ~fallback t
     | TyStruct fs ->
       List.iter (fun f ->
           check_type ~where:"a struct field type" ~fallback:f.sf_name.span f.sf_ty) fs
     | TyEnum vs ->
       List.iter (fun v ->
           List.iter (check_type ~where:"an enum payload type" ~fallback:v.vd_name.span)
             v.vd_fields;
           Option.iter (check_type ~where:"an enum variant's return type"
                          ~fallback:v.vd_name.span) v.vd_ret_ty) vs
     | TyExtern _ -> ())
  | TopEffect ed ->
    List.iter (fun op ->
        List.iter (check_param ~fallback:op.eod_name.span) op.eod_params;
        check_ret ~fallback:op.eod_name.span op.eod_ret_ty) ed.ed_ops
  | TopTrait trd ->
    List.iter (function
        | TraitFn fs -> check_fn_sig fs
        | TraitFnDefault fd -> check_fn_decl fd
        | TraitType { tt_name; tt_default; _ } ->
          Option.iter (check_type ~where:"an associated type" ~fallback:tt_name.span)
            tt_default) trd.trd_items
  | TopImpl ib ->
    let fallback =
      match ib.ib_items with
      | ImplFn fd :: _ -> fd.fd_name.span
      | ImplType (id, _) :: _ -> id.span
      | [] -> Span.dummy
    in
    check_type ~where:"an `impl` self type" ~fallback ib.ib_self_ty;
    List.iter (function
        | ImplFn fd -> check_fn_decl fd
        | ImplType (id, t) ->
          check_type ~where:"an associated type" ~fallback:id.span t) ib.ib_items
  | TopConst { tc_name; tc_ty; tc_value; _ } ->
    check_type ~where:"a constant's type" ~fallback:tc_name.span tc_ty;
    check_expr ~fallback:tc_name.span tc_value
  | TopExternType _ -> ()
  | TopExternFn { ef_name; ef_params; ef_ret_ty } ->
    List.iter (check_param ~fallback:ef_name.span) ef_params;
    check_ret ~fallback:ef_name.span ef_ret_ty

(** Refuse the withdrawn surface in a whole program. Returns the first
    refusal; [Ok ()] when the program is inside the v1 surface or the
    post-v1 route is active. *)
let check_program (p : program) : (unit, string * Span.t) result =
  if !post_v1 then Ok ()
  else
    try List.iter check_top p.prog_decls; Ok ()
    with Withdrawn (msg, span) -> Error (msg, span)

(** Same, for a lone expression (the REPL's expression entry point). No
    declaration is in scope, so spans fall back to the operand. *)
let check_expr_only (e : expr) : (unit, string * Span.t) result =
  if !post_v1 then Ok ()
  else
    try check_expr ~fallback:Span.dummy e; Ok ()
    with Withdrawn (msg, span) -> Error (msg, span)
