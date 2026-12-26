(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2024-2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Quantity checking for Quantitative Type Theory (QTT).

    AffineScript uses a three-point quantity semiring {0, 1, omega} to track
    how many times each variable may be used at runtime:

    - [QZero]  (0): erased at runtime, compile-time only.
    - [QOne]   (1): linear — must be used exactly once.
    - [QOmega] (omega): unrestricted — any number of uses.

    This module implements:
    1. The quantity semiring (addition, multiplication, ordering).
    2. A usage-counting pass that walks expressions/statements.
    3. Compatibility checking between declared quantities and observed usage.
    4. A top-level entry point [{!check_function_quantities}] for integration
       with the type checker.

    Reference: AffineScript SPEC.adoc Section 3.2 — QTT semiring specification. *)

open Ast

module NameMap = Map.Make (String)

(* {1 Quantity semiring} *)

(** Addition in the quantity semiring.

    The addition table encodes "use in either context":
    {v
      +  |  0   1   omega
    -----+-----------------
      0  |  0   1   omega
      1  |  1   omega omega
    omega| omega omega omega
    v} *)
let q_add (q1 : quantity) (q2 : quantity) : quantity =
  match (q1, q2) with
  | (QZero, q) | (q, QZero) -> q
  | (QOne, QOne) -> QOmega
  | (QOmega, _) | (_, QOmega) -> QOmega

(** Multiplication in the quantity semiring.

    The multiplication table encodes "use under a context scaled by q":
    {v
      *  |  0   1   omega
    -----+-----------------
      0  |  0   0   0
      1  |  0   1   omega
    omega|  0   omega omega
    v} *)
let q_mul (q1 : quantity) (q2 : quantity) : quantity =
  match (q1, q2) with
  | (QZero, _) | (_, QZero) -> QZero
  | (QOne, q) | (q, QOne) -> q
  | (QOmega, QOmega) -> QOmega

(** Ordering: 0 <= 1 <= omega.

    [q_le q1 q2] returns [true] when [q1] is usable wherever [q2] is expected.
    This means a more restricted quantity can substitute for a less restricted
    one (subquantity). *)
let q_le (q1 : quantity) (q2 : quantity) : bool =
  match (q1, q2) with
  | (QZero, _) -> true
  | (_, QOmega) -> true
  | (QOne, QOne) -> true
  | _ -> false

(* {1 Usage tracking} *)

(** Usage count for a variable during analysis. *)
type usage =
  | UZero    (** Not used *)
  | UOne     (** Used exactly once *)
  | UMany    (** Used two or more times *)
[@@deriving show, eq]

(** Convert a usage count to its corresponding quantity. *)
let usage_to_quantity (u : usage) : quantity =
  match u with
  | UZero -> QZero
  | UOne -> QOne
  | UMany -> QOmega

(** Join two usages — computes the upper bound for branching.

    When a variable is used in one branch but not another, we take the
    maximum usage across branches. This is correct for [if/match] where
    exactly one branch executes. *)
let join_usage (u1 : usage) (u2 : usage) : usage =
  match (u1, u2) with
  | (UMany, _) | (_, UMany) -> UMany
  | (UOne, _) | (_, UOne) -> UOne
  | (UZero, UZero) -> UZero

(** Add two usages — computes the sum for sequential composition.

    When a variable is used in a sequence of statements, the total usage
    is the sum: used once then once more means used many times. *)
let add_usage (u1 : usage) (u2 : usage) : usage =
  match (u1, u2) with
  | (UZero, u) | (u, UZero) -> u
  | _ -> UMany

(** Scale a usage by a quantity — implements the q·u operation that
    the QTT-orthodox Let rule needs to scale the value-context Γ₁ by
    the binder's quantity q.

    Per ADR-002, [let x :^q = e1 in e2] is type-checked under
    [q·Γ₁ + Γ₂ ⊢ ...]. The semiring action on usages is:

      0 · u  = UZero            (erased — usage is annihilated)
      1 · u  = u                (linear — usage passes through unchanged)
      ω · UZero = UZero         (no use stays no use)
      ω · UOne  = UMany         (a single use, replicated, becomes many)
      ω · UMany = UMany         (many stays many)

    The interesting case is [ω · UOne = UMany]: it is the rule that
    closes BUG-001. A linear variable consumed in [e1] under an
    ω-binder gets its usage promoted to UMany, which the
    [check_quantity] step then catches as
    [LinearVariableUsedMultiple]. *)
let scale_usage (q : quantity) (u : usage) : usage =
  match (q, u) with
  | (QZero, _) -> UZero
  | (QOne, u) -> u
  | (QOmega, UZero) -> UZero
  | (QOmega, UOne) -> UMany
  | (QOmega, UMany) -> UMany

(* {1 Errors} *)

(** Quantity checking errors with precise descriptions. *)
type quantity_error =
  | LinearVariableUnused of ident
      (** A parameter declared as linear (1) was never used. *)
  | LinearVariableUsedMultiple of ident
      (** A parameter declared as linear (1) was used more than once. *)
  | LinearVariableUnusedOnPath of ident
      (** A linear (1) binding is used on one execution path and dropped on
          another (one branch, one match arm, or an early return). #858. *)
  | ErasedVariableUsed of ident
      (** A parameter declared as erased (0) was used at runtime. *)
  | QuantityMismatch of ident * quantity * usage
      (** General mismatch: variable, declared quantity, actual usage. *)
[@@deriving show]

(** Result type carrying a quantity error paired with a source span. *)
type 'a result = ('a, quantity_error * Span.t) Result.t

(** Pretty-print a quantity using the canonical Option C surface form
    from ADR-007. Used in error messages so source vocabulary and
    diagnostic vocabulary stay aligned. *)
let canonical_quantity_name (q : quantity) : string =
  match q with
  | QZero -> "@erased"
  | QOne -> "@linear"
  | QOmega -> "@unrestricted"

(** Pretty-print a usage count in plain English. *)
let usage_in_words (u : usage) : string =
  match u with
  | UZero -> "never used"
  | UOne -> "used exactly once"
  | UMany -> "used multiple times"

(** Format a quantity error for human-readable output. Per ADR-007, all
    diagnostic text uses the @linear/@erased/@unrestricted vocabulary,
    even when the source program used the :1/:0/:ω sugar form. The
    user reads consistent words regardless of which surface they wrote. *)
let format_quantity_error (err : quantity_error) : string =
  match err with
  | LinearVariableUnused id ->
    Printf.sprintf
      "@linear binding '%s' must be used exactly once, but was never used"
      id.name
  | LinearVariableUsedMultiple id ->
    Printf.sprintf
      "@linear binding '%s' must be used exactly once, but was used multiple times"
      id.name
  | LinearVariableUnusedOnPath id ->
    Printf.sprintf
      "@linear binding '%s' must be used exactly once on every path, but one path does not use it"
      id.name
  | ErasedVariableUsed id ->
    Printf.sprintf
      "@erased binding '%s' must not be used at runtime"
      id.name
  | QuantityMismatch (id, q, u) ->
    Printf.sprintf
      "quantity mismatch for '%s': declared %s but %s"
      id.name (canonical_quantity_name q) (usage_in_words u)

(* {1 Quantity environment} *)

(** Quantity environment: maps variable names to declared quantities and
    tracks observed usage counts.

    We key by [string] (variable name) rather than [Symbol.symbol_id] so
    that the environment is self-contained and does not require the symbol
    table to be in a particular state during analysis. *)
type env = {
  quantities : (string, quantity) Hashtbl.t;
    (** Declared quantity for each tracked variable. *)
  usages : (string, usage) Hashtbl.t;
    (** Current observed usage count for each tracked variable. *)
  dropped : (string, unit) Hashtbl.t;
    (** Variables that some path uses and another path leaves unused. Only
        a @linear binding is rejected for it, by [check_binding] (#858). *)
  errors : (quantity_error * Span.t) list ref;
    (** Quantity errors accumulated by nested constructs (lambda params).
        [infer_usage_expr] returns [unit], so nested violations are
        pushed here and drained at the end of [check_function_quantities]. *)
  readers : bool list NameMap.t;
    (** Ref parameter positions of visible, body-checked top-level functions.
        A local binder hides a certificate only within its lexical scope. *)
}

(* ============================================================================
   Cmd linearity — type-annotation-based quantity inference (Stage 11)
   ============================================================================ *)

(** [is_cmd_type te] — true when [te] is an application of the built-in
    [Cmd] type constructor (e.g. [Cmd Msg], [Cmd Int]).

    The [Cmd] type is intrinsically linear: every let-binding whose declared
    type annotation is [Cmd _] is automatically treated as QOne (linear) by
    the quantity checker.  This means the programmer does not need to write
    [@linear] explicitly — the type annotation is sufficient.

    Note: this only matches AST-level type annotations supplied by the
    programmer.  Bindings without a type annotation (e.g. [let cmd = cmd_none])
    get QOmega as usual.  For full intrinsic linearity without annotation, a
    post-typecheck elaboration pass would be needed (deferred). *)
let is_cmd_type (te : type_expr) : bool =
  match te with
  | TyApp ({ name = "Cmd"; _ }, _) -> true
  | _ -> false

(** Infer the quantity of a let-binding from its optional type annotation.

    Returns [QOne] if the annotation is [Cmd _]; [QOmega] otherwise.
    Explicit [el_quantity] / [sl_quantity] annotations always take precedence
    (handled at call sites by checking [Option.value] first). *)
let quantity_of_ty_annotation (te_opt : type_expr option) : quantity =
  match te_opt with
  | Some te when is_cmd_type te -> QOne
  | _ -> QOmega

(** Create a fresh quantity environment. *)
let create_env ?(readers = NameMap.empty) () : env =
  {
    quantities = Hashtbl.create 16;
    usages = Hashtbl.create 16;
    dropped = Hashtbl.create 4;
    errors = ref [];
    readers;
  }

(** Declare a variable with its quantity annotation in the environment.

    Resets the usage counter to [UZero]. *)
let env_declare (env : env) (name : string) (q : quantity) : unit =
  Hashtbl.replace env.quantities name q;
  Hashtbl.replace env.usages name UZero;
  Hashtbl.remove env.dropped name

(** Record one use of a variable.

    Increments the usage counter: UZero -> UOne -> UMany. *)
let env_use (env : env) (name : string) : unit =
  match Hashtbl.find_opt env.usages name with
  | Some UZero -> Hashtbl.replace env.usages name UOne
  | Some UOne -> Hashtbl.replace env.usages name UMany
  | Some UMany -> ()  (* Already saturated *)
  | None -> ()  (* Not a tracked variable (e.g. free/global) *)

(** [check_program_quantities] records these positions for top-level functions
    with checked bodies. The borrow checker enforces read-only access (#888).
    An extern's read-only contract is assumed and supplies no certificate. *)
let is_ref_mode_param (p : param) : bool =
  match p.p_ownership with
  | Some Ref -> true
  | Some _ -> false
  | None -> (match p.p_ty with TyRef _ -> true | _ -> false)

let shadow_readers env names =
  { env with readers = List.fold_left (fun m n -> NameMap.remove n m) env.readers names }

let bind_pattern env pat = shadow_readers env (pattern_binders pat)

(** Snapshot the current usage state — used before analysing branches. *)
let env_snapshot (env : env) : (string, usage) Hashtbl.t =
  Hashtbl.copy env.usages

(** Restore a previously snapshotted usage state. *)
let env_restore (env : env) (snapshot : (string, usage) Hashtbl.t) : unit =
  Hashtbl.reset env.usages;
  Hashtbl.iter (Hashtbl.replace env.usages) snapshot

(** Usage of [name] in a snapshot; a variable absent from it is unused. *)
let usage_in (snapshot : (string, usage) Hashtbl.t) (name : string) : usage =
  Hashtbl.find_opt snapshot name |> Option.value ~default:UZero

(** One way through a branching construct. A path that [leaves] ends in a
    [return], so the code after the construct never runs on it. *)
type path = { usages_after : (string, usage) Hashtbl.t; leaves : bool }

(** Make the usage state after a branching construct, from the state after
    each of its paths.

    The count is the upper bound over the paths, which is the at-most-once half
    of [@linear]. The at-least-once half needs the lower bound: a variable that
    one path uses and another does not is recorded in [env.dropped] (#858).

    A path that leaves does not reach the code after the construct. Only a
    count that is already too high is kept from it; what it left unused was
    recorded at its [return]. *)
let env_merge_paths (env : env) (paths : path list) : unit =
  let reaching = List.filter (fun p -> not p.leaves) paths in
  let live = if reaching = [] then paths else reaching in
  let names = Hashtbl.create 16 in
  List.iter (fun p ->
    Hashtbl.iter (fun name _ -> Hashtbl.replace names name ()) p.usages_after
  ) paths;
  Hashtbl.reset env.usages;
  Hashtbl.iter (fun name () ->
    let on_live = List.map (fun p -> usage_in p.usages_after name) live in
    let upper = List.fold_left join_usage UZero on_live in
    if upper <> UZero && List.mem UZero on_live then
      Hashtbl.replace env.dropped name ();
    let too_many =
      List.exists (fun p -> usage_in p.usages_after name = UMany) paths in
    Hashtbl.replace env.usages name (if too_many then UMany else upper)
  ) names

(** Add what the walk since [before] used, scaled by [q]. *)
let env_scale_since (env : env) (before : (string, usage) Hashtbl.t)
    (q : quantity) : unit =
  let after = env_snapshot env in
  env_restore env before;
  Hashtbl.iter (fun name after_u ->
    let before_u = usage_in before name in
    let delta = if equal_usage before_u after_u then UZero else after_u in
    Hashtbl.replace env.usages name (add_usage before_u (scale_usage q delta))
  ) after

(** Whether evaluating [e] always ends in a [return]. Syntactic, and [false]
    when unsure. *)
let rec always_returns (e : expr) : bool =
  match e with
  | ExprReturn _ -> true
  | ExprSpan (e, _) -> always_returns e
  | ExprBlock blk -> block_always_returns blk
  | ExprIf { ei_then; ei_else = Some els; _ } ->
    always_returns ei_then && always_returns els
  | ExprMatch { em_arms = (_ :: _ as arms); _ } ->
    List.for_all (fun arm -> always_returns arm.ma_body) arms
  | _ -> false

and block_always_returns (blk : block) : bool =
  List.exists (function StmtExpr e -> always_returns e | _ -> false)
    blk.blk_stmts
  || (match blk.blk_expr with Some e -> always_returns e | None -> false)

(* {1 check_quantity — per-variable compatibility} *)

(** Check that a single variable's actual usage is compatible with its
    declared quantity.

    - quantity 0: must be used 0 times (erased).
    - quantity 1: must be used exactly 1 time (linear).
    - quantity omega: can be used any number of times (unrestricted). *)
let check_quantity (id : ident) (declared : quantity) (actual : usage)
    : unit result =
  match (declared, actual) with
  (* Erased: must not be used *)
  | (QZero, UZero) -> Ok ()
  | (QZero, _) -> Error (ErasedVariableUsed id, id.span)
  (* Linear: must be used exactly once *)
  | (QOne, UOne) -> Ok ()
  | (QOne, UZero) -> Error (LinearVariableUnused id, id.span)
  | (QOne, UMany) -> Error (LinearVariableUsedMultiple id, id.span)
  (* Unrestricted: any usage is fine *)
  | (QOmega, _) -> Ok ()

(** [check_quantity], plus the path rule for a linear binding: used exactly
    once on every path, not only on the path that uses it most (#858). *)
let check_binding (env : env) (id : ident) (declared : quantity) (actual : usage)
    : unit result =
  match check_quantity id declared actual with
  | Ok () when declared = QOne && Hashtbl.mem env.dropped id.name ->
    Error (LinearVariableUnusedOnPath id, id.span)
  | r -> r

(* {1 infer_usage — expression/statement walker} *)

(** Walk an expression and record variable usages in the environment.

    This is a recursive descent that mirrors the AST structure.
    Branching constructs walk each path from the same state and merge the
    results with [env_merge_paths]. A construct that may run any number of
    times (a loop, a lambda, an operation handler) scales its usage by
    omega. *)
let rec infer_usage_expr (env : env) (expr : expr) : unit =
  match expr with
  | ExprVar id ->
    env_use env id.name

  | ExprLit _ -> ()

  | ExprApp (func, args) ->
    infer_usage_expr env func;
    (* Grade 0 for a bare variable passed to a certified [ref]-mode
       parameter: the callee only reads it, so
       `peek(q); consume(q)` uses a `@linear q` once (#884 p05/p06).
       Liveness (no read after the move) is the borrow checker's, which
       runs first and rejects `consume(q); peek(q)`. *)
    let rec peel = function ExprSpan (e, _) -> peel e | e -> e in
    let ref_flags =
      match peel func with
      | ExprVar f -> NameMap.find_opt f.name env.readers
      | _ -> None
    in
    List.iteri (fun i arg ->
      let graded_zero =
        match ref_flags, peel arg with
        | Some flags, ExprVar id when Hashtbl.find_opt env.quantities id.name <> Some QZero ->
          (match List.nth_opt flags i with Some true -> true | _ -> false)
        | _ -> false
      in
      if not graded_zero then infer_usage_expr env arg) args

  | ExprLambda lam ->
    (* A lambda may be called zero or many times, so any outer variable
       it captures is effectively used QOmega times.  We implement this
       by walking the body in a temporary copy of the env (shadowing the
       lambda's own params), computing the per-variable delta, and then
       merging those deltas back scaled by QOmega.

       Consequence: a lambda that captures an @linear variable raises
       LinearVariableUsedMultiple, because scale_usage QOmega UOne = UMany.
       This closes BUG-004.

       Additionally: lambda params with explicit quantity annotations are
       declared in the env so env_use tracks them, and their usage is
       verified against their declared quantity after the body walk.
       Violations are pushed to env.errors (since infer_usage_expr is unit)
       and drained by check_function_quantities at the top level. *)
    let param_names =
      List.map (fun (p : param) -> p.p_name.name) lam.elam_params
    in
    let before_snapshot = env_snapshot env in
    (* Save any quantity entries that the param names may shadow, so we
       can restore them after the lambda body is analysed. *)
    let old_quantities = List.map (fun name ->
      (name, Hashtbl.find_opt env.quantities name)
    ) param_names in
    (* Declare each lambda param in the env so env_use can track it.
       Annotated params get their declared quantity; unannotated params
       get QOmega (unrestricted — no constraint to verify). *)
    List.iter (fun (p : param) ->
      let q = Option.value p.p_quantity ~default:QOmega in
      env_declare env p.p_name.name q
    ) lam.elam_params;
    (* A `return` in the body leaves the lambda, not the function around it. *)
    let dropped_outside = Hashtbl.copy env.dropped in
    infer_usage_expr (shadow_readers env param_names) lam.elam_body;
    let after_snapshot = env_snapshot env in
    (* Check annotated params against their declared quantities.
       Only params with an explicit annotation are verified — unannotated
       params default to QOmega which accepts any usage count. *)
    List.iter (fun (p : param) ->
      match p.p_quantity with
      | None -> ()
      | Some declared_q ->
        let actual =
          Hashtbl.find_opt after_snapshot p.p_name.name
          |> Option.value ~default:UZero
        in
        (match check_binding env p.p_name declared_q actual with
         | Ok () -> ()
         | Error e -> env.errors := e :: !(env.errors))
    ) lam.elam_params;
    Hashtbl.reset env.dropped;
    Hashtbl.iter (Hashtbl.replace env.dropped) dropped_outside;
    (* Restore outer env, then re-apply QOmega-scaled deltas for captured
       outer variables only (exclude lambda params). *)
    env_restore env before_snapshot;
    (* Restore quantity entries that lambda params may have shadowed. *)
    List.iter (fun (name, old_q) ->
      match old_q with
      | Some q -> Hashtbl.replace env.quantities name q
      | None   -> Hashtbl.remove  env.quantities name
    ) old_quantities;
    Hashtbl.iter (fun name after_u ->
      if List.mem name param_names then ()
      else begin
        let before_u =
          Hashtbl.find_opt before_snapshot name |> Option.value ~default:UZero
        in
        let delta =
          if equal_usage before_u after_u then UZero
          else after_u
        in
        (* Any use inside a lambda body counts as potentially-unbounded. *)
        let scaled = scale_usage QOmega delta in
        let merged = add_usage before_u scaled in
        Hashtbl.replace env.usages name merged
      end
    ) after_snapshot

  | ExprLet lb ->
    (* ADR-002 / ADR-007: Let value context is scaled by the binder's
       quantity. Concretely:
         q·Γ₁ ⊢ e1 : A    (Γ₂, x:^q A) ⊢ e2 : B
         ─────────────────────────────────────
              q·Γ₁ + Γ₂ ⊢ let x :^q = e1 in e2 : B
       For the usage analysis we implement this as: snapshot the env,
       walk e1 (which records usages into the live env), compute the
       per-variable delta added by walking e1, scale each delta entry
       by q, restore the snapshot, and re-apply the scaled deltas as
       additions. Then walk e2 normally.

       Stage 11: if no explicit quantity annotation is given but the type
       annotation is [Cmd _], infer QOne automatically (intrinsic linearity). *)
    let q = match lb.el_quantity with
      | Some q -> q
      | None   -> quantity_of_ty_annotation lb.el_ty
    in
    let before = env_snapshot env in
    infer_usage_expr env lb.el_value;
    env_scale_since env before q;
    Option.iter (infer_usage_expr (bind_pattern env lb.el_pat)) lb.el_body

  | ExprIf ei ->
    (* Condition is always evaluated *)
    infer_usage_expr env ei.ei_cond;
    let before = env_snapshot env in
    let then_path = walk_path env before ei.ei_then in
    let else_path = match ei.ei_else with
      | Some e -> walk_path env before e
      | None -> { usages_after = before; leaves = false }
    in
    env_merge_paths env [then_path; else_path]

  | ExprMatch em ->
    infer_usage_expr env em.em_scrutinee;
    if em.em_arms <> [] then
      env_merge_paths env (walk_arms env em.em_arms)

  | ExprTuple exprs ->
    List.iter (infer_usage_expr env) exprs

  | ExprArray exprs ->
    List.iter (infer_usage_expr env) exprs

  | ExprRecord er ->
    List.iter (fun (_id, e_opt) ->
      Option.iter (infer_usage_expr env) e_opt
    ) er.er_fields;
    Option.iter (infer_usage_expr env) er.er_spread

  | ExprField (e, _) ->
    infer_usage_expr env e

  | ExprTupleIndex (e, _) ->
    infer_usage_expr env e

  | ExprIndex (arr, idx) ->
    infer_usage_expr env arr;
    infer_usage_expr env idx

  | ExprRowRestrict (e, _) ->
    infer_usage_expr env e

  | ExprBlock blk ->
    infer_usage_block env blk

  | ExprBinary (left, (OpAnd | OpOr), right) ->
    (* The right operand runs only if the left one does not decide. *)
    infer_usage_expr env left;
    let skipped = env_snapshot env in
    let evaluated = walk_path env skipped right in
    env_merge_paths env [{ usages_after = skipped; leaves = false }; evaluated]

  | ExprBinary (left, _, right) ->
    infer_usage_expr env left;
    infer_usage_expr env right

  | ExprUnary (_, e) ->
    infer_usage_expr env e

  | ExprHandle eh ->
    infer_usage_expr env eh.eh_body;
    List.iter (fun arm ->
      match arm with
      | HandlerReturn (pat, body) -> infer_usage_expr (bind_pattern env pat) body
      | HandlerOp (_op, pats, body) ->
        (* An operation may be performed any number of times. *)
        let before = env_snapshot env in
        infer_usage_expr (List.fold_left bind_pattern env pats) body;
        env_scale_since env before QOmega
    ) eh.eh_handlers

  | ExprResume e_opt ->
    Option.iter (infer_usage_expr env) e_opt

  | ExprReturn e_opt ->
    Option.iter (infer_usage_expr env) e_opt;
    (* The path ends here: what it has not used yet, it never will. *)
    Hashtbl.iter (fun name u ->
      if u = UZero then Hashtbl.replace env.dropped name ()
    ) env.usages

  | ExprBreak _ | ExprContinue _ -> ()

  | ExprTry et ->
    infer_usage_block env et.et_body;
    Option.iter (fun arms ->
      (* Either nothing was thrown, or one catch arm runs after the body. *)
      let not_thrown = { usages_after = env_snapshot env;
                         leaves = block_always_returns et.et_body } in
      env_merge_paths env (not_thrown :: walk_arms env arms)
    ) et.et_catch;
    Option.iter (infer_usage_block env) et.et_finally

  | ExprUnsafe ops ->
    List.iter (fun op ->
      match op with
      | UnsafeRead e -> infer_usage_expr env e
      | UnsafeWrite (e1, e2) ->
        infer_usage_expr env e1;
        infer_usage_expr env e2
      | UnsafeOffset (e1, e2) ->
        infer_usage_expr env e1;
        infer_usage_expr env e2
      | UnsafeTransmute (_, _, e) -> infer_usage_expr env e
      | UnsafeForget e -> infer_usage_expr env e
    ) ops

  | ExprVariant _ -> ()

  | ExprSpan (e, _) ->
    infer_usage_expr env e

(** Walk [e] from the state [before]; the live state afterwards is
    unspecified until [env_merge_paths]. *)
and walk_path (env : env) (before : (string, usage) Hashtbl.t) (e : expr) : path =
  env_restore env before;
  infer_usage_expr env e;
  { usages_after = env_snapshot env; leaves = always_returns e }

(** Walk the arms of a [match] or [catch], each as one path. A guard that
    fails falls through, so what it used is already used in the later arms. A
    name the arm's pattern binds hides the outer one: its uses are not the
    outer variable's. *)
and walk_arms (env : env) (arms : match_arm list) : path list =
  let entry = ref (env_snapshot env) in
  List.map (fun (arm : match_arm) ->
    let before = !entry in
    let arm_env = bind_pattern env arm.ma_pat in
    let hide_bound () =
      List.iter (fun name ->
        match Hashtbl.find_opt before name with
        | Some u -> Hashtbl.replace env.usages name u
        | None -> Hashtbl.remove env.usages name
      ) (pattern_binders arm.ma_pat)
    in
    env_restore env before;
    Option.iter (fun guard ->
      infer_usage_expr arm_env guard;
      hide_bound ();
      (* The guard ran and failed, or the pattern did not match. *)
      let failed = env_snapshot env in
      let not_tried = match arm.ma_pat with
        | (PatVar _ | PatBind (_, _)) | PatWildcard _ -> []
        | _ -> [{ usages_after = before; leaves = false }]
      in
      env_merge_paths env ({ usages_after = failed; leaves = false } :: not_tried);
      entry := env_snapshot env;
      env_restore env failed
    ) arm.ma_guard;
    infer_usage_expr arm_env arm.ma_body;
    hide_bound ();
    { usages_after = env_snapshot env; leaves = always_returns arm.ma_body }
  ) arms

(** Walk a block and record variable usages. *)
and infer_usage_block (env : env) (blk : block) : unit =
  (* Collect local variables whose quantity must be checked at block end.
     For each [StmtLet] whose type annotation infers QOne (i.e. [Cmd _] types),
     we declare the bound variable in the env BEFORE processing the statement so
     that subsequent uses within the block are tracked via [env_use]. *)
  let local_linear_vars = ref [] in
  let env = List.fold_left (fun env stmt ->
    (match stmt with
    | StmtLet sl ->
      let q = match sl.sl_quantity with
        | Some q -> q
        | None   -> quantity_of_ty_annotation sl.sl_ty
      in
      if q = QOne then
        (match sl.sl_pat with
        | (PatVar id | PatBind (_, id)) ->
          env_declare env id.name QOne;
          local_linear_vars := id :: !local_linear_vars
        | _ -> ())
    | _ -> ());
    infer_usage_stmt env stmt;
    match stmt with
    | StmtLet sl -> bind_pattern env sl.sl_pat
    | _ -> env
  ) env blk.blk_stmts in
  Option.iter (infer_usage_expr env) blk.blk_expr;
  (* Check that each local linear variable was used exactly once.
     Errors are pushed to env.errors for the caller to drain. *)
  List.iter (fun id ->
    let actual =
      Hashtbl.find_opt env.usages id.name |> Option.value ~default:UZero
    in
    match check_binding env id QOne actual with
    | Ok () -> ()
    | Error e -> env.errors := e :: !(env.errors)
  ) !local_linear_vars

(** Walk a statement and record variable usages. *)
and infer_usage_stmt (env : env) (stmt : stmt) : unit =
  match stmt with
  | StmtLet sl ->
    (* Same scaling treatment as ExprLet — see ADR-002 commentary
       there. The statement form has no body to walk afterward;
       subsequent statements in the enclosing block are walked
       independently by infer_usage_block.
       Stage 11: infer QOne from [Cmd _] type annotation when no explicit
       quantity is given (same rule as ExprLet). *)
    let q = match sl.sl_quantity with
      | Some q -> q
      | None   -> quantity_of_ty_annotation sl.sl_ty
    in
    let before = env_snapshot env in
    infer_usage_expr env sl.sl_value;
    env_scale_since env before q
  | StmtExpr e ->
    infer_usage_expr env e
  | StmtAssign (lhs, _, rhs) ->
    infer_usage_expr env lhs;
    infer_usage_expr env rhs
  | StmtWhile (cond, body) ->
    (* The condition and the body run any number of times (#858). *)
    let before = env_snapshot env in
    infer_usage_expr env cond;
    infer_usage_block env body;
    env_scale_since env before QOmega
  | StmtFor (pat, iter, body) ->
    infer_usage_expr env iter;
    let before = env_snapshot env in
    infer_usage_block (bind_pattern env pat) body;
    (* The loop variable hides an outer binding of the same name. *)
    List.iter (fun name ->
      match Hashtbl.find_opt before name with
      | Some u -> Hashtbl.replace env.usages name u
      | None -> Hashtbl.remove env.usages name
    ) (pattern_binders pat);
    env_scale_since env before QOmega

(* {1 check_function_quantities — top-level entry point} *)

(** Check that all quantity-annotated parameters in a function declaration
    are used the correct number of times.

    This is the primary integration point called after type checking.
    It:
    1. Creates a fresh quantity environment.
    2. Declares each parameter with its quantity (defaulting to omega).
    3. Walks the function body to count usages.
    4. Checks each annotated parameter's usage against its declared quantity.

    Returns [Ok ()] if all quantities are satisfied, or
    [Error (err, span)] for the first violation found. *)
let check_function_quantities ?(readers = NameMap.empty) (fd : fn_decl) : unit result =
  let env = shadow_readers (create_env ~readers ())
      (List.map (fun (p : param) -> p.p_name.name) fd.fd_params) in
  (* Step 1: declare parameter quantities *)
  List.iter (fun (param : param) ->
    let q = Option.value param.p_quantity ~default:QOmega in
    env_declare env param.p_name.name q
  ) fd.fd_params;
  (* Step 2: walk function body to infer usages *)
  begin match fd.fd_body with
  | FnBlock blk -> infer_usage_block env blk
  | FnExpr e -> infer_usage_expr env e
  | FnExtern -> ()  (* No body to inspect *)
  end;
  (* Step 3: check each top-level parameter *)
  let param_result =
    List.fold_left (fun acc (param : param) ->
      match acc with
      | Error _ -> acc  (* Stop at first error *)
      | Ok () ->
        let declared = Option.value param.p_quantity ~default:QOmega in
        let actual =
          Hashtbl.find_opt env.usages param.p_name.name
          |> Option.value ~default:UZero
        in
        check_binding env param.p_name declared actual
    ) (Ok ()) fd.fd_params
  in
  (* Step 4: drain errors accumulated by nested lambda param checks.
     infer_usage_expr is unit, so nested violations are pushed to
     env.errors during the body walk above. Report the first one. *)
  match param_result with
  | Error _ -> param_result
  | Ok () ->
    match !(env.errors) with
    | [] -> Ok ()
    | (err, span) :: _ -> Error (err, span)

(** Check quantities for all functions in a program.

    Iterates over all top-level function declarations and checks each one.
    Returns [Ok ()] if all pass, or the first error found. *)
let check_program_quantities (program : program) : unit result =
  let readers = List.fold_left (fun readers decl -> match decl with
    | TopFn fd ->
      (match fd.fd_body with
       | FnBlock _ | FnExpr _ ->
         NameMap.add fd.fd_name.name (List.map is_ref_mode_param fd.fd_params) readers
       | FnExtern -> readers)
    | _ -> readers) NameMap.empty program.prog_decls in
  List.fold_left (fun acc decl ->
    match acc with
    | Error _ -> acc
    | Ok () ->
      match decl with
      | TopFn fd -> check_function_quantities ~readers fd
      | _ -> Ok ()
  ) (Ok ()) program.prog_decls

(* {1 Backward compatibility aliases}

   These maintain the old API surface while the codebase transitions
   to the new function names. *)

(** @deprecated Use {!check_function_quantities} instead. *)
let check_function (_symbols : Symbol.t) (fd : fn_decl) : unit result =
  check_function_quantities fd

(** @deprecated Use {!check_program_quantities} instead. *)
let check_program (_symbols : Symbol.t) (program : program) : unit result =
  check_program_quantities program
