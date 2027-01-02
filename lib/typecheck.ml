(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2024-2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** Bidirectional type checker for AffineScript.

    Implements a Hindley-Milner-style type checker with bidirectional
    mode switching (synth/check), let-polymorphism via levels, and
    integration with the unification engine ({!Unify}).

    Design:
    - [synth]: infer a type for an expression (mode ⇒)
    - [check]: verify an expression against an expected type (mode ⇐)
    - At application sites we synth the function and check the argument
    - At let-bindings we generalize to produce polymorphic schemes
    - Effect annotations are unified alongside types

    Limitations (Phase 1):
    - Quantity checking is a separate pass (see {!Quantity})
    - Refinement types are checked structurally, not via SMT
    - Trait resolution uses name matching (see {!Trait})
    - Effect inference is basic: we unify declared effects
*)

open Types
open Ast

let string_of_binary_op = function
  | OpAdd -> "+"
  | OpSub -> "-"
  | OpMul -> "*"
  | OpDiv -> "/"
  | OpMod -> "%"
  | OpEq -> "=="
  | OpNe -> "!="
  | OpLt -> "<"
  | OpLe -> "<="
  | OpGt -> ">"
  | OpGe -> ">="
  | OpAnd -> "&&"
  | OpOr -> "||"
  | OpBitAnd -> "&"
  | OpBitOr -> "|"
  | OpBitXor -> "^"
  | OpShl -> "<<"
  | OpShr -> ">>"
  | OpConcat -> "++"

let rec expr_summary (expr : expr) : string =
  match expr with
  | ExprVar id -> id.name
  | ExprLit (LitBool (b, _)) -> string_of_bool b
  | ExprLit (LitInt (i, _)) -> string_of_int i
  | ExprLit (LitFloat (f, _)) -> string_of_float f
  | ExprLit (LitChar (c, _)) -> Printf.sprintf "%c" c
  | ExprLit (LitString (s, _)) -> Printf.sprintf "\"%s\"" s
  | ExprLit (LitUnit _) -> "()"
  | ExprBinary (l, op, r) ->
    Printf.sprintf "(%s %s %s)" (expr_summary l) (string_of_binary_op op) (expr_summary r)
  | ExprUnary (_, inner) -> expr_summary inner
  | ExprApp (f, args) ->
    let fdesc = expr_summary f in
    let argsdesc = match args with
      | [] -> ""
      | hd :: _ -> expr_summary hd
    in
    Printf.sprintf "%s(%s...)" fdesc argsdesc
  | ExprField (e, id) ->
    Printf.sprintf "%s.%s" (expr_summary e) id.name
  | ExprTuple _ -> "<tuple>"
  | ExprRecord _ -> "<record>"
  | ExprBlock _ -> "{...}"
  | ExprIf _ -> "if(...)"
  | ExprLet _ -> "let(...)"
  | ExprMatch _ -> "match(...)"
  | ExprRowRestrict _ -> "row_restrict"
  | ExprTupleIndex _ -> "tuple_index"
  | ExprIndex _ -> "index"
  | ExprArray _ -> "array"
  | ExprReturn _ -> "return"
  | ExprBreak _ -> "break"
  | ExprContinue _ -> "continue"
  | ExprTry _ -> "try"
  | ExprHandle _ -> "handle"
  | ExprResume _ -> "resume"
  | ExprUnsafe _ -> "unsafe"
  | ExprVariant (id, _) -> id.name
  | ExprSpan (inner, _) -> expr_summary inner
  | _ -> "<expr>"

(** {1 Errors} *)

(** Type checking error *)
type type_error =
  | UnboundVariable of string
  | NotCopy of ty
      (** A1: a `where T: Copy` parameter was instantiated with a type that
          is not Copy (it would be duplicated). *)
  | TypeMismatch of { expected : ty; got : ty }
  | OccursCheck of string * ty
  | NotImplemented of string
  | ArityMismatch of { name : string; expected : int; got : int }
  | NotAFunction of ty
  | FieldNotFound of { field : string; record_ty : ty }
  | TupleIndexOutOfBounds of { index : int; length : int }
  | DuplicateField of string
  | UnificationError of Unify.unify_error
  | PatternTypeMismatch of string
  | BranchTypeMismatch of { then_ty : ty; else_ty : ty }
  | QuantityError of Quantity.quantity_error * Span.t
      (** QTT quantity violation detected after type checking. *)
  | UnknownEffect of string
      (** Effect name not in the v1 registry, not a legacy alias, and
          not a user-declared effect (issue #59). *)
  | EffectNotDeclared of { inferred : string; declared : string }
      (** The function body performs an effect (v1: `Partial`, from a
          catch-less `try` / the `?` desugar) that is absent from the
          function's explicitly declared effect row (issue #59). Only
          raised when a row is declared; an undeclared row stays
          permissive under tracking-only v1. *)
  | UnknownModule of string
      (** A module-qualified type/effect reference (`Mod.T` / `Mod::E`)
          named a module qualifier not introduced by any `use` in the
          current program (ADR-014, #228). Symmetric to the value-path
          resolution check done by #178. *)
  | NotInLoop of string
      (** `break` / `continue` used outside any enclosing loop body
          (issue #459). The string carries the keyword name for the
          error message. *)
  | TraitCoherenceError of string
      (** Two impls of the same trait have overlapping (unifiable) self
          types, so method resolution would be ambiguous (#559). The string
          is the human-readable overlap description. *)
  | Located of type_error * Span.t
      (** An error with the source location it was found at. Phase B of
          the span threading (json_output.ml): renderers print the
          location, then the inner error. Raised first at calls
          ([NotAFunction]); other errors gain it as their sites learn a
          span. *)

(* Known exports of stdlib/prelude.affine. Mirrors the same list in
   lib/face.ml — when an UnboundVariable fires at type-check time with
   one of these names, the formatter suggests `use prelude::{...}`.
   Same discoverability fix as the resolver path; the typechecker has
   its own miss path (e.g. match arms reference unbound constructors
   that the resolver missed). Keep in sync with stdlib/prelude.affine. *)
let prelude_exports = [
  "Option"; "Result";
  "Some"; "None"; "Ok"; "Err";
  "map"; "filter"; "fold"; "contains";
  "sum"; "product"; "min"; "max"; "clamp";
  "not"; "all"; "any"; "range"; "repeat";
]

let prelude_hint (name : string) : string =
  if List.mem name prelude_exports then
    Printf.sprintf "\n  hint: `%s` is defined in `stdlib/prelude.affine` — add `use prelude::{%s};` (or `use prelude::*;`) at the top of the file."
      name name
  else ""

(** Format a type error for human consumption. *)
let rec show_type_error = function
  | Located (e, span) ->
    Format.asprintf "%a: %s" Span.pp_short span (show_type_error e)
  | NotCopy ty ->
    Printf.sprintf
      "Type %s is not Copy, but a `where T: Copy` parameter requires it (the \
       value would be duplicated). Copy: scalars, records and enums of Copy \
       fields, `extern type X: copy`."
      (ty_to_string ty)
  | UnboundVariable v -> "Unbound variable: " ^ v ^ prelude_hint v
  | TypeMismatch { expected; got } ->
    Printf.sprintf "Type mismatch: expected %s, got %s"
      (ty_to_string expected) (ty_to_string got)
  | OccursCheck (v, ty) ->
    Printf.sprintf "Occurs check: %s in %s" v (ty_to_string ty)
  | NotImplemented msg -> "Not implemented: " ^ msg
  | ArityMismatch { name; expected; got } ->
    Printf.sprintf "Function %s expects %d arguments, got %d" name expected got
  | NotAFunction ty ->
    Printf.sprintf "Expected a function type, got %s" (ty_to_string ty)
  | FieldNotFound { field; record_ty } ->
    Printf.sprintf "Field '%s' not found in type %s" field (ty_to_string record_ty)
  | TupleIndexOutOfBounds { index; length } ->
    Printf.sprintf "Tuple index %d out of bounds (tuple has %d elements)" index length
  | DuplicateField f ->
    Printf.sprintf "Duplicate field: %s" f
  | UnificationError ue ->
    Printf.sprintf "Unification error: %s" (Unify.show_unify_error ue)
  | PatternTypeMismatch msg ->
    Printf.sprintf "Pattern type mismatch: %s" msg
  | BranchTypeMismatch { then_ty; else_ty } ->
    Printf.sprintf "Branch type mismatch: then-branch has type %s, else-branch has type %s"
      (ty_to_string then_ty) (ty_to_string else_ty)
  | QuantityError (qerr, _span) ->
    Printf.sprintf "Quantity error: %s" (Quantity.format_quantity_error qerr)
  | UnknownEffect name ->
    Printf.sprintf
      "Unknown effect '%s'. Use a v1 effect (%s), a reserved name (%s), \
       or declare it with `effect %s;`."
      name
      (String.concat ", " Effect.v1_effects)
      (String.concat ", " Effect.reserved_effects)
      name
  | EffectNotDeclared { inferred; declared } ->
    Printf.sprintf
      "Effect mismatch (issue #59): the function body performs %s but its \
       declared effect row is /{%s}. A catch-less `try` / the `?` operator \
       performs `Partial` — add it to the row, e.g. /{%s}."
      inferred declared
      (if declared = "" then "Partial" else declared ^ ", Partial")
  | UnknownModule m ->
    Printf.sprintf
      "Unknown module '%s' in qualified type/effect reference (ADR-014, #228). \
       Add `use %s;` to bring the module into scope, or `use %s::{Item};` to \
       import items unqualified."
      m m m
  | NotInLoop kw ->
    Printf.sprintf
      "`%s` used outside a loop body (#459). `break` and `continue` must be \
       lexically enclosed by a `while` or `for` loop."
      kw
  | TraitCoherenceError msg ->
    Printf.sprintf
      "Trait coherence violation (#559): %s. Two implementations whose self \
       types can unify would make method resolution ambiguous; remove or \
       narrow one of the overlapping impls."
      msg

let format_type_error = show_type_error

(** Where an expression starts, when the AST knows: identifiers and
    literals carry spans; compound expressions take the span of their
    first spanned part. [None] when nothing in it is spanned. *)
let rec expr_start_span (e : expr) : Span.t option =
  let known s = if s = Span.dummy then None else Some s in
  match e with
  | ExprSpan (_, s) -> known s
  | ExprVar id -> known id.span
  | ExprLit (LitInt (_, s) | LitFloat (_, s) | LitBool (_, s)
            | LitChar (_, s) | LitString (_, s) | LitUnit s) -> known s
  | ExprIf { ei_cond; _ } -> expr_start_span ei_cond
  | ExprMatch { em_scrutinee; _ } -> expr_start_span em_scrutinee
  | ExprApp (f, _) | ExprField (f, _) | ExprTupleIndex (f, _)
  | ExprIndex (f, _) | ExprBinary (f, _, _) | ExprUnary (_, f) -> expr_start_span f
  | ExprTuple (f :: _) | ExprArray (f :: _) -> expr_start_span f
  | _ -> None

let rec strip_spans = function ExprSpan (e, _) -> strip_spans e | e -> e

(** ISO-1: the type of every [let x = y] whose right-hand side is a bare
    variable, keyed by that variable occurrence's span. The borrow checker
    has no types of its own; it reads this table to decide whether the
    [let] copies [y] (a Copy type) or moves it (anything else). Without it,
    [let b = a] of an owned non-Copy handle left both [a] and [b] usable,
    so [free(a); free(b)] was accepted. Stored as the inference type
    itself, so [repr] at borrow time sees the final substitution. Reset
    by [check_program]. *)
let let_var_rhs_types : (Span.t, ty) Hashtbl.t = Hashtbl.create 64

(** Option A (#880/#888 follow-up): the type of every variable occurrence and
    every field projection the type checker synthesised, keyed by the
    identifier's span (the parser records no other expression spans). The
    borrow checker's "consumes parameter i" summary and its by-value-argument
    and aggregate moves read it to tell a Copy value from a moved one. Reset
    by [check_program]. *)
let occurrence_types : (Span.t, ty) Hashtbl.t = Hashtbl.create 256

(** #880/#888 residual: the type of each variable a pattern binds, keyed by
    the binder's span, so the borrow checker can tell whether a `match` arm
    moves a non-Copy component out of its scrutinee. *)
let pattern_binder_types : (Span.t, ty) Hashtbl.t = Hashtbl.create 64
(** #900: the scheme each top-level function name is bound to, with its
    declared parameter count. A zero-argument call [f()] whose callee is still
    bound to that scheme (not shadowed by a local) calls the declared
    function, so it must declare no parameters: a declared [()] parameter is
    passed explicitly, [f(())]. Every later pass (borrow, interpreter,
    codegen) pairs arguments with the declared parameters. *)
let top_fn_arity : (string, scheme * int) Hashtbl.t = Hashtbl.create 64

let note_let_var_rhs (rhs : expr) (ty : ty) : unit =
  match strip_spans rhs with
  | ExprVar id -> Hashtbl.replace let_var_rhs_types id.span ty
  | _ -> ()

(** {1 Copy (owner ruling A1, 7 Dec 2026)}

    A value of a Copy type may be duplicated by a plain copy; anything else
    moves. Copy is:
    - the scalars [Int], [Float], [Bool], [Char], [Unit], [Never] (no new
      base types: [String] moves);
    - shared references [ref T] and functions;
    - tuples, closed records and enums whose components are all Copy
      (structural; a recursive type is not Copy: least fixpoint);
    - an [extern type X: copy] (an ASSUMED trusted-base contract: the host
      handle is a freely shareable reference, e.g. a DOM node);
    - inside a generic function, a type parameter bounded [where T: Copy].
    A call that instantiates a [where T: Copy] parameter records an
    obligation, checked by [check_program] once all types are known. *)

(** [extern type X: copy] names. *)
let copy_extern_types : (string, unit) Hashtbl.t = Hashtbl.create 16

(** Each enum's parameter tyvars and the types of all its constructors'
    fields, for structural Copy. *)
let copy_enum_defs : (string, Types.tyvar list * ty list) Hashtbl.t =
  Hashtbl.create 32

(** Type-parameter tyvars bounded [where T: Copy]. Tyvar ids are global, so
    the same id identifies the parameter inside the body and in the
    generalised scheme. *)
let copy_bounded_tyvars : (Types.tyvar, unit) Hashtbl.t = Types.copy_bounded_tyvars

(** Instantiations of [where T: Copy] parameters still to check, with the
    span of the variable occurrence that instantiated them. *)
let copy_obligations : (ty * Span.t) list ref = ref []

(** Span of the variable occurrence currently being instantiated. *)
let last_var_span : Span.t ref = ref Span.dummy

let rec is_copy_ty_in (seen : string list) (sub : (Types.tyvar * bool) list)
    (t : ty) : bool =
  match repr t with
  | TCon ("Int" | "Float" | "Bool" | "Char" | "Unit" | "Never") -> true
  | TTuple ts -> List.for_all (is_copy_ty_in seen sub) ts
  | TRef _ | TArrow _ -> true
  | TRecord row -> row_is_copy seen sub row
  | TVar r ->
    (match !r with
     | Unbound (v, _) ->
       (match List.assoc_opt v sub with
        | Some b -> b
        | None -> Hashtbl.mem copy_bounded_tyvars v)
     | Link t' -> is_copy_ty_in seen sub t')
  | TCon name -> Hashtbl.mem copy_extern_types name || enum_is_copy seen name []
  | TApp (TCon name, args) ->
    Hashtbl.mem copy_extern_types name
    || enum_is_copy seen name (List.map (is_copy_ty_in seen sub) args)
  | _ -> false

and row_is_copy seen sub (row : row) : bool =
  match repr_row row with
  | REmpty -> true
  | RExtend (_, t, rest) -> is_copy_ty_in seen sub t && row_is_copy seen sub rest
  | RVar _ -> false

and enum_is_copy seen (name : string) (arg_copies : bool list) : bool =
  if List.mem name seen then false
  else
    match Hashtbl.find_opt copy_enum_defs name with
    | Some (params, fields) when List.length params = List.length arg_copies ->
      let sub' = List.combine params arg_copies in
      List.for_all (is_copy_ty_in (name :: seen) sub') fields
    | _ -> false

(** Is a value of this (fully inferred) type duplicated by a plain copy
    without breaking ownership? See the Copy section above; everything that
    is not Copy moves, so a [let] of it is a move. *)
let is_copy_ty (t : ty) : bool = is_copy_ty_in [] [] t

(** [Some copy] when the type checker typed [let _ = <var at span>];
    [None] when it did not (the borrow checker was run without the type
    checker, e.g. a unit test that calls [Borrow.check_program] directly). *)
let let_var_rhs_is_copy (span : Span.t) : bool option =
  Option.map is_copy_ty (Hashtbl.find_opt let_var_rhs_types span)

(** #893: the monomorphic placeholder [check_program] binds for each function
    before checking bodies (for forward and mutual references), by name.
    [check_fn_decl] unifies it with the function's real scheme. *)
let forward_placeholders : (string, ty) Hashtbl.t = Hashtbl.create 32

(** The type the type checker inferred for a variable occurrence or field
    projection, keyed by the identifier's span; [None] when it did not
    type it. *)
let occurrence_ty (span : Span.t) : ty option =
  Option.map repr (Hashtbl.find_opt occurrence_types span)

(** [Some copy] for a variable occurrence or field projection the type
    checker typed, keyed by the identifier's span. *)
let occurrence_is_copy (span : Span.t) : bool option =
  Option.map is_copy_ty (Hashtbl.find_opt occurrence_types span)

(** [Some copy] for a variable bound by a pattern, keyed by the binder's span;
    [None] when the type checker did not type it. *)
let pattern_binder_is_copy (span : Span.t) : bool option =
  Option.map is_copy_ty (Hashtbl.find_opt pattern_binder_types span)

(** [Some copy] for the element type of an [Array[T]] variable occurrence. *)
let occurrence_elem_is_copy (span : Span.t) : bool option =
  match Option.map repr (Hashtbl.find_opt occurrence_types span) with
  | Some (TApp (TCon "Array", [t])) -> Some (is_copy_ty t)
  | _ -> None

(** The error for calling [callee] whose type [ty] is not a function,
    located at the callee's start when the AST knows it.

    (A [StatementContinued] variant used to name the #644 continuation
    rule here. Since #863 a statement `if`/`match` ends at its closing
    brace, so that rule is gone and the variant could only mislead.) *)
let not_a_function_error (callee : expr) (ty : ty) : type_error =
  let err = NotAFunction ty in
  match expr_start_span callee with
  | Some s -> Located (err, s)
  | None -> err

(** Raised by [lower_effect_expr] for an unknown effect name; caught at
    the [check_program] boundary and converted to [UnknownEffect]
    (lowering is not in the result monad). *)
exception Effect_validation_error of string

(** Raised by [strip_module_qualifier] when a qualified type/effect
    reference names a module that no `use` decl introduced; caught at
    [check_program] and converted to [UnknownModule]. Mirrors the
    [Effect_validation_error] exception/boundary pattern. *)
exception Module_resolution_error of string

(** {1 Context} *)

(** Type checking context.

    [level] tracks the current let-nesting depth for generalization.
    Variables bound at a deeper level than the current one can be
    generalized when we exit back to a shallower level. *)
type context = {
  var_types : (Symbol.symbol_id, scheme) Hashtbl.t;
  (** Symbol-ID-keyed type map — used by resolve.ml for imports *)
  name_types : (string, scheme) Hashtbl.t;
  (** Name-keyed type map — used by the type checker for lookups *)
  type_env : (string, ty) Hashtbl.t;
  (** Named type constructors → their definition types *)
  constructor_env : (string, ty) Hashtbl.t;
  (** Data constructors (enum variants) → their function types *)
  symbols : Symbol.t;
  mutable level : int;
  mutable current_eff : eff;
  (** The current effect context — unified with declared effects *)
  trait_registry : Trait.trait_registry;
  (** Trait registry — stores trait definitions and impls for dispatch *)
  declared_effects : (string, unit) Hashtbl.t;
  (** User-declared effect names (`effect <name>;`). Consulted by
      [lower_effect_expr] alongside the v1 registry (issue #59). *)
  call_effects : (int, eff) Hashtbl.t;
  (** ADR-016 / #234 S2b: per-call-site effect rows, keyed by the
      shared [Effect_sites] ordinal. Populated after a successful check
      pass; the value is the callee's declared effect row (EPure when
      the callee is not a statically-named function). Built here but
      NOT yet consulted by codegen — S3 threads & switches the WasmGC
      CPS boundary predicate onto it (the structural recogniser remains
      the sound table-miss fallback). *)
  module_quals : (string, unit) Hashtbl.t;
  (** ADR-014 / #228: set of module-name qualifiers introduced by
      [`use Mod;`] (ImportSimple) decls in the current program. Used by
      [lower_type_expr]/[lower_effect_expr] to strip a qualified
      `Mod::T` reference back to `T` when `Mod` is in scope, or raise
      [Module_resolution_error] when it isn't. Symmetric to the
      value-path lowering done by [Resolve.lower_qualified_value_paths]
      (#178). Populated at [check_program] entry from
      [prog.prog_imports]. *)
  type_arity : (string, int) Hashtbl.t;
  (** Number of type parameters of each user-declared parametric enum
      (`enum Html<M>` -> 1), so [infer_kind] gives it kind
      `Type -> ... -> Type` instead of treating every non-builtin type
      constructor as kind `Type` (which rejected `Html<Int>` in any
      signature with "Too many arguments for kind"). *)
  mutable in_loop : bool;
  (** #459: tracks whether the synth/check walker is currently inside
      a loop body. Set true on entry to a [StmtWhile]/[StmtFor] body,
      restored on exit. Read by [ExprBreak]/[ExprContinue] handlers to
      reject loop-control expressions outside of a loop with
      [NotInLoop]. *)
  mutable type_path : string;
  (** #929: the module path that qualifies this module's declared nominal
      types. Empty for the root program and the prelude; see
      [type_identity]. *)
}

type 'a result = ('a, type_error) Result.t

let ( let* ) = Result.bind

(** Lift a unification result into a type-checking result. *)
let unify_or_err (t1 : ty) (t2 : ty) : unit result =
  match Unify.unify t1 t2 with
  | Ok () -> Ok ()
  | Error ue -> Error (UnificationError ue)

let unify_eff_or_err (e1 : eff) (e2 : eff) : unit result =
  match Unify.unify_eff e1 e2 with
  | Ok () -> Ok ()
  | Error ue -> Error (UnificationError ue)

(** {1 Context management} *)

(** Create an empty typing context sharing [symbols], with fresh inference
    state and registries. Builtins are installed separately by
    [register_builtins]. *)
let create_context (symbols : Symbol.t) : context =
  {
    var_types = Hashtbl.create 128;
    name_types = Hashtbl.create 128;
    type_env = Hashtbl.create 64;
    constructor_env = Hashtbl.create 64;
    symbols;
    level = 0;
    current_eff = fresh_effvar 0;
    trait_registry = Trait.create_registry ();
    declared_effects = Hashtbl.create 16;
    call_effects = Hashtbl.create 64;
    module_quals = Hashtbl.create 4;
    type_arity = Hashtbl.create 16;
    in_loop = false;
    type_path = "";
  }

(** Type names the checker gives a meaning of its own: primitives and the
    builtin types that have no constructor a program could call. *)
let builtin_owned_type_names =
  [ "Int"; "Float"; "Bool"; "String"; "Char"; "Unit"; "Never"; "Array";
    "ScalarText"; "Cmd" ]

(** The identity of a nominal type (enum or extern type) [name] declared in
    the module being checked (#929). A type declared in a module is
    [path::name], so two modules' types never unify just because they share
    a name, and a program cannot build a value of another module's type by
    declaring a look-alike. The root program and the prelude keep bare
    names, which builtins such as [Option] and [Result] refer to; a root
    type that takes a builtin-owned name gets the [<root>] path, so it
    cannot stand in for the builtin (a root `enum Array<T> { Fake(Int) }`
    otherwise let an [Int] be indexed as an array). The keyword types
    ([Int], [String], [ScalarText], ...) cannot be declared at all. *)
let type_identity (ctx : context) (name : string) : string =
  if ctx.type_path <> "" then ctx.type_path ^ "::" ^ name
  else if List.mem name builtin_owned_type_names then "<root>::" ^ name
  else name

(** ADR-014 / #228. Strip a leading `Mod::` qualifier from a folded
    type/effect name. Returns the unqualified tail when `Mod` was
    introduced by a `use Mod;` decl; raises [Module_resolution_error]
    when the qualifier is unknown; passes the name through unchanged
    when not qualified. Only the first `::`-separated head is treated
    as a module qualifier — deeper segments (`A::B::T`) carry through
    unchanged so a nested module reference still errors symmetrically
    when its head isn't in scope. *)
let strip_module_qualifier (ctx : context) (name : string) : string =
  match String.index_opt name ':' with
  | None -> name
  | Some _ ->
    let parts = String.split_on_char ':' name
                |> List.filter (fun s -> s <> "") in
    (match parts with
     | head :: (_ :: _ as rest) ->
       if Hashtbl.mem ctx.module_quals head then
         String.concat "::" rest
       else
         raise (Module_resolution_error head)
     | _ -> name)

(** Enter a deeper let-level. *)
let enter_level (ctx : context) : unit =
  ctx.level <- ctx.level + 1

(** Exit a let-level. *)
let exit_level (ctx : context) : unit =
  ctx.level <- ctx.level - 1

(** Bind a variable to a monomorphic type (no generalization). *)
let bind_var (ctx : context) (name : string) (ty : ty) : unit =
  let sc = { sc_tyvars = []; sc_effvars = []; sc_rowvars = []; sc_body = ty } in
  Hashtbl.replace ctx.name_types name sc

(** Bind a variable to a polymorphic scheme. *)
let bind_scheme (ctx : context) (name : string) (sc : scheme) : unit =
  Hashtbl.replace ctx.name_types name sc

(** {1 Instantiation and generalization} *)

(** Instantiate a polymorphic scheme by replacing bound variables
    with fresh unification variables at the current level. *)
let instantiate (level : int) (sc : scheme) : ty =
  let subst = Hashtbl.create 8 in
  (* Create fresh type variables for each quantified tyvar *)
  List.iter (fun (tv, _kind) ->
    let fresh = fresh_tyvar level in
    Hashtbl.replace subst tv fresh
  ) sc.sc_tyvars;
  (* A1: a [where T: Copy] parameter instantiated here must be Copy;
     checked once all types are known ([check_program]). *)
  List.iter (fun (tv, _kind) ->
    if Hashtbl.mem copy_bounded_tyvars tv then
      copy_obligations := (Hashtbl.find subst tv, !last_var_span) :: !copy_obligations
  ) sc.sc_tyvars;
  (* Apply substitution to the body *)
  let rec apply_subst ty =
    match repr ty with
    | TVar r ->
      begin match !r with
        | Unbound (v, _) ->
          begin match Hashtbl.find_opt subst v with
            | Some fresh -> fresh
            | None -> ty
          end
        | Link t -> apply_subst t
      end
    | TCon _ | TNullary -> ty
    | TApp (t, args) ->
      TApp (apply_subst t, List.map apply_subst args)
    | TArrow (a, q, b, e) ->
      TArrow (apply_subst a, q, apply_subst b, e)
    | TTuple tys ->
      TTuple (List.map apply_subst tys)
    | TRecord row ->
      TRecord (apply_subst_row row)
    | TVariant row ->
      TVariant (apply_subst_row row)
    | TForall (v, k, body) ->
      TForall (v, k, apply_subst body)
    | TExists (v, k, body) ->
      TExists (v, k, apply_subst body)
    | TRef t -> TRef (apply_subst t)
    | TMut t -> TMut (apply_subst t)
    | TOwn t -> TOwn (apply_subst t)
  and apply_subst_row row =
    match repr_row row with
    | REmpty -> REmpty
    | RExtend (l, ty, rest) ->
      RExtend (l, apply_subst ty, apply_subst_row rest)
    | RVar _ -> row
  in
  apply_subst sc.sc_body

(** Generalize a type by quantifying over all type variables
    that were introduced at a level deeper than the context's
    current level. *)
let generalize (ctx : context) (ty : ty) : scheme =
  let tyvars = ref [] in
  let rec collect ty =
    match repr ty with
    | TVar r ->
      begin match !r with
        | Unbound (v, lev) when lev > ctx.level ->
          if not (List.exists (fun (v', _) -> v' = v) !tyvars) then
            tyvars := (v, Types.KType) :: !tyvars
        | Unbound _ -> ()
        | Link t -> collect t
      end
    | TCon _ | TNullary -> ()
    | TApp (t, args) ->
      collect t; List.iter collect args
    | TArrow (a, _, b, _) ->
      collect a; collect b
    | TTuple tys ->
      List.iter collect tys
    | TRecord row | TVariant row ->
      collect_row row
    | TForall (_, _, body) | TExists (_, _, body) ->
      collect body
    | TRef t | TMut t | TOwn t ->
      collect t
  and collect_row row =
    match repr_row row with
    | REmpty -> ()
    | RExtend (_, ty, rest) ->
      collect ty; collect_row rest
    | RVar _ -> ()
  in
  collect ty;
  { sc_tyvars = !tyvars; sc_effvars = []; sc_rowvars = [];
    sc_body = ty }

(** Look up a variable, returning a fresh instantiation of its scheme. *)
let lookup_var (ctx : context) (name : string) : ty result =
  match Hashtbl.find_opt ctx.name_types name with
  | Some sc -> Ok (instantiate ctx.level sc)
  | None -> Error (UnboundVariable name)

(** {1 Kind checking} *)

(** Infer a kind using builtin kinds and user arities recorded in [ctx].
    Unregistered type names and unbound variables default to [KType].
    Applications return the remaining kind after consuming their arguments;
    argument kind mismatches and over-application return [NotImplemented]. *)
let rec infer_kind (ctx : context) (ty : ty) : kind result =
  match repr ty with
  | TVar r ->
    begin match !r with
      | Unbound (_, _) -> Ok KType
      | Link t -> infer_kind ctx t
    end
  | TNullary -> Ok KType
  | TCon name ->
    begin match name with
      | "Array" | "Option" | "List" | "Vec" | "Cmd" | "Ref" -> Ok (KArrow (KType, KType))
      | "Result" -> Ok (KArrow (KType, KArrow (KType, KType)))
      | user ->
        (match Hashtbl.find_opt ctx.type_arity user with
         | Some n ->
           let rec arrows k = if k = 0 then KType else KArrow (KType, arrows (k - 1)) in
           Ok (arrows n)
         | None -> Ok KType)
    end
  | TApp (head, args) ->
    let* k = infer_kind ctx head in
    check_kind_app ctx k args
  | TArrow (_, _, _, _) | TTuple _ | TRecord _ | TVariant _ ->
    Ok KType
  | TForall (_, _, body) | TExists (_, _, body) ->
    let* _ = infer_kind ctx body in
    Ok KType
  | TRef t | TMut t | TOwn t ->
    infer_kind ctx t

and check_kind (ctx : context) (ty : ty) (expected : kind) : unit result =
  let* got = infer_kind ctx ty in
  if got = expected then Ok ()
  else Error (NotImplemented (Printf.sprintf "Kind mismatch: expected %s, got %s" (show_kind expected) (show_kind got)))

and check_kind_app (ctx : context) (k : kind) (args : ty list) : kind result =
  match args with
  | [] -> Ok k
  | arg :: rest ->
    begin match k with
      | KArrow (param_k, ret_k) ->
        let* () = check_kind ctx arg param_k in
        check_kind_app ctx ret_k rest
      | _ -> Error (NotImplemented "Too many arguments for kind")
    end

(** {1 AST type_expr → internal ty conversion} *)

let lower_quantity (q : Ast.quantity) : Types.quantity =
  match q with
  | QZero -> QZero
  | QOne -> QOne
  | QOmega -> QOmega

(** Convert an AST [type_expr] to an internal [ty].

    Type variables are looked up in [type_env]; unknown names become
    fresh unification variables so that inference can resolve them. *)
let rec lower_type_expr (ctx : context) (te : type_expr) : ty =
  match te with
  | TyVar { name; _ } ->
    begin match Hashtbl.find_opt ctx.type_env name with
      | Some ty -> ty
      | None ->
        (* Unresolved type variable: create a fresh unification var *)
        let tv = fresh_tyvar ctx.level in
        Hashtbl.replace ctx.type_env name tv;
        tv
    end
  | TyCon { name; _ } ->
    let name = strip_module_qualifier ctx name in
    begin match name with
      | "Int" -> ty_int
      | "Float" -> ty_float
      | "Bool" -> ty_bool
      | "String" -> ty_string
      | "Char" -> ty_char
      | "Unit" | "()" -> ty_unit
      | "Never" -> ty_never
      | _ ->
        begin match Hashtbl.find_opt ctx.type_env name with
          | Some ty -> ty
          | None -> TCon name
        end
    end
  | TyApp ({ name; _ }, args) ->
    let name = strip_module_qualifier ctx name in
    let head = match Hashtbl.find_opt ctx.type_env name with
      | Some ty -> ty
      | None -> TCon name
    in
    let arg_tys = List.map (fun arg ->
      match arg with
      | TyArg te -> lower_type_expr ctx te
    ) args in
    TApp (head, arg_tys)
  | TyArrow (a, q_opt, b, eff_opt) ->
    (* Experiment: `() -> T` is a thunk; `(()) -> T` takes a unit argument. *)
    let a' = match a with
      | TyTuple [] -> Types.ty_nullary
      | _ -> lower_type_expr ctx a in
    let b' = lower_type_expr ctx b in
    let q = match q_opt with
      | Some q -> lower_quantity q
      | None -> QOmega  (* Default to unrestricted *)
    in
    let eff = match eff_opt with
      | Some e -> lower_effect_expr ctx e
      | None -> EPure
    in
    TArrow (a', q, b', eff)
  | TyTuple [] ->
    ty_unit
  | TyTuple tes ->
    TTuple (List.map (lower_type_expr ctx) tes)
  | TyRecord (fields, _row_var) ->
    let row = List.fold_right (fun (rf : row_field) acc ->
      RExtend (rf.rf_name.name, lower_type_expr ctx rf.rf_ty, acc)
    ) fields REmpty in
    TRecord row
  | TyOwn te -> TOwn (lower_type_expr ctx te)
  | TyRef (_, te) -> TRef (lower_type_expr ctx te)
  | TyMut (_, te) -> TMut (lower_type_expr ctx te)
  | TyHole ->
    fresh_tyvar ctx.level

and lower_effect_expr (ctx : context) (ee : effect_expr) : eff =
  (* Resolve a source effect name to a canonical singleton (issue #59):
     Pure → pure; v1/reserved/legacy-alias → canonical registry name;
     user-declared (`effect <name>;`) → kept as written; anything else
     is rejected so contributors cannot silently invent effect names. *)
  let resolve (name : string) : eff =
    let name = strip_module_qualifier ctx name in
    if name = "Pure" then EPure
    else match Effect.canonical_effect_name name with
      | Some canonical -> ESingleton canonical
      | None ->
        if Hashtbl.mem ctx.declared_effects name then ESingleton name
        else raise (Effect_validation_error name)
  in
  match ee with
  | EffVar { name; _ } -> resolve name
  | EffCon ({ name; _ }, args) ->
    (* Parametric effect, e.g. `Throws[MyErr]` (issue #59). Effect
       *tracking* only: carry the type argument by mangling it into the
       singleton name, so `Throws[A]`, `Throws[B]` and bare `Throws` are
       distinct under the string-equality unification of `eff` — without
       growing the `eff` ADT (which would ripple across every effect
       operation). The base name is still validated via `resolve`. *)
    (match resolve name with
     | ESingleton base when args <> [] ->
       let arg_str =
         args
         |> List.map (fun (TyArg te) -> ty_to_string (lower_type_expr ctx te))
         |> String.concat ", "
       in
       ESingleton (base ^ "[" ^ arg_str ^ "]")
     | other -> other)
  | EffUnion (e1, e2) ->
    EUnion [lower_effect_expr ctx e1; lower_effect_expr ctx e2]

(** {1 Binary/unary operator typing} *)

(** Return the type of a binary operator given its operand types. *)
let type_of_binop ?(level = Types.fresh_level) (op : binary_op) : ty * ty * ty =
  match op with
  (* Arithmetic: Int -> Int -> Int *)
  | OpAdd | OpSub | OpMul | OpDiv | OpMod ->
    (ty_int, ty_int, ty_int)
  (* Comparison: Int -> Int -> Bool *)
  | OpLt | OpLe | OpGt | OpGe ->
    (ty_int, ty_int, ty_bool)
  (* Equality: polymorphic, but we approximate as 'a -> 'a -> Bool *)
  | OpEq | OpNe ->
    let tv = fresh_tyvar level in
    (tv, tv, ty_bool)
  (* Logical: Bool -> Bool -> Bool *)
  | OpAnd | OpOr ->
    (ty_bool, ty_bool, ty_bool)
  (* Bitwise: Int -> Int -> Int *)
  | OpBitAnd | OpBitOr | OpBitXor | OpShl | OpShr ->
    (ty_int, ty_int, ty_int)
  | OpConcat ->
    (ty_string, ty_string, ty_string)

let type_of_unop ?(level = Types.fresh_level) (op : unary_op) : ty * ty =
  match op with
  | OpNeg -> (ty_int, ty_int)
  | OpNot -> (ty_bool, ty_bool)
  | OpBitNot -> (ty_int, ty_int)
  | OpRef | OpMutRef ->
    (* `&mut e` types exactly like `&e` — a reference. Exclusivity is a
       static borrow-checker property only (CORE-01 pt2 / #177). *)
    let tv = fresh_tyvar level in
    (tv, TRef tv)
  | OpDeref ->
    let tv = fresh_tyvar level in
    (TRef tv, tv)

(** {1 Pattern typing} *)

(** Key in [name_types] for constructor [ctor] of enum [ty], so that a
    qualified `ty::ctor` can be typed when only [ty] was imported (#927). *)
let variant_prefix = "\000variant:"
let variant_key (ty : string) (ctor : string) : string =
  variant_prefix ^ ty ^ "::" ^ ctor

(** Key in [name_types] for constructor [ctor] in scope by its bare name.
    Patterns and `T::C` read constructors only through [variant_key] and
    this key, never through a plain value name, so a function named like a
    constructor cannot stand in for one (#927). *)
let ctor_key (ctor : string) : string = "\000ctor:" ^ ctor

(** Key under which an enum's *exportable* constructor is kept: written only
    when [Ast.ctor_vis] of the owning enum is public, so imports decide
    publicness by the constructor's own type, not by whichever symbol holds
    its bare name (two enums may share a constructor name). *)
let export_prefix = "\000export:"
let export_key (ty : string) (ctor : string) : string =
  export_prefix ^ ty ^ "::" ^ ctor

(** The type constructor at the head of [ty], if known. *)
let head_tcon (ty : ty) : string option =
  match repr ty with
  | TCon n -> Some n
  | TApp (t, _) -> (match repr t with TCon n -> Some n | _ -> None)
  | _ -> None

(** Type-check a pattern and return the list of bindings it introduces.
    Each binding is [(name, ty)].  The pattern is checked against [expected_ty]
    when in checking mode. *)
let rec check_pattern (ctx : context) (pat : pattern) (expected : ty)
    : ((string * ty) list) result =
  match pat with
  | PatWildcard _ ->
    Ok []
  | (PatVar { name; span } | PatBind (_, { name; span })) ->
    Hashtbl.replace pattern_binder_types span expected;
    Ok [(name, expected)]
  | PatLit lit ->
    let lit_ty = type_of_literal lit in
    let* () = unify_or_err expected lit_ty in
    Ok []
  | PatTuple pats ->
    let n = List.length pats in
    let elem_tys = List.init n (fun _ -> fresh_tyvar ctx.level) in
    let* () = unify_or_err expected (TTuple elem_tys) in
    let* bindings_list = check_patterns ctx pats elem_tys in
    Ok (List.concat bindings_list)
  | PatCon ({ name; _ }, sub_pats) ->
    (* Resolve the constructor's type, freshly instantiated *per use-site*.
       Prefer the polymorphic scheme bound in [name_types] (set via
       [bind_scheme] for both builtin Ok/Err/Some/None/RuntimeError and
       user-declared variants) so every occurrence gets independent type
       variables — exactly as [lookup_var] does for ordinary identifiers.
       Fall back to the monomorphic [constructor_env] entry only when no
       scheme is registered. Previously this read [constructor_env] alone
       and wrapped it as a 0-tyvar scheme, so all occurrences *shared* one
       set of variables: two `Ok(_)` patterns in one match then forced both
       payloads to the same type (`Unify ((_ -> _), T)` in result.affine). *)
    (* #927: only constructor entries count, never an ordinary value of the
       same name. The scrutinee's type is tried first, so `Mode::On` (the
       parser drops the qualifier) and bare `On` resolve through an import
       of `Mode` alone; an opaque type's constructors are not copied there. *)
    let by_key k = Option.map (instantiate ctx.level)
        (Hashtbl.find_opt ctx.name_types k) in
    let ctor_ty_opt =
      match Option.bind (head_tcon expected)
              (fun t -> by_key (variant_key t name)) with
      | Some _ as r -> r
      | None -> by_key (ctor_key name)
    in
    begin match ctor_ty_opt with
      | Some ctor_ty' ->
        (* Constructor type should be T1 -> T2 -> ... -> ResultType *)
        let rec peel_arrows ty pats acc =
          match pats with
          | [] ->
            let* () = unify_or_err expected ty in
            Ok (List.rev acc)
          | p :: rest ->
            begin match repr ty with
              | TArrow (param_ty, _, ret_ty, _) ->
                let* binds = check_pattern ctx p param_ty in
                peel_arrows ret_ty rest (binds :: acc)
              | _ ->
                Error (ArityMismatch { name; expected = List.length sub_pats;
                                       got = List.length pats - List.length rest })
            end
        in
        let* bindings_list = peel_arrows ctor_ty' sub_pats [] in
        Ok (List.concat bindings_list)
      | None ->
        (* Unknown, or private to another module (an `opaque` type, #927).
           A nullary one used to be accepted as a bare tag with no
           unification, so `match v { Hidden => .. }` opened an opaque value
           and `match 3 { Nope => 1 }` type-checked. *)
        Error (UnboundVariable name)
    end
  | PatRecord (fields, _has_rest) ->
    let bindings = ref [] in
    List.iter (fun (({ name; _ } : ident), pat_opt) ->
      let field_ty = fresh_tyvar ctx.level in
      begin match pat_opt with
        | Some sub_pat ->
          begin match check_pattern ctx sub_pat field_ty with
            | Ok bs -> bindings := bs @ !bindings
            | Error _ -> ()
          end
        | None ->
          bindings := (name, field_ty) :: !bindings
      end
    ) fields;
    Ok !bindings
  | PatOr (p1, _p2) ->
    (* Both branches must produce the same bindings; we check the first *)
    check_pattern ctx p1 expected
  | PatAs ({ name; _ }, sub_pat) ->
    let* binds = check_pattern ctx sub_pat expected in
    Ok ((name, expected) :: binds)

and check_patterns (ctx : context) (pats : pattern list) (tys : ty list)
    : ((string * ty) list list) result =
  match pats, tys with
  | [], [] -> Ok []
  | p :: ps, t :: ts ->
    let* binds = check_pattern ctx p t in
    let* rest = check_patterns ctx ps ts in
    Ok (binds :: rest)
  | _ -> Error (PatternTypeMismatch "pattern/type list length mismatch")

(** {1 Literal typing} *)

and type_of_literal (lit : literal) : ty =
  match lit with
  | LitInt _ -> ty_int
  | LitFloat _ -> ty_float
  | LitBool _ -> ty_bool
  | LitChar _ -> ty_char
  | LitString _ -> ty_string
  | LitUnit _ -> ty_unit

(** String-wall slice 8b. Physical-identity record of the `++` ([OpConcat])
    nodes that typed as {b String} concatenation (rather than array concat).
    Populated by {!synth} while checking, consumed by
    {!elaborate_string_concat} to rewrite exactly those nodes into
    {!Ast.ExprStringConcat} for the byte-concat wasm lowering.

    Keyed by physical identity ([==], via [List.memq]) and not by span/value:
    [ExprBinary] carries no span, and two distinct same-text `++` occurrences
    are value-equal. This is sound because typecheck and the elaboration run
    over the {e same} program object — [parse_with_face]'s lowered [prog],
    shared by resolve/typecheck/codegen — so the node [synth] records is
    physically the node the elaboration rewrites. Stale entries from a prior
    compile never match the current [prog]'s nodes, so accumulation across
    compiles is harmless; {!elaborate_string_concat} clears the list when it
    consumes it. *)
let string_concat_sites : expr list ref = ref []

(** Discard any recorded String-concat sites (e.g. before re-checking). *)
let reset_string_concat_sites () : unit = string_concat_sites := []

(** String-wall slice 9. Physical-identity record of the `==`/`!=` ([OpEq]/
    [OpNe]) nodes whose operands typed as {b String}. Polymorphic equality
    ([type_of_binop] gives `'a -> 'a -> Bool`) lets String `==` typecheck and
    then fall to the [I32Eq] *pointer* comparison in codegen — wrong for the
    `[len][utf8]` layout (two equal-valued strings at distinct addresses
    compare unequal). Populated by {!synth}, consumed by
    {!elaborate_string_concat} (which clears it) to rewrite exactly those
    nodes into {!Ast.ExprStringEq} for the byte-comparison wasm lowering.
    Same physical-identity ([List.memq]) discipline as
    {!string_concat_sites}. *)
let string_eq_sites : expr list ref = ref []

(** Discard any recorded String-equality sites (e.g. before re-checking). *)
let reset_string_eq_sites () : unit = string_eq_sites := []

(** String-wall slice 10 (#458). Physical-identity record of the relational
    ([OpLt] / [OpLe] / [OpGt] / [OpGe]) nodes whose operands typed as {b
    String}. These typecheck in {!synth}'s [comparison] branch (returning
    Bool), but codegen would otherwise lower them to a signed-integer compare
    on the two `[len][utf8]` *pointers*, which is meaningless. Populated by
    {!synth}, consumed by {!elaborate_string_concat} (which clears it) to
    rewrite them into {!Ast.ExprStringRel} for the byte-wise lexicographic
    wasm lowering. Same physical-identity ([List.memq]) discipline as
    {!string_eq_sites}. *)
let string_rel_sites : expr list ref = ref []

(** Discard any recorded String-relational sites (e.g. before re-checking). *)
let reset_string_rel_sites () : unit = string_rel_sites := []

(** Float wall. Physical-identity record of the `Float`-typed binary-op nodes
    (`+`/`-`/`*`/`/`, `<`/`<=`/`>`/`>=`, `==`/`!=`). They type-check (synth
    dispatches `Float`) but codegen's [gen_binop] returns only the i32
    instruction family, so an f64 operand reaches `i32.lt_s`/`i32.add`/… and
    fails wasm validation. Populated by {!synth} (three sites: the arith
    branch's `Float` case, the `comparison` branch's `Float` case, and the
    `==`/`!=` else branch when the operands are `Float`); consumed by
    {!elaborate_string_concat} (which clears it) to rewrite them into
    {!Ast.ExprFloatBinary} for the f64 lowering. *)
let float_binop_sites : expr list ref = ref []

(** Discard any recorded Float-binop sites (e.g. before re-checking). *)
let reset_float_binop_sites () : unit = float_binop_sites := []

(** Float heap wall (issue-draft 05, durable fix). Physical-identity record of
    the heap nodes whose *cell* type is `Float`: an [ExprArray] whose element
    typed as `Float` (→ {!Ast.ExprFloatArray}, 8-byte f64 cells) and an
    [ExprIndex] whose result typed as `Float` (→ {!Ast.ExprFloatIndex}, 8-byte
    f64 load). Because `synth` sees every node's *checked* type, recording is
    total — every Float construction and every Float-yielding access is caught,
    regardless of how the array flowed there — so codegen never has to guess a
    cell width (the gap that forced the interim loud-fail). Same physical-
    identity ([List.memq]) discipline and same-program-object soundness as
    {!float_binop_sites}; consumed and cleared by {!elaborate_string_concat}. *)
let float_heap_sites : expr list ref = ref []

(** Discard any recorded Float-heap sites (e.g. before re-checking). *)
let reset_float_heap_sites () : unit = float_heap_sites := []

(** String-wall #560. Physical-identity map from each call of a polymorphic
    builtin the core-WASM backend cannot lower untyped (`slice`, `show`) to
    the instantiated function type at that call. After checking, the first
    parameter of that type is the argument's type, so
    {!elaborate_string_concat} can pick a monomorphic lowering:
    `slice` on a String becomes `__builtin:string_slice`; `show` on Int
    becomes `__builtin:int_to_string` (names no program can write, so its own
    `string_slice` / `int_to_string` cannot capture them, #836); on Bool an if
    over two literals. Same physical-identity
    discipline as {!string_concat_sites}. *)
let poly_builtin_sites : (expr * ty) list ref = ref []

let reset_poly_builtin_sites () : unit = poly_builtin_sites := []

(** #478. Physical-identity record of the left-hand side of every compound
    assignment (`x += y`, `x /= y`, ...) whose operands are `Float`. A
    compound assignment is checked as the binary operation it abbreviates,
    so its `Float` case is decided by the same rule as {!float_binop_sites};
    {!elaborate_division} reads it to split `/=` into Float and Int
    division. *)
let float_assign_sites : expr list ref = ref []

(** #478. The division sites of each program {!check_program} accepted,
    keyed by the physical identity of its declaration list: its Float
    binary-operation sites and its Float compound-assignment sites. A
    program with no entry was not checked, or was rebuilt after it was, and
    {!elaborate_division} refuses it rather than call every `/` Int. *)
module Checked_divisions = Ephemeron.K1.Make (struct
  type t = top_level list
  let equal = ( == )
  let hash = Hashtbl.hash  (* structural, so consistent with [==] *)
end)

let checked_divisions : (expr list * expr list) Checked_divisions.t =
  Checked_divisions.create 16

(** True while {!elaborate_division} walks a program: the walker then
    rewrites only division and leaves every core-WASM rewrite out. *)
let division_only : bool ref = ref false

(** The core-WASM site list [l], or none while {!elaborate_division} runs. *)
let wasm_sites (l : 'a list ref) : 'a list = if !division_only then [] else !l

(** The schemes [register_builtins] binds for `slice` / `show` / `len`. A
    call is recorded in {!poly_builtin_sites} only when its callee still
    resolves to the builtin's own scheme (physical identity), so a local or
    user binding of the same name (#841: user definitions win) is never
    rewritten into a `__builtin:` lowering. *)
let builtin_poly_schemes : (string * scheme) list ref = ref []

(** Float heap wall — heterogeneous tuples. A tuple with at least one scalar
    `Float` field is laid out with uniform 8-byte cells (see {!Ast.ExprCellTuple}).
    These two physical-identity *maps* carry the per-cell kinds (a set is not
    enough): [cell_tuple_sites] maps an [ExprTuple] node to its per-field "is f64
    cell?" flags (for construction); [cell_tuple_index_sites] maps an
    [ExprTupleIndex] node to whether the accessed field is f64 (for the load).
    `synth` populates both; {!elaborate_string_concat} consumes ([List.assq]) and
    clears them. A field that is itself a float aggregate is stored as an i32
    pointer (flag = false), so only *scalar* `Float` fields flag an f64 cell. *)
let cell_tuple_sites : (expr * bool list) list ref = ref []
let reset_cell_tuple_sites () : unit = cell_tuple_sites := []
let cell_tuple_index_sites : (expr * bool) list ref = ref []
let reset_cell_tuple_index_sites () : unit = cell_tuple_index_sites := []

(** Float heap wall — float-bearing records (closed rows only). Uniform 8-byte
    cells, fields placed by name sorted ascending (see {!Ast.ExprCellRecord}).
    [cell_record_sites] maps an [ExprRecord] node to its per-field
    [(field_name, is_f64)]; [cell_field_sites] maps an [ExprField] access node to
    the accessed field's [(byte_offset, is_f64)] (offset = sorted-name position ×
    8, computed from the CLOSED record row — an open/polymorphic row is left on
    the i32 path and loud-fails via the guard). Same physical-identity ([List.assq])
    discipline; consumed/cleared by {!elaborate_string_concat}. *)
let cell_record_sites : (expr * (string * bool) list) list ref = ref []
let reset_cell_record_sites () : unit = cell_record_sites := []
let cell_field_sites : (expr * (int * bool)) list ref = ref []
let reset_cell_field_sites () : unit = cell_field_sites := []

(** A closed record row's fields as [(name, ty)], or [None] if the row is open
    (ends in a row variable) — in which case the heap layout cannot be fixed. *)
let rec closed_row_fields (row : row) : (string * ty) list option =
  match repr_row row with
  | REmpty -> Some []
  | RExtend (l, t, rest) ->
    (match closed_row_fields rest with Some fs -> Some ((l, t) :: fs) | None -> None)
  | RVar _ -> None

(** Sorted-by-name (offset, is_f64) layout for a closed float-bearing record:
    cell i (in ascending-name order) at byte offset i*8, f64 iff scalar Float.
    Returns [None] unless the row is closed AND has at least one scalar Float. *)
let record_cell_layout (row : row) : (string * (int * bool)) list option =
  match closed_row_fields row with
  | None -> None
  | Some fields ->
    let sorted = List.sort (fun (a, _) (b, _) -> String.compare a b) fields in
    let is_f t = match repr t with TCon "Float" -> true | _ -> false in
    if not (List.exists (fun (_, t) -> is_f t) sorted) then None
    else Some (List.mapi (fun i (name, t) -> (name, (i * 8, is_f t))) sorted)

(** {1 Expression synthesis (mode ⇒)} *)

(** Synthesise an expression's type, updating inference state and recording
    sites for later elaboration. Zero-parameter lambdas have type [Unit -> T].
    Record updates unify replaced fields with their existing types and add
    new fields to closed rows; an open base is constrained to contain the
    updated fields and retains its type. Typing and unification errors are
    returned; annotation lowering can propagate [Module_resolution_error]
    or [Effect_validation_error]. *)
let rec synth (ctx : context) (expr : expr) : ty result =
  match expr with
  (* Literals *)
  | ExprLit lit ->
    Ok (type_of_literal lit)

  (* Variables — instantiate their scheme *)
  | ExprVar { name; span } ->
    last_var_span := span;
    let* ty = lookup_var ctx name in
    (* option A: remember each variable occurrence's type for the borrow
       checker (Copy or not). *)
    Hashtbl.replace occurrence_types span ty;
    Ok ty

  (* Let bindings: let pat = e1 in e2 *)
  | ExprLet { el_pat; el_ty; el_value; el_body; el_mut = _; el_quantity = _ } ->
    (* Synthesize or check the value *)
    enter_level ctx;
    let* val_ty = begin match el_ty with
      | Some te ->
        let ann_ty = lower_type_expr ctx te in
        let* () = check ctx el_value ann_ty in
        Ok ann_ty
      | None ->
        synth ctx el_value
    end in
    exit_level ctx;
    (* Generalize the value type *)
    let sc = generalize ctx val_ty in
    (* Bind pattern variables *)
    let* bindings = check_pattern ctx el_pat val_ty in
    let old_bindings = List.map (fun (name, _) ->
      (name, Hashtbl.find_opt ctx.name_types name)
    ) bindings in
    List.iter (fun (name, _ty) ->
      bind_scheme ctx name sc
    ) bindings;
    (* Type-check the body if present, else return Unit *)
    let result = begin match el_body with
      | Some body -> synth ctx body
      | None -> Ok ty_unit
    end in
    (* Restore old bindings *)
    List.iter (fun (name, old) ->
      match old with
      | Some sc' -> Hashtbl.replace ctx.name_types name sc'
      | None -> Hashtbl.remove ctx.name_types name
    ) old_bindings;
    result

  (* If-then-else *)
  | ExprIf { ei_cond; ei_then; ei_else } ->
    let* () = check ctx ei_cond ty_bool in
    let* then_ty = synth ctx ei_then in
    begin match ei_else with
      | Some else_expr ->
        let* else_ty = synth ctx else_expr in
        let* () = unify_or_err then_ty else_ty in
        Ok then_ty
      | None ->
        (* No else branch: result is Unit *)
        let* () = unify_or_err then_ty ty_unit in
        Ok ty_unit
    end

  (* Match expressions *)
  | ExprMatch { em_scrutinee; em_arms } ->
    let* scrut_ty = synth ctx em_scrutinee in
    let result_ty = fresh_tyvar ctx.level in
    let* () = List.fold_left (fun acc (arm : match_arm) ->
      let* () = acc in
      let* bindings = check_pattern ctx arm.ma_pat scrut_ty in
      (* Save and bind pattern variables *)
      let old = List.map (fun (n, _) ->
        (n, Hashtbl.find_opt ctx.name_types n)
      ) bindings in
      List.iter (fun (n, t) -> bind_var ctx n t) bindings;
      (* Check guard if present *)
      let* () = match arm.ma_guard with
        | Some guard -> check ctx guard ty_bool
        | None -> Ok ()
      in
      (* Body must unify with result type *)
      let* arm_ty = synth ctx arm.ma_body in
      let* () = unify_or_err result_ty arm_ty in
      (* Restore *)
      List.iter (fun (n, old_sc) ->
        match old_sc with
        | Some sc -> Hashtbl.replace ctx.name_types n sc
        | None -> Hashtbl.remove ctx.name_types n
      ) old;
      Ok ()
    ) (Ok ()) em_arms in
    Ok result_ty

  (* Lambda *)
  | ExprLambda { elam_params; elam_ret_ty; elam_body } ->
    let param_tys = List.map (fun (p : param) ->
      lower_type_expr ctx p.p_ty
    ) elam_params in
    (* Save old bindings, bind params *)
    let old = List.map2 (fun (p : param) ty ->
      let old = Hashtbl.find_opt ctx.name_types p.p_name.name in
      bind_var ctx p.p_name.name ty;
      (p.p_name.name, old)
    ) elam_params param_tys in
    (* Synthesize or check body *)
    let* body_ty = begin match elam_ret_ty with
      | Some te ->
        let ret_ty = lower_type_expr ctx te in
        let* () = check ctx elam_body ret_ty in
        Ok ret_ty
      | None ->
        synth ctx elam_body
    end in
    (* Restore *)
    List.iter (fun (n, old_sc) ->
      match old_sc with
      | Some sc -> Hashtbl.replace ctx.name_types n sc
      | None -> Hashtbl.remove ctx.name_types n
    ) old;
    (* Build the arrow type: curried for multi-param.
       Each arrow carries the declared quantity of the corresponding parameter.
       If the parameter has no explicit annotation, we default to QOmega
       (unrestricted), matching the convention used by check_fn_decl. *)
    let eff = fresh_effvar ctx.level in
    let param_qty_pairs = List.map2 (fun (p : param) param_ty ->
      let q = match p.p_quantity with
        | Some q -> lower_quantity q
        | None   -> QOmega
      in
      (q, param_ty)
    ) elam_params param_tys in
    (* A zero-parameter lambda `fn() => e` is a thunk: type it
       `Unit -> T`, the same type an explicit `() -> T` annotation lowers
       to (see the zero-argument [ExprApp] case, which consumes either
       form). Typing it as the bare `T` made it impossible to pass a thunk
       to a `() -> T` parameter. *)
    let param_qty_pairs =
      if elam_params = [] then [ (Types.QOmega, Types.ty_nullary) ] else param_qty_pairs in
    let ty = List.fold_right (fun (q, param_ty) acc ->
      TArrow (param_ty, q, acc, eff)
    ) param_qty_pairs body_ty in
    Ok ty

  (* Function application *)
  | ExprApp (fn_expr, args) as app_node ->
    let* fn_ty = synth ctx fn_expr in
    let locate_call r = match r with
      | Error (NotAFunction t) -> Error (not_a_function_error fn_expr t)
      | r -> r
    in
    (* #560: remember the instantiated type at `slice`/`show` calls; the
       argument type is read off it after [apply_args] has unified it. *)
    (match fn_expr, args with
     | ExprVar { name = ("slice" | "show" | "len") as n; _ }, _ :: _
       when (match Hashtbl.find_opt ctx.name_types n,
                   List.assoc_opt n !builtin_poly_schemes with
             | Some a, Some b -> a == b
             | _ -> false) ->
       poly_builtin_sites := (app_node, fn_ty) :: !poly_builtin_sites
     | _ -> ());
    begin match args with
      | [] ->
        (* A zero-argument call [f()]. Zero-parameter function
           *declarations* are typed as their bare return type (the param
           fold in [check_fn_decl] is over []), so [apply_args fn_ty []]
           correctly yields that type. But an explicit [() -> T] thunk
           type — a record field, a parameter, a lambda — lowers to
           [TArrow (Unit, _, T, _)]; invoking it must consume the unit and
           yield [T]. Curried/partial application never reaches this branch
           with [args = []] (it always carries a non-empty arg list at the
           [ExprApp] site), so peeling a single unit arrow here is sound. *)
        (* #900: a declared function with parameters is not called with none;
           its unit parameter is passed explicitly. *)
        let declared_arity = match fn_expr with
          | ExprVar { name; _ } ->
            (match Hashtbl.find_opt top_fn_arity name,
                   Hashtbl.find_opt ctx.name_types name with
             | Some (sc, n), Some cur when sc == cur -> Some (name, n)
             | _ -> None)
          | _ -> None
        in
        begin match declared_arity with
        | Some (name, n) when n > 0 ->
          Error (ArityMismatch { name; expected = n; got = 0 })
        | _ ->
          begin match repr fn_ty with
            | TArrow (param_ty, _q, ret_ty, _eff)
              when repr param_ty = Types.ty_nullary -> Ok ret_ty
            | _ -> locate_call (apply_args ctx fn_ty args)
          end
        end
      | _ -> locate_call (apply_args ctx fn_ty args)
    end

  (* Tuple *)
  | ExprTuple exprs as tup_node ->
    let* tys = synth_list ctx exprs in
    (* Float heap wall: a tuple with any scalar `Float` field uses uniform 8-byte
       cells (ExprCellTuple). Record the per-field "is f64 cell?" flags (scalar
       Float → f64; anything else, incl. pointers to float aggregates → i32). *)
    let cell_kinds = List.map (fun t -> match repr t with TCon "Float" -> true | _ -> false) tys in
    if List.exists Fun.id cell_kinds
    then cell_tuple_sites := (tup_node, cell_kinds) :: !cell_tuple_sites;
    Ok (TTuple tys)

  (* Array *)
  | ExprArray exprs as arr_node ->
    begin match exprs with
      | [] ->
        let elem_ty = fresh_tyvar ctx.level in
        Ok (TApp (TCon "Array", [elem_ty]))
      | first :: rest ->
        let* first_ty = synth ctx first in
        let* () = List.fold_left (fun acc e ->
          let* () = acc in
          check ctx e first_ty
        ) (Ok ()) rest in
        (* Float heap wall: an [Float]-element array literal must lay out 8-byte
           f64 cells — record it for rewrite to {!Ast.ExprFloatArray}. *)
        (match repr first_ty with
         | TCon "Float" -> float_heap_sites := arr_node :: !float_heap_sites
         | _ -> ());
        Ok (TApp (TCon "Array", [first_ty]))
    end

  (* Record literal *)
  | ExprRecord { er_fields; er_spread } as rec_node ->
    let* field_tys = List.fold_left (fun acc (({ name; span } : ident), expr_opt) ->
      let* fields = acc in
      let* ty = begin match expr_opt with
        | Some e -> synth ctx e
        | None ->
          (* punned `#{ x }` reads the variable `x`: record it as an
             occurrence (option A) *)
          let* t = lookup_var ctx name in
          Hashtbl.replace occurrence_types span t;
          Ok t
      end in
      Ok ((name, ty) :: fields)
    ) (Ok []) er_fields in
    let row = List.fold_right (fun (name, ty) acc ->
      RExtend (name, ty, acc)
    ) field_tys REmpty in
    (* Float heap wall: a float-bearing record literal (closed, no spread) lays
       out uniform 8-byte cells, fields sorted by name. Record per-field f64
       flags. A spread (`{..r, x: 1.0}`) adds fields not in this row, so the
       layout would be incomplete — skip it (keeps loud-failing). *)
    (match er_spread, record_cell_layout row with
     | None, Some layout ->
       let kinds = List.map (fun (name, (_off, is_f64)) -> (name, is_f64)) layout in
       cell_record_sites := (rec_node, kinds) :: !cell_record_sites
     | _ -> ());
    begin match er_spread with
      | None -> Ok (TRecord row)
      | Some base ->
        (* Functional update `#{ ..base, f: v }`: the result has every field
           of [base], with each explicitly given field replacing the base's
           (same type — a struct update cannot change a field's type) and
           any field the base lacks added. The spread used to be ignored, so
           the result was typed as only the explicit fields and an update
           could never produce the struct it started from. *)
        let* base_ty = synth ctx base in
        let rec follow (r : row) : row =
          match r with
          | RVar { contents = RLink r' } -> follow r'
          | _ -> r
        in
        let explicit = List.rev field_tys in
        let rec closed (r : row) : bool =
          match follow r with
          | REmpty -> true
          | RExtend (_, _, rest) -> closed rest
          | RVar _ -> false
        in
        begin match repr base_ty with
          | TRecord brow when closed brow ->
            let rec update_row (r : row) (seen : string list) : (row * string list) result =
              match follow r with
              | RExtend (l, t, rest) ->
                let* () = match List.assoc_opt l explicit with
                  | Some nt -> unify_or_err t nt
                  | None -> Ok ()
                in
                let* (rest', seen') = update_row rest (l :: seen) in
                Ok (RExtend (l, t, rest'), seen')
              | tail -> Ok (tail, seen)
            in
            let* (updated, base_labels) = update_row brow [] in
            let added = List.filter (fun (l, _) -> not (List.mem l base_labels)) explicit in
            Ok (TRecord (List.fold_right (fun (l, t) acc -> RExtend (l, t, acc)) added updated))
          | _ ->
            (* An open or not-yet-known base: it must have the explicitly
               updated fields (same types), and the result is the base's own
               type. Extending an open row here would make it contain itself
               (row occurs check). *)
            let expected = TRecord (List.fold_right (fun (l, t) acc -> RExtend (l, t, acc))
                                      explicit (fresh_rowvar ctx.level)) in
            let* () = unify_or_err base_ty expected in
            Ok base_ty
        end
    end

  (* Field access — first try record-field projection, then trait method lookup *)
  | ExprField (obj, { name = field; span = field_span }) as field_node ->
    let* obj_ty = synth ctx obj in
    (* Auto-deref reference/owned wrappers before record projection
       (issue #122 v2): `c.field` where `c : ref/own/mut S` projects the
       field of S — the borrow checker still governs aliasing separately.
       Without this, `fn(c: ref S) = c.field` failed with
       "Field 'field' not found in type ref {...}". *)
    let rec strip_ref t =
      match repr t with
      | TRef u | TMut u | TOwn u -> strip_ref u
      | u -> u
    in
    let obj_ty_deref = strip_ref obj_ty in
    let field_ty = fresh_tyvar ctx.level in
    let rest_row = fresh_rowvar ctx.level in
    let expected_record = TRecord (RExtend (field, field_ty, rest_row)) in
    begin match Unify.unify (repr obj_ty_deref) expected_record with
    | Ok () ->
      (* Float heap wall: if obj is a CLOSED float-bearing record, `r.field`
         loads from the sorted-by-name uniform-8 layout (every field access on
         such a record is rewritten, since the whole record uses 8-byte cells).
         An open row yields no layout → stays on the i32 path / loud-fails. *)
      (match repr obj_ty_deref with
       | TRecord row ->
         (match record_cell_layout row with
          | Some layout ->
            (match List.assoc_opt field layout with
             | Some (offset, is_f64) ->
               cell_field_sites := (field_node, (offset, is_f64)) :: !cell_field_sites
             | None -> ())
          | None -> ())
       | _ -> ());
      (* option A: remember the projection's type for the borrow checker. *)
      Hashtbl.replace occurrence_types field_span field_ty;
      Ok field_ty
    | Error _ ->
      (* Record projection failed — try trait method dispatch.
         We search all registered impls for a method named [field]
         whose self type unifies with [obj_ty]. *)
      begin match Trait.find_method_for_type ctx.trait_registry obj_ty field with
      | Some (_impl, method_decl) ->
        (* Build the method's monomorphic type from the fn_decl.
           Parameters: each p_ty is lowered to an internal ty.
           Return type defaults to a fresh type variable when omitted.
           Effects are left as a fresh effect variable (unannotated). *)
        let param_tys = List.map (fun (p : Ast.param) ->
          lower_type_expr ctx p.p_ty
        ) method_decl.Ast.fd_params in
        let ret_ty = match method_decl.Ast.fd_ret_ty with
          | Some te -> lower_type_expr ctx te
          | None -> fresh_tyvar ctx.level
        in
        let eff = fresh_effvar ctx.level in
        (* Fold params into a curried arrow, right-to-left *)
        let method_ty = List.fold_right (fun (param_and_ty) acc ->
          let (p, pt) = (param_and_ty : Ast.param * ty) in
          let q = match p.Ast.p_quantity with
            | Some q -> lower_quantity q
            | None -> QOmega
          in
          TArrow (pt, q, acc, eff)
        ) (List.combine method_decl.Ast.fd_params param_tys) ret_ty in
        Ok method_ty
      | None ->
        (* Neither record field nor trait method — report a field-not-found error *)
        Error (FieldNotFound { field; record_ty = obj_ty })
      end
    end

  (* Tuple indexing *)
  | ExprTupleIndex (tup, idx) as tidx_node ->
    let* tup_ty = synth ctx tup in
    begin match repr tup_ty with
      | TTuple tys ->
        if idx >= 0 && idx < List.length tys then begin
          (* Float heap wall: if the tuple has ANY scalar `Float` field it uses
             uniform 8-byte cells, so EVERY access (not just float fields) must
             be rewritten to the i*8 layout. Record whether the accessed field
             is itself f64 (→ f64 load) or i32. *)
          if List.exists (fun t -> match repr t with TCon "Float" -> true | _ -> false) tys
          then begin
            let accessed_is_float =
              match repr (List.nth tys idx) with TCon "Float" -> true | _ -> false in
            cell_tuple_index_sites := (tidx_node, accessed_is_float) :: !cell_tuple_index_sites
          end;
          Ok (List.nth tys idx)
        end
        else
          Error (TupleIndexOutOfBounds { index = idx; length = List.length tys })
      | _ ->
        (* Create a tuple type with enough slots *)
        let n = idx + 1 in
        let elem_tys = List.init n (fun _ -> fresh_tyvar ctx.level) in
        let* () = unify_or_err tup_ty (TTuple elem_tys) in
        Ok (List.nth elem_tys idx)
    end

  (* Array indexing *)
  | ExprIndex (arr, idx_expr) as idx_node ->
    let* arr_ty = synth ctx arr in
    let* () = check ctx idx_expr ty_int in
    let elem_ty = fresh_tyvar ctx.level in
    let* () = unify_or_err arr_ty (TApp (TCon "Array", [elem_ty])) in
    (* Float heap wall: a `Float`-yielding index must load an 8-byte f64 cell —
       record it for rewrite to {!Ast.ExprFloatIndex}. *)
    (match repr elem_ty with
     | TCon "Float" -> float_heap_sites := idx_node :: !float_heap_sites
     | _ -> ());
    Ok elem_ty

  (* Binary operators

     Arithmetic and comparison ops are dispatched on the lhs type so that
     [Float] kernels typecheck without requiring a typeclass system. Order:
     synthesise lhs, walk through repr to pierce variables; if it's a Float,
     pin rhs to Float and return the matching result type; otherwise fall
     through to the legacy [type_of_binop] path which is Int-monomorphic. *)
  | ExprBinary (lhs, op, rhs) as concat_node ->
    let arith_or_bitwise = match op with
      | OpAdd | OpSub | OpMul | OpDiv | OpMod
      | OpBitAnd | OpBitOr | OpBitXor | OpShl | OpShr -> true
      | _ -> false
    in
    let comparison = match op with
      | OpLt | OpLe | OpGt | OpGe -> true
      | _ -> false
    in
    if arith_or_bitwise then begin
      let* lhs_ty = synth ctx lhs in
      match repr lhs_ty with
      | TCon "Float" ->
        let* () = check ctx rhs ty_float in
        (* Float wall: record this arith node so elaboration rewrites it to
           ExprFloatBinary (codegen must emit f64 ops, not the i32 family). *)
        float_binop_sites := concat_node :: !float_binop_sites;
        Ok ty_float
      | _ ->
        let (lhs_ty', rhs_ty, result_ty) = type_of_binop ~level:ctx.level op in
        let* () = unify_or_err lhs_ty lhs_ty' in
        let* () = check ctx rhs rhs_ty in
        Ok result_ty
    end else if comparison then begin
      let* lhs_ty = synth ctx lhs in
      match repr lhs_ty with
      | TCon "Float" ->
        let* () = check ctx rhs ty_float in
        (* Float wall: relational Float comparison -> ExprFloatBinary (f64 cmp). *)
        float_binop_sites := concat_node :: !float_binop_sites;
        Ok ty_bool
      | TCon "String" ->
        (* String relational ops are byte-wise lexicographic, matching
           JS / Lua / Rust convention. Surfaced by #458 (was the
           rate-limiter for several TS→AS ports). *)
        let* () = check ctx rhs ty_string in
        (* String-wall slice 10: record this relational node for elaboration
           to ExprStringRel. The [comparison] branch only fires for
           OpLt/OpLe/OpGt/OpGe, so every recorded node carries one of those
           ops; without this, codegen lowers `<` to a signed compare of the
           two string *pointers*. *)
        string_rel_sites := concat_node :: !string_rel_sites;
        Ok ty_bool
      | _ ->
        let (lhs_ty', rhs_ty, result_ty) = type_of_binop ~level:ctx.level op in
        let* () = unify_or_err lhs_ty lhs_ty' in
        let* () = check ctx rhs rhs_ty in
        Ok result_ty
    end else if (match op with OpConcat -> true | _ -> false) then begin
      (* `++` is polymorphic over String and [T] (issue #122 v2.5):
         `a ++ b` (string concat) and `acc ++ [x]` (array concat) — the
         latter is how stdlib/string.affine's split/join/etc. accumulate.
         Dispatch on the synthesised lhs type. *)
      let* lhs_ty = synth ctx lhs in
      (match repr lhs_ty with
       | TApp (TCon "Array", [elem]) ->
         let* () = check ctx rhs (TApp (TCon "Array", [elem])) in
         Ok (TApp (TCon "Array", [elem]))
       | TCon "String" ->
         let* () = check ctx rhs ty_string in
         (* String-wall slice 8b: record this `++` node (physical identity)
            as a String concat, so elaborate_string_concat can rewrite it to
            ExprStringConcat for the byte-concat wasm lowering. *)
         string_concat_sites := concat_node :: !string_concat_sites;
         Ok ty_string
       | _ ->
         (* lhs type not yet determined (e.g. `let mut acc = []`):
            disambiguate on the rhs rather than defaulting to String. *)
         let* rhs_ty = synth ctx rhs in
         (match repr rhs_ty with
          | TApp (TCon "Array", [elem]) ->
            let* () = unify_or_err lhs_ty (TApp (TCon "Array", [elem])) in
            Ok (TApp (TCon "Array", [elem]))
          | _ ->
            let* () = unify_or_err lhs_ty ty_string in
            let* () = unify_or_err rhs_ty ty_string in
            (* Slice 8b: also a String concat (lhs was undetermined). *)
            string_concat_sites := concat_node :: !string_concat_sites;
            Ok ty_string))
    end else begin
      let (lhs_ty, rhs_ty, result_ty) = type_of_binop ~level:ctx.level op in
      let* () = check ctx lhs lhs_ty in
      let* () = check ctx rhs rhs_ty in
      (* String-wall slice 9: `==`/`!=` are polymorphic ('a -> 'a -> Bool),
         so a String comparison lands here rather than in the [comparison]
         branch. After the checks pin [lhs_ty], record the node (physical
         identity) for elaboration to [ExprStringEq] — otherwise codegen
         lowers it to [I32Eq], comparing string *pointers* not bytes. *)
      (match op with
       | OpEq | OpNe ->
         (match repr lhs_ty with
          | TCon "String" -> string_eq_sites := concat_node :: !string_eq_sites
          | TCon "Float" -> float_binop_sites := concat_node :: !float_binop_sites
          | _ -> ())
       | _ -> ());
      Ok result_ty
    end

  (* Unary operators — OpNeg dispatches Int/Float on operand, like binops. *)
  | ExprUnary (op, operand) ->
    (match op with
     | OpNeg ->
       let* operand_ty = synth ctx operand in
       (match repr operand_ty with
        | TCon "Float" -> Ok ty_float
        | _ ->
          let* () = unify_or_err operand_ty ty_int in
          Ok ty_int)
     | OpDeref ->
       (* Lenient deref: `*e` peels one borrow layer when `e` is a
          reference type, but is the identity on a value type. Params
          declared with a `ref`/`mut` mode are lowered to their bare
          value type (the borrow checker tracks the actual borrow), so
          stdlib code that reads them via `*self` / `*other` must still
          type-check. Real `TRef`/`TMut`/`TOwn` still peel to the inner
          type. *)
       let* operand_ty = synth ctx operand in
       (match repr operand_ty with
        | TRef t | TMut t | TOwn t -> Ok t
        | t -> Ok t)
     | _ ->
       let (operand_ty, result_ty) = type_of_unop ~level:ctx.level op in
       let* () = check ctx operand operand_ty in
       Ok result_ty)

  (* Block *)
  | ExprBlock blk ->
    synth_block ctx blk

  (* Return — return type is Never (it doesn't produce a value locally) *)
  | ExprReturn expr_opt ->
    begin match expr_opt with
      | Some e ->
        let* _ty = synth ctx e in
        Ok ty_never
      | None ->
        Ok ty_never
    end

  (* Break / continue — diverging like return.  Loop-context check
     happens at the statement-walker boundary (StmtWhile/StmtFor flip
     ctx.in_loop); top-level break/continue is rejected there. #459. *)
  | ExprBreak _ ->
    if ctx.in_loop then Ok ty_never
    else Error (NotInLoop "break")
  | ExprContinue _ ->
    if ctx.in_loop then Ok ty_never
    else Error (NotInLoop "continue")

  (* Variant constructor: Type::Variant *)
  | ExprVariant ({ name = type_name; _ }, { name = variant_name; _ }) ->
    (* `T::C` names a constructor: read only constructor entries, never an
       ordinary value of the same name (a local `fn MkNat` must not build a
       hidden `Nat`). *)
    (* The written type name may be an alias or an import binding; its
       entries are keyed by the type's identity (#929). *)
    let type_id =
      match Option.bind (Hashtbl.find_opt ctx.type_env type_name) head_tcon with
      | Some id -> id
      | None -> type_name in
    begin match
      (match Hashtbl.find_opt ctx.name_types (variant_key type_id variant_name) with
       | Some sc -> Some (instantiate ctx.level sc)
       | None ->
         match Hashtbl.find_opt ctx.name_types (ctor_key variant_name) with
         | Some sc -> Some (instantiate ctx.level sc)
         | None -> None)
    with
      | Some ctor_ty -> Ok ctor_ty
      | None ->
        (* Unknown, or private to another module (an `opaque` type, #927).
           This used to return a fresh variable, so `T::Hidden(..)` built a
           value of an opaque type, and `Bogus::Thing` type-checked. *)
        Error (UnboundVariable variant_name)
    end

  (* Row restriction *)
  | ExprRowRestrict (obj, { name = field; _ }) ->
    let* obj_ty = synth ctx obj in
    let field_ty = fresh_tyvar ctx.level in
    let rest_row = fresh_rowvar ctx.level in
    let* () = unify_or_err obj_ty (TRecord (RExtend (field, field_ty, rest_row))) in
    Ok (TRecord rest_row)

  (* Span wrapper — unwrap and recurse *)
  | ExprSpan (inner, _span) ->
    synth ctx inner

  (* Effect handling *)
  | ExprHandle { eh_body; _ } ->
    synth ctx eh_body

  (* Resume *)
  | ExprResume expr_opt ->
    begin match expr_opt with
      | Some e -> synth ctx e
      | None -> Ok ty_unit
    end

  (* Try-catch-finally.
     Body type is synthesised first and becomes the overall result type.
     Each catch arm is type-checked against a fresh error-type variable
     (the effect system will constrain this once effect inference is
     complete) and its body type must unify with the result type.
     The finally block (if present) is checked for unit — its value is
     discarded at runtime; a non-unit finally type is a type error. *)
  | ExprTry { et_body; et_catch; et_finally } ->
    let* body_ty = synth_block ctx et_body in
    let result_ty = fresh_tyvar ctx.level in
    let* () = unify_or_err result_ty body_ty in
    let* () = match et_catch with
      | None -> Ok ()
      | Some arms ->
          (* All catch arms match against a single opaque error type. *)
          let err_ty = fresh_tyvar ctx.level in
          List.fold_left (fun acc (arm : match_arm) ->
            let* () = acc in
            let* bindings = check_pattern ctx arm.ma_pat err_ty in
            (* Save bindings that will be shadowed, then install new ones. *)
            let old = List.map (fun (n, _) ->
              (n, Hashtbl.find_opt ctx.name_types n)
            ) bindings in
            List.iter (fun (n, t) -> bind_var ctx n t) bindings;
            let* arm_ty = synth ctx arm.ma_body in
            let* () = unify_or_err result_ty arm_ty in
            (* Restore previous bindings. *)
            List.iter (fun (n, old_sc) ->
              match old_sc with
              | Some sc -> Hashtbl.replace ctx.name_types n sc
              | None    -> Hashtbl.remove ctx.name_types n
            ) old;
            Ok ()
          ) (Ok ()) arms
    in
    let* () = match et_finally with
      | None -> Ok ()
      | Some blk ->
          (* Finally must be unit — its value is always discarded. *)
          let* fin_ty = synth_block ctx blk in
          unify_or_err fin_ty ty_unit
    in
    (* issue #59: a catch-less `try` — including the `e?` desugar
       (parser.mly: `expr_postfix QUESTION`) — lets failure
       short-circuit out of the body, so the enclosing function
       performs `Partial`. A handled `try` (a catch arm is present)
       discharges the failure locally and adds no effect. This is the
       single concrete effect source wired for tracking-only v1; the
       row is enforced against the declared one in [check_fn_decl]. *)
    (match et_catch with
     | None ->
       ctx.current_eff <- Effect.union_eff ctx.current_eff (ESingleton "Partial")
     | Some _ -> ());
    Ok result_ty

  (* Unsafe *)
  | ExprUnsafe _ ->
    Ok (fresh_tyvar ctx.level)

(** Apply a function type to a list of arguments. *)
and apply_args (ctx : context) (fn_ty : ty) (args : expr list) : ty result =
  match args with
  | [] -> Ok fn_ty
  | arg :: rest ->
    let fn_ty' = repr fn_ty in
    match fn_ty' with
      | TArrow (param_ty, _q, ret_ty, _eff) ->
        let* () = check ctx arg param_ty in
        apply_args ctx ret_ty rest
      | TVar _ ->
        (* Unknown function type: create fresh arrow *)
        let param_ty = fresh_tyvar ctx.level in
        let ret_ty = fresh_tyvar ctx.level in
        let eff = fresh_effvar ctx.level in
        let q = lower_quantity QOmega in (* Default for unknown *)
        let* () = unify_or_err fn_ty' (TArrow (param_ty, q, ret_ty, eff)) in
        let* () = check ctx arg param_ty in
        apply_args ctx ret_ty rest
      | _ ->
        Error (NotAFunction fn_ty')
and synth_list (ctx : context) (exprs : expr list) : (ty list) result =
  List.fold_right (fun e acc ->
    let* tys = acc in
    let* ty = synth ctx e in
    Ok (ty :: tys)
  ) exprs (Ok [])

(** {1 Block and statement typing} *)

(** Returns true if an expression always diverges — i.e., it never produces
    a value in normal control flow. Used to give blocks a Never type when
    all paths exit via return. *)
and always_diverges (e : expr) : bool =
  match e with
  | ExprReturn _ -> true
  | ExprBreak _ -> true
  | ExprContinue _ -> true
  | ExprBlock blk -> block_always_diverges blk
  | ExprIf { ei_cond = _; ei_then; ei_else = Some else_e } ->
    always_diverges ei_then && always_diverges else_e
  | _ -> false

(** Returns true if a block always diverges (all paths return). *)
and block_always_diverges (blk : block) : bool =
  match blk.blk_expr with
  | Some e -> always_diverges e
  | None ->
    begin match List.rev blk.blk_stmts with
    | StmtExpr e :: _ -> always_diverges e
    | _ -> false
    end

(* A block is a scope: the names its `let`s bind end with it. Without the
   restore, a block-local `let x = 1` replaced the type of an outer `x` for
   the rest of the function, so `let x = "s"; if c { let x = 1; } x + 1` was
   accepted as an [Int] and returned "s1" at run time. *)
and synth_block (ctx : context) (blk : block) : ty result =
  let names =
    List.sort_uniq compare
      (List.concat_map (function
         | StmtLet { sl_pat; _ } -> pattern_binders sl_pat
         | _ -> []) blk.blk_stmts)
  in
  let saved = List.map (fun n -> (n, Hashtbl.find_opt ctx.name_types n)) names in
  let restore () =
    List.iter (fun (n, sc) ->
      match sc with
      | Some sc -> Hashtbl.replace ctx.name_types n sc
      | None -> Hashtbl.remove ctx.name_types n) saved
  in
  Fun.protect ~finally:restore (fun () -> synth_block_body ctx blk)

and synth_block_body (ctx : context) (blk : block) : ty result =
  (* Type-check each statement for side effects *)
  let* () = List.fold_left (fun acc stmt ->
    let* () = acc in
    check_stmt ctx stmt
  ) (Ok ()) blk.blk_stmts in
  (* The block's type is the type of the final expression, or Unit *)
  match blk.blk_expr with
  | Some e -> synth ctx e
  | None ->
    (* When all paths through the block diverge (every code path ends with
       return/break/etc.), the block has type Never rather than Unit. This
       allows functions declared as returning T to have bodies that exclusively
       use `return expr;` rather than a final expression. *)
    if block_always_diverges blk
    then Ok ty_never
    else Ok ty_unit

and check_stmt (ctx : context) (stmt : stmt) : unit result =
  match stmt with
  | StmtLet { sl_pat; sl_ty; sl_value; sl_mut = _; sl_quantity = _ } ->
    enter_level ctx;
    let* val_ty = begin match sl_ty with
      | Some te ->
        let ann_ty = lower_type_expr ctx te in
        let* () = check ctx sl_value ann_ty in
        Ok ann_ty
      | None ->
        synth ctx sl_value
    end in
    exit_level ctx;
    note_let_var_rhs sl_value val_ty;
    let* bindings = check_pattern ctx sl_pat val_ty in
    (* Bind each name to *its own* type. For a plain [let x = e] the sole
       binding's type is [val_ty], so this generalizes exactly as before;
       for a destructuring [let (a, b) = e] / record pattern each name is
       generalized at its component type rather than the whole tuple. *)
    List.iter (fun (name, ty) ->
      bind_scheme ctx name (generalize ctx ty)
    ) bindings;
    Ok ()
  | StmtExpr e ->
    let* _ty = synth ctx e in
    Ok ()
  | StmtAssign (lhs, AssignEq, rhs) ->
    let* lhs_ty = synth ctx lhs in
    let* () = check ctx rhs lhs_ty in
    (* ISO-1: `b = a` copies or moves `a` exactly as `let b = a` does. *)
    note_let_var_rhs rhs lhs_ty;
    Ok ()
  | StmtAssign (lhs, op, rhs) ->
    (* #478: `x op= y` is `x = x op y`, so it is checked as that binary
       operation: `s -= "b"` on a String and `b /= c` on a Bool are type
       errors, as `s - "b"` and `b / c` are. The node built here is checked
       and then dropped; its Float case is recorded against [lhs], which
       stays in the program. *)
    let bop = match op with
      | AssignAdd -> OpAdd | AssignSub -> OpSub | AssignMul -> OpMul
      | AssignDiv | AssignEq -> OpDiv
    in
    let node = ExprBinary (lhs, bop, rhs) in
    let* _result_ty = synth ctx node in
    if List.memq node !float_binop_sites then begin
      float_binop_sites := List.filter (fun e -> e != node) !float_binop_sites;
      float_assign_sites := lhs :: !float_assign_sites
    end;
    Ok ()
  | StmtWhile (cond, body) ->
    let* () = check ctx cond ty_bool in
    let prev = ctx.in_loop in
    ctx.in_loop <- true;
    let res = synth_block ctx body in
    ctx.in_loop <- prev;
    let* _ty = res in
    Ok ()
  | StmtFor (pat, iter_expr, body) ->
    let* iter_ty = synth ctx iter_expr in
    let elem_ty = fresh_tyvar ctx.level in
    let* () = unify_or_err iter_ty (TApp (TCon "Array", [elem_ty])) in
    let* bindings = check_pattern ctx pat elem_ty in
    let old = List.map (fun (n, _) ->
      (n, Hashtbl.find_opt ctx.name_types n)
    ) bindings in
    List.iter (fun (n, t) -> bind_var ctx n t) bindings;
    let prev = ctx.in_loop in
    ctx.in_loop <- true;
    let res = synth_block ctx body in
    ctx.in_loop <- prev;
    let* _ty = res in
    List.iter (fun (n, old_sc) ->
      match old_sc with
      | Some sc -> Hashtbl.replace ctx.name_types n sc
      | None -> Hashtbl.remove ctx.name_types n
    ) old;
    Ok ()

(** {1 Checking mode (mode ⇐)} *)

(** Check that an expression has the expected type, constraining inference
    variables in place. A zero-parameter lambda checked against an arrow
    requires a [Unit] argument and checks its body against the return type.
    Returns typing or unification errors and propagates annotation-lowering
    exceptions as in [synth]. *)
and check (ctx : context) (expr : expr) (expected : ty) : unit result =
  match expr with
  (* Lambda against arrow type: check mode is more precise.
     We peel the expected arrow type one param at a time.  For each param:
     - If the param has an explicit quantity annotation, we verify it is
       consistent with the arrow quantity from the expected type.
     - The arrow quantity from the expected type is used as the definitive
       quantity for binding (so an unannotated lambda param correctly inherits
       the quantity from its context, e.g. a @linear annotation on the let). *)
  | ExprLambda { elam_params; elam_body; elam_ret_ty = _ }
    when (match repr expected with TArrow _ -> true | _ -> false) ->
    let rec peel_arrows ty params =
      match params, repr ty with
      | [], _ -> Ok ()
      | p :: rest, TArrow (param_ty, q, ret_ty, _eff) ->
        (* Validate explicit quantity annotation against the expected arrow. *)
        let* () = match p.p_quantity with
          | Some pq ->
            let pq' = lower_quantity pq in
            if pq' = q then Ok ()
            else Error (TypeMismatch {
              expected = TArrow (param_ty, q,   ret_ty, EPure);
              got      = TArrow (param_ty, pq', ret_ty, EPure);
            })
          | None -> Ok ()
        in
        bind_var ctx p.p_name.name param_ty;
        peel_arrows ret_ty rest
      | _ -> synth_and_unify ctx expr expected
    in
    let old = List.map (fun (p : param) ->
      (p.p_name.name, Hashtbl.find_opt ctx.name_types p.p_name.name)
    ) elam_params in
    let* () = peel_arrows expected elam_params in
    (* Now check the body against the final return type. A zero-parameter
       lambda checked against `() -> T` (= `Unit -> T`) consumes the unit
       parameter: its body has type `T`. *)
    let* final_ret =
      if elam_params = [] then
        match repr expected with
        | TArrow (param_ty, _, ret, _) ->
          let* () = unify_or_err param_ty Types.ty_nullary in
          Ok ret
        | _ -> Ok expected
      else
        Ok (List.fold_left (fun ty _ ->
          match repr ty with
          | TArrow (_, _, ret, _) -> ret
          | _ -> ty
        ) expected elam_params) in
    let* () = check ctx elam_body final_ret in
    (* Restore *)
    List.iter (fun (n, old_sc) ->
      match old_sc with
      | Some sc -> Hashtbl.replace ctx.name_types n sc
      | None -> Hashtbl.remove ctx.name_types n
    ) old;
    Ok ()

  (* If without else against Unit *)
  | ExprIf { ei_cond; ei_then; ei_else = None } ->
    let* () = check ctx ei_cond ty_bool in
    let* () = check ctx ei_then ty_unit in
    unify_or_err expected ty_unit

  (* Default: synth and unify *)
  | _ ->
    synth_and_unify ctx expr expected

and synth_and_unify (ctx : context) (expr : expr) (expected : ty) : unit result =
  let* got = synth ctx expr in
  unify_or_err expected got

(** {1 String-concat elaboration (slice 8b)} *)

(* Rewrite every `++` node {!synth} recorded as a String concat into
   [ExprStringConcat], leaving array `++` as [ExprBinary _ OpConcat _]. The
   traversal mirrors {!Resolve.lower_expr} exactly so it is total over the
   expression grammar — any constructor it failed to descend into would leave
   a String `++` un-elaborated, where the slice-8a guard would (loudly) catch
   the obvious cases and a var-var case could still miscompile. *)
let poly_builtin_shadowed : string list ref = ref []

(** #560: monomorphic lowering for a recorded `slice`/`show` call, from the
    argument type (first parameter of the instantiated [fty]). Cases the
    backends do not agree on are renamed to `__show_unsupported:<Type>`, so
    core-WASM codegen reports them by name instead of "unbound `show`". *)
let elab_poly_builtin (id : ident) (fty : ty) (args : expr list) : expr =
  let arg_ty = match repr fty with TArrow (a, _, _, _) -> Some (repr a) | _ -> None in
  let call name = ExprApp (ExprVar { id with name }, args) in
  match id.name, arg_ty, args with
  (* #836: `__builtin:` names cannot be written in source, so a program's
     own `string_slice` / `int_to_string` never captures these calls. *)
  | "slice", Some (TCon "String"), _ -> call "__builtin:string_slice"
  (* #831 / ADR-0029: `len` on a String counts Unicode scalar values, which
     core wasm cannot read off the length word (that is the octet count, and
     arrays share the arm), so the String case gets its own lowering. *)
  | "len", Some (TCon "String"), _ -> call "__builtin:string_len"
  | "len", Some (TApp (TCon "Array", _)), _ -> ExprApp (ExprVar id, args)
  (* Any other argument type (a type parameter, an unresolved variable): core
     wasm cannot tell a String's scalar count from an array's length word, so
     the call is renamed for a loud, named refusal instead of silently
     reading octets. *)
  | "len", Some t, _ ->
    let tname = match t with TCon c -> c | TApp (TCon c, _) -> c | _ -> "this type" in
    call ("__len_unresolved:" ^ tname)
  | "show", Some (TCon "Int"), _ -> call "__builtin:int_to_string"
  | "show", Some (TCon "Bool"), [b] ->
    ExprIf { ei_cond = b;
             ei_then = ExprLit (LitString ("true", id.span));
             ei_else = Some (ExprLit (LitString ("false", id.span))) }
  | "show", Some t, _ ->
    let tname = match t with TCon c -> c | TApp (TCon c, _) -> c | _ -> "this type" in
    call ("__show_unsupported:" ^ tname)
  | _ -> ExprApp (ExprVar id, args)

(** #478. An expression whose evaluation has no effect and gives the same
    value each time, so reading it twice is reading it once. *)
let rec pure_expr (e : expr) : bool =
  match e with
  | ExprVar _ | ExprLit _ | ExprVariant _ -> true
  | ExprSpan (e', _) | ExprField (e', _) | ExprTupleIndex (e', _) -> pure_expr e'
  | ExprIndex (a, i) -> pure_expr a && pure_expr i
  | ExprUnary ((OpNeg | OpNot | OpBitNot), e') -> pure_expr e'
  | ExprBinary (a, (OpAdd | OpSub | OpMul | OpEq | OpNe | OpLt | OpLe
                   | OpGt | OpGe | OpBitAnd | OpBitOr | OpBitXor), b) ->
    pure_expr a && pure_expr b
  | _ -> false

let hoist_counter = ref 0

(** Bind [e] to a fresh name unless it is pure and not [force]d. The name
    cannot be written in a program: the lexer reserves the `__div_` prefix.
    It is a legal name in every target language. *)
let hoist_value ?(force = false) (e : expr) : stmt list * expr =
  if (not force) && pure_expr e then ([], e)
  else begin
    incr hoist_counter;
    let id = { name = Printf.sprintf "__div_%d" !hoist_counter; span = Span.dummy } in
    ([ StmtLet { sl_mut = false; sl_quantity = None; sl_pat = PatVar id;
                 sl_ty = None; sl_value = e } ],
     ExprVar id)
  end

(** Split an assignment place into the bindings of its impure parts, in
    source order, and a pure place. Bases are bound by reference (arrays
    and records are shared on the JS backends this serves), so a write
    through the bound name is a write to the original. *)
let rec hoist_place (p : expr) : stmt list * expr =
  match p with
  | ExprSpan (p', sp) -> let (s, q) = hoist_place p' in (s, ExprSpan (q, sp))
  | ExprField (b, f) -> let (s, b') = hoist_value b in (s, ExprField (b', f))
  | ExprTupleIndex (b, i) ->
    let (s, b') = hoist_value b in (s, ExprTupleIndex (b', i))
  | ExprIndex (b, i) ->
    (* A pure base is not a stable one: an index with an effect can replace
       what the base reads (`rows[0][f(rows)]`, where [f] reassigns
       `rows[0]`). JS reads the base first, so when the index has an effect
       the base is bound first, pure or not. *)
    let (s1, b') = hoist_value ~force:(not (pure_expr i)) b in
    let (s2, i') = hoist_value i in
    (s1 @ s2, ExprIndex (b', i'))
  | _ -> ([], p)

let rec elab_expr (e : expr) : expr =
  match e with
  | ExprBinary (l, op, r) ->
    let l' = elab_expr l in
    let r' = elab_expr r in
    if !division_only then
      (if op = OpDiv && List.memq e !float_binop_sites
       then ExprFloatBinary (l', op, r')
       else ExprBinary (l', op, r'))
    else if List.memq e !string_concat_sites
    then ExprStringConcat (l', r')
    else if List.memq e !string_eq_sites
    then ExprStringEq (l', r', (match op with OpNe -> true | _ -> false))
    else if List.memq e !string_rel_sites
    then ExprStringRel (l', r', op)
    else if List.memq e !float_binop_sites
    then ExprFloatBinary (l', op, r')
    else ExprBinary (l', op, r')
  | ExprStringConcat (l, r) -> ExprStringConcat (elab_expr l, elab_expr r)
  | ExprStringEq (l, r, neg) -> ExprStringEq (elab_expr l, elab_expr r, neg)
  | ExprStringRel (l, r, op) -> ExprStringRel (elab_expr l, elab_expr r, op)
  | ExprFloatBinary (l, op, r) -> ExprFloatBinary (elab_expr l, op, elab_expr r)
  | ExprSpan (e', sp) -> ExprSpan (elab_expr e', sp)
  | ExprLit _ | ExprVar _ | ExprVariant _ -> e
  | ExprField (base, fld) ->
    (* Float heap wall: rewrite `r.f` on a closed float-bearing record. *)
    (match List.assq_opt e (wasm_sites cell_field_sites) with
     | Some (offset, is_f64) -> ExprCellField (elab_expr base, offset, is_f64)
     | None -> ExprField (elab_expr base, fld))
  | ExprCellField (base, off, k) -> ExprCellField (elab_expr base, off, k)
  | ExprLet r ->
    ExprLet { r with el_value = elab_expr r.el_value;
                     el_body = Option.map elab_expr r.el_body }
  | ExprIf r ->
    ExprIf { ei_cond = elab_expr r.ei_cond;
             ei_then = elab_expr r.ei_then;
             ei_else = Option.map elab_expr r.ei_else }
  | ExprMatch r ->
    ExprMatch { em_scrutinee = elab_expr r.em_scrutinee;
                em_arms = List.map elab_arm r.em_arms }
  | ExprLambda r -> ExprLambda { r with elam_body = elab_expr r.elam_body }
  | ExprApp (f, args) ->
    let args' = List.map elab_expr args in
    (match List.assq_opt e (wasm_sites poly_builtin_sites), f with
     | Some fty, ExprVar ({ name; _ } as id)
       when not (List.mem name !poly_builtin_shadowed) ->
       elab_poly_builtin id fty args'
     | _ -> ExprApp (elab_expr f, args'))
  | ExprTupleIndex (e1, i) ->
    (* Float heap wall: rewrite a float-bearing tuple's `t.i` into the cell load. *)
    (match List.assq_opt e (wasm_sites cell_tuple_index_sites) with
     | Some is_f64 -> ExprCellTupleIndex (elab_expr e1, i, is_f64)
     | None -> ExprTupleIndex (elab_expr e1, i))
  | ExprCellTupleIndex (e1, i, k) -> ExprCellTupleIndex (elab_expr e1, i, k)
  | ExprIndex (a, i) ->
    (* Float heap wall: rewrite a `Float`-yielding index into the f64 load. *)
    if List.memq e (wasm_sites float_heap_sites)
    then ExprFloatIndex (elab_expr a, elab_expr i)
    else ExprIndex (elab_expr a, elab_expr i)
  | ExprFloatIndex (a, i) -> ExprFloatIndex (elab_expr a, elab_expr i)
  | ExprTuple es ->
    (* Float heap wall: rewrite a float-bearing tuple into uniform 8-byte cells. *)
    (match List.assq_opt e (wasm_sites cell_tuple_sites) with
     | Some kinds -> ExprCellTuple (List.map2 (fun el k -> (elab_expr el, k)) es kinds)
     | None -> ExprTuple (List.map elab_expr es))
  | ExprCellTuple kes -> ExprCellTuple (List.map (fun (el, k) -> (elab_expr el, k)) kes)
  | ExprArray es ->
    (* Float heap wall: rewrite an [Float]-element array into 8-byte f64 cells. *)
    if List.memq e (wasm_sites float_heap_sites)
    then ExprFloatArray (List.map elab_expr es)
    else ExprArray (List.map elab_expr es)
  | ExprFloatArray es -> ExprFloatArray (List.map elab_expr es)
  | ExprRecord r ->
    (* Float heap wall: rewrite a closed float-bearing record literal. *)
    (match List.assq_opt e (wasm_sites cell_record_sites) with
     | Some kinds ->
       ExprCellRecord (List.map (fun (id, eo) ->
         let v = match eo with Some ex -> elab_expr ex | None -> ExprVar id in
         let is_f64 = match List.assoc_opt id.name kinds with Some b -> b | None -> false in
         (id, v, is_f64)) r.er_fields)
     | None ->
       ExprRecord
         { er_fields =
             List.map (fun (id, eo) -> (id, Option.map elab_expr eo)) r.er_fields;
           er_spread = Option.map elab_expr r.er_spread })
  | ExprCellRecord fs ->
    ExprCellRecord (List.map (fun (id, ex, k) -> (id, elab_expr ex, k)) fs)
  | ExprRowRestrict (e1, id) -> ExprRowRestrict (elab_expr e1, id)
  | ExprUnary (op, e1) -> ExprUnary (op, elab_expr e1)
  | ExprBlock b -> ExprBlock (elab_block b)
  | ExprReturn eo -> ExprReturn (Option.map elab_expr eo)
  | ExprBreak _ | ExprContinue _ -> e
  | ExprTry r ->
    ExprTry { et_body = elab_block r.et_body;
              et_catch = Option.map (List.map elab_arm) r.et_catch;
              et_finally = Option.map elab_block r.et_finally }
  | ExprHandle r ->
    ExprHandle { eh_body = elab_expr r.eh_body;
                 eh_handlers = List.map elab_handler r.eh_handlers }
  | ExprResume eo -> ExprResume (Option.map elab_expr eo)
  | ExprUnsafe ops -> ExprUnsafe (List.map elab_unsafe ops)

and elab_arm a =
  { a with ma_guard = Option.map elab_expr a.ma_guard;
           ma_body = elab_expr a.ma_body }

and elab_handler = function
  | HandlerReturn (p, e) -> HandlerReturn (p, elab_expr e)
  | HandlerOp (id, ps, e) -> HandlerOp (id, ps, elab_expr e)

and elab_unsafe = function
  | UnsafeRead e -> UnsafeRead (elab_expr e)
  | UnsafeWrite (a, b) -> UnsafeWrite (elab_expr a, elab_expr b)
  | UnsafeOffset (a, b) -> UnsafeOffset (elab_expr a, elab_expr b)
  | UnsafeTransmute (t1, t2, e) -> UnsafeTransmute (t1, t2, elab_expr e)
  | UnsafeForget e -> UnsafeForget (elab_expr e)

and elab_block b =
  { blk_stmts = List.concat_map elab_stmt b.blk_stmts;
    blk_expr = Option.map elab_expr b.blk_expr }

and elab_stmt = function
  | StmtLet r -> [ StmtLet { r with sl_value = elab_expr r.sl_value } ]
  | StmtExpr e -> [ StmtExpr (elab_expr e) ]
  | StmtAssign (a, AssignDiv, b) when !division_only ->
    (* #478: `x /= y` becomes `x = x / y`, its division marked Float or
       left Int like any other. The place's subexpressions that are not
       pure are bound first, in source order, so each is evaluated once:
       place, then the read of it, then [b], then the write. *)
    let float = List.memq a !float_assign_sites in
    let (pre, place) = hoist_place (elab_expr a) in
    let b' = elab_expr b in
    pre @ [ StmtAssign (place, AssignEq,
                        if float then ExprFloatBinary (place, OpDiv, b')
                        else ExprBinary (place, OpDiv, b')) ]
  | StmtAssign (a, op, b) -> [ StmtAssign (elab_expr a, op, elab_expr b) ]
  | StmtWhile (e, b) -> [ StmtWhile (elab_expr e, elab_block b) ]
  | StmtFor (p, e, b) -> [ StmtFor (p, elab_expr e, elab_block b) ]

let elab_fn_body = function
  | FnBlock b -> FnBlock (elab_block b)
  | FnExpr e -> FnExpr (elab_expr e)
  | FnExtern -> FnExtern

let elab_top = function
  | TopFn fd -> TopFn { fd with fd_body = elab_fn_body fd.fd_body }
  | TopConst r -> TopConst { r with tc_value = elab_expr r.tc_value }
  | TopImpl ib ->
    TopImpl { ib with ib_items = List.map (function
      | ImplFn fd -> ImplFn { fd with fd_body = elab_fn_body fd.fd_body }
      | ImplType _ as it -> it) ib.ib_items }
  | TopTrait td ->
    TopTrait { td with trd_items = List.map (function
      | TraitFnDefault fd ->
        TraitFnDefault { fd with fd_body = elab_fn_body fd.fd_body }
      | other -> other) td.trd_items }
  | (TopType _ | TopEffect _ | TopExternType _ | TopExternFn _) as t -> t

(** Rewrite the String case of `++` to {!Ast.ExprStringConcat} across [program],
    using the sites {!synth} recorded during type-checking. Pure apart from
    clearing the recorded sites; returns [program] unchanged when nothing was
    recorded. Intended to run on the wasm-codegen path only (the interpreter
    and other backends handle String `++` directly). *)
let elaborate_string_concat (program : program) : program =
  (* Drives both the slice-8b String-`++` rewrite and the slice-9 String
     `==`/`!=` rewrite — [elab_expr] consults both site lists, so one walk
     (and the existing single wasm-path call site) covers both. *)
  let any_sites =
    !string_concat_sites <> [] || !string_eq_sites <> [] || !string_rel_sites <> []
    || !float_binop_sites <> [] || !float_heap_sites <> []
    || !cell_tuple_sites <> [] || !cell_tuple_index_sites <> []
    || !cell_record_sites <> [] || !cell_field_sites <> []
    || !poly_builtin_sites <> []
  in
  (* #560: a program that defines its own `slice`/`show`/`len` keeps calling it. *)
  let poly n = n = "slice" || n = "show" || n = "len" in
  poly_builtin_shadowed :=
    List.filter_map (function
      | TopFn fd when poly fd.fd_name.name -> Some fd.fd_name.name
      | TopExternFn { ef_name; _ } when poly ef_name.name -> Some ef_name.name
      | _ -> None) program.prog_decls;
  let result =
    if any_sites
    then { program with prog_decls = List.map elab_top program.prog_decls }
    else program
  in
  reset_string_concat_sites ();
  reset_string_eq_sites ();
  reset_string_rel_sites ();
  reset_float_binop_sites ();
  reset_float_heap_sites ();
  reset_cell_tuple_sites ();
  reset_cell_tuple_index_sites ();
  reset_cell_record_sites ();
  reset_cell_field_sites ();
  reset_poly_builtin_sites ();
  float_assign_sites := [];
  result

(** #478. Mark, in a program {!check_program} has just accepted, which
    divisions are Float: a Float `/` becomes {!Ast.ExprFloatBinary} with
    [OpDiv], and `x /= y` becomes `x = x / y` with its division marked the
    same way. Every `/` left unmarked is then an Int division. That is a
    fact of typing, not a guess: a `/` whose left operand is not already
    `Float` is checked as `Int -> Int -> Int`. Backends whose target divides
    in floating point (Bun, Deno, JS, userscript) truncate every unmarked
    `/`, and refuse a program whose [prog_typed_div] is false.

    Run it after each module's check and before flattening: flattening
    rebuilds declarations, which loses the physical identity the sites are
    keyed by. It rewrites nothing else, and clears the division sites. *)
let elaborate_division (program : program) : program =
  let decls = program.prog_decls in
  match Checked_divisions.find_opt checked_divisions decls with
  | None ->
    invalid_arg
      "Typecheck.elaborate_division: the program was not accepted by \
       check_program, or was rebuilt after it (#478)"
  | Some (binops, assigns) ->
    let saved = (!float_binop_sites, !float_assign_sites) in
    float_binop_sites := binops;
    float_assign_sites := assigns;
    division_only := true;
    Fun.protect
      ~finally:(fun () ->
          division_only := false;
          float_binop_sites := fst saved;
          float_assign_sites := snd saved)
      (fun () ->
         { program with prog_decls = List.map elab_top decls;
                        prog_typed_div = true })

(** {1 Declaration checking} *)

(** Register built-in types and functions. *)
let register_builtins (ctx : context) : unit =
  (* Arithmetic builtins *)
  let int_binop = TArrow (ty_int, QOmega, TArrow (ty_int, QOmega, ty_int, EPure), EPure) in
  let float_binop = TArrow (ty_float, QOmega, TArrow (ty_float, QOmega, ty_float, EPure), EPure) in
  bind_var ctx "print" (TArrow (ty_string, QOmega, ty_unit, ESingleton "IO"));
  bind_var ctx "println" (TArrow (ty_string, QOmega, ty_unit, ESingleton "IO"));
  (* ADR-015 S4a (#180): WASI clock primitive. `clock_now_ms(clock_id)`
     -> Int (monotonic/realtime milliseconds, clock_id 0=realtime/
     1=monotonic). Tracking effect `Time` (reserved). Lowers to a
     `wasi_snapshot_preview1.clock_time_get` import on the wasm
     target; on the S3 component path the reactor adapter bridges to
     `wasi:clocks`. *)
  bind_var ctx "clock_now_ms"
    (TArrow (ty_int, QOmega, ty_int, ESingleton "Time"));
  (* ADR-015 S4b (#180): WASI environment / argv COUNTS. The Unit arg
     satisfies the zero-param-fn collapse wart (`fn()->T` lowers to
     bare `T`; callable zero-arg builtins take `Unit -> R`). String
     accessors (env_at/arg_at) need byte-level wasm IR ops — tracked
     follow-up. Effect row `Time` (reserved). *)
  bind_var ctx "env_count" (TArrow (ty_unit, QOmega, ty_int, ESingleton "Time"));
  bind_var ctx "arg_count" (TArrow (ty_unit, QOmega, ty_int, ESingleton "Time"));
  (* ADR-015 S5 (#180): env_at(i) / arg_at(i) -> String / Time.
     Lowers via [Wasi_runtime.gen_str_at_via_get] (8-local scratch +
     byte-scan + heap-allocated AS string). Effect row matches the
     count siblings since they share the WASI environ/args surface. *)
  bind_var ctx "env_at" (TArrow (ty_int, QOmega, ty_string, ESingleton "Time"));
  bind_var ctx "arg_at" (TArrow (ty_int, QOmega, ty_string, ESingleton "Time"));
  (* ADR-015 S6b (#180): WASI socket primitive. `net_shutdown(fd, how)`
     -> Int errno (0 on success, ENOTSOCK on a non-socket fd, etc.).
     `how`: 1 = RD, 2 = WR, 3 = RDWR. Lowers to a
     `wasi_snapshot_preview1.sock_shutdown` import; under the S3+S6a
     component path the command adapter bridges to `wasi:sockets/tcp`.
     Larger socket primitives (recv/send/accept) need byte-level wasm
     IR for buffer / network-address marshalling and remain a tracked
     follow-up alongside env_at/arg_at. Effect row `Net`. *)
  bind_var ctx "net_shutdown"
    (TArrow (ty_int, QOmega,
             TArrow (ty_int, QOmega, ty_int, ESingleton "Net"),
             ESingleton "Net"));
  (* ADR-015 S5 (#485): native wasi:filesystem. Effect row `File`
     (reserved). file_open returns fd (>=0) or -errno; file_read
     returns a length-prefixed string (empty on error); file_fd_write
     / file_close return errno. *)
  bind_var ctx "file_open"
    (TArrow (ty_string, QOmega,
             TArrow (ty_int, QOmega, ty_int, ESingleton "File"),
             ESingleton "File"));
  bind_var ctx "file_read"
    (TArrow (ty_int, QOmega,
             TArrow (ty_int, QOmega, ty_string, ESingleton "File"),
             ESingleton "File"));
  bind_var ctx "file_fd_write"
    (TArrow (ty_int, QOmega,
             TArrow (ty_string, QOmega, ty_int, ESingleton "File"),
             ESingleton "File"));
  bind_var ctx "file_close"
    (TArrow (ty_int, QOmega, ty_int, ESingleton "File"));
  (* #487: sock_recv / sock_send / sock_accept. Effect row `Net`. *)
  bind_var ctx "net_recv"
    (TArrow (ty_int, QOmega,
             TArrow (ty_int, QOmega, ty_string, ESingleton "Net"),
             ESingleton "Net"));
  bind_var ctx "net_send"
    (TArrow (ty_int, QOmega,
             TArrow (ty_string, QOmega, ty_int, ESingleton "Net"),
             ESingleton "Net"));
  bind_var ctx "net_accept"
    (TArrow (ty_int, QOmega, ty_int, ESingleton "Net"));
  bind_var ctx "eprint" (TArrow (ty_string, QOmega, ty_unit, ESingleton "IO"));
  bind_var ctx "eprintln" (TArrow (ty_string, QOmega, ty_unit, ESingleton "IO"));
  bind_var ctx "read_line"
    (TArrow (ty_unit, QOmega, TApp (TCon "Result", [ty_string; ty_string]), ESingleton "IO"));
  bind_var ctx "int_to_string" (TArrow (ty_int, QOmega, ty_string, EPure));
  bind_var ctx "int" (TArrow (ty_float, QOmega, ty_int, EPure));
  bind_var ctx "float" (TArrow (ty_int, QOmega, ty_float, EPure));
  bind_var ctx "float_to_string" (TArrow (ty_float, QOmega, ty_string, EPure));
  bind_var ctx "string_length" (TArrow (ty_string, QOmega, ty_int, EPure));
  (* Unicode / UTF-8 octet primitives — backend-independent by contract
     (docs/UNICODE-STRINGS.adoc). Code points are [Int] (Unicode scalar
     values), not [Char]: Char is one octet on the interpreter and wasm. *)
  bind_var ctx "utf8_byte_length" (TArrow (ty_string, QOmega, ty_int, EPure));
  bind_var ctx "code_points"
    (TArrow (ty_string, QOmega, TApp (TCon "Array", [ty_int]), EPure));
  bind_var ctx "string_from_code_points"
    (TArrow (TApp (TCon "Array", [ty_int]), QOmega, ty_string, EPure));
  bind_var ctx "sqrt" (TArrow (ty_float, QOmega, ty_float, EPure));
  bind_var ctx "abs" int_binop;
  bind_var ctx "max" int_binop;
  bind_var ctx "min" int_binop;
  bind_var ctx "pow_float" float_binop;
  (* `len` / `show` are TRULY polymorphic — bound as generalized schemes
     so each call site instantiates a fresh tyvar. v2.5/v2.6 mistakenly
     bound them via bind_var as `'a -> _` with a SINGLE SHARED tyvar:
     the first `len(String)` pinned it, then `len([T])` failed with
     `Unify TypeMismatch (String, Array[T])` (diagnosed via the sb7
     minimal repro; blocked the ubicity#30 storage port). issue #122. *)
  let poly1 (body_of : ty -> ty) : scheme =
    let tv = fresh_tyvar 0 in
    let v = (match tv with
      | TVar r -> (match !r with Unbound (v, _) -> v | _ -> assert false)
      | _ -> assert false) in
    { sc_tyvars = [(v, Types.KType)]; sc_effvars = []; sc_rowvars = [];
      sc_body = body_of tv }
  in
  bind_scheme ctx "len" (poly1 (fun a -> TArrow (a, QOmega, ty_int, EPure)));
  (* slice : a -> Int -> Int -> a  (issue #135 slice 2; arrays and strings,
     mirroring `len`'s permissive `a`).  Curried like other builtin schemes. *)
  bind_scheme ctx "slice"
    (poly1 (fun a ->
       TArrow (a, QOmega,
         TArrow (ty_int, QOmega,
           TArrow (ty_int, QOmega, a, EPure), EPure), EPure)));
  (* Honest string/char primitives underpinning stdlib/string.affine
     (issue #122 v2.5). Concrete String/Char types; the Deno-ESM backend
     lowers each to a JS intrinsic. char ::= TCon "Char". *)
  let ty_char = TCon "Char" in
  (* Option/Result type constructors, used only to spell the *types* of
     builtin signatures (parse_int, read_file, …) — not the value
     constructors. *)
  let opt t = TApp (TCon "Option", [t]) in
  let res a b = TApp (TCon "Result", [a; b]) in
  (* #138: Some/None/Ok/Err are no longer seeded as polymorphic builtin
     schemes. The stdlib now resolves them through the proper module
     path — prelude.affine declares `type Option`/`type Result` and
     every consumer does `use prelude::{Some, None, Ok, Err}`. Removing
     the b895374 / #122 front-end band-aid keeps it from becoming
     load-bearing now that real resolution + the module model have
     landed (stdlib 19/19). Codegen still provides the runtime. *)
  let fresh_named () =
    let tv = fresh_tyvar 0 in
    let v = (match tv with
      | TVar r -> (match !r with Unbound (v, _) -> v | _ -> assert false)
      | _ -> assert false) in
    (v, tv)
  in
  (* [RuntimeError(String)] is the interpreter's builtin exception variant
     (see [Interp]: panics surface as [VVariant ("RuntimeError", VString
     msg)]). The honest stdlib pattern-matches it in [try/catch] arms
     (stdlib/testing.affine, stdlib/result.affine). The catch error type is
     opaque (a fresh tyvar per [try]), so the result is left polymorphic and
     unifies with whatever the arm expects. *)
  let (v_rte, t_rte) = fresh_named () in
  let rte_ty = TArrow (ty_string, QOmega, t_rte, EPure) in
  bind_scheme ctx "RuntimeError"
    { sc_tyvars = [(v_rte, Types.KType)]; sc_effvars = []; sc_rowvars = [];
      sc_body = rte_ty };
  Hashtbl.replace ctx.constructor_env "RuntimeError" rte_ty;
  Hashtbl.replace ctx.name_types (ctor_key "RuntimeError")
    { sc_tyvars = [(v_rte, Types.KType)]; sc_effvars = []; sc_rowvars = [];
      sc_body = rte_ty };
  bind_var ctx "string_get"
    (TArrow (ty_string, QOmega, TArrow (ty_int, QOmega, ty_char, EPure), EPure));
  bind_var ctx "string_sub"
    (TArrow (ty_string, QOmega,
       TArrow (ty_int, QOmega,
         TArrow (ty_int, QOmega, ty_string, EPure), EPure), EPure));
  bind_var ctx "string_find"
    (TArrow (ty_string, QOmega,
       TArrow (ty_string, QOmega, ty_int, EPure), EPure));
  bind_var ctx "to_lowercase" (TArrow (ty_string, QOmega, ty_string, EPure));
  bind_var ctx "to_uppercase" (TArrow (ty_string, QOmega, ty_string, EPure));
  bind_var ctx "trim"         (TArrow (ty_string, QOmega, ty_string, EPure));
  bind_var ctx "parse_int"    (TArrow (ty_string, QOmega, opt ty_int, EPure));
  bind_var ctx "parse_float"  (TArrow (ty_string, QOmega, opt ty_float, EPure));
  bind_var ctx "char_to_int"  (TArrow (ty_char, QOmega, ty_int, EPure));
  bind_var ctx "int_to_char"  (TArrow (ty_int, QOmega, ty_char, EPure));
  (* One Char as a one-character String. Without it, code that builds a
     String from code points had no total route: string_from_char_code
     keeps only the low 8 bits. *)
  bind_var ctx "char_to_string" (TArrow (ty_char, QOmega, ty_string, EPure));
  (* Checked scalar text (ADR-0029). A String is a sequence of Unicode
     scalar values on every backend, but a JS host can pass a string with a
     lone surrogate through an export, and the String index ops then throw.
     [ScalarText] is a keyword type with no constructor: [scalar_text] is
     the only way to make one, so a function that takes ScalarText knows its
     caller checked the text. The check is total (None, never a throw);
     [scalar_text_to_string] gives the String back. Not Copy, like String. *)
  let ty_scalar_text = TCon "ScalarText" in
  bind_var ctx "scalar_text" (TArrow (ty_string, QOmega, opt ty_scalar_text, EPure));
  bind_var ctx "scalar_text_to_string"
    (TArrow (ty_scalar_text, QOmega, ty_string, EPure));
  (* Byte-oriented String accessors underpinning stdlib/encoding.affine's
     base64. Unlike string_get/int_to_char (which traffic in [Char] and, on
     the interpreter, clamp to ASCII), these go String<->Int directly so a
     byte 0..255 round-trips on both the interpreter and the Deno-ESM
     backend. string_from_char_code masks its argument to the low 8 bits. *)
  bind_var ctx "string_char_code_at"
    (TArrow (ty_string, QOmega, TArrow (ty_int, QOmega, ty_int, EPure), EPure));
  bind_var ctx "string_from_char_code"
    (TArrow (ty_int, QOmega, ty_string, EPure));
  bind_scheme ctx "show"
    (poly1 (fun a -> TArrow (a, QOmega, ty_string, EPure)));
  builtin_poly_schemes :=
    List.filter_map (fun n ->
        Option.map (fun sc -> (n, sc)) (Hashtbl.find_opt ctx.name_types n))
      [ "slice"; "show"; "len" ];
  (* Reconcile with the resolver builtin-seed list (resolve.ml seed_builtins):
     file-I/O / env / time / float-math builtins were seeded for resolution
     but never typed here, so stdlib files using them failed typecheck with
     "Unbound variable". Signatures per the io.affine / math.affine headers. *)
  (* File I/O — effectful, Result/Option-returning *)
  bind_var ctx "read_file"
    (TArrow (ty_string, QOmega, res ty_string ty_string, ESingleton "IO"));
  bind_var ctx "write_file"
    (TArrow (ty_string, QOmega,
       TArrow (ty_string, QOmega, res ty_unit ty_string, ESingleton "IO"), EPure));
  bind_var ctx "append_file"
    (TArrow (ty_string, QOmega,
       TArrow (ty_string, QOmega, res ty_unit ty_string, ESingleton "IO"), EPure));
  bind_var ctx "file_exists" (TArrow (ty_string, QOmega, ty_bool, ESingleton "IO"));
  bind_var ctx "is_directory" (TArrow (ty_string, QOmega, ty_bool, ESingleton "IO"));
  (* Environment / process / time *)
  bind_var ctx "getenv" (TArrow (ty_string, QOmega, opt ty_string, ESingleton "IO"));
  bind_var ctx "getcwd" (TArrow (ty_unit, QOmega, res ty_string ty_string, ESingleton "IO"));
  bind_var ctx "time_now" (TArrow (ty_unit, QOmega, ty_float, ESingleton "IO"));
  (* Float math — pure; floor/ceil/round/trunc truncate to Int per headers *)
  let f_to_i = TArrow (ty_float, QOmega, ty_int, EPure) in
  let f_to_f = TArrow (ty_float, QOmega, ty_float, EPure) in
  bind_var ctx "floor" f_to_i; bind_var ctx "ceil" f_to_i;
  bind_var ctx "round" f_to_i; bind_var ctx "trunc" f_to_i;
  bind_var ctx "sin" f_to_f; bind_var ctx "cos" f_to_f; bind_var ctx "tan" f_to_f;
  bind_var ctx "atan" f_to_f; bind_var ctx "exp" f_to_f; bind_var ctx "cbrt" f_to_f;
  bind_var ctx "log" f_to_f; bind_var ctx "log10" f_to_f; bind_var ctx "log2" f_to_f;
  bind_var ctx "atan2"
    (TArrow (ty_float, QOmega, TArrow (ty_float, QOmega, ty_float, EPure), EPure));
  bind_var ctx "panic" (TArrow (ty_string, QOmega, ty_never, EPure));
  bind_var ctx "exit" (TArrow (ty_int, QOmega, ty_never, ESingleton "IO"));
  (* TEA runtime — accepts any record, returns unit with IO effect *)
  let tea_tv = fresh_tyvar 0 in
  bind_var ctx "tea_run" (TArrow (tea_tv, QOmega, ty_unit, ESingleton "IO"));
  (* Cmd Msg — linear side-effect obligation type (Stage 11).
     Cmd has kind * → *.
     cmd_none : Cmd 'a — the no-op command; a linear value obligating zero IO.
     cmd_perform : (unit ->{IO} unit) -> Cmd 'a — wraps an IO action as a Cmd.
     Cmd values bound with a [Cmd _] type annotation are automatically
     treated as QOne (linear) by the quantity checker. *)
  let cmd_tv  = fresh_tyvar 0 in
  let cmd_tv2 = fresh_tyvar 0 in
  bind_var ctx "cmd_none"
    (TApp (TCon "Cmd", [cmd_tv]));
  bind_var ctx "cmd_perform"
    (TArrow (TArrow (Types.ty_nullary, QOmega, ty_unit, ESingleton "IO"),
             QOmega,
             TApp (TCon "Cmd", [cmd_tv2]),
             EPure))

(** Check a top-level function's signature and body, then bind its generalised
    scheme in [ctx]. Externs register their signature without a body check.
    On success, parameter and body-local names do not escape into the module.
    Kind, body and unification errors are returned; inferred effects outside
    an explicit effect row return [EffectNotDeclared]. Annotation lowering
    can raise [Module_resolution_error] or [Effect_validation_error].
    An error may leave partially updated context state. *)
let check_fn_decl ?(owner = false) ?(top = false) (ctx : context) (fd : fn_decl) : unit result =
  (* #135 slice 7: register the explicit `<T>` type parameters as fresh,
     generalizable unification variables before lowering param/return
     types.  Without this, an uppercase param like `x: T` lowered to a
     *rigid* `TCon "T"` (lower_type_expr TyCon fallthrough), which
     `generalize` ignores — so every generic top-level function was
     effectively monomorphic and the second instantiation blew up with
     `Unify.TypeMismatch (T, Int)` (and `use prelude::{…}` import-checks
     failed transitively).  Mirrors the let-generalization discipline:
     enter a deeper level, create the vars there, generalize at the outer
     level so they become the scheme's quantified tyvars. *)
  let tp_names = List.map (fun (tp : type_param) -> tp.tp_name.name)
      fd.fd_type_params in
  let saved_tp = List.map (fun n -> (n, Hashtbl.find_opt ctx.type_env n))
      tp_names in
  enter_level ctx;
  List.iter (fun n ->
    Hashtbl.replace ctx.type_env n (fresh_tyvar ctx.level)) tp_names;
  (* A1: `where T: Copy` marks the parameter's tyvar as Copy-bounded. Other
     bounds are not enforced by the type checker. *)
  List.iter (fun (c : constraint_) ->
    match c with
    | ConstraintTrait (id, bounds) ->
      if List.exists (fun (b : trait_bound) -> b.tb_name.name = "Copy") bounds then
        (match Option.map repr (Hashtbl.find_opt ctx.type_env id.name) with
         | Some (TVar { contents = Unbound (v, _) }) when List.mem id.name tp_names ->
           Hashtbl.replace copy_bounded_tyvars v ()
         | _ -> ())) fd.fd_where;
  let restore_tp () =
    List.iter (fun (n, old) -> match old with
      | Some t -> Hashtbl.replace ctx.type_env n t
      | None -> Hashtbl.remove ctx.type_env n) saved_tp
  in
  (* Extern functions have no body — register the signature so callers can
     typecheck against it, then bail out before the body-check pass. *)
  if fd.fd_body = FnExtern then begin
    let* param_tys = List.fold_left (fun acc (p : param) ->
      let* tys = acc in
      let ty = lower_type_expr ctx p.p_ty in
      let* () = check_kind ctx ty KType in
      Ok (ty :: tys)
    ) (Ok []) fd.fd_params in
    let param_tys = List.rev param_tys in
    let* ret_ty = match fd.fd_ret_ty with
      | Some te ->
        let ty = lower_type_expr ctx te in
        let* () = check_kind ctx ty KType in
        Ok ty
      | None -> Ok (fresh_tyvar ctx.level)
    in
    let fn_eff = match fd.fd_eff with
      | Some ee -> lower_effect_expr ctx ee
      | None -> fresh_effvar ctx.level
    in
    let fn_ty = List.fold_right2 (fun param_ty (p : param) acc ->
      let q = match p.p_quantity with
        | Some q -> lower_quantity q
        | None -> QOmega
      in
      TArrow (param_ty, q, acc, fn_eff)
    ) param_tys fd.fd_params ret_ty in
    exit_level ctx;
    let sc = generalize ctx fn_ty in
    bind_scheme ctx fd.fd_name.name sc;
    if top then
      Hashtbl.replace top_fn_arity fd.fd_name.name (sc, List.length fd.fd_params);
    restore_tp ();
    Ok ()
  end
  else
  (* Lower parameter types *)
  let* param_tys = List.fold_left (fun acc (p : param) ->
    let* tys = acc in
    let ty = lower_type_expr ctx p.p_ty in
    let* () = check_kind ctx ty KType in
    Ok (ty :: tys)
  ) (Ok []) fd.fd_params in
  let param_tys = List.rev param_tys in
  (* Lower return type *)
  let* ret_ty = match fd.fd_ret_ty with
    | Some te ->
      let ty = lower_type_expr ctx te in
      let* () = check_kind ctx ty KType in
      Ok ty
    | None -> Ok (fresh_tyvar ctx.level)
  in
  (* Lower effect *)
  (* Build the function type *)
  let fn_eff = match fd.fd_eff with
    | Some ee -> lower_effect_expr ctx ee
    | None -> fresh_effvar ctx.level
  in
  let fn_ty = List.fold_right2 (fun param_ty (p : param) acc ->
    let q = match p.p_quantity with
      | Some q -> lower_quantity q
      | None -> QOmega
    in
    TArrow (param_ty, q, acc, fn_eff)
  ) param_tys fd.fd_params ret_ty in
  (* Bind the function name (allows recursion) *)
  bind_var ctx fd.fd_name.name fn_ty;
  (* #900: the body sees this binding, so a recursive [f()] is held to the
     declared arity too. *)
  (if top then match Hashtbl.find_opt ctx.name_types fd.fd_name.name with
     | Some sc -> Hashtbl.replace top_fn_arity fd.fd_name.name (sc, List.length fd.fd_params)
     | None -> ());
  (* Everything the body binds — parameters and block-local `let`s — is
     scoped to it. Only parameters used to be restored, so a local
     `let node = ...` overwrote the module-level `node` in [name_types],
     and importers saw the local's type as the module's export. Snapshot
     here and restore the whole table after the body. *)
  let scope_snapshot = Hashtbl.copy ctx.name_types in
  (* Bind parameters *)
  List.iter2 (fun (p : param) ty -> bind_var ctx p.p_name.name ty)
    fd.fd_params param_tys;
  (* issue #59 — effect inference spine: infer this body's effect row
     into a fresh accumulator, then (only if a row was explicitly
     declared) require the inferred row to be a subset of it. An
     undeclared row stays permissive under tracking-only v1. *)
  let saved_eff = ctx.current_eff in
  ctx.current_eff <- EPure;
  (* Check the body against the return type *)
  let* () = begin match fd.fd_body with
    | FnBlock blk ->
      let* body_ty = synth_block ctx blk in
      unify_or_err ret_ty body_ty
    | FnExpr e ->
      check ctx e ret_ty
  end in
  (* Restore every binding the body introduced (see [scope_snapshot]). *)
  Hashtbl.reset ctx.name_types;
  Hashtbl.iter (fun n sc -> Hashtbl.replace ctx.name_types n sc) scope_snapshot;
  let inferred_eff = ctx.current_eff in
  ctx.current_eff <- saved_eff;
  let* () =
    match fd.fd_eff with
    | Some _ when not (Effect.eff_subset inferred_eff fn_eff) ->
      Error (EffectNotDeclared {
        inferred = Effect.string_of_eff inferred_eff;
        declared = Effect.string_of_eff fn_eff;
      })
    | _ -> Ok ()
  in
  (* Generalize and rebind the function with its polymorphic type.
     exit_level first so the `<T>` type-param vars (created at the deeper
     level above) are quantified by `generalize` (#135 slice 7). *)
  exit_level ctx;
  let sc = generalize ctx fn_ty in
  (* #893: a function without a return annotation gets a monomorphic
     placeholder for forward references (an annotated one is registered with
     its real scheme up front). Calls that came before it unified only with
     the placeholder: check them against the real signature now, by unifying
     the placeholder with a fresh instance of the scheme. Only the top-level
     declaration that owns the placeholder does this ([owner]; an impl method
     of the same name does not). Parameter quantities are not part of a
     call's type, so they are erased on the instance. *)
  let* () =
    match (if owner then Hashtbl.find_opt forward_placeholders fd.fd_name.name else None) with
    | Some ph ->
      Hashtbl.remove forward_placeholders fd.fd_name.name;
      (match repr ph with
       | TVar { contents = Unbound _ } -> Ok ()  (* no forward call constrained it *)
       | _ ->
         (* a `where T: Copy` obligation from a forward call is reported at
            the callee's name *)
         last_var_span := fd.fd_name.span;
         let rec erase_q t =
           match repr t with
           | TArrow (a, _, b, e) -> TArrow (a, QOmega, erase_q b, e)
           | t -> t
         in
         unify_or_err ph (erase_q (instantiate ctx.level sc)))
    | None -> Ok ()
  in
  bind_scheme ctx fd.fd_name.name sc;
  if top then
    Hashtbl.replace top_fn_arity fd.fd_name.name (sc, List.length fd.fd_params);
  restore_tp ();
  Ok ()

(** Reserved [name_types] key under which a module records the definition
    of its type [name], so importers can name the type with its structure
    (an imported struct's fields; imports otherwise carry only value
    schemes). The NUL byte keeps it disjoint from every identifier. *)
(** #900: reserved [name_types] key under which a module exports the declared
    parameter count of its top-level function [name], so an importer holds
    [f()] to the same arity rule (see [top_fn_arity]). The count is the
    scheme body [TCon "<n>"]; arity cannot be read off the arrows, since a
    zero-parameter function may return a function. *)
let arity_def_key (name : string) : string = "\000arity:" ^ name

let name_of_arity_key (key : string) : string option =
  let pfx = "\000arity:" in
  let n = String.length pfx in
  if String.length key > n && String.sub key 0 n = pfx
  then Some (String.sub key n (String.length key - n))
  else None

let type_def_key (name : string) : string = "\000type:" ^ name

(** Extract the non-empty type name from a [type_def_key] key, or [None]
    if the prefix is absent or the name is empty. *)
let type_of_def_key (key : string) : string option =
  let pfx = "\000type:" in
  let n = String.length pfx in
  if String.length key > n && String.sub key 0 n = pfx
  then Some (String.sub key n (String.length key - n))
  else None

(** Register a type definition and any enum constructor schemes in [ctx].
    Parametric enums and extern types record their arities; declarations
    without type parameters also export a definition under [type_def_key].
    Returns kind-checking errors. Annotation lowering can propagate
    [Module_resolution_error] or [Effect_validation_error]. *)
let register_type_decl (ctx : context) (td : type_decl) : unit result =
  let id = type_identity ctx td.td_name.name in
  let* ty = match td.td_body with
    | TyAlias te ->
      let ty = lower_type_expr ctx te in
      let* () = check_kind ctx ty KType in
      Ok ty
    | TyStruct fields ->
      (* Register struct as a record type constructor *)
      let row = List.fold_right (fun (sf : struct_field) acc ->
        RExtend (sf.sf_name.name, lower_type_expr ctx sf.sf_ty, acc)
      ) fields REmpty in
      let ty = TRecord row in
      let* () = check_kind ctx ty KType in
      Ok ty
    | TyEnum variants ->
      (* Register each variant as a constructor.

         Bind the declared type-param names (e.g. T, E) to fresh tyvars in
         the type env so that BOTH the result type and the field types
         resolve to the *same* variables (previously the result tyvars were
         anonymous `fresh_tyvar 0` and each field `T` became its own
         unrelated var via lower_type_expr's TyVar fallback).

         The param tyvars are created one level deeper than the current
         context so that `generalize` (which quantifies vars with
         level > ctx.level) actually quantifies them — at level 0 it was a
         no-op, leaving imported ctor schemes monomorphic with shared vars
         (the import-path bug behind result.affine's Unify ((_->_), T)). *)
      let param_names =
        List.map (fun (tp : type_param) -> tp.tp_name.name) td.td_type_params
      in
      if param_names <> [] then
        Hashtbl.replace ctx.type_arity id (List.length param_names);
      (* A parameter may share its name with a declared type (`enum T` and
         `enum Box<T>`); restore that binding afterwards, as function
         generics do, so the type keeps its identity (#929). *)
      let saved_params =
        List.map (fun n -> (n, Hashtbl.find_opt ctx.type_env n)) param_names in
      enter_level ctx;
      let param_tvs = List.map (fun n ->
        let tv = fresh_tyvar ctx.level in
        Hashtbl.replace ctx.type_env n tv;
        tv
      ) param_names in
      let result_ty = match param_tvs with
        | [] -> TCon id
        | tvs -> TApp (TCon id, tvs)
      in
      let ctors = List.map (fun (vd : variant_decl) ->
        let ctor_ty = List.fold_right (fun field_te acc ->
          TArrow (lower_type_expr ctx field_te, QOmega, acc, EPure)
        ) vd.vd_fields result_ty in
        (vd.vd_name.name, ctor_ty)
      ) variants in
      (* A1: record the fields for structural Copy, in terms of the
         parameter tyvars. *)
      Hashtbl.replace copy_enum_defs id
        (List.filter_map (fun t ->
           match repr t with TVar { contents = Unbound (v, _) } -> Some v | _ -> None)
           param_tvs,
         List.concat_map (fun (vd : variant_decl) ->
           List.map (lower_type_expr ctx) vd.vd_fields) variants);
      exit_level ctx;
      (* Don't let this decl's param names leak into sibling type decls. *)
      List.iter (fun (n, old) -> match old with
        | Some t -> Hashtbl.replace ctx.type_env n t
        | None -> Hashtbl.remove ctx.type_env n) saved_params;
      List.iter (fun (name, ctor_ty) ->
        let sc = match param_names with
          | [] -> { sc_tyvars = []; sc_effvars = []; sc_rowvars = []; sc_body = ctor_ty }
          | _ -> generalize ctx ctor_ty
        in
        Hashtbl.replace ctx.constructor_env name ctor_ty;
        bind_scheme ctx name sc
        ;
        (* Constructor entries (#927): `T::C` and bare `C` for this module,
           and an export entry only when the enum's constructors are public
           (see [Resolve.import_ctor_entries]). *)
        Hashtbl.replace ctx.name_types (variant_key id name) sc;
        Hashtbl.replace ctx.name_types (ctor_key name) sc;
        (match Ast.ctor_vis td with
         | Ast.Public | Ast.PubCrate ->
           Hashtbl.replace ctx.name_types (export_key id name) sc
         | _ -> ())
      ) ctors;
      Ok (TCon id)
    | TyExtern is_copy ->
      (* A1: `extern type X: copy` (ASSUMED trusted-base contract). *)
      if is_copy then Hashtbl.replace copy_extern_types id ();
      (* Opaque host-supplied type. Register a TCon so user code can name it
         in signatures; the body is intentionally absent. A parametric one
         (`extern type Cell<T>`) records its arity for [infer_kind], like a
         parametric enum. *)
      if td.td_type_params <> [] then
        Hashtbl.replace ctx.type_arity id
          (List.length td.td_type_params);
      Ok (TCon id)
  in
  Hashtbl.replace ctx.type_env td.td_name.name ty;
  (* Export the definition for importers (see [type_def_key]). A generic
     struct/alias body mentions its parameters, which have no meaning
     outside this declaration, so only monomorphic ones are exported. An
     enum or extern type exports its identity (#929), generic or not, so an
     importer names the same type. *)
  let nominal = match td.td_body with TyEnum _ | TyExtern _ -> true | _ -> false in
  if td.td_type_params = [] || nominal then
    Hashtbl.replace ctx.name_types (type_def_key td.td_name.name)
      { sc_tyvars = []; sc_effvars = []; sc_rowvars = []; sc_body = ty };
  Ok ()

(** Register an effect declaration. *)
let register_effect_decl (ctx : context) (ed : effect_decl) : unit result =
  Hashtbl.replace ctx.declared_effects ed.ed_name.name ();
  List.iter (fun (op : effect_op_decl) ->
    let param_tys = List.map (fun (p : param) ->
      lower_type_expr ctx p.p_ty
    ) op.eod_params in
    let ret_ty = match op.eod_ret_ty with
      | Some te -> lower_type_expr ctx te
      | None -> ty_unit
    in
    let eff = ESingleton ed.ed_name.name in
    let op_ty = List.fold_right (fun pty acc ->
      TArrow (pty, QOmega, acc, eff)
    ) param_tys ret_ty in
    bind_var ctx op.eod_name.name op_ty
  ) ed.ed_ops;
  Ok ()

(** Check a single top-level declaration. *)
let check_decl (ctx : context) (decl : top_level) : (unit, type_error) Result.t =
  match decl with
  | TopFn fd ->
    check_fn_decl ~owner:true ~top:true ctx fd
  | TopType td ->
    register_type_decl ctx td
  | TopEffect ed ->
    register_effect_decl ctx ed
  | TopTrait _td ->
    (* Trait declarations are registered in the forward pass; nothing to
       re-check here since there are no bodies to type-check in Phase 1. *)
    Ok ()
  | TopImpl ib ->
    (* Type-check each method body in the impl against the trait's declared
       method signatures (where those exist).  Methods whose trait signature
       cannot be found are still checked for internal consistency.

       We also verify that the impl satisfies its trait (all required methods
       are present) using [Trait.check_impl_satisfies_trait]. *)
    let self_ty = lower_type_expr ctx ib.ib_self_ty in
    (* Make Self available as a type alias inside method bodies *)
    let old_self = Hashtbl.find_opt ctx.type_env "Self" in
    Hashtbl.replace ctx.type_env "Self" self_ty;
    (* Build a synthetic trait_impl record for the satisfaction check *)
    let synth_impl = {
      Trait.ti_trait_name = (match ib.ib_trait_ref with
        | Some tr -> tr.Ast.tr_name.name
        | None -> "");
      Trait.ti_trait_args = (match ib.ib_trait_ref with
        | Some tr -> tr.Ast.tr_args
        | None -> []);
      Trait.ti_self_ty = self_ty;
      Trait.ti_type_params = ib.ib_type_params;
      Trait.ti_methods = List.filter_map (fun item ->
        match item with
        | Ast.ImplFn fd -> Some (fd.Ast.fd_name.name, fd)
        | Ast.ImplType _ -> None
      ) ib.ib_items;
      Trait.ti_assoc_types = [];
      Trait.ti_where = ib.ib_where;
    } in
    (* Verify method presence (trait satisfaction) — convert trait errors to
       type errors so they surface through the standard pipeline. *)
    let* () = match ib.ib_trait_ref with
      | None -> Ok ()  (* Inherent impl — no trait to satisfy *)
      | Some _ ->
        begin match Trait.check_impl_satisfies_trait ctx.trait_registry synth_impl with
        | Ok () -> Ok ()
        | Error re ->
          Error (NotImplemented (Trait.show_resolution_error re))
        end
    in
    (* Type-check each method body *)
    let result = List.fold_left (fun acc item ->
      let* () = acc in
      match item with
      | Ast.ImplFn fd ->
        (* Type-check the method body using the standard function checker *)
        check_fn_decl ctx fd
      | Ast.ImplType _ ->
        (* Associated type definitions carry no body to check *)
        Ok ()
    ) (Ok ()) ib.ib_items in
    (* Restore the previous Self binding *)
    begin match old_self with
    | Some ty -> Hashtbl.replace ctx.type_env "Self" ty
    | None -> Hashtbl.remove ctx.type_env "Self"
    end;
    result
  | TopConst { tc_name; tc_ty; tc_value; _ } ->
    let expected = lower_type_expr ctx tc_ty in
    let* () = check ctx tc_value expected in
    bind_var ctx tc_name.name expected;
    Ok ()

(** {1 Program-level entry point} *)

(** Type-check an entire program.

    First registers all type and effect declarations (forward pass),
    then checks all function declarations and constants.

    [?import_types] seeds [name_types] with cross-module imports — supplied by
    [Resolve.resolve_program_with_loader] so that [ExprApp (ExprVar f, ...)]
    can resolve [f] to the imported function's scheme even though [f] does
    not appear in [prog.prog_decls]. *)
(* ADR-016 / #234 S2b: build the per-call-site effect side-table.
   Keyed by the shared [Effect_sites] ordinal so the (future) codegen
   consumer agrees with this producer. A call's effect row is the
   callee's *declared* row when the callee is a statically-named
   function (`f(..)`, `m.f(..)`, through `ExprSpan`); otherwise EPure
   (sound: S3's predicate is "row ⊇ Async ⇒ boundary", and an
   over-conservative EPure just defers to the structural fallback —
   exactly today's behaviour). Extern fns parse as [TopFn] with
   [FnExtern]/[fd_eff] (parser.mly), so this covers the stdlib async
   primitives and user `Async` fns uniformly. Pure traversal; built,
   not yet consumed. *)
let populate_call_effects (ctx : context) (prog : Ast.program) : unit =
  let fn_eff : (string, eff) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (function
      | Ast.TopFn fd ->
        let e =
          match fd.fd_eff with
          | Some ee -> (try lower_effect_expr ctx ee with _ -> EPure)
          | None -> EPure
        in
        Hashtbl.replace fn_eff fd.fd_name.name e
      | _ -> ())
    prog.prog_decls;
  let rec callee_name (e : Ast.expr) : string option =
    match e with
    | Ast.ExprVar id -> Some id.name
    | Ast.ExprField (_, id) -> Some id.name
    | Ast.ExprSpan (e, _) -> callee_name e
    | _ -> None
  in
  (* The local `fd_eff` map only covers callees declared in *this*
     unit's `prog_decls`. On WasmGC, imported async primitives
     (`http_request_thenable`, …) and any cross-module callee are NOT
     in `prog_decls` (the backend does not flatten imports) — their
     resolved effect row lives in the callee's scheme in
     `ctx.name_types` (populated by resolve, incl. imports). Fall back
     to that: union the effect components along the arrow spine (the
     declared row is among them; a superset is sound for the
     boundary predicate "row ⊇ Async"). Without this the side-table
     was silently empty for imported async primitives — masked by S3's
     structural disjunct and exposed when S4 retires it. *)
  let rec eff_of_ty (t : ty) : eff =
    match t with
    | TArrow (_, _, b, e) ->
      (match e with
       | EPure -> eff_of_ty b
       | _ -> (match eff_of_ty b with
               | EPure -> e
               | e2 -> EUnion [ e; e2 ]))
    | _ -> EPure
  in
  let scheme_eff (n : string) : eff =
    match Hashtbl.find_opt ctx.name_types n with
    | Some sc -> (try eff_of_ty (instantiate ctx.level sc) with _ -> EPure)
    | None -> EPure
  in
  Effect_sites.iter
    (fun ord call ->
      let row =
        match call with
        | Ast.ExprApp (head, _) ->
          (match callee_name head with
           | Some n ->
             (match Hashtbl.find_opt fn_eff n with
              | Some e when e <> EPure -> e
              | _ -> scheme_eff n)
           | None -> EPure)
        | _ -> EPure
      in
      Hashtbl.replace ctx.call_effects ord row)
    prog;
  (* ADR-016 / #234 S3: publish the ordinal→has-Async view for the
     codegen consumer. `Async` lowers to the canonical `ESingleton
     "Async"` (or appears in an `EUnion`, e.g. `/{Net,Async}`). *)
  let rec eff_has_async (e : eff) : bool =
    match e with
    | EPure | EVar _ -> false
    | ESingleton s -> s = "Async"
    | EUnion es -> List.exists eff_has_async es
  in
  let async_tbl : (int, bool) Hashtbl.t = Hashtbl.create 64 in
  Hashtbl.iter
    (fun ord e -> Hashtbl.replace async_tbl ord (eff_has_async e))
    ctx.call_effects;
  Effect_sites.set_async_by_ord async_tbl

(** Record previously unknown arities of type constructors applied in [ty]
    (e.g. `Html<M>` in an imported `text : String -> Html<M>`). Imported
    schemes are the only cross-module type information [check_program]
    receives, so this is how an imported `enum Html<M>` gets kind
    `Type -> Type` in the importer. Builtins keep their fixed kinds, and
    existing entries in [ctx.type_arity] are preserved. Row variables are
    not followed, including linked row variables. *)
let rec record_type_arities (ctx : context) (ty : ty) : unit =
  let go = record_type_arities ctx in
  let rec go_row = function
    | RExtend (_, t, rest) -> go t; go_row rest
    | REmpty | RVar _ -> ()
  in
  match repr ty with
  | TApp (TCon name, args) ->
    (match name with
     | "Array" | "Option" | "List" | "Vec" | "Cmd" | "Ref" | "Result" -> ()
     | _ ->
       if not (Hashtbl.mem ctx.type_arity name) then
         Hashtbl.replace ctx.type_arity name (List.length args));
    List.iter go args
  | TApp (head, args) -> go head; List.iter go args
  | TArrow (a, _, b, _) -> go a; go b
  | TTuple ts -> List.iter go ts
  | TRecord row | TVariant row -> go_row row
  | TForall (_, _, body) | TExists (_, _, body) -> go body
  | TRef t | TMut t | TOwn t -> go t
  | TVar _ | TCon _ | TNullary -> ()

(** Check declarations, trait coherence and quantities in a fresh context.
    [import_types] supplies value schemes and definitions keyed by
    [type_def_key]; local declarations can replace imported bindings.
    Generic extern signatures are generalised before bodies are checked.
    On success, returns the context and publishes call-effect information
    through [Effect_sites]. Typing also records sites for later elaboration.
    Returns the first error encountered, converting [Effect_validation_error]
    and [Module_resolution_error] to [UnknownEffect] and [UnknownModule]. *)
let check_program ?(import_types : (string, scheme) Hashtbl.t option)
    ?(type_path = "")
    (symbols : Symbol.t) (prog : Ast.program)
    : (context, type_error) Result.t =
  try
  copy_obligations := [];
  (* #478: this check's division sites start empty; on success they are
     kept for {!elaborate_division}, keyed by this program. *)
  reset_float_binop_sites ();
  float_assign_sites := [];
  Hashtbl.reset forward_placeholders;
  Hashtbl.reset let_var_rhs_types;
  Hashtbl.reset occurrence_types;
  Hashtbl.reset pattern_binder_types;
  Hashtbl.reset top_fn_arity;
  let ctx = create_context symbols in
  ctx.type_path <- type_path;
  register_builtins ctx;
  (* ADR-014 / #228: record `use Mod;` qualifiers so qualified type/effect
     references can be stripped & resolved (or rejected with a clear
     UnknownModule error). Only [ImportSimple] binds a qualifier; List/Glob
     imports bring names unqualified, matching [Resolve.import_qualifiers]
     for value paths. *)
  List.iter (fun imp -> match imp with
    | Ast.ImportSimple (path, alias) ->
      let name = match alias with
        | Some id -> id.name
        | None -> (match List.rev path with id :: _ -> id.name | [] -> "")
      in
      if name <> "" then Hashtbl.replace ctx.module_quals name ()
    | Ast.ImportList _ | Ast.ImportGlob _ -> ()
  ) prog.prog_imports;
  Option.iter (fun tbl ->
    Hashtbl.iter (fun name sc ->
      match type_of_def_key name with
      | Some ty_name ->
        (* An imported type's definition. Local declarations, registered in
           the forward pass below, replace it. It is kept among this
           module's definitions too, so a module importing a type from
           here names the same type (#929). *)
        Hashtbl.replace ctx.type_env ty_name sc.sc_body;
        Hashtbl.replace ctx.name_types name sc
      | None ->
        if name_of_arity_key name <> None then
          Hashtbl.replace ctx.name_types name sc  (* re-exported as is *)
        else begin
          Hashtbl.replace ctx.name_types name sc;
          record_type_arities ctx sc.sc_body
        end) tbl
  ) import_types;
  (* #900: an imported function keeps its declared arity, tied to the scheme
     just installed under its name (an alias imports both under the alias). *)
  Hashtbl.iter (fun key sc ->
    match name_of_arity_key key, sc.sc_body with
    | Some fname, TCon n ->
      (match int_of_string_opt n, Hashtbl.find_opt ctx.name_types fname with
       | Some n, Some fsc -> Hashtbl.replace top_fn_arity fname (fsc, n)
       | _ -> ())
    | _ -> ()) ctx.name_types;
  (* #929: bind every nominal type this program declares to its identity
     before anything is lowered, so a reference that comes before the
     declaration (a later enum named in a constructor field, a signature)
     names the same type. A local declaration replaces an imported one. *)
  List.iter (function
    | TopType ({ td_body = (TyEnum _ | TyExtern _); _ } as td) ->
      Hashtbl.replace ctx.type_env td.td_name.name
        (TCon (type_identity ctx td.td_name.name))
    | _ -> ()) prog.prog_decls;
  (* Forward pass: register all types, effects, traits, impls, and
     function signatures so that mutually recursive declarations resolve. *)
  let* () = List.fold_left (fun acc decl ->
    let* () = acc in
    match decl with
    | TopType td -> register_type_decl ctx td
    | TopEffect ed -> register_effect_decl ctx ed
    | TopFn fd ->
      (* Pre-register function with a fresh type for mutual recursion *)
      let fn_ty = fresh_tyvar ctx.level in
      bind_var ctx fd.fd_name.name fn_ty;
      (* #893: a function that declares its return type gets its real scheme
         in the second pass below; only one without gets reconciled later. *)
      if fd.fd_ret_ty = None && fd.fd_body <> FnExtern then
        Hashtbl.replace forward_placeholders fd.fd_name.name fn_ty;
      (match Hashtbl.find_opt ctx.name_types fd.fd_name.name with
       | Some sc -> Hashtbl.replace top_fn_arity fd.fd_name.name (sc, List.length fd.fd_params)
       | None -> ());
      Ok ()
    | TopTrait td ->
      (* Register trait definition in the trait registry so that
         find_impl / find_method_for_type can locate it. *)
      Trait.register_trait ctx.trait_registry td;
      Ok ()
    | TopImpl ib ->
      (* Lower the self type and register the impl in the trait registry.
         This makes impl methods visible to ExprField trait fallback. *)
      let self_ty = lower_type_expr ctx ib.ib_self_ty in
      Trait.register_impl ctx.trait_registry ib self_ty;
      Ok ()
    | _ -> Ok ()
  ) (Ok ()) prog.prog_decls in
  (* Extern functions are fully described by their signatures, so register
     their generalised schemes now (after every type is known) rather than
     the fresh monomorphic placeholder above: a generic extern used before
     its declaration otherwise had its type fixed by the first use, and a
     second instantiation failed (`TypeMismatch (Int, Bool)`). *)
  let* () = List.fold_left (fun acc decl ->
    let* () = acc in
    match decl with
    | TopFn fd when fd.fd_body = FnExtern -> check_fn_decl ~top:true ctx fd
    | TopFn fd when fd.fd_ret_ty <> None ->
      (* #893: a function whose signature is fully annotated is registered
         with its real, generalised scheme before any body is checked, as an
         extern is: a forward call instantiates it like a backward call
         (polymorphic, with its parameter quantities). The body is checked
         in the check pass and rebinds the same scheme. *)
      check_fn_decl ~top:true ctx { fd with fd_body = FnExtern }
    | _ -> Ok ()
  ) (Ok ()) prog.prog_decls in
  (* #559: trait coherence — now that every impl is registered, reject
     overlapping impls of the same trait (self types that unify). Done before
     the check pass so an ambiguous instance base is reported up front. *)
  let* () = match Trait.check_all_coherence ctx.trait_registry with
    | Ok () -> Ok ()
    | Error re -> Error (TraitCoherenceError (Trait.show_resolution_error re))
  in
  (* Check pass: verify all declarations.
     #893: a function without a return annotation has only a monomorphic
     placeholder until its body is checked. A caller checked first would
     constrain that placeholder and be generalised over its variables, so
     its scheme is wrong in both directions (too monomorphic, or quantified
     over a variable the callee later fixes). So such a callee is checked
     before any declaration that names it, in dependency order, as HM does
     for a let-rec group. Only a genuine cycle (mutual recursion between
     unannotated functions) still goes through the placeholder. *)
  let unannotated : (string, fn_decl) Hashtbl.t = Hashtbl.create 16 in
  List.iter (function
    | TopFn fd when Hashtbl.mem forward_placeholders fd.fd_name.name ->
      if Hashtbl.mem unannotated fd.fd_name.name
      then Hashtbl.remove forward_placeholders fd.fd_name.name  (* duplicate name: leave order alone *)
      else Hashtbl.replace unannotated fd.fd_name.name fd
    | _ -> ()) prog.prog_decls;
  Hashtbl.filter_map_inplace (fun n fd ->
    if Hashtbl.mem forward_placeholders n then Some fd else None) unannotated;
  let started : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let deps_of_body = function
    | FnBlock b -> free_names_block b
    | FnExpr e -> free_names e
    | FnExtern -> []
  in
  let rec check_deps_first (body : fn_body) (self : string option) : unit result =
    List.fold_left (fun acc n ->
      let* () = acc in
      if Some n = self || Hashtbl.mem started n then Ok ()
      else match Hashtbl.find_opt unannotated n with
        | None -> Ok ()
        | Some fd ->
          Hashtbl.replace started n ();
          let* () = check_deps_first fd.fd_body (Some n) in
          check_decl ctx (TopFn fd))
      (Ok ()) (List.sort_uniq compare (deps_of_body body))
  in
  let result = List.fold_left (fun acc decl ->
    let* () = acc in
    match decl with
    | TopFn fd when Hashtbl.mem unannotated fd.fd_name.name ->
      if Hashtbl.mem started fd.fd_name.name then Ok ()
      else begin
        Hashtbl.replace started fd.fd_name.name ();
        let* () = check_deps_first fd.fd_body (Some fd.fd_name.name) in
        check_decl ctx decl
      end
    | TopFn fd ->
      let* () = check_deps_first fd.fd_body (Some fd.fd_name.name) in
      check_decl ctx decl
    | TopImpl ib ->
      let* () = List.fold_left (fun acc item ->
        let* () = acc in
        match item with
        | ImplFn m -> check_deps_first m.fd_body None
        | _ -> Ok ()) (Ok ()) ib.ib_items in
      check_decl ctx decl
    | _ -> check_decl ctx decl
  ) (Ok ()) prog.prog_decls in
  (* A1: every `where T: Copy` instantiation must be Copy, now that all
     types are known. *)
  let result =
    match result with
    | Error _ -> result
    | Ok () ->
      (match List.find_opt (fun (t, _) -> not (is_copy_ty t)) (List.rev !copy_obligations) with
       | Some (t, span) -> Error (Located (NotCopy t, span))
       | None -> Ok ())
  in
  match result with
  | Ok () ->
    (* Quantity checking pass: verify QTT quantity annotations.
       This runs after type checking succeeds so that we report type
       errors first (they are more fundamental). *)
    begin match Quantity.check_program_quantities prog with
    | Ok () ->
      (* ADR-016 / #234 S2b: build the per-call-site effect side-table
         on the fully-checked program. Built, not yet consumed. *)
      populate_call_effects ctx prog;
      (* #900: export each top-level function's declared arity. *)
      Hashtbl.iter (fun name (_, n) ->
        Hashtbl.replace ctx.name_types (arity_def_key name)
          { sc_tyvars = []; sc_effvars = []; sc_rowvars = [];
            sc_body = TCon (string_of_int n) }) top_fn_arity;
      Checked_divisions.replace checked_divisions prog.prog_decls
        (!float_binop_sites, !float_assign_sites);
      Ok ctx
    | Error (qerr, span) ->
      Error (QuantityError (qerr, span))
    end
  | Error e -> Error e
  with
  | Effect_validation_error name -> Error (UnknownEffect name)
  | Module_resolution_error m -> Error (UnknownModule m)
