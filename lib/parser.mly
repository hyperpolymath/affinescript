/* Menhir parser for AffineScript */

%{
open Ast

let mk_span startpos endpos =
  let file = startpos.Lexing.pos_fname in
  let start_pos = {
    Span.line = startpos.Lexing.pos_lnum;
    col = startpos.Lexing.pos_cnum - startpos.Lexing.pos_bol + 1;
    offset = startpos.Lexing.pos_cnum;
  } in
  let end_pos = {
    Span.line = endpos.Lexing.pos_lnum;
    col = endpos.Lexing.pos_cnum - endpos.Lexing.pos_bol + 1;
    offset = endpos.Lexing.pos_cnum;
  } in
  Span.make ~file ~start_pos ~end_pos

let mk_ident name startpos endpos =
  { name; span = mk_span startpos endpos }

(* #903: in a function type, a `()` parameter is one unit argument, `Unit`;
   only an empty parameter list, `fn() -> T` or `() -> T`, is a thunk. *)
let unit_params startpos endpos params =
  List.map (function
    | TyTuple [] -> TyCon (mk_ident "Unit" startpos endpos)
    | p -> p) params

(* issue #122 v2: inherent-impl support. The old grammar pre-committed to
   `impl_trait_ref? self_ty` where both alternatives start with an ident,
   so `impl Counter {` (inherent) was a parse error at `{`. The rule now
   parses one type_expr unconditionally, then an optional `FOR type_expr`;
   when the `FOR` is present the leading type was the trait. This recovers
   the trait name/args from that leading type_expr. *)
let trait_ref_of_type_expr (t : type_expr) : trait_ref =
  match t with
  | TyCon id | TyVar id -> { tr_name = id; tr_args = [] }
  | TyApp (id, args)    -> { tr_name = id; tr_args = args }
  | _ -> failwith "impl: trait reference must be a named type"

(* Fold a non-empty comma-separated braced effect row `{E1, E2, ...}`
   into the binary EffUnion AST.  Right-associated; union is
   order-insensitive downstream so association is immaterial. *)

(* A block from its statements, each paired with "block-like and ended
   without a semicolon" (see [stmt]). With no trailing expression, a last
   block-like statement is the block's value: the Rust rule, which keeps
   `{ ..; if c { a } else { b } }` and `{ match x { .. } }` valued now that a
   statement `if`/`match` ends at its closing brace. *)
let block_of_stmts (stmts : (stmt * bool) list) (final : expr option) : block =
  match final, List.rev stmts with
  | None, (StmtExpr e, true) :: rest ->
    { blk_stmts = List.rev_map fst rest; blk_expr = Some e }
  | _ -> { blk_stmts = List.map fst stmts; blk_expr = final }

let rec effect_union_of_list = function
  | []        -> assert false  (* separated_nonempty_list guarantees >= 1 *)
  | [e]       -> e
  | e :: rest -> EffUnion (e, effect_union_of_list rest)

%}

/* Tokens with values */
%token <int> INT
%token <float> FLOAT
%token <char> CHAR
%token <string> STRING
%token <string> LOWER_IDENT
%token <string> UPPER_IDENT
%token <string> ROW_VAR

/* Literal keywords */
%token TRUE FALSE

/* Keywords */
%token SELF_KW
%token FN LET CONST MUT OWN REF TYPE STRUCT ENUM TRAIT IMPL
%token EFFECT HANDLE RESUME MATCH IF ELSE WHILE FOR
%token RETURN BREAK CONTINUE IN WHERE TOTAL OPAQUE MODULE USE
%token PUB AS EXTERN UNSAFE ASSUME TRANSMUTE FORGET TRY CATCH FINALLY

/* Built-in types */
%token NAT INT_T BOOL FLOAT_T STRING_T CHAR_T SCALAR_TEXT_T TYPE_K ROW NEVER

/* Punctuation */
%token LPAREN RPAREN LBRACE RBRACE LBRACKET RBRACKET
%token HASH_LBRACE   /* `#{` record-literal opener (affinescript#215) */
%token COMMA SEMICOLON COLON COLONCOLON DOT DOTDOT
%token ARROW FAT_ARROW PIPE AT UNDERSCORE BACKSLASH QUESTION

/* Quantity */
%token ZERO ONE OMEGA

/* Operators */
%token PLUS PLUSPLUS MINUS STAR SLASH PERCENT
%token EQ EQEQ NE LT LE GT GE
%token AMPAMP PIPEPIPE BANG
%token AMP CARET TILDE LTLT GTGT
%token PLUSEQ MINUSEQ STAREQ SLASHEQ

/* End of file */
%token EOF

/* Precedence (lowest to highest) */
/* `LOWEST_TYPE_ARROW` is a pseudo-token (never lexed) carrying the
   lowest precedence. It tags the base `type_expr_arrow -> type_expr_primary`
   reduction so that in state 41 — after a `type_expr_primary`, lookahead
   `ARROW` (continue an arrow type) or `MINUS` (open the legacy `-{E}->`
   effect row) — the parser SHIFTS rather than reducing the base case.
   Shift was already Menhir's (correct) arbitrary resolution there (a
   bare type can never be followed by `->`/`-{` *and* want to stop), so
   declaring this precedence is parse-behaviour-preserving and only
   silences the spurious conflict. `ARROW` has no precedence elsewhere
   and is a conflict lookahead ONLY in state 41 (verified via
   `menhir --explain`), so giving it precedence here is side-effect-free.
   See affinescript#215 (family A). */
%nonassoc LOWEST_TYPE_ARROW
%nonassoc ARROW
%left PIPEPIPE
%left AMPAMP
%left PIPE
%left CARET
%left AMP
%left EQEQ NE
%left LT LE GT GE
%left LTLT GTGT
%left PLUS PLUSPLUS MINUS
%left STAR SLASH PERCENT
/* Removed (affinescript#215 family F): the assignment-op level
   (EQ PLUSEQ MINUSEQ STAREQ SLASHEQ), the unary level
   (BANG TILDE UMINUS UREF UDEREF), and the postfix level
   (DOT LBRACKET LPAREN) — Menhir certified every one of these
   precedence levels "never useful" (they resolve no conflict; the
   expr cascade disambiguates structurally). Removal is
   parse-behaviour-neutral, proven by the unchanged conflict counts
   and the green 257-test gate. UMINUS/UREF/UDEREF were pseudo-tokens
   used only by the now-removed `%prec` on the unary rules. */

/* Entry point */
%start <Ast.program> program
%start <Ast.expr> expr_only

%%

/* ========== Program ========== */

program:
  | module_decl = module_decl? imports = list(import_decl) decls = list(top_level) EOF
    { { prog_module = module_decl; prog_imports = imports; prog_decls = decls;
        prog_typed_div = false } }

module_decl:
  | MODULE path = module_path SEMICOLON { path }

module_path:
  | id = ident { [id] }
  | path = module_path DOT id = ident { path @ [id] }

/* ADR-014 (#228): module-qualified type/effect path. Separator is `.` or
   `::` (mixed permitted); `::` is canonical (consistent with ADR-011 value
   paths). A qualified name is >=2 `upper_ident` segments; it is folded to a
   single canonical `::`-joined string so downstream (resolve/typecheck/all
   codegens, formatter) sees one ident and needs no change — the formatter
   prints the stored `::` form, normalising any `.` input for free.
   Right-recursive + restricted to `upper_ident` so it only adds
   `DOT`/`COLONCOLON` lookahead after a type/effect-position `upper_ident`
   (no prior reduce action there — that void is the `parse error at .`
   #228 reports), introducing zero new LR conflicts. */
%inline qsep:
  | DOT        { () }
  | COLONCOLON { () }

qualified_type_name:
  | head = upper_ident qsep rest = qualified_type_name_rest
    { head ^ "::" ^ rest }
  /* #448 item 1: stdlib has lowercase module names (json, option,
     prelude, dict, …) that must be representable as qualifier heads
     at type/effect position. Same right-recursive shape, lookahead
     at qsep (`.`/`::`) disambiguates against the bare lower_ident →
     TyVar reduce; `qualified_type_name_rest` stays upper_ident-only
     so a tail segment like `.value` still parse-errors. */
  | head = lower_ident qsep rest = qualified_type_name_rest
    { head ^ "::" ^ rest }

qualified_type_name_rest:
  | name = upper_ident { name }
  | name = upper_ident qsep rest = qualified_type_name_rest
    { name ^ "::" ^ rest }

/* ========== Imports ========== */

import_decl:
  | USE path = module_path SEMICOLON
    { ImportSimple (path, None) }
  | USE path = module_path AS alias = ident SEMICOLON
    { ImportSimple (path, Some alias) }
  | USE path = module_path COLONCOLON LBRACE items = separated_list(COMMA, import_item) RBRACE SEMICOLON
    { ImportList (path, items) }
  | USE path = module_path COLONCOLON STAR SEMICOLON
    { ImportGlob path }

import_item:
  | name = ident { { ii_name = name; ii_alias = None } }
  | name = ident AS alias = ident { { ii_name = name; ii_alias = Some alias } }

/* ========== Top-level declarations ========== */

top_level:
  | f = fn_decl { TopFn f }
  | t = type_decl { TopType t }
  | e = effect_decl { TopEffect e }
  | tr = trait_decl { TopTrait tr }
  | i = impl_block { TopImpl i }
  | c = const_decl { c }
  | f = extern_fn_decl { TopFn f }
  | t = extern_type_decl { TopType t }

/* `extern fn name[T..](params) -> Ret;` — host-supplied implementation,
   no body, terminated by SEMICOLON. The fn_decl carries FnExtern as its
   body so downstream passes can detect the extern shape. */
extern_fn_decl:
  | vis = visibility? EXTERN FN name = ident
    type_params = type_params?
    LPAREN params = param_list_trailing_comma RPAREN
    ret = return_type?
    SEMICOLON
    { { fd_vis = Option.value vis ~default:Private;
        fd_total = false;
        fd_name = name;
        fd_type_params = Option.value type_params ~default:[];
        fd_params = params;
        fd_ret_ty = fst (Option.value ret ~default:(None, None));
        fd_eff = snd (Option.value ret ~default:(None, None));
        fd_where = [];
        fd_body = FnExtern } }

/* `extern type Name[T..];` — opaque host-supplied type.
   `extern type Name[T..]: copy;` — the host promises the handle may be
   duplicated freely (Copy); an ASSUMED trusted-base contract. */
extern_type_decl:
  | vis = visibility? EXTERN TYPE name = ident
    type_params = type_params?
    copy = extern_copy_marker?
    SEMICOLON
    { { td_vis = Option.value vis ~default:Private;
        td_opaque = false;
        td_name = name;
        td_type_params = Option.value type_params ~default:[];
        td_body = TyExtern (Option.is_some copy) } }

extern_copy_marker:
  | COLON m = ident
    { if m.name <> "copy" then
        raise (Parser_errors.Parse_action_error
          ("expected `copy` after `:` in an extern type declaration, got `"
           ^ m.name ^ "`", $startpos, $endpos))
      else () }

const_decl:
  | vis = visibility? CONST name = ident COLON ty = type_expr EQ value = expr SEMICOLON
    { TopConst { tc_vis = Option.value vis ~default:Private;
                 tc_mut = false;
                 tc_name = name; tc_ty = ty; tc_value = value } }
  /* #548: `const mut <name>: T = init;` — mutable module-level binding.
     Mirrors the function-scope `let mut <name>: T = init;` shape (handled
     in let_stmt / let_expr) one level up to module scope. The MUT token
     here is the same one already accepted in let_stmt's `LET mut_ = MUT?`
     prefix; no new token, no new keyword. Lowering emits JS `let` instead
     of JS `const` so the binding is JS-mutable; writes from inside any
     function body go through the existing StmtAssign path (which already
     compiles to `name = value;` and was already valid for module-level
     `let`-style bindings on the codegen side). */
  | vis = visibility? CONST MUT name = ident COLON ty = type_expr EQ value = expr SEMICOLON
    { TopConst { tc_vis = Option.value vis ~default:Private;
                 tc_mut = true;
                 tc_name = name; tc_ty = ty; tc_value = value } }


fn_decl:
  | vis = visibility? total = TOTAL? FN name = ident
    type_params = type_params?
    LPAREN params = param_list_trailing_comma RPAREN
    ret = return_type?
    where_clause = where_clause?
    body = fn_body
    { { fd_vis = Option.value vis ~default:Private;
        fd_total = Option.is_some total;
        fd_name = name;
        fd_type_params = Option.value type_params ~default:[];
        fd_params = params;
        fd_ret_ty = fst (Option.value ret ~default:(None, None));
        fd_eff = snd (Option.value ret ~default:(None, None));
        fd_where = Option.value where_clause ~default:[];
        fd_body = body } }

return_type:
  | ARROW ty = type_expr { (Some ty, None) }
  | MINUS LBRACE eff = effect_expr RBRACE ARROW ty = type_expr { (Some ty, Some eff) }
  /* `-> T / E` — the ADR-008 canonical effect-row return annotation
     (issue #135 slice 3).  This was the *settled* surface
     (SETTLED-DECISIONS ADR-008) yet entirely absent from the grammar; the
     whole stdlib effect layer uses it (`extern fn print(s: String) ->
     Unit / io;` etc.) and even a normal `fn ... -> T / io` could not be
     written.  Single `effect_term` covers 100% of stdlib usage; multi-
     effect rows remain expressible via the existing `-{ E1 + E2 }->`
     form.  Grammar-cost note: adding any `ARROW type_expr SLASH _`
     production to `return_type` adds exactly one arbitrarily-resolved
     reduce/reduce item to an already-r/r state (35 -> 36; the 5 r/r
     states are unchanged).  This is irreducible without a grammar-wide
     restructure of return/effect parsing, is in this grammar's existing
     permissive-ambiguity class, and per ADR-009 ("conformance suite is
     authoritative; the parser conforms to the spec, validated by tests")
     is accepted: behaviour is verified — `-> T / io` parses, division
     `a / b`, `-{ E }->`, and braced `effect E {}` are all unaffected,
     full suite green.  ADR-008 mandates this syntax; it is not sugar. */
  | ARROW ty = type_expr SLASH eff = effect_term { (Some ty, Some eff) }
  /* `-> T / {E1, E2, ...}` — braced comma-separated effect row.  This is
     the surface the effects-migration-stance guide uses verbatim
     (`/{IO}`, `/{IO, Async}`); previously only the bare single-term
     `-> T / E` and the prefix `-{ E1 + E2 }->` forms parsed, so migrators
     could not write the documented syntax.  The `SLASH LBRACE` prefix is
     unambiguous: bare `-> T / E` continues on IDENT, the prefix row uses
     `MINUS LBRACE`, and `{` cannot open a division operand in type
     position — so this adds no new reduce/reduce item beyond the existing
     ADR-008/ADR-009 permissive-ambiguity class (verified by conflict
     count + full suite). */
  | ARROW ty = type_expr SLASH LBRACE effs = separated_nonempty_list(COMMA, effect_term) RBRACE
    { (Some ty, Some (effect_union_of_list effs)) }

fn_body:
  | blk = block { FnBlock blk }
  | EQ e = expr SEMICOLON { FnExpr e }

visibility:
  | PUB { Public }
  | PUB LPAREN LOWER_IDENT RPAREN
    { match $3 with
      | "crate" -> PubCrate
      | "super" -> PubSuper
      | _ -> failwith "Expected 'crate' or 'super'" }

type_params:
  | LBRACKET params = separated_nonempty_list(COMMA, type_param) RBRACKET { params }
  /* Angle-bracket alias matching the type-application syntax: `fn f<T>` ≡
     `fn f[T]`, `type Option<T> = ...` ≡ `type Option[T] = ...`. */
  | LT params = separated_nonempty_list(COMMA, type_param) GT { params }

type_param:
  | qty = quantity? name = ident kind = kind_annotation?
    { { tp_quantity = qty; tp_name = name; tp_kind = kind } }
  (* Row variable type parameter, e.g. `[..r]` — lexed as a single ROW_VAR token *)
  | rv = ROW_VAR
    { { tp_quantity = None;
        tp_name = mk_ident rv $startpos $endpos;
        tp_kind = Some KRow } }

kind_annotation:
  | COLON k = kind { k }

kind:
  | TYPE_K { KType }
  | ROW { KRow }
  | k1 = kind ARROW k2 = kind { KArrow (k1, k2) }
  | LPAREN k = kind RPAREN { k }

quantity:
  | ZERO { QZero }
  | ONE { QOne }
  | OMEGA { QOmega }

(* ADR-007 Option C — primary attribute form for quantity annotations.
   `@linear` ≡ QOne, `@erased` ≡ QZero, `@unrestricted` ≡ QOmega.
   Rejects unknown attribute names with a parse error. *)
quantity_attr:
  | AT name = lower_ident
    { match name with
      | "linear" -> QOne
      | "erased" -> QZero
      | "unrestricted" -> QOmega
      | other ->
        let msg = Printf.sprintf
          "unknown quantity attribute '@%s'; expected @linear, @erased, or @unrestricted"
          other in
        raise (Parser_errors.Parse_action_error (msg, $startpos, $endpos)) }

(* ADR-007 Option B — sugar form for quantity annotations on let/stmt_let.
   Reads as `:1`, `:0`, or `:ω` immediately after the pattern. The lexer
   emits INT for `0` and `1`, so we accept INT here and validate the value
   at parse time, rejecting any integer outside {0, 1}. OMEGA is the
   `omega` keyword or `ω` codepoint. *)
quantity_b_sugar:
  | COLON n = INT
    { match n with
      | 0 -> QZero
      | 1 -> QOne
      | other ->
        let msg = Printf.sprintf
          "invalid quantity literal '%d'; expected 0, 1, or ω (omega)"
          other in
        raise (Parser_errors.Parse_action_error (msg, $startpos, $endpos)) }
  | COLON OMEGA { QOmega }

param:
  (* Self receiver: bare `self` — SELF_KW is a distinct keyword token.
     No COLON or type annotation; type defaults to `Self`.
     Four forms below cover all quantity × ownership × self combinations
     that are LR(1) without option() conflicts. *)
  | SELF_KW
    { { p_quantity = None; p_ownership = None;
        p_name = mk_ident "self" $startpos $endpos;
        p_ty = TyCon (mk_ident "Self" $startpos $endpos) } }
  | own = ownership SELF_KW
    { { p_quantity = None; p_ownership = Some own;
        p_name = mk_ident "self" $startpos $endpos;
        p_ty = TyCon (mk_ident "Self" $startpos $endpos) } }
  (* Normal params: explicit combinations to avoid option() LR(1) conflicts.
     Tokens sets are disjoint: SELF_KW / ownership (REF|OWN|MUT) / quantity
     (ZERO|ONE|OMEGA) / AT / ident (LOWER_IDENT|UPPER_IDENT). *)
  | name = ident COLON ty = type_expr
    { { p_quantity = None; p_ownership = None; p_name = name; p_ty = ty } }
  | own = ownership name = ident COLON ty = type_expr
    { { p_quantity = None; p_ownership = Some own; p_name = name; p_ty = ty } }
  | qty = quantity name = ident COLON ty = type_expr
    { { p_quantity = Some qty; p_ownership = None; p_name = name; p_ty = ty } }
  | qty = quantity own = ownership name = ident COLON ty = type_expr
    { { p_quantity = Some qty; p_ownership = Some own; p_name = name; p_ty = ty } }
  (* ADR-007 Option C: @linear / @erased / @unrestricted attribute form *)
  | qty_attr = quantity_attr name = ident COLON ty = type_expr
    { { p_quantity = Some qty_attr; p_ownership = None; p_name = name; p_ty = ty } }
  | qty_attr = quantity_attr own = ownership name = ident COLON ty = type_expr
    { { p_quantity = Some qty_attr; p_ownership = Some own; p_name = name; p_ty = ty } }

ownership:
  | OWN { Own }
  | REF { Ref }
  | MUT { Mut }

/* `param_list_trailing_comma` — comma-separated param list that also
   accepts an optional trailing comma before the closing RPAREN, per the
   Rust-likes estate convention.  Hand-rolled right-recursive form
   (rather than `separated_list(COMMA, param) COMMA?`) so the trailing
   COMMA is absorbed inside the recursion: after each `param`, the LR(1)
   choice on COMMA is unambiguous (shift into the recursive tail, whose
   body may be empty when RPAREN follows).  Adds no new s/r or r/r
   conflicts beyond the grammar's existing baseline. */
param_list_trailing_comma:
  | /* empty */ { [] }
  | p = param { [p] }
  | p = param COMMA rest = param_list_trailing_comma { p :: rest }

/* `expr_list_trailing_comma` — comma-separated expression list that also
   accepts an optional trailing comma before the closing delimiter. Used by
   array literals (`[a, b, c,]`) and function-call argument lists
   (`f(a, b, c,)`). Same right-recursive shape as
   `param_list_trailing_comma` (above): the COMMA-after-`expr` is absorbed
   inside the recursive tail, whose body may be empty when the closing
   token (RBRACKET / RPAREN) follows. Conflict-neutral: the existing rules
   used `separated_list(COMMA, expr)`, which already inspects COMMA in the
   same lookahead position; only the post-final-COMMA branch is new and
   has no other production to compete with. Added 2026-05-26 (Refs
   hyperpolymath/gitbot-fleet#148: sustainabot hand-port —
   `json::encode_object([("k", v),])` and `f(..., last_arg,)`). */
expr_list_trailing_comma:
  | /* empty */ { [] }
  | e = expr { [e] }
  | e = expr COMMA rest = expr_list_trailing_comma { e :: rest }

where_clause:
  | WHERE constraints = separated_nonempty_list(COMMA, constraint_) { constraints }

constraint_:
  | id = ident COLON bounds = separated_nonempty_list(PLUS, trait_bound)
    { ConstraintTrait (id, bounds) }

trait_bound:
  | name = ident { { tb_name = name; tb_args = [] } }
  | name = ident LBRACKET args = separated_list(COMMA, type_arg) RBRACKET
    { { tb_name = name; tb_args = args } }

/* ========== Types ========== */

type_decl:
  /* Type alias: `type Foo = Bar` — semicolon is optional (conformance spec omits it) */
  | vis = visibility? TYPE name = ident type_params = type_params? EQ ty = type_expr SEMICOLON?
    { { td_vis = Option.value vis ~default:Private;
        td_opaque = false;
        td_name = name;
        td_type_params = Option.value type_params ~default:[];
        td_body = TyAlias ty } }
  /* Inline variant syntax with optional leading pipe:
       type X = A | B | C(Int)       (no leading pipe — classic style)
       type X = | A | B | C(Int)     (leading pipe — spec style)
     Semicolon is optional in both forms (conformance spec omits it). */
  | vis = visibility? TYPE name = ident type_params = type_params? EQ
    first = variant_decl PIPE rest = separated_nonempty_list(PIPE, variant_decl) SEMICOLON?
    { { td_vis = Option.value vis ~default:Private;
        td_opaque = false;
        td_name = name;
        td_type_params = Option.value type_params ~default:[];
        td_body = TyEnum (first :: rest) } }
  | vis = visibility? TYPE name = ident type_params = type_params? EQ
    PIPE first = variant_decl rest = list(preceded(PIPE, variant_decl)) SEMICOLON?
    { { td_vis = Option.value vis ~default:Private;
        td_opaque = false;
        td_name = name;
        td_type_params = Option.value type_params ~default:[];
        td_body = TyEnum (first :: rest) } }
  | vis = visibility? STRUCT name = ident type_params = type_params?
    LBRACE fields = separated_list(COMMA, struct_field) RBRACE
    { { td_vis = Option.value vis ~default:Private;
        td_opaque = false;
        td_name = name;
        td_type_params = Option.value type_params ~default:[];
        td_body = TyStruct fields } }
  | vis = visibility? ENUM name = ident type_params = type_params?
    LBRACE variants = separated_list(COMMA, variant_decl) RBRACE
    { { td_vis = Option.value vis ~default:Private;
        td_opaque = false;
        td_name = name;
        td_type_params = Option.value type_params ~default:[];
        td_body = TyEnum variants } }
  /* Abstract types (#927): `pub opaque enum T { .. }` and
     `pub opaque type T = | A | B` export the name T while its constructors
     stay private, so only this module can build or open a T. Only an enum
     has constructors to hide, so `opaque` on a struct or alias does not
     parse. These are separate productions rather than `OPAQUE?` so the
     plain forms above keep their LR automaton unchanged. */
  | vis = visibility? OPAQUE ENUM name = ident type_params = type_params?
    LBRACE variants = separated_list(COMMA, variant_decl) RBRACE
    { { td_vis = Option.value vis ~default:Private;
        td_opaque = true;
        td_name = name;
        td_type_params = Option.value type_params ~default:[];
        td_body = TyEnum variants } }
  | vis = visibility? OPAQUE TYPE name = ident type_params = type_params? EQ
    variants = opaque_variant_alts SEMICOLON?
    { { td_vis = Option.value vis ~default:Private;
        td_opaque = true;
        td_name = name;
        td_type_params = Option.value type_params ~default:[];
        td_body = TyEnum variants } }

opaque_variant_alts:
  | first = variant_decl PIPE rest = separated_nonempty_list(PIPE, variant_decl)
    { first :: rest }
  | PIPE first = variant_decl rest = list(preceded(PIPE, variant_decl))
    { first :: rest }

struct_field:
  | vis = visibility? name = field_name COLON ty = type_expr
    { { sf_vis = Option.value vis ~default:Private; sf_name = name; sf_ty = ty } }

variant_decl:
  | name = ident { { vd_name = name; vd_fields = []; vd_ret_ty = None } }
  | name = ident LPAREN fields = separated_list(COMMA, type_expr) RPAREN
    { { vd_name = name; vd_fields = fields; vd_ret_ty = None } }
  | name = ident LPAREN fields = separated_list(COMMA, type_expr) RPAREN COLON ret = type_expr
    { { vd_name = name; vd_fields = fields; vd_ret_ty = Some ret } }

/* ========== Type Expressions ========== */

type_expr:
  | ty = type_expr_arrow { ty }

type_expr_arrow:
  | arg = type_expr_primary ARROW ret = type_expr_arrow
    { TyArrow (arg, None, ret, None) }
  | arg = type_expr_primary MINUS LBRACE eff = effect_expr RBRACE ARROW ret = type_expr_arrow
    { TyArrow (arg, None, ret, Some eff) }
  /* #547: slash-effect-row trailing form `T -> R / { E1, ... }` and
     single-effect `T -> R / E`. Mirrors the return_type slash forms
     in fn-decl signatures (lines 271-282) one level up to type-
     expression position, closing the parser asymmetry surfaced in
     #547: until this PR the `fn(...) -> R / { E }` syntax accepted
     in fn-decl signatures parse-errored in record-field / type-alias
     positions, forcing every effectful function-typed record field
     to fall back to the older `-{E}->` arrow form. Both spellings
     remain accepted; the slash form is the canonical effect-row
     spelling from the Frontier Guide. Effect attaches to the
     outermost arrow (the position of the slash); inner-arrow
     attachment is still expressible via `-{E}->`. */
  | arg = type_expr_primary ARROW ret = type_expr_arrow SLASH LBRACE effs = separated_nonempty_list(COMMA, effect_term) RBRACE
    { TyArrow (arg, None, ret, Some (effect_union_of_list effs)) }
  | arg = type_expr_primary ARROW ret = type_expr_arrow SLASH single = effect_term
    { TyArrow (arg, None, ret, Some single) }
  /* `(A, B, ...) -> R` lowers to the curried arrow `A -> B -> ... -> R`
     so user source can write multi-arg fn types without manual currying.
     The existing tuple-as-type rule (LPAREN ty COMMA tys RPAREN) still
     applies when no ARROW follows — disambiguated at the first lookahead
     past the closing RPAREN. */
  | LPAREN ty1 = type_expr COMMA tys = separated_nonempty_list(COMMA, type_expr) RPAREN ARROW ret = type_expr_arrow
    { List.fold_right (fun p acc -> TyArrow (p, None, acc, None)) (ty1 :: tys) ret }
  | ty = type_expr_primary %prec LOWEST_TYPE_ARROW { ty }

type_expr_primary:
  | LPAREN RPAREN { TyTuple [] }
  /* Experiment (#900 residual ruling): `(())` is the unit type written so
     that `(()) -> T` (one unit argument) differs from `() -> T` (a thunk). */
  | LPAREN ty = type_expr RPAREN
    { match ty with
      | TyTuple [] -> TyCon (mk_ident "Unit" $startpos $endpos)
      | _ -> ty }
  | LPAREN ty = type_expr COMMA tys = separated_nonempty_list(COMMA, type_expr) RPAREN
    { TyTuple (ty :: tys) }
  | UNDERSCORE { TyHole }
  | OWN ty = type_expr_primary { TyOwn ty }
  | REF ty = type_expr_primary { TyRef (None, ty) }
  | MUT ty = type_expr_primary { TyMut (None, ty) }
  | name = lower_ident { TyVar (mk_ident name $startpos $endpos) }
  | name = upper_ident { TyCon (mk_ident name $startpos $endpos) }
  /* ADR-014 (#228): module-qualified type name. `Pkg.Type` and
     `Pkg::Type` (and deeper, `A.B.C` / `A::B::C`, mixed separators) are
     accepted; the segments are folded into a single canonical name joined
     by `::`, so `::` is the canonical form on print with no formatter
     change and `.` is silently normalised. Conflict-safe: this only adds
     `DOT`/`COLONCOLON` as lookahead after a type-position `upper_ident`,
     where no reduce action previously existed (that absence is exactly the
     `parse error at .` #228 reports), so it introduces no new LR conflict.
     Resolution treats the `::`-joined name as a qualified reference. */
  | name = qualified_type_name { TyCon (mk_ident name $startpos $endpos) }
  | name = qualified_type_name LBRACKET args = separated_nonempty_list(COMMA, type_arg) RBRACKET
    { TyApp (mk_ident name $startpos $endpos, args) }
  | name = qualified_type_name LT args = separated_nonempty_list(COMMA, type_arg) GT
    { TyApp (mk_ident name $startpos $endpos, args) }
  | name = upper_ident LBRACKET args = separated_nonempty_list(COMMA, type_arg) RBRACKET
    { TyApp (mk_ident name $startpos(name) $endpos(name), args) }
  /* Angle-bracket alias for type application: `Option<T>` ≡ `Option[T]`,
     `Result<T, E>` ≡ `Result[T, E]`. Type contexts don't admit comparison
     operators so `<` / `>` are unambiguous here even though the lexer's
     LT/GT tokens are shared with expression-position less-than. */
  | name = upper_ident LT args = separated_nonempty_list(COMMA, type_arg) GT
    { TyApp (mk_ident name $startpos(name) $endpos(name), args) }
  /* Array sugar: `[T]` desugars to `Array[T]` (issues-drafts/02; #40). The
     element type can be any type_expr (recursive), so `[[Int]]` means
     Array[Array[Int]] and `[Result[T, E]]` works as expected. This is the
     syntax stdlib has used all along (`fn map<T, U>(arr: [T], ...)`). The
     typechecker (lib/typecheck.ml ~724, 813, 1024) canonicalises array
     literals/operations on `TApp (TCon "Array", ...)`, so `Array` is the
     right desugar target — `List` here would trigger a
     `Unify.TypeMismatch (List, Array)` at check time. */
  | LBRACKET elem = type_expr RBRACKET
    { TyApp (mk_ident "Array" $startpos $endpos, [TyArg elem]) }
  /* Function-type-as-type: `fn(A, B) -> C` lowers to the curried arrow
     chain `A -> B -> C`. Zero-arg `fn() -> T` lowers to `Unit -> T`
     (modelled as `TyTuple [] -> T`). Required for higher-order signatures
     like `f: fn() -> T` in stdlib/Option.affine. */
  | FN LPAREN params = separated_list(COMMA, type_expr) RPAREN ARROW
    ret = type_expr_arrow
    { match params with
      | [] -> TyArrow (TyTuple [], None, ret, None)
      | _  -> List.fold_right (fun p acc -> TyArrow (p, None, acc, None)) (unit_params $startpos $endpos params) ret }
  /* #547: slash-effect-row form for fn-type, single + braced. Mirrors
     the `MINUS LBRACE ... ARROW` variant immediately below it. The
     effect attaches to the innermost arrow (the one whose result is
     ret) to match the existing prefix-row semantics. */
  | FN LPAREN params = separated_list(COMMA, type_expr) RPAREN ARROW
    ret = type_expr_arrow SLASH LBRACE effs = separated_nonempty_list(COMMA, effect_term) RBRACE
    { let eff = effect_union_of_list effs in
      match params with
      | [] -> TyArrow (TyTuple [], None, ret, Some eff)
      | _ ->
        let rev_params = List.rev (unit_params $startpos $endpos params) in
        (match rev_params with
         | [] -> assert false
         | last :: earlier_rev ->
           let innermost = TyArrow (last, None, ret, Some eff) in
           List.fold_left
             (fun acc p -> TyArrow (p, None, acc, None))
             innermost
             earlier_rev) }
  | FN LPAREN params = separated_list(COMMA, type_expr) RPAREN ARROW
    ret = type_expr_arrow SLASH single = effect_term
    { match params with
      | [] -> TyArrow (TyTuple [], None, ret, Some single)
      | _ ->
        let rev_params = List.rev (unit_params $startpos $endpos params) in
        (match rev_params with
         | [] -> assert false
         | last :: earlier_rev ->
           let innermost = TyArrow (last, None, ret, Some single) in
           List.fold_left
             (fun acc p -> TyArrow (p, None, acc, None))
             innermost
             earlier_rev) }
  /* Effect-row variant: `fn(A, B) -{E}-> C`. Mirrors the prefix-row arrow
     already accepted in `type_expr_arrow` and in `return_type`, and is
     required by hand-ports such as `fn(Http::Request) -{IO}-> Http::Response`
     (gitbot-fleet#148 Router.affine). For multi-arg `fn`, the row attaches
     to the *final* (innermost) arrow — that is where the call actually
     performs the effect, and it matches the single-arg case where
     `A -{E}-> R` puts the row on the lone arrow. Lowering:
     `fn(A, B) -{E}-> R` ≡ `A -> (B -{E}-> R)`. Grammar-cost: the
     `FN LPAREN ... RPAREN` prefix already disambiguates against every
     other type-position production, so adding the `MINUS LBRACE eff
     RBRACE ARROW` continuation here introduces no new lookahead conflict
     beyond the existing `type_expr_arrow` row-arrow rule it mirrors. */
  | FN LPAREN params = separated_list(COMMA, type_expr) RPAREN
    MINUS LBRACE eff = effect_expr RBRACE ARROW
    ret = type_expr_arrow
    { match params with
      | [] -> TyArrow (TyTuple [], None, ret, Some eff)
      | _ ->
        (* Attach eff to the innermost arrow (the one whose result is ret). *)
        let rev_params = List.rev (unit_params $startpos $endpos params) in
        (match rev_params with
         | [] -> assert false
         | last :: earlier_rev ->
           let innermost = TyArrow (last, None, ret, Some eff) in
           List.fold_left
             (fun acc p -> TyArrow (p, None, acc, None))
             innermost
             earlier_rev) }
  /* Row-polymorphic record type.  We use a custom recursive rule rather than
     `separated_list` because Menhir's separated_list greedily consumes the
     COMMA separator and then cannot backtrack when the next token (ROW_VAR)
     is not a valid row_field start.  ty_record_body / ty_record_rest parse
     the interior in one pass without lookahead conflicts. */
  | LBRACE body = ty_record_body RBRACE
    { TyRecord (fst body, snd body) }
  /* Built-in types */
  | NAT { TyCon (mk_ident "Nat" $startpos $endpos) }
  | INT_T { TyCon (mk_ident "Int" $startpos $endpos) }
  | BOOL { TyCon (mk_ident "Bool" $startpos $endpos) }
  | FLOAT_T { TyCon (mk_ident "Float" $startpos $endpos) }
  | STRING_T { TyCon (mk_ident "String" $startpos $endpos) }
  | CHAR_T { TyCon (mk_ident "Char" $startpos $endpos) }
  | SCALAR_TEXT_T { TyCon (mk_ident "ScalarText" $startpos $endpos) }
  | NEVER { TyCon (mk_ident "Never" $startpos $endpos) }

/* ty_record_body / ty_record_rest: recursive rules for the interior of a
   row-polymorphic record type `{ f1: T1, f2: T2, ..r }`.

   Using `separated_list` would cause an LALR(1) conflict: after parsing the
   COMMA that separates a row_field from a ROW_VAR tail, the separator has
   already been consumed and the parser cannot determine whether the next
   production should be a row_field continuation or the row tail.  These
   rules shift that decision to the token AFTER the comma. */

ty_record_body:
  (* empty record: {} *)
  |
    { ([], None) }
  (* record with only a row tail: {..r} *)
  | rv = ROW_VAR
    { ([], Some (mk_ident rv $startpos $endpos)) }
  (* record starting with a named field: {name: T, ...} *)
  | field = row_field rest = ty_record_rest
    { (field :: fst rest, snd rest) }

ty_record_rest:
  (* end — no trailing comma, no row tail *)
  |
    { ([], None) }
  (* trailing comma only *)
  | COMMA
    { ([], None) }
  (* row tail after comma: , ..r *)
  | COMMA rv = ROW_VAR
    { ([], Some (mk_ident rv $startpos(rv) $endpos(rv))) }
  (* another named field after comma: , name: T ... *)
  | COMMA field = row_field rest = ty_record_rest
    { (field :: fst rest, snd rest) }

row_field:
  | name = field_name COLON ty = type_expr
    { { rf_name = name; rf_ty = ty } }

type_arg:
  | ty = type_expr { TyArg ty }

/* ========== Effects ========== */

effect_decl:
  | vis = visibility? EFFECT name = ident type_params = type_params?
    LBRACE ops = list(effect_op_decl) RBRACE
    { { ed_vis = Option.value vis ~default:Private;
        ed_name = name;
        ed_type_params = Option.value type_params ~default:[];
        ed_ops = ops } }
  /* Bare forward-declaration form `effect <name>;` (issue #135 slice 3).
     stdlib/effects.affine declares `effect io;` / `effect state;` etc. and
     supplies the operations separately as `extern fn ... / io;`. An empty
     op list is the right model: the effect is a named row label whose ops
     live in externs. */
  | vis = visibility? EFFECT name = ident type_params = type_params? SEMICOLON
    { { ed_vis = Option.value vis ~default:Private;
        ed_name = name;
        ed_type_params = Option.value type_params ~default:[];
        ed_ops = [] } }

effect_op_decl:
  (* Type parameters on effect operations are allowed: `fn await[T](promise: Promise[T]) -> T;` *)
  | FN name = ident _type_params = type_params? LPAREN params = param_list_trailing_comma RPAREN ret = return_type? SEMICOLON
    { { eod_name = name;
        eod_params = params;
        eod_ret_ty = fst (Option.value ret ~default:(None, None)) } }

effect_expr:
  | e = effect_term { e }
  | e1 = effect_expr PLUS e2 = effect_term { EffUnion (e1, e2) }

effect_term:
  | name = ident { EffVar name }
  | name = ident LBRACKET args = separated_list(COMMA, type_arg) RBRACKET
    { EffCon (name, args) }
  /* ADR-014 (#228): module-qualified effect, e.g. `-{Externs.Net}->` /
     `-{Externs::Net}->`. Same canonical `::`-fold as qualified types. */
  | name = qualified_type_name
    { EffVar (mk_ident name $startpos $endpos) }
  | name = qualified_type_name LBRACKET args = separated_list(COMMA, type_arg) RBRACKET
    { EffCon (mk_ident name $startpos $endpos, args) }

/* ========== Traits ========== */

trait_decl:
  | vis = visibility? TRAIT name = ident type_params = type_params?
    super = supertraits?
    _where_clause = where_clause?
    LBRACE items = list(trait_item) RBRACE
    { { trd_vis = Option.value vis ~default:Private;
        trd_name = name;
        trd_type_params = Option.value type_params ~default:[];
        trd_super = Option.value super ~default:[];
        trd_items = items } }

supertraits:
  | COLON bounds = separated_nonempty_list(PLUS, trait_bound) { bounds }

trait_item:
  | sig_ = fn_sig SEMICOLON { TraitFn sig_ }
  /* Trait method *default body* (issue #135 slice 5).  Previously the two
     forms were `fn_sig SEMICOLON` vs a whole `fn_decl`, which share the
     long prefix `visibility? FN name params return_type?`; the LR conflict
     resolved toward the signature form, so `pub fn ne(ref self, ...) ->
     Bool { ... }` (stdlib/traits.affine) failed at the `{`.  Left-factor:
     parse `fn_sig` once, then branch on SEMICOLON vs fn_body — no shared-
     prefix ambiguity (the two now differ purely on the next token).
     Trait defaults don't use `total`/`where` (none in stdlib); fd_total
     = false, fd_where = []. */
  | sig_ = fn_sig body = fn_body
    { TraitFnDefault { fd_vis = sig_.fs_vis;
                       fd_total = false;
                       fd_name = sig_.fs_name;
                       fd_type_params = sig_.fs_type_params;
                       fd_params = sig_.fs_params;
                       fd_ret_ty = sig_.fs_ret_ty;
                       fd_eff = sig_.fs_eff;
                       fd_where = [];
                       fd_body = body } }
  | TYPE name = ident kind = kind_annotation? default = type_default? SEMICOLON
    { TraitType { tt_name = name; tt_kind = kind; tt_default = default } }

type_default:
  | EQ ty = type_expr { ty }

fn_sig:
  | vis = visibility? FN name = ident
    type_params = type_params?
    LPAREN params = param_list_trailing_comma RPAREN
    ret = return_type?
    { { fs_vis = Option.value vis ~default:Private;
        fs_name = name;
        fs_type_params = Option.value type_params ~default:[];
        fs_params = params;
        fs_ret_ty = fst (Option.value ret ~default:(None, None));
        fs_eff = snd (Option.value ret ~default:(None, None)) } }

/* ========== Impl ========== */

impl_block:
  | IMPL type_params = type_params?
    head = type_expr
    forspec = impl_for?
    where_clause = where_clause?
    LBRACE items = list(impl_item) RBRACE
    { let trait_ref, self_ty =
        match forspec with
        | Some st -> (Some (trait_ref_of_type_expr head), st)
        | None    -> (None, head)
      in
      { ib_type_params = Option.value type_params ~default:[];
        ib_trait_ref = trait_ref;
        ib_self_ty = self_ty;
        ib_where = Option.value where_clause ~default:[];
        ib_items = items } }

impl_for:
  | FOR self_ty = type_expr { self_ty }

impl_item:
  | f = fn_decl { ImplFn f }
  | TYPE name = ident EQ ty = type_expr SEMICOLON { ImplType (name, ty) }

/* ========== Expressions ========== */

expr_only:
  | e = expr EOF { e }

expr:
  | e = expr_assign { e }

expr_assign:
  /* `return`/`resume` are diverging prefix expressions: they greedily
     consume the whole trailing expression and are NOT operands of
     binary operators (affinescript#215 family B). Hoisting them here,
     out of expr_primary, removes the ~12 per-precedence-level S/R
     conflicts. `(return a) + b` now needs the explicit parens — which
     is correct, since `return` diverges and was never a useful operand. */
  | RETURN e = expr? { ExprReturn e }
  | RESUME e = expr? { ExprResume e }
  | BREAK    { ExprBreak (mk_span $startpos $endpos) }
  | CONTINUE { ExprContinue (mk_span $startpos $endpos) }
  | lhs = expr_or EQ rhs = expr_assign
    { ExprLet { el_mut = false; el_quantity = None;
                el_pat = PatVar (mk_ident "_" $startpos(lhs) $endpos(lhs));
                el_ty = None; el_value = lhs; el_body = Some rhs } }
  | e = expr_or { e }

expr_or:
  | e1 = expr_or PIPEPIPE e2 = expr_and { ExprBinary (e1, OpOr, e2) }
  | e = expr_and { e }

expr_and:
  | e1 = expr_and AMPAMP e2 = expr_bitor { ExprBinary (e1, OpAnd, e2) }
  | e = expr_bitor { e }

expr_bitor:
  | e1 = expr_bitor PIPE e2 = expr_bitxor { ExprBinary (e1, OpBitOr, e2) }
  | e = expr_bitxor { e }

expr_bitxor:
  | e1 = expr_bitxor CARET e2 = expr_bitand { ExprBinary (e1, OpBitXor, e2) }
  | e = expr_bitand { e }

expr_bitand:
  | e1 = expr_bitand AMP e2 = expr_cmp { ExprBinary (e1, OpBitAnd, e2) }
  | e = expr_cmp { e }

expr_cmp:
  | e1 = expr_cmp EQEQ e2 = expr_shift { ExprBinary (e1, OpEq, e2) }
  | e1 = expr_cmp NE e2 = expr_shift { ExprBinary (e1, OpNe, e2) }
  | e1 = expr_cmp LT e2 = expr_shift { ExprBinary (e1, OpLt, e2) }
  | e1 = expr_cmp LE e2 = expr_shift { ExprBinary (e1, OpLe, e2) }
  | e1 = expr_cmp GT e2 = expr_shift { ExprBinary (e1, OpGt, e2) }
  | e1 = expr_cmp GE e2 = expr_shift { ExprBinary (e1, OpGe, e2) }
  | e = expr_shift { e }

expr_shift:
  | e1 = expr_shift LTLT e2 = expr_add { ExprBinary (e1, OpShl, e2) }
  | e1 = expr_shift GTGT e2 = expr_add { ExprBinary (e1, OpShr, e2) }
  | e = expr_add { e }

expr_add:
  | e1 = expr_add PLUS e2 = expr_mul { ExprBinary (e1, OpAdd, e2) }
  | e1 = expr_add PLUSPLUS e2 = expr_mul { ExprBinary (e1, OpConcat, e2) }
  | e1 = expr_add MINUS e2 = expr_mul { ExprBinary (e1, OpSub, e2) }
  | e = expr_mul { e }


expr_mul:
  | e1 = expr_mul STAR e2 = expr_unary { ExprBinary (e1, OpMul, e2) }
  | e1 = expr_mul SLASH e2 = expr_unary { ExprBinary (e1, OpDiv, e2) }
  | e1 = expr_mul PERCENT e2 = expr_unary { ExprBinary (e1, OpMod, e2) }
  | e = expr_unary { e }

expr_unary:
  | MINUS e = expr_unary { ExprUnary (OpNeg, e) }
  | BANG e = expr_unary { ExprUnary (OpNot, e) }
  | TILDE e = expr_unary { ExprUnary (OpBitNot, e) }
  | AMP MUT e = expr_unary { ExprUnary (OpMutRef, e) }
  | AMP e = expr_unary { ExprUnary (OpRef, e) }
  | STAR e = expr_unary { ExprUnary (OpDeref, e) }
  | e = expr_postfix { e }

expr_postfix:
  /* field_name used here so that `r.handle` parses even though `handle` is a
     keyword; field access is unambiguous after DOT. */
  | e = expr_postfix DOT field = field_name { ExprField (e, field) }
  | e = expr_postfix DOT n = INT { ExprTupleIndex (e, n) }
  | e = expr_postfix LBRACKET idx = expr RBRACKET { ExprIndex (e, idx) }
  /* Slice / range index (issue #135 slice 2): `e[a:b]`, `e[a:]`, `e[:b]`,
     `e[:]`.  Desugars to the `slice` builtin (a -> Int -> Int -> a; lowered
     to JS `.slice` on the Deno-ESM backend, like `len`).  No new AST node:
     missing low = 0, missing high = `len(e)`.  Used by stdlib/option.affine
     (`list[1:]`) and stdlib/collections.affine. */
  | e = expr_postfix LBRACKET lo = expr COLON hi = expr RBRACKET
    { ExprApp (ExprVar (mk_ident "slice" $startpos $endpos), [e; lo; hi]) }
  | e = expr_postfix LBRACKET lo = expr COLON RBRACKET
    { ExprApp (ExprVar (mk_ident "slice" $startpos $endpos),
               [e; lo; ExprApp (ExprVar (mk_ident "len" $startpos $endpos), [e])]) }
  | e = expr_postfix LBRACKET COLON hi = expr RBRACKET
    { ExprApp (ExprVar (mk_ident "slice" $startpos $endpos),
               [e; ExprLit (LitInt (0, mk_span $startpos $endpos)); hi]) }
  | e = expr_postfix LBRACKET COLON RBRACKET
    { ExprApp (ExprVar (mk_ident "slice" $startpos $endpos),
               [e; ExprLit (LitInt (0, mk_span $startpos $endpos));
                ExprApp (ExprVar (mk_ident "len" $startpos $endpos), [e])]) }
  | e = expr_postfix LPAREN args = expr_list_trailing_comma RPAREN { ExprApp (e, args) }
  | e = expr_postfix BACKSLASH field = field_name { ExprRowRestrict (e, field) }
  | e = expr_postfix QUESTION { ExprTry { et_body = { blk_stmts = []; blk_expr = Some e };
                                          et_catch = None; et_finally = None } }
  | e = expr_primary { e }

/* Statements. Defined before [expr_primary] on purpose (owner ruling
   2026-12-01, superseding the #644 continuation rule). A statement-position
   `if` or `match` and the expression `if`/`match` reduce on the same
   lookahead tokens (the six that can continue an expression, and the
   closing brace of the block), a reduce/reduce conflict that Menhir resolves
   in favour of the production that appears first. Placing the statement
   first makes a statement `if`/`match` end at its own closing brace, as in
   Rust: `if c { .. }` followed by `(a, b)` is two statements, never a call.

   Each production also says whether it is block-like and ended without a
   semicolon (the [bool]). [block_of_stmts] makes a trailing one the block's
   value, so a block ending in `if c { a } else { b }` or `match x { .. }`
   keeps that value, as Rust's trailing expression statement does. */
stmt:
  | LET mut_ = MUT? pat = pattern ty = type_annotation? EQ value = expr SEMICOLON
    { (StmtLet { sl_mut = Option.is_some mut_; sl_quantity = None;
                 sl_pat = pat; sl_ty = ty; sl_value = value }, false) }
  | qty_attr = quantity_attr LET mut_ = MUT? pat = pattern ty = type_annotation? EQ value = expr SEMICOLON
    { (StmtLet { sl_mut = Option.is_some mut_; sl_quantity = Some qty_attr;
                 sl_pat = pat; sl_ty = ty; sl_value = value }, false) }
  | LET mut_ = MUT? pat = pattern qty = quantity_b_sugar ty = type_annotation? EQ value = expr SEMICOLON
    { (StmtLet { sl_mut = Option.is_some mut_; sl_quantity = Some qty;
                 sl_pat = pat; sl_ty = ty; sl_value = value }, false) }
  | e = expr SEMICOLON { (StmtExpr e, false) }
  | IF cond = expr then_blk = block else_part = else_part?
    { (StmtExpr (ExprIf { ei_cond = cond; ei_then = ExprBlock then_blk; ei_else = else_part }), true) }
  | MATCH scrutinee = expr LBRACE arms = list(match_arm) RBRACE
    { (StmtExpr (ExprMatch { em_scrutinee = scrutinee; em_arms = arms }), true) }
  | lhs = expr_postfix EQ rhs = expr SEMICOLON { (StmtAssign (lhs, AssignEq, rhs), false) }
  | lhs = expr_postfix PLUSEQ rhs = expr SEMICOLON { (StmtAssign (lhs, AssignAdd, rhs), false) }
  | lhs = expr_postfix MINUSEQ rhs = expr SEMICOLON { (StmtAssign (lhs, AssignSub, rhs), false) }
  | lhs = expr_postfix STAREQ rhs = expr SEMICOLON { (StmtAssign (lhs, AssignMul, rhs), false) }
  | lhs = expr_postfix SLASHEQ rhs = expr SEMICOLON { (StmtAssign (lhs, AssignDiv, rhs), false) }
  | WHILE cond = expr body = block { (StmtWhile (cond, body), false) }
  | FOR pat = pattern IN iter = expr body = block { (StmtFor (pat, iter, body), false) }

expr_primary:
  /* Literals */
  | n = INT { ExprLit (LitInt (n, mk_span $startpos $endpos)) }
  | f = FLOAT { ExprLit (LitFloat (f, mk_span $startpos $endpos)) }
  | c = CHAR { ExprLit (LitChar (c, mk_span $startpos $endpos)) }
  | s = STRING { ExprLit (LitString (s, mk_span $startpos $endpos)) }
  | TRUE { ExprLit (LitBool (true, mk_span $startpos $endpos)) }
  | FALSE { ExprLit (LitBool (false, mk_span $startpos $endpos)) }

  /* Identifiers */
  /* `self` in expression position (issue #122 v2). The method-receiver
     param productions already bind a parameter named "self"; this lets
     the body actually reference it (`self.field`, `self.method(x)`).
     Without this production SELF_KW had no expression form, so every
     method body referencing self was a parse error — even
     stdlib/traits.affine failed to parse. Resolves/typechecks as an
     ordinary parameter binding named "self". */
  | SELF_KW { ExprVar (mk_ident "self" $startpos $endpos) }
  /* `total` is a soft keyword: it modifies `fn` in declaration position,
     but is a perfectly ordinary value name in expression/assignment
     position.  Keep the lexer keyword so `total fn` remains unambiguous,
     and recover it here as an identifier (#682). */
  | TOTAL { ExprVar (mk_ident "total" $startpos $endpos) }
  | OPAQUE { ExprVar (mk_ident "opaque" $startpos $endpos) }
  | name = lower_ident { ExprVar (mk_ident name $startpos $endpos) }
  /* Struct literal: `Point #{ x: v, y: w }` (affinescript#215). The `#{`
     sigil makes this unambiguous against a bare block and removes the
     Rust-style struct-literal-in-`if`/`match`-scrutinee hazard entirely;
     no production-ordering hack needed any more. */
  | _ty = upper_ident HASH_LBRACE b = expr_record_body RBRACE
    { ExprRecord { er_fields = fst b; er_spread = snd b } }
  | name = upper_ident { ExprVar (mk_ident name $startpos $endpos) }
  | ty = upper_ident COLONCOLON variant = upper_ident
    { ExprVariant (mk_ident ty $startpos(ty) $endpos(ty),
                   mk_ident variant $startpos(variant) $endpos(variant)) }
  /* INT-01 follow-up (Refs #178): module-qualified value path in
     value-expression position, e.g. `Mod::fn(x)` or `Mod::CONST`. We
     emit the same `ExprField (ExprVar Mod, lower_ident)` shape that
     the `Mod.fn` form already produces, so [Resolve.lower_qualified
     _value_paths] handles both syntaxes identically (canonical
     `::`-fold; no resolver change required). Disambiguated from the
     `Type::Variant` rule above by lower_ident vs upper_ident. */
  | modu = upper_ident COLONCOLON fname = lower_ident
    { ExprField (ExprVar (mk_ident modu $startpos(modu) $endpos(modu)),
                 mk_ident fname $startpos(fname) $endpos(fname)) }
  /* Builtin-type-qualified value path: `Int::to_string(n)`, `String::len(s)`,
     etc. The built-in type names are reserved keyword tokens (INT_T, STRING_T,
     ...) rather than UPPER_IDENT, so the `upper_ident COLONCOLON lower_ident`
     production above never fires for them. We replicate the same
     `ExprField (ExprVar TypeName, lower_ident)` shape so [Resolve] sees a
     uniform qualified-path AST. The lookahead after COLONCOLON (a lower_ident)
     distinguishes this from any type-position use of the same keyword.
     Added 2026-05-26 (Refs gitbot-fleet#148 sustainabot hand-port:
     Int::to_string, Int::from_string, Float::to_string, etc.). */
  | NAT COLONCOLON fname = lower_ident
    { ExprField (ExprVar (mk_ident "Nat" $startpos($1) $endpos($1)),
                 mk_ident fname $startpos(fname) $endpos(fname)) }
  | INT_T COLONCOLON fname = lower_ident
    { ExprField (ExprVar (mk_ident "Int" $startpos($1) $endpos($1)),
                 mk_ident fname $startpos(fname) $endpos(fname)) }
  | BOOL COLONCOLON fname = lower_ident
    { ExprField (ExprVar (mk_ident "Bool" $startpos($1) $endpos($1)),
                 mk_ident fname $startpos(fname) $endpos(fname)) }
  | FLOAT_T COLONCOLON fname = lower_ident
    { ExprField (ExprVar (mk_ident "Float" $startpos($1) $endpos($1)),
                 mk_ident fname $startpos(fname) $endpos(fname)) }
  | STRING_T COLONCOLON fname = lower_ident
    { ExprField (ExprVar (mk_ident "String" $startpos($1) $endpos($1)),
                 mk_ident fname $startpos(fname) $endpos(fname)) }
  | CHAR_T COLONCOLON fname = lower_ident
    { ExprField (ExprVar (mk_ident "Char" $startpos($1) $endpos($1)),
                 mk_ident fname $startpos(fname) $endpos(fname)) }
  /* Lowercase-module-qualified value path: `json::encode_string(s)`,
     `string::join(xs, sep)`, etc. The stdlib already defines lowercase
     modules (`stdlib/json.affine` declares `module json;`,
     `stdlib/string.affine` declares `module string;`) and `use json::{...}`
     parses because `module_path` is a list of `ident` (upper or lower).
     The expression-position qualified path, however, only covered
     `upper_ident COLONCOLON lower_ident`, leaving every call into a
     lowercase stdlib module as a parse error. We mirror that rule for
     lower-module values so [Resolve] sees the same canonical
     `ExprField (ExprVar Mod, fname)` AST regardless of module casing.
     LR(1)-safe: the only competing reduction for `lower_ident` at this
     position is `name = lower_ident { ExprVar ... }`, and on a COLONCOLON
     lookahead no rule starting from `expr_primary COLONCOLON` exists, so
     the parser shifts unambiguously into this rule. Added 2026-05-26
     (Refs gitbot-fleet#148 sustainabot hand-port: json::encode_object,
     string::join, etc.). */
  | modu = lower_ident COLONCOLON fname = lower_ident
    { ExprField (ExprVar (mk_ident modu $startpos(modu) $endpos(modu)),
                 mk_ident fname $startpos(fname) $endpos(fname)) }

  /* Grouping and tuples */
  | LPAREN RPAREN { ExprLit (LitUnit (mk_span $startpos $endpos)) }
  | LPAREN e = expr RPAREN { e }
  | LPAREN e = expr COMMA es = separated_nonempty_list(COMMA, expr) RPAREN
    { ExprTuple (e :: es) }

  /* Arrays */
  | LBRACKET es = expr_list_trailing_comma RBRACKET { ExprArray es }

  /* Anonymous record `#{ f: v, ..spread }` (affinescript#215). The `#{`
     sigil removes the entire block-vs-record-literal ambiguity (family
     C+D) by construction — bare `{` is now unconditionally a block.
     expr_record_body / expr_record_rest stay recursive to avoid the
     ROW_VAR greedy-separator conflict on `..spread` after a COMMA. */
  | HASH_LBRACE b = expr_record_body RBRACE
    { ExprRecord { er_fields = fst b; er_spread = snd b } }

  /* Block */
  | blk = block { ExprBlock blk }

  /* Control flow */
  | IF cond = expr then_blk = block else_part = else_part?
    { ExprIf { ei_cond = cond; ei_then = ExprBlock then_blk; ei_else = else_part } }

  | MATCH scrutinee = expr LBRACE arms = list(match_arm) RBRACE
    { ExprMatch { em_scrutinee = scrutinee; em_arms = arms } }

  /* Let expressions — ADR-007 hybrid surface syntax for quantities.
     Four production paths cover the cross product of {C-attr, B-sugar, neither}
     × {with type, without type}. The C-attribute form (`@linear let x = e`)
     and the B-sugar form (`let x :1 = e`) cannot both appear on the same let
     binder; they are alternative spellings, not stackable annotations. */
  | LET mut_ = MUT? pat = pattern ty = type_annotation? EQ value = expr
    { ExprLet { el_mut = Option.is_some mut_; el_quantity = None; el_pat = pat;
                el_ty = ty; el_value = value; el_body = None } }
  | qty_attr = quantity_attr LET mut_ = MUT? pat = pattern ty = type_annotation? EQ value = expr
    { ExprLet { el_mut = Option.is_some mut_; el_quantity = Some qty_attr; el_pat = pat;
                el_ty = ty; el_value = value; el_body = None } }
  | LET mut_ = MUT? pat = pattern qty = quantity_b_sugar ty = type_annotation? EQ value = expr
    { ExprLet { el_mut = Option.is_some mut_; el_quantity = Some qty; el_pat = pat;
                el_ty = ty; el_value = value; el_body = None } }

  /* Lambda */
  | PIPE params = separated_list(COMMA, lambda_param) PIPE body = expr
    { ExprLambda { elam_params = params; elam_ret_ty = None; elam_body = body } }
  | PIPE params = separated_list(COMMA, lambda_param) PIPE ARROW ret = type_expr body = block
    { ExprLambda { elam_params = params; elam_ret_ty = Some ret; elam_body = ExprBlock body } }
  /* `fn(params) => expr` and `fn(params) -> RetTy { block }` — anonymous
     function expressions (issue #135). Lowers to the same ExprLambda as the
     `|params| body` form; this is the surface the stdlib actually uses
     (`map(fn(x) => Some(x), list)` in stdlib/option.affine). The leading
     `fn` + parenthesised params is unambiguous in expression position
     (no other expression form starts with `fn`). */
  | FN LPAREN params = separated_list(COMMA, lambda_param) RPAREN FAT_ARROW body = expr
    { ExprLambda { elam_params = params; elam_ret_ty = None; elam_body = body } }
  | FN LPAREN params = separated_list(COMMA, lambda_param) RPAREN ARROW ret = type_expr body = block
    { ExprLambda { elam_params = params; elam_ret_ty = Some ret; elam_body = ExprBlock body } }
  /* Effect-annotated lambda: `fn(params) -{eff}-> RetTy { body }`.
     Mirrors the type-position `fn(...) -{E}-> T` form already accepted in
     `type_expr_primary`. ExprLambda has no effect-row slot (lambda effects
     are inferred from the body by the typechecker), so the parsed effect
     row is dropped here. The annotation is a surface affordance for the
     user (and the AffineScript-aware formatter), matching the symmetric
     type-position syntax that is already part of the language. The MINUS
     LBRACE lookahead after RPAREN unambiguously distinguishes this from
     the unannotated `-> RetTy` form above (no other lambda production
     has that pair there). Added 2026-05-26 (Refs hyperpolymath/gitbot-
     fleet#148: sustainabot hand-port — `fn() -{IO}-> Json { payload }`
     in Oikos.affine, tea/Cmd.affine, tea/Runtime.affine). */
  | FN LPAREN params = separated_list(COMMA, lambda_param) RPAREN
    MINUS LBRACE _eff = effect_expr RBRACE ARROW
    ret = type_expr body = block
    { ExprLambda { elam_params = params; elam_ret_ty = Some ret; elam_body = ExprBlock body } }

  /* `return`/`resume` moved to expr_assign (affinescript#215 family B) */

  /* Handle */
  | HANDLE body = expr LBRACE handlers = list(handler_arm) RBRACE
    { ExprHandle { eh_body = body; eh_handlers = handlers } }

  /* Try/catch/finally */
  | TRY body = block catch = try_catch? finally = try_finally?
    { ExprTry { et_body = body; et_catch = catch; et_finally = finally } }

  /* Unsafe operations */
  | UNSAFE LBRACE ops = list(unsafe_op) RBRACE
    { ExprUnsafe ops }

  /* #558: `assume(predicate)` is the removed refinement-assertion form
     (spec.md §830; refinement / dependent types were removed 2026-04-10,
     CORE-05 deferred post-v1). The `ASSUME` keyword token had no production,
     so it surfaced a cryptic generic parse error. Reject it honestly and
     deliberately instead — the predicate is parsed only so the error can
     point at it, never enforced (there is no silent-accept path). The
     refinement TYPE form `T where (P)` cannot be given the same fence without
     regressing trait where-clauses (the shared `WHERE` token forces a
     shift/reduce decision before the predicate is visible), so it still
     surfaces a generic parse error. */
  | ASSUME LPAREN expr RPAREN
    { raise (Parser_errors.Parse_action_error
        ("refinement assertion `assume(...)` is not supported in v1: \
          refinement and dependent types were removed 2026-04-10 (CORE-05 \
          is deferred post-v1); the predicate is parsed but never enforced. \
          Refs #558.", $startpos, $endpos)) }

/* expr_record_body / expr_record_rest: recursive parse of `{ f:v, ..spread }`
   record expressions.  Spread is lexed as ROW_VAR when it is a bare
   identifier (e.g. `..record`), or starts with DOTDOT when it is an
   arbitrary expression (e.g. `..{ a: 1 }`).  We handle both in
   expr_record_spread and use a recursive structure to avoid the greedy-
   separator conflict. */

expr_record_body:
  (* empty record: {} *)
  |
    { ([], None) }
  (* spread-only: { ..var } or { ..expr } *)
  | sp = expr_record_spread
    { ([], Some sp) }
  (* Rust-style record-update: spread first, then comma-separated fields:
     `Record #{ ..base, field: x, other: y }`. Required by sustainabot
     hand-port (gitbot-fleet#148) — `Model #{ ..model, totalProcessed: n }`
     in Oikos.affine and `Router #{ ..router, routes: rs }` in Router.affine.
     The leading spread captures the source-of-defaults; subsequent fields
     override. Mirrors the existing trailing-spread form below (`{ f: v,
     ..s }`) but in the opposite order. LR(1)-safe: after parsing
     `expr_record_spread`, the lookahead is either RBRACE (existing
     spread-only rule already reduces) or COMMA (this rule shifts);
     the choice is unambiguous on one-token lookahead. Added 2026-05-26. *)
  | sp = expr_record_spread COMMA field = record_field rest = expr_record_rest
    { (field :: fst rest, Some sp) }
  (* field possibly followed by more: { f: v, ... } *)
  | field = record_field rest = expr_record_rest
    { (field :: fst rest, snd rest) }

expr_record_rest:
  (* no more fields, no spread *)
  |
    { ([], None) }
  (* trailing comma only *)
  | COMMA
    { ([], None) }
  (* spread after comma *)
  | COMMA sp = expr_record_spread
    { ([], Some sp) }
  (* another field after comma *)
  | COMMA field = record_field rest = expr_record_rest
    { (field :: fst rest, snd rest) }

expr_record_spread:
  (* `..ident` — lexed as a single ROW_VAR token *)
  | rv = ROW_VAR { ExprVar (mk_ident rv $startpos $endpos) }
  (* `..expr` — DOTDOT consumed, then an arbitrary expression *)
  | DOTDOT e = expr { e }

record_field:
  | name = field_name COLON value = expr { (name, Some value) }
  | name = field_name { (name, None) }

type_annotation:
  | COLON ty = type_expr { ty }

else_part:
  | ELSE IF cond = expr then_blk = block else_part = else_part?
    { ExprIf { ei_cond = cond; ei_then = ExprBlock then_blk; ei_else = else_part } }
  | ELSE blk = block { ExprBlock blk }

lambda_param:
  | name = ident { { p_quantity = None; p_ownership = None; p_name = name;
                     p_ty = TyHole } }
  | name = ident COLON ty = type_expr
    { { p_quantity = None; p_ownership = None; p_name = name; p_ty = ty } }
  /* ADR-007 Option C: @linear x or @linear x: Type */
  | qty_attr = quantity_attr name = ident
    { { p_quantity = Some qty_attr; p_ownership = None; p_name = name; p_ty = TyHole } }
  | qty_attr = quantity_attr name = ident COLON ty = type_expr
    { { p_quantity = Some qty_attr; p_ownership = None; p_name = name; p_ty = ty } }

match_arm:
  | pat = pattern guard = match_guard? FAT_ARROW body = expr COMMA?
    { { ma_pat = pat; ma_guard = guard; ma_body = body } }

match_guard:
  | IF cond = expr { cond }

handler_arm:
  | RETURN LPAREN pat = pattern RPAREN FAT_ARROW body = expr COMMA?
    { HandlerReturn (pat, body) }
  | name = ident LPAREN pats = separated_list(COMMA, pattern) RPAREN FAT_ARROW body = expr COMMA?
    { HandlerOp (name, pats, body) }

try_catch:
  | CATCH LBRACE arms = list(match_arm) RBRACE { arms }

try_finally:
  | FINALLY blk = block { blk }

unsafe_op:
  /* UnsafeRead: read(ptr); */
  | name = lower_ident LPAREN ptr = expr RPAREN SEMICOLON
    { match name with
      | "read" -> UnsafeRead ptr
      | "write" -> failwith "write requires two arguments"
      | "offset" -> failwith "offset requires two arguments"
      | _ -> failwith ("unknown unsafe operation: " ^ name) }

  /* UnsafeWrite: write(ptr, value); */
  | name = lower_ident LPAREN ptr = expr COMMA value = expr RPAREN SEMICOLON
    { match name with
      | "write" -> UnsafeWrite (ptr, value)
      | "offset" -> UnsafeOffset (ptr, value)
      | _ -> failwith ("unknown unsafe operation: " ^ name) }

  /* UnsafeForget: forget(expr); */
  | FORGET LPAREN e = expr RPAREN SEMICOLON
    { UnsafeForget e }

  /* UnsafeTransmute: transmute<From, To>(expr); */
  | TRANSMUTE LT from_ty = type_expr COMMA to_ty = type_expr GT LPAREN e = expr RPAREN SEMICOLON
    { UnsafeTransmute (from_ty, to_ty, e) }

/* ========== Statements ========== */

(* Self-delimiting expressions that can serve as the final expression in a
   block without a trailing semicolon.  Because they all end with '}', the
   LR(1) parser can distinguish "this was the last expression" (followed by
   the outer '}') from "this was a statement" (which would need ';'). *)
block_terminator:
  | IF cond = expr then_blk = block else_part = else_part?
    { ExprIf { ei_cond = cond; ei_then = ExprBlock then_blk; ei_else = else_part } }
  | MATCH scrutinee = expr LBRACE arms = list(match_arm) RBRACE
    { ExprMatch { em_scrutinee = scrutinee; em_arms = arms } }
  | inner = block
    { ExprBlock inner }

block:
  /* Keep the empty block explicit.  Using `list(stmt)` for this alternative
     made `Pat => {}` depend on Menhir's conflict choice between the inner
     and outer closing braces (#644).  A block with statements remains
     non-empty in the two statement-bearing alternatives below. */
  | LBRACE RBRACE
    { { blk_stmts = []; blk_expr = None } }
  | LBRACE stmts = nonempty_list(stmt) RBRACE
    { block_of_stmts stmts None }
  | LBRACE stmts = nonempty_list(stmt) final = block_terminator RBRACE
    { block_of_stmts stmts (Some final) }
  | LBRACE stmts = stmt_list_nonempty_trailing_expr RBRACE
    { block_of_stmts (fst stmts) (Some (snd stmts)) }
  | LBRACE e = expr RBRACE
    { { blk_stmts = []; blk_expr = Some e } }

stmt_list_nonempty_trailing_expr:
  | s = stmt rest = stmt_list_nonempty_trailing_expr { (s :: fst rest, snd rest) }
  | s = stmt e = expr { ([s], e) }

/* ========== Patterns ========== */

pattern:
  | p = pattern_or { p }

pattern_or:
  | p1 = pattern_or PIPE p2 = pattern_primary { PatOr (p1, p2) }
  | p = pattern_primary { p }

pattern_primary:
  | UNDERSCORE { PatWildcard (mk_span $startpos $endpos) }
  /* `total` is contextual rather than reserved in a binder.  The lexer must
     keep TOTAL for the `total fn` modifier, so accept it as a pattern
     variable here as well (#682). */
  | TOTAL { PatVar (mk_ident "total" $startpos $endpos) }
  | OPAQUE { PatVar (mk_ident "opaque" $startpos $endpos) }
  | name = lower_ident { PatVar (mk_ident name $startpos $endpos) }
  /* Explicit binding modes (borrowing match). `ref x` binds a shared borrow of
     the matched component; `own x` binds it by value, which moves a non-Copy
     component out of the scrutinee. A plain `x` takes the default mode: a
     borrow when the scrutinee is a place behind a `ref`, by value otherwise. */
  | REF name = lower_ident
    { PatBind (Ref, mk_ident name $startpos(name) $endpos(name)) }
  | OWN name = lower_ident
    { PatBind (Own, mk_ident name $startpos(name) $endpos(name)) }
  | n = INT { PatLit (LitInt (n, mk_span $startpos $endpos)) }
  | c = CHAR { PatLit (LitChar (c, mk_span $startpos $endpos)) }
  | s = STRING { PatLit (LitString (s, mk_span $startpos $endpos)) }
  | TRUE { PatLit (LitBool (true, mk_span $startpos $endpos)) }
  | FALSE { PatLit (LitBool (false, mk_span $startpos $endpos)) }
  | name = upper_ident { PatCon (mk_ident name $startpos $endpos, []) }
  | name = upper_ident LPAREN pats = separated_list(COMMA, pattern) RPAREN
    { PatCon (mk_ident name $startpos(name) $endpos(name), pats) }
  /* Qualified variant patterns `Type::Variant` / `Type::Variant(p, ..)`
     (issue #122 v2). The type qualifier is discarded — PatCon carries
     only the variant name, matching ExprVariant and the codegen tag
     dispatch (`scrut.tag === "Variant"`). Without these, `match c {
     Color::Red => .. }` (and stdlib/traits.affine's `Ordering::Less`)
     was a parse error. */
  | _ty = upper_ident COLONCOLON name = upper_ident
    { PatCon (mk_ident name $startpos(name) $endpos(name), []) }
  | _ty = upper_ident COLONCOLON name = upper_ident
    LPAREN pats = separated_list(COMMA, pattern) RPAREN
    { PatCon (mk_ident name $startpos(name) $endpos(name), pats) }
  | LPAREN RPAREN { PatTuple [] }
  | LPAREN p = pattern RPAREN { p }
  | LPAREN p = pattern COMMA ps = separated_nonempty_list(COMMA, pattern) RPAREN
    { PatTuple (p :: ps) }
  | LBRACE fields = separated_list(COMMA, pattern_field) rest = pattern_rest? RBRACE
    { PatRecord (fields, Option.is_some rest) }
  | name = lower_ident AT p = pattern_primary
    { PatAs (mk_ident name $startpos(name) $endpos(name), p) }

pattern_field:
  | name = field_name COLON p = pattern { (name, Some p) }
  | name = field_name { (name, None) }

pattern_rest:
  | COMMA DOTDOT { () }

/* ========== Helpers ========== */

ident:
  | name = lower_ident { mk_ident name $startpos $endpos }
  | name = upper_ident { mk_ident name $startpos $endpos }

(* field_name extends ident with contextual keywords that are legal as struct/
   record field names.  Only keywords that do NOT introduce shift/reduce or
   reduce/reduce conflicts are listed here.  HANDLE is safe because it always
   requires `name COLON ty` in type-record context and `name: expr` in
   expression-record context; the surrounding COLON disambiguates.
   TOTAL is safe by the same reasoning: as a function-decl modifier it always
   appears between visibility? and FN (never after DOT, never before COLON in
   a record body), and as a field name it always appears immediately before
   COLON (record-field decl, record-literal field, dotted field access). The
   surrounding COLON / DOT disambiguates. Added 2026-05-26 (Refs gitbot-fleet#148
   sustainabot hand-port: HealthIndex.total, Recommendation.total, etc.). *)
field_name:
  | id = ident { id }
  | HANDLE { mk_ident "handle" $startpos $endpos }
  | TOTAL { mk_ident "total" $startpos $endpos }

lower_ident:
  | name = LOWER_IDENT { name }

upper_ident:
  | name = UPPER_IDENT { name }

%%
