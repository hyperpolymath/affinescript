(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell *)

(** JavaScript Code Generator (MVP).

    Translates AffineScript AST to ES2020 JavaScript source code.
    Targets Deno/Node — no Web Audio, no DOM. Output is a single self-contained
    file that includes a minimal runtime prelude (Some/None/Ok/Err builders,
    println). Effects are erased at this layer; IO operations call the prelude.

    Phase 1 (this file): functions, arithmetic, control flow, let, tuples,
    records, simple match, Option/Result constructors, try/catch. Sufficient
    for the conformance subset that does not depend on ownership at runtime.
*)

open Ast

(* ============================================================================
   Code Generation Context
   ============================================================================ *)

type codegen_ctx = {
  output : Buffer.t;
  indent : int;
  symbols : Symbol.t;
  in_function : bool;
  (* #478: the program's [prog_typed_div]: an [ExprBinary] `/` is an Int
     division only when it is true. *)
  typed_div : bool;
  (* Names the program declares as [extern fn]: the host binds them, so they
     are emitted as they are. See {!binding_name}. *)
  externs : (string, unit) Hashtbl.t;
}

let create_ctx symbols = {
  output = Buffer.create 1024;
  indent = 0;
  symbols;
  in_function = false;
  typed_div = false;
  externs = Hashtbl.create 8;
}

let emit ctx str =
  Buffer.add_string ctx.output str

let emit_line ctx str =
  let spaces = String.make (ctx.indent * 2) ' ' in
  Buffer.add_string ctx.output spaces;
  Buffer.add_string ctx.output str;
  Buffer.add_char ctx.output '\n'

let increase_indent ctx = { ctx with indent = ctx.indent + 1 }
let decrease_indent ctx = { ctx with indent = max 0 (ctx.indent - 1) }

(* ============================================================================
   Runtime prelude

   Emitted once at the top of every output file. Keeps generated code free of
   library dependencies — `deno run foo.js` or `node foo.js` is enough.
   ============================================================================ *)

(* #831 / ADR-0029: the String-index runtime shared by the plain-JS prelude
   below and the Bun-ESM runtime ([Codegen_deno.common_prelude]), so the two
   JS backends cannot drift. Every index counts Unicode scalar values, as on
   the interpreter and core wasm; a lone surrogate fails loudly. *)
let scalar_index_runtime = {|// #831 / ADR-0029 (owner ruling relayed 2026-12-07): a String index counts
// Unicode scalar values on every backend. A JS string is UTF-16, so each
// index op goes through a validated scalar view: the UTF-16 offset at which
// each scalar starts, then s.length. A small cache (the last four strings
// viewed, compared by identity, replaced round-robin) keeps the
// `n = len(s); while i < n { ...(s, i) }` scan linear, also when one loop
// indexes two or three strings in turn (a matcher reading a pattern and a
// path). With one entry such a loop rebuilt the view on every call, which
// made it quadratic.
// A lone surrogate is not a scalar value: the view throws, never guesses.
const __as_svCache = { s: [null, null, null, null], o: [null, null, null, null], next: 0 };
const __as_scalarView = (s, who) => {
  s = String(s);
  const cache = __as_svCache;
  for (let k = 0; k < 4; k++) if (cache.s[k] === s) return cache.o[k];
  const offs = [];
  for (let i = 0; i < s.length; i++) {
    offs.push(i);
    const c = s.charCodeAt(i);
    if (c >= 0xD800 && c <= 0xDBFF && i + 1 < s.length) {
      const d = s.charCodeAt(i + 1);
      if (d >= 0xDC00 && d <= 0xDFFF) { i++; continue; }
    }
    if (c >= 0xD800 && c <= 0xDFFF) {
      throw new Error(`${who}: lone surrogate at UTF-16 index ${i} (the string is not a sequence of Unicode scalar values)`);
    }
  }
  offs.push(s.length);
  cache.s[cache.next] = s; cache.o[cache.next] = offs;
  cache.next = (cache.next + 1) % 4;
  return offs;
};
const __as_isScalar = (n) => Number.isInteger(n) && n >= 0 && n <= 0x10FFFF && !(n >= 0xD800 && n <= 0xDFFF);
const __as_strLen = (s) => __as_scalarView(s, "len").length - 1;
const __as_len = (x) => (typeof x === "string" ? __as_strLen(x) : x.length);
const __as_strSub = (s, start, n) => {
  s = String(s);
  const o = __as_scalarView(s, "string_sub"), cnt = o.length - 1;
  const a = Math.max(0, Math.min(start, cnt));
  const k = Math.max(0, Math.min(n, cnt - a));
  return s.slice(o[a], o[a + k]);
};
const __as_slice = (x, lo, hi) => {
  if (typeof x !== "string") return x.slice(lo, hi);
  const o = __as_scalarView(x, "slice"), cnt = o.length - 1;
  const norm = (i) => (i < 0 ? Math.max(0, cnt + i) : Math.min(i, cnt));
  const a = norm(lo), b = norm(hi);
  return b > a ? x.slice(o[a], o[b]) : "";
};
const __as_strGet = (s, i) => {
  s = String(s);
  const o = __as_scalarView(s, "string_get"), cnt = o.length - 1;
  if (!(Number.isInteger(i) && i >= 0 && i < cnt)) {
    throw new Error(`string_get: index ${i} out of bounds (length ${cnt})`);
  }
  return s.slice(o[i], o[i + 1]);
};
const __as_strFind = (s, n) => {
  s = String(s); n = String(n);
  __as_scalarView(n, "string_find");
  const o = __as_scalarView(s, "string_find");
  const u = s.indexOf(n);
  if (u < 0) return -1;
  let k = 0;
  while (o[k] < u) k++;
  return k;
};
const __as_charToInt = (c) => String(c).codePointAt(0);
const __as_intToChar = (n) => {
  if (!__as_isScalar(n)) throw new Error(`int_to_char: ${n} is not a Unicode scalar value (0..0x10FFFF excluding surrogates)`);
  return String.fromCodePoint(n);
};
const __as_strCharCodeAt = (s, i) => {
  s = String(s);
  const o = __as_scalarView(s, "string_char_code_at");
  return Number.isInteger(i) && i >= 0 && i < o.length - 1 ? s.codePointAt(o[i]) : -1;
};
const __as_strFromCharCode = (n) => {
  if (!__as_isScalar(n)) throw new Error(`string_from_char_code: ${n} is not a Unicode scalar value (0..0x10FFFF excluding surrogates)`);
  return String.fromCodePoint(n);
};
|}

let prelude = {|// ---- AffineScript JS runtime (MVP) ----
const Some = (value) => ({ tag: "Some", value });
const None = { tag: "None" };
const Ok   = (value) => ({ tag: "Ok",  value });
const Err  = (value) => ({ tag: "Err", value });
const Unit = null;
const print   = (s) => { (typeof Deno !== "undefined" ? Deno.stdout.writeSync(new TextEncoder().encode(String(s))) : process.stdout.write(String(s))); };
const println = (s) => { console.log(String(s)); };
// Synchronous line read. Buffers all of stdin on first call, then yields
// one line per invocation. Works under Node without await ceremony.
let __as_stdin_buf = null, __as_stdin_off = 0;
const read_line = () => {
  if (__as_stdin_buf === null) {
    try { __as_stdin_buf = require("fs").readFileSync(0, "utf8"); }
    catch (_) { __as_stdin_buf = ""; }
  }
  const nl = __as_stdin_buf.indexOf("\n", __as_stdin_off);
  if (nl < 0) { const r = __as_stdin_buf.slice(__as_stdin_off); __as_stdin_off = __as_stdin_buf.length; return r; }
  const r = __as_stdin_buf.slice(__as_stdin_off, nl);
  __as_stdin_off = nl + 1;
  return r;
};
// Unicode / UTF-8 octet primitives (docs/UNICODE-STRINGS.adoc): the same
// contract as the interpreter, Bun-ESM and wasm. A lone surrogate is not a
// Unicode scalar value, so each primitive throws on one. Internal names: the
// source names are bound to these only when the program does not bind them
// itself (see [unicode_aliases] in [generate]).
const __as_codePoints = (s) => {
  s = String(s);
  const out = [];
  for (let i = 0; i < s.length; i++) {
    const c = s.charCodeAt(i);
    if (c >= 0xD800 && c <= 0xDBFF && i + 1 < s.length) {
      const d = s.charCodeAt(i + 1);
      if (d >= 0xDC00 && d <= 0xDFFF) { out.push(((c - 0xD800) << 10) + (d - 0xDC00) + 0x10000); i++; continue; }
    }
    if (c >= 0xD800 && c <= 0xDFFF) throw new Error("code_points: lone surrogate at UTF-16 index " + i);
    out.push(c);
  }
  return out;
};
const __as_utf8ByteLength = (s) => {
  let n = 0;
  for (const cp of __as_codePoints(s)) n += cp < 0x80 ? 1 : cp < 0x800 ? 2 : cp < 0x10000 ? 3 : 4;
  return n;
};
const __as_stringFromCodePoints = (cps) => {
  let s = "";
  for (let i = 0; i < cps.length; i++) {
    const n = cps[i];
    if (!Number.isInteger(n) || n < 0 || n > 0x10FFFF || (n >= 0xD800 && n <= 0xDFFF))
      throw new Error("string_from_code_points: " + n + " at index " + i + " is not a Unicode scalar value");
    s += String.fromCodePoint(n);
  }
  return s;
};
|} ^ scalar_index_runtime ^ {|const __as_charToString = (c) => String(c);
const __as_concat = (a, b) => (Array.isArray(a) ? a.concat(b) : a + b);
// ---- end runtime ----

|}

(* ============================================================================
   Identifier sanitisation

   AffineScript identifiers are mostly JS-safe. Reserved keywords are renamed
   with a trailing underscore so generated code parses.
   ============================================================================ *)

let js_reserved = [
  "abstract"; "arguments"; "await"; "boolean"; "break"; "byte"; "case";
  "catch"; "char"; "class"; "const"; "continue"; "debugger"; "default";
  "delete"; "do"; "double"; "else"; "enum"; "eval"; "export"; "extends";
  "false"; "final"; "finally"; "float"; "for"; "function"; "goto"; "if";
  "implements"; "import"; "in"; "instanceof"; "int"; "interface"; "let";
  "long"; "native"; "new"; "null"; "package"; "private"; "protected";
  "public"; "return"; "short"; "static"; "super"; "switch"; "synchronized";
  "this"; "throw"; "throws"; "transient"; "true"; "try"; "typeof"; "var";
  "void"; "volatile"; "while"; "with"; "yield";
]

let mangle (name : string) : string =
  if List.mem name js_reserved then name ^ "_"
  else name

(** #936: the JS globals that the runtimes of the JS-family backends, and the
    code they emit for expressions, refer to by their bare names. A program
    may bind the same name (`enum Kind { Number }`, `fn console(..)`), and as a
    JS binding it would replace the global for the whole module: the runtime
    then crashes, or takes the wrong path and returns a wrong value.
    `test/test_js_globals_936.ml` checks that the list is complete. A global
    reached as `globalThis.x` cannot be shadowed and need not be here. *)
let runtime_globals = [
  "Array"; "BigInt"; "Boolean"; "Buffer"; "Bun"; "DataView"; "Date"; "Deno";
  "Error"; "JSON"; "Map"; "Math"; "MessageChannel"; "NaN"; "Number";
  "Object"; "Promise"; "RangeError"; "RegExp"; "String"; "TextEncoder";
  "Uint8Array"; "WebAssembly"; "console"; "crypto"; "document";
  "globalThis"; "parseFloat"; "parseInt"; "performance"; "process";
  "require"; "structuredClone"; "undefined";
]

(** The JS name for a variable, function, constant or constructor of the
    program: {!mangle}, or with a `$` for one of {!runtime_globals}. `$` cannot
    occur in an AffineScript identifier, so the new name is always free. Only
    for bindings: a field, a method and a constructor's [tag] keep their name,
    because JS callers see it. *)
let protect_global ~(is_extern : string -> bool) ~(mangle : string -> string)
    (name : string) : string =
  if List.mem name runtime_globals && not (is_extern name) then name ^ "$"
  else mangle name

(** The names [program] declares as [extern fn]. *)
let declared_externs (program : program) : (string, unit) Hashtbl.t =
  let t = Hashtbl.create 8 in
  List.iter (function
      | TopExternFn { ef_name; _ } -> Hashtbl.replace t ef_name.name ()
      | TopFn { fd_name; fd_body = FnExtern; _ } ->
        Hashtbl.replace t fd_name.name ()
      | _ -> ()) program.prog_decls;
  t

let binding_name ctx (name : string) : string =
  protect_global ~is_extern:(Hashtbl.mem ctx.externs) ~mangle name

(** A record-shorthand binder as a JS pattern: `x`, or `x: x$`. *)
let shorthand_pattern ~(field : string) ~(binding : string) : string =
  if field = binding then field else field ^ ": " ^ binding

(** Lower a UTF-8 byte string to a JS double-quoted literal that is
    safe under strict-mode ESM.

    OCaml's [String.escaped] emits non-ASCII bytes as [\NNN] *decimal*
    sequences; JavaScript parses [\NNN] as *octal* escapes which strict
    mode rejects ([SyntaxError: Octal escape sequences are not allowed
    in strict mode]) and which would decode to wrong characters even
    outside strict mode. This helper instead decodes the UTF-8 byte
    sequence to code points and emits [\uXXXX] (BMP) or [\u{XXXXX}]
    (non-BMP) Unicode escapes — accepted everywhere, no parser-mode
    surprises, and preserves the original character. Closes #460. *)
let js_string_lit (s : string) : string =
  let buf = Buffer.create (String.length s + 8) in
  Buffer.add_char buf '"';
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let b0 = Char.code s.[!i] in
    if b0 < 0x80 then begin
      (match Char.chr b0 with
       | '\\' -> Buffer.add_string buf "\\\\"
       | '"'  -> Buffer.add_string buf "\\\""
       | '\n' -> Buffer.add_string buf "\\n"
       | '\r' -> Buffer.add_string buf "\\r"
       | '\t' -> Buffer.add_string buf "\\t"
       | c when b0 >= 0x20 && b0 <= 0x7E -> Buffer.add_char buf c
       | _ -> Buffer.add_string buf (Printf.sprintf "\\x%02X" b0));
      incr i
    end else begin
      let cp, len =
        if b0 < 0xC0 then (b0, 1)
        else if b0 < 0xE0 && !i + 1 < n then
          let b1 = Char.code s.[!i + 1] in
          (((b0 land 0x1F) lsl 6) lor (b1 land 0x3F), 2)
        else if b0 < 0xF0 && !i + 2 < n then
          let b1 = Char.code s.[!i + 1] in
          let b2 = Char.code s.[!i + 2] in
          (((b0 land 0x0F) lsl 12) lor ((b1 land 0x3F) lsl 6) lor (b2 land 0x3F), 3)
        else if !i + 3 < n then
          let b1 = Char.code s.[!i + 1] in
          let b2 = Char.code s.[!i + 2] in
          let b3 = Char.code s.[!i + 3] in
          (((b0 land 0x07) lsl 18) lor ((b1 land 0x3F) lsl 12)
            lor ((b2 land 0x3F) lsl 6) lor (b3 land 0x3F), 4)
        else (b0, 1)
      in
      if cp <= 0xFFFF then
        Buffer.add_string buf (Printf.sprintf "\\u%04X" cp)
      else
        Buffer.add_string buf (Printf.sprintf "\\u{%X}" cp);
      i := !i + len
    end
  done;
  Buffer.add_char buf '"';
  Buffer.contents buf

(* ============================================================================
   Expression Code Generation
   ============================================================================ *)

let rec gen_expr ctx (expr : expr) : string =
  match expr with
  | ExprLit lit -> gen_literal lit
  | ExprVar name -> binding_name ctx name.name
  | ExprApp (func, args) ->
      let func_str = gen_expr ctx func in
      let arg_strs = List.map (gen_expr ctx) args in
      func_str ^ "(" ^ String.concat ", " arg_strs ^ ")"
  (* #478: an unmarked `/` in a typed program is an Int division, which
     truncates toward zero; a Float one is an [ExprFloatBinary]. *)
  | ExprBinary (e1, OpDiv, e2) ->
      if not ctx.typed_div then
        failwith "a division needs a type-checked program: run \
                  Typecheck.elaborate_division on it first (#478)";
      "Math.trunc((" ^ gen_expr ctx e1 ^ ") / (" ^ gen_expr ctx e2 ^ "))"
  | ExprBinary (e1, OpConcat, e2) ->
      (* `++` is String or array concatenation. JS `+` stringifies arrays
         (`[1] + [2]` is "12"), so dispatch on shape, as Bun-ESM does. This
         was latent until #831 let stdlib code that appends arrays (e.g.
         stdlib/utf8.affine `utf8_encode`) compile on this backend. *)
      "__as_concat(" ^ gen_expr ctx e1 ^ ", " ^ gen_expr ctx e2 ^ ")"
  | ExprFloatBinary (e1, op, e2) | ExprBinary (e1, op, e2) ->
      let op_str = match op with
        | OpAdd -> "+"
        | OpSub -> "-"
        | OpMul -> "*"
        | OpDiv -> "/"
        | OpMod -> "%"
        | OpEq  -> "==="
        | OpNe  -> "!=="
        | OpLt  -> "<"
        | OpLe  -> "<="
        | OpGt  -> ">"
        | OpGe  -> ">="
        | OpAnd -> "&&"
        | OpOr  -> "||"
        | OpBitAnd -> "&"
        | OpBitOr  -> "|"
        | OpBitXor -> "^"
        | OpShl -> "<<"
        | OpShr -> ">>"
        | OpConcat -> assert false  (* handled above: __as_concat *)
      in
      "(" ^ gen_expr ctx e1 ^ " " ^ op_str ^ " " ^ gen_expr ctx e2 ^ ")"
  | ExprUnary (op, e) ->
      (match op with
      | OpNeg    -> "(-" ^ gen_expr ctx e ^ ")"
      | OpNot    -> "(!" ^ gen_expr ctx e ^ ")"
      | OpBitNot -> "(~" ^ gen_expr ctx e ^ ")"
      | OpRef    -> "({ get: () => " ^ gen_expr ctx e ^ ", set: (_) => {} })"
      | OpDeref  -> "(" ^ gen_expr ctx e ^ ".get())")
  | ExprIf { ei_cond; ei_then; ei_else } ->
      let cond_str = gen_expr ctx ei_cond in
      let then_str = gen_expr ctx ei_then in
      let else_str = match ei_else with
        | Some e -> gen_expr ctx e
        | None   -> "Unit"
      in
      "(" ^ cond_str ^ " ? " ^ then_str ^ " : " ^ else_str ^ ")"
  | ExprLet { el_pat; el_value; el_body; el_mut; el_quantity = _; el_ty = _ } ->
      let pat_str = gen_pattern ctx el_pat in
      let val_str = gen_expr ctx el_value in
      let kw = if el_mut then "let" else "const" in
      (match el_body with
      | Some body ->
          let body_str = gen_expr ctx body in
          "((() => { " ^ kw ^ " " ^ pat_str ^ " = " ^ val_str ^ "; return " ^
          body_str ^ "; })())"
      | None ->
          (* Statement-position let folded into expression: emit IIFE returning Unit. *)
          "((() => { " ^ kw ^ " " ^ pat_str ^ " = " ^ val_str ^ "; return Unit; })())")
  | ExprTuple exprs ->
      let expr_strs = List.map (gen_expr ctx) exprs in
      "[" ^ String.concat ", " expr_strs ^ "]"
  | ExprArray exprs ->
      let expr_strs = List.map (gen_expr ctx) exprs in
      "[" ^ String.concat ", " expr_strs ^ "]"
  | ExprIndex (arr, idx) ->
      gen_expr ctx arr ^ "[" ^ gen_expr ctx idx ^ "]"
  | ExprTupleIndex (e, n) ->
      gen_expr ctx e ^ "[" ^ string_of_int n ^ "]"
  | ExprRecord { er_fields; er_spread } ->
      let field_strs = List.map (fun (name, e_opt) ->
        let val_str = match e_opt with
          | Some e -> gen_expr ctx e
          | None   -> binding_name ctx name.name  (* punning: { x } -> { x: x } *)
        in
        mangle name.name ^ ": " ^ val_str
      ) er_fields in
      let spread_str = match er_spread with
        | Some e -> "...(" ^ gen_expr ctx e ^ "), "
        | None   -> ""
      in
      "({ " ^ spread_str ^ String.concat ", " field_strs ^ " })"
  | ExprField (record, field) ->
      gen_expr ctx record ^ "." ^ mangle field.name
  | ExprMatch { em_scrutinee; em_arms } ->
      gen_match ctx em_scrutinee em_arms
  | ExprBlock block ->
      gen_block_expr ctx block
  | ExprReturn (Some e) ->
      "(() => { return " ^ gen_expr ctx e ^ "; })()"
  | ExprReturn None ->
      "(() => { return Unit; })()"
  (* #459: see codegen_deno's matching comment. In statement position
     `break`/`continue` lower to bare JS keywords; the expression-
     position fallback uses an IIFE that can't actually escape the
     loop, but legal AffineScript places these inside a loop body so
     the statement path (gen_stmt) is what fires. *)
  | ExprBreak _    -> "(() => { break; })()"
  | ExprContinue _ -> "(() => { continue; })()"
  | ExprLambda { elam_params; elam_body; elam_ret_ty = _ } ->
      let param_strs = List.map (fun (p : param) -> binding_name ctx p.p_name.name) elam_params in
      "((" ^ String.concat ", " param_strs ^ ") => " ^ gen_expr ctx elam_body ^ ")"
  | ExprTry { et_body; et_catch; et_finally } ->
      gen_try ctx et_body et_catch et_finally
  | ExprVariant (ty, ctor) ->
      (* `Type::Variant` — emit a tagged object factory.  Special-cases for
         the prelude builders so `Option::None` / `Result::Ok` map directly. *)
      (match ty.name, ctor.name with
       | _, "None"  -> "None"
       | _, "Some"  -> "Some"
       | _, "Ok"    -> "Ok"
       | _, "Err"   -> "Err"
       | _, name    -> Printf.sprintf "({ tag: %S })" name)
  | ExprSpan (inner, _) -> gen_expr ctx inner
  | ExprRowRestrict (e, _field) -> gen_expr ctx e  (* runtime no-op *)
  | ExprHandle _ ->
      (* Was: silent erasure (body-only, handler arms dropped) — wrong-value
         miscompiles even for effects-free return arms (issue #555).  Fail
         loudly at compile time; `Failure` is converted to `Error` at this
         backend's entry point. *)
      failwith
        "effect handler (handle { ... }) is not supported by the JS-text \
         backend — handler arms cannot be dispatched (Refs #555); \
         use `--interp` / `-i`"
  | ExprResume _ ->
      failwith
        "`resume` is not supported by the JS-text backend — only valid \
         inside a `handle` block (Refs #555); use `--interp` / `-i`"
  | ExprUnsafe _ ->
      "(() => { throw new Error('unsafe op not supported in JS backend'); })()"

and gen_literal (lit : literal) : string =
  match lit with
  | LitInt (n, _)        -> string_of_int n
  | LitFloat (f, _)      ->
      Float_lit.to_source f
  | LitBool (true, _)    -> "true"
  | LitBool (false, _)   -> "false"
  | LitString (s, _)     -> js_string_lit s
  | LitChar (c, _)       -> js_string_lit (String.make 1 c)
  | LitUnit _            -> "Unit"

and gen_pattern ctx (pat : pattern) : string =
  (* Used in binder positions: let x = ..., function params, for x in ... *)
  match pat with
  | PatWildcard _ -> "_"
  | (PatVar name | PatBind (_, name))   -> binding_name ctx name.name
  | PatLit _      -> "_"  (* Literal patterns can't bind; only meaningful in match *)
  | PatTuple pats ->
      let pat_strs = List.map (gen_pattern ctx) pats in
      "[" ^ String.concat ", " pat_strs ^ "]"
  | PatRecord (fields, _) ->
      let strs = List.map (fun (n, sub) ->
        match sub with
        | None     ->
          shorthand_pattern ~field:(mangle n.name)
            ~binding:(binding_name ctx n.name)
        | Some sub -> mangle n.name ^ ": " ^ gen_pattern ctx sub
      ) fields in
      "{ " ^ String.concat ", " strs ^ " }"
  | PatAs (id, _) -> binding_name ctx id.name
  | PatCon (id, _) -> binding_name ctx id.name  (* approximate *)
  | PatOr (p, _) -> gen_pattern ctx p

and gen_match ctx scrutinee arms =
  (* Lower `match` to an IIFE that destructures the scrutinee once and runs an
     if-else cascade. Each arm gets a freshly-scoped block so binders don't
     collide. *)
  let scrutinee_str = gen_expr ctx scrutinee in
  let scrut_var = "__scrut" in
  let rec gen_arms = function
    | [] ->
        "throw new Error(\"non-exhaustive match\");"
    | arm :: rest ->
        let cond = gen_pattern_test scrut_var arm.ma_pat in
        let bindings = gen_pattern_bindings ctx scrut_var arm.ma_pat in
        let guard = match arm.ma_guard with
          | Some g -> " && (" ^ gen_expr ctx g ^ ")"
          | None   -> ""
        in
        let body = gen_expr ctx arm.ma_body in
        let inner_bindings =
          if bindings = "" then ""
          else bindings ^ " "
        in
        let prefix =
          (* When we have bindings, emit them inside the branch so they are
             scoped to that arm and visible to the guard check. *)
          if bindings = "" then
            "if (" ^ cond ^ guard ^ ") { return " ^ body ^ "; }"
          else if arm.ma_guard = None then
            "if (" ^ cond ^ ") { " ^ inner_bindings ^ "return " ^ body ^ "; }"
          else
            "if (" ^ cond ^ ") { " ^ inner_bindings ^
            "if (" ^ (match arm.ma_guard with Some g -> gen_expr ctx g | None -> "true") ^
            ") { return " ^ body ^ "; } }"
        in
        prefix ^ " " ^ gen_arms rest
  in
  "((" ^ scrut_var ^ ") => { " ^ gen_arms arms ^ " })(" ^ scrutinee_str ^ ")"

and gen_pattern_test scrut pat =
  match pat with
  | PatWildcard _ | (PatVar _ | PatBind (_, _)) -> "true"
  | PatLit lit -> scrut ^ " === " ^ gen_literal lit
  (* Tagged-union variant: { tag: "Some", value: ... }
     Sub-patterns MUST be tested too. This used to discard [args], so
     [Some(Circle(n))] and [Some(Square(n))] produced the same guard and the
     second arm was unreachable -- the first arm's body ran for both. Paths
     mirror gen_pattern_bindings: .value for arity 1, .values[i] otherwise. *)
  | PatCon (id, args) ->
      let tag_test = scrut ^ ".tag === " ^ Printf.sprintf "%S" id.name in
      let sub_tests =
        match args with
        | []       -> []
        | [single] -> [gen_pattern_test (scrut ^ ".value") single]
        | many     ->
            List.mapi (fun i p ->
              gen_pattern_test
                (scrut ^ ".values[" ^ string_of_int i ^ "]") p) many
      in
      String.concat " && "
        (tag_test :: List.filter (fun s -> s <> "true") sub_tests)
  | PatTuple pats ->
      let conds = List.mapi (fun i p ->
        gen_pattern_test (scrut ^ "[" ^ string_of_int i ^ "]") p
      ) pats in
      String.concat " && " (("Array.isArray(" ^ scrut ^ ")") :: conds)
  | PatRecord (fields, _) ->
      let conds = List.map (fun (n, sub) ->
        match sub with
        | None     -> "true"
        | Some sub -> gen_pattern_test (scrut ^ "." ^ mangle n.name) sub
      ) fields in
      String.concat " && " conds
  | PatAs (_, p) -> gen_pattern_test scrut p
  | PatOr (p1, p2) ->
      "((" ^ gen_pattern_test scrut p1 ^ ") || (" ^ gen_pattern_test scrut p2 ^ "))"

and gen_pattern_bindings ctx scrut pat =
  (* Emit `const x = scrut.<path>;` declarations for every binder reachable
     from this pattern, skipping the wildcard and literal cases. *)
  let buf = Buffer.create 64 in
  let rec walk path = function
    | PatWildcard _ | PatLit _ -> ()
    | (PatVar id | PatBind (_, id)) ->
        Buffer.add_string buf
          ("const " ^ binding_name ctx id.name ^ " = " ^ path ^ "; ")
    | PatTuple pats ->
        List.iteri (fun i p ->
          walk (path ^ "[" ^ string_of_int i ^ "]") p
        ) pats
    | PatRecord (fields, _) ->
        List.iter (fun (n, sub) ->
          let sub_path = path ^ "." ^ mangle n.name in
          match sub with
          | None     ->
              Buffer.add_string buf
                ("const " ^ binding_name ctx n.name ^ " = " ^ sub_path ^ "; ")
          | Some sub -> walk sub_path sub
        ) fields
    | PatCon (_, args) ->
        (* Convention: variant payload lives at .value (single-arg, like Some)
           or .values[i] (multi-arg). Use .value for arity 1 to match prelude. *)
        (match args with
         | [] -> ()
         | [single] -> walk (path ^ ".value") single
         | many ->
             List.iteri (fun i p ->
               walk (path ^ ".values[" ^ string_of_int i ^ "]") p
             ) many)
    | PatAs (id, sub) ->
        Buffer.add_string buf ("const " ^ binding_name ctx id.name ^ " = " ^ path ^ "; ");
        walk path sub
    | PatOr (p, _) -> walk path p
  in
  walk scrut pat;
  Buffer.contents buf

and gen_block_expr ctx block =
  (* JS has no block-as-expression. Emit an IIFE; statements run in order, and
     the trailing expression (if any) becomes the return value. *)
  let body = Buffer.create 64 in
  List.iter (fun s ->
    Buffer.add_string body (gen_stmt ctx s);
    Buffer.add_string body " "
  ) block.blk_stmts;
  let result = match block.blk_expr with
    | Some e -> "return " ^ gen_expr ctx e ^ ";"
    | None   -> "return Unit;"
  in
  "(() => { " ^ Buffer.contents body ^ result ^ " })()"

and gen_try ctx body catch finally =
  let body_str = gen_block_expr ctx body in
  let catch_str = match catch with
    | None | Some [] -> "catch (__e) { throw __e; }"
    | Some (arm :: _) ->
        let bind = match arm.ma_pat with
          | (PatVar id | PatBind (_, id)) -> "const " ^ binding_name ctx id.name ^ " = __e; "
          | _ -> ""
        in
        "catch (__e) { " ^ bind ^ "return " ^ gen_expr ctx arm.ma_body ^ "; }"
  in
  let finally_str = match finally with
    | None     -> ""
    | Some blk -> " finally { " ^ gen_block_expr ctx blk ^ "; }"
  in
  "(() => { try { return " ^ body_str ^ "; } " ^ catch_str ^ finally_str ^ " })()"

and gen_stmt ctx (stmt : stmt) : string =
  match stmt with
  | StmtLet { sl_pat; sl_value; sl_mut; sl_quantity = _; sl_ty = _ } ->
      let pat_str = gen_pattern ctx sl_pat in
      let val_str = gen_expr ctx sl_value in
      let kw = if sl_mut then "let" else "const" in
      kw ^ " " ^ pat_str ^ " = " ^ val_str ^ ";"
  | StmtExpr e ->
      gen_expr ctx e ^ ";"
  | StmtAssign (_, AssignDiv, _) ->
      (* #478: {!Typecheck.elaborate_division} rewrites `x /= y` to
         `x = x / y`; one that is left was never elaborated. *)
      failwith "a compound division needs a type-checked program: run \
                Typecheck.elaborate_division on it first (#478)"
  | StmtAssign (lhs, op, rhs) ->
      let op_str = match op with
        | AssignEq  -> "="
        | AssignAdd -> "+="
        | AssignSub -> "-="
        | AssignMul -> "*="
        | AssignDiv -> "/="
      in
      gen_expr ctx lhs ^ " " ^ op_str ^ " " ^ gen_expr ctx rhs ^ ";"
  | StmtWhile (cond, body) ->
      "while (" ^ gen_expr ctx cond ^ ") { " ^
      String.concat " " (List.map (gen_stmt ctx) body.blk_stmts) ^
      (match body.blk_expr with
       | Some e -> " " ^ gen_expr ctx e ^ ";"
       | None   -> "") ^
      " }"
  | StmtFor (pat, iter, body) ->
      "for (const " ^ gen_pattern ctx pat ^ " of " ^ gen_expr ctx iter ^ ") { " ^
      String.concat " " (List.map (gen_stmt ctx) body.blk_stmts) ^
      (match body.blk_expr with
       | Some e -> " " ^ gen_expr ctx e ^ ";"
       | None   -> "") ^
      " }"

(* ============================================================================
   Top-Level Declaration Code Generation
   ============================================================================ *)

let gen_function ctx (fd : fn_decl) : unit =
  let name = binding_name ctx fd.fd_name.name in
  let param_strs = List.map (fun (p : param) -> binding_name ctx p.p_name.name) fd.fd_params in
  let header = Printf.sprintf "function %s(%s) {" name (String.concat ", " param_strs) in
  emit_line ctx header;
  let ctx_body = increase_indent { ctx with in_function = true } in
  (match fd.fd_body with
   | FnExpr body_expr ->
       emit_line ctx_body ("return " ^ gen_expr ctx_body body_expr ^ ";")
   | FnBlock block ->
       List.iter (fun s -> emit_line ctx_body (gen_stmt ctx_body s)) block.blk_stmts;
       (match block.blk_expr with
        | Some e -> emit_line ctx_body ("return " ^ gen_expr ctx_body e ^ ";")
        | None   -> ()));
  emit_line (decrease_indent ctx_body) "}";
  emit ctx "\n"

let gen_type_decl ctx (td : type_decl) : unit =
  (* Phase 1: emit constructor factories for enum variants so pattern matches
     and `Type::Variant` references both work. Structs and aliases are erased. *)
  match td.td_body with
  | TyEnum variants ->
      (* The runtime preamble already declares Some/None/Ok/Err; re-emitting
         them for a program that declares `type Option`/`type Result` (e.g.
         stdlib/prelude.affine) redeclares the same const (SyntaxError under
         node). Skip the preamble-provided constructors. Mirrors the Deno-ESM
         fix (#606). *)
      let preamble_ctors = [ "Some"; "None"; "Ok"; "Err" ] in
      List.iter (fun (vd : variant_decl) ->
        if List.mem vd.vd_name.name preamble_ctors then ()
        else begin
        let name = binding_name ctx vd.vd_name.name in
        let arity = List.length vd.vd_fields in
        if arity = 0 then
          emit_line ctx (Printf.sprintf "const %s = { tag: \"%s\" };" name vd.vd_name.name)
        else if arity = 1 then
          emit_line ctx
            (Printf.sprintf "const %s = (value) => ({ tag: \"%s\", value });"
               name vd.vd_name.name)
        else
          let params = List.init arity (fun i -> "v" ^ string_of_int i) in
          emit_line ctx
            (Printf.sprintf "const %s = (%s) => ({ tag: \"%s\", values: [%s] });"
               name (String.concat ", " params)
               vd.vd_name.name (String.concat ", " params))
        end
      ) variants;
      emit ctx "\n"
  | TyStruct _ | TyAlias _ ->
      emit_line ctx (Printf.sprintf "// type %s (erased)" td.td_name.name)

let gen_top_level ctx (top : top_level) : unit =
  match top with
  | TopFn fd     -> gen_function ctx fd
  | TopType td   -> gen_type_decl ctx td
  | TopConst { tc_name; tc_value; _ } ->
      emit_line ctx
        (Printf.sprintf "const %s = %s;" (binding_name ctx tc_name.name)
           (gen_expr ctx tc_value))
  | TopEffect _  -> emit_line ctx "// effect declaration (erased)"
  | TopTrait _   -> emit_line ctx "// trait declaration (erased)"
  | TopImpl _    -> emit_line ctx "// impl block (erased)"

(** A variant named like a prelude constructor ([Some]/[Ok]/[Err] of one
    field, [None] of none) is that constructor: the prelude builds the same
    [{ tag, value }] value and references are lowered to it, so it is not
    emitted again (a program declaring its own [Option]/[Result]).  One of
    another arity would silently become the prelude's binding, so it is
    refused (#801).  Mirrors [Codegen_deno.preamble_ctor_shared]. *)
let preamble_ctor_shared (td : type_decl) (vd : variant_decl) : bool =
  let arity = List.length vd.vd_fields in
  match vd.vd_name.name with
  | ("Some" | "Ok" | "Err" | "None") as n ->
    let want = if n = "None" then 0 else 1 in
    if arity = want then true
    else
      failwith
        (Printf.sprintf
           "variant `%s` of `%s` has %d field(s), but the runtime's `%s` has \
            %d; rename the variant (#801)"
           n td.td_name.name arity n want)
  | _ -> false

(* ============================================================================
   Closed-world check for builtins (#832)

   [gen_expr] emits a variable as its bare (mangled) name.  The front end
   accepts every name [Resolve.seed_builtins] seeds, but this backend's
   runtime prelude defines only a few of them.  A program that named any
   other builtin (`len`, `string_sub`, `int_to_string`, ...) used to compile
   and then stop with a `ReferenceError` when the call was reached.  The
   reference is now refused at compile time, by name.

   The set of builtins is taken from the resolver itself, so a builtin added
   there is refused here until this backend provides it: the two lists cannot
   drift apart silently.
   ============================================================================ *)

(** Every name the resolver seeds as a builtin. *)
let resolver_builtins : Symbol.t Lazy.t =
  lazy (let s = Symbol.create () in Resolve.seed_builtins s; s)

let is_resolver_builtin (name : string) : bool =
  Symbol.lookup (Lazy.force resolver_builtins) name <> None

(** Free names of every body this backend emits: function bodies (minus
    their parameters) and constant initialisers.  `impl` blocks are erased by
    [gen_top_level], so their bodies are not emitted and are not checked.
    Uses [Ast.free_names], so a parameter, `let`, match-arm, lambda or `for`
    binder of the same name hides the builtin, as it does in the emitted JS. *)
let emitted_free_names (program : program) : string list =
  List.concat_map (function
      | TopFn fd ->
        let params =
          List.map (fun (p : param) -> p.p_name.name) fd.fd_params in
        let free = match fd.fd_body with
          | FnExpr e -> Ast.free_names e
          | FnBlock b -> Ast.free_names_block b
        in
        List.filter (fun n -> not (List.mem n params)) free
      | TopConst { tc_value; _ } -> Ast.free_names tc_value
      | TopType _ | TopEffect _ | TopTrait _ | TopImpl _ -> [])
    program.prog_decls

(** Top-level value names the program itself binds in the emitted script. *)
let program_top_names (program : program) : string list =
  List.concat_map (function
      | TopFn fd -> [ fd.fd_name.name ]
      | TopConst { tc_name; _ } -> [ tc_name.name ]
      | TopType { td_body = TyEnum variants; _ } ->
        List.map (fun (vd : variant_decl) -> vd.vd_name.name) variants
      | TopType _ | TopEffect _ | TopTrait _ | TopImpl _ -> [])
    program.prog_decls

(** Builtins the program refers to that the emitted script would not define.
    [runtime_provides n] says whether the runtime (the prelude, plus any
    alias [generate] emits) binds [n] at top level.  Sorted, no duplicates. *)
let unprovided_builtins ~(runtime_provides : string -> bool)
    (program : program) : string list =
  let own = program_top_names program in
  emitted_free_names program
  |> List.filter (fun n ->
      is_resolver_builtin n
      && not (List.mem n own)
      && not (runtime_provides n))
  |> List.sort_uniq compare

let refuse_unprovided_builtins ~runtime_provides (program : program) : unit =
  match unprovided_builtins ~runtime_provides program with
  | [] -> ()
  | names ->
    let quoted = String.concat ", " (List.map (fun n -> "`" ^ n ^ "`") names) in
    failwith
      (Printf.sprintf
         "%s %s not provided by the JS-text backend: the emitted script \
          would stop with a ReferenceError when the reference is reached \
          (#832). The Bun-ESM backend (`--bun-esm`, output `.bun.js`) and \
          the interpreter (`eval`) provide more of the builtins"
         (if List.length names = 1 then "builtin" else "builtins")
         (quoted ^ (if List.length names = 1 then " is" else " are")))

(* ============================================================================
   Main Code Generation Entry Point
   ============================================================================ *)

let generate (program : program) (symbols : Symbol.t) : string =
  let ctx = { (create_ctx symbols) with typed_div = program.prog_typed_div;
              externs = declared_externs program } in


  emit_line ctx "// Generated by AffineScript compiler";
  emit_line ctx "// SPDX-License-Identifier: MPL-2.0";
  emit ctx prelude;
  (* #801: one top-level JS name per binding.  A classic script silently
     keeps the last of two `function f` declarations, so a second binding of
     a name is refused here rather than emitted.  An enum constructor of the
     same name and arity as one already emitted is the same runtime value
     (a `{ tag }` object or factory) and is emitted once. *)
  let top_names = Hashtbl.create 64 in
  (* The prelude above already declares these at top level.  Enum
     constructors named Some/None/Ok/Err are filtered before [claim]. *)
  List.iter (fun n -> Hashtbl.replace top_names n "")
    [ "Some"; "None"; "Ok"; "Err"; "Unit"; "print"; "println";
      "__as_stdin_buf"; "__as_stdin_off"; "read_line";
      "__as_codePoints"; "__as_utf8ByteLength"; "__as_stringFromCodePoints";
      "__as_svCache"; "__as_scalarView"; "__as_isScalar"; "__as_strLen";
      "__as_len"; "__as_strSub"; "__as_slice"; "__as_strGet"; "__as_strFind";
      "__as_charToInt"; "__as_intToChar"; "__as_strCharCodeAt";
      "__as_strFromCharCode"; "__as_charToString"; "__as_concat" ];
  (* [unicode_aliases]: bind the Unicode primitives' (and, since #831, the
     String-index builtins') source names to their
     runtime helpers only when the program declares no top-level binding of
     that name. A user's own top-level `code_points` then replaces the
     intrinsic (as on the interpreter and Bun-ESM), and a local or parameter
     of that name shadows the alias by ordinary JS scoping. *)
  let declared_top =
    List.filter_map (function
        | TopFn fd -> Some fd.fd_name.name
        | TopConst tc -> Some tc.tc_name.name
        | _ -> None) program.prog_decls
  in
  List.iter (fun (name, helper) ->
      if not (List.mem name declared_top) then begin
        emit_line ctx (Printf.sprintf "const %s = %s;" name helper);
        Hashtbl.replace top_names name ""
      end)
    [ ("utf8_byte_length", "__as_utf8ByteLength");
      ("code_points", "__as_codePoints");
      ("string_from_code_points", "__as_stringFromCodePoints");
      (* #831 / ADR-0029: the String-index family, counting Unicode scalar
         values as on every other backend ([scalar_index_runtime]). *)
      ("len", "__as_len");
      ("string_length", "__as_strLen");
      ("string_get", "__as_strGet");
      ("string_sub", "__as_strSub");
      ("string_char_code_at", "__as_strCharCodeAt");
      ("string_from_char_code", "__as_strFromCharCode");
      ("string_find", "__as_strFind");
      ("slice", "__as_slice");
      ("char_to_int", "__as_charToInt");
      ("int_to_char", "__as_intToChar");
      ("char_to_string", "__as_charToString") ];
  let claim name signature =
    match Hashtbl.find_opt top_names name with
    | None -> Hashtbl.replace top_names name signature; true
    | Some s when s <> "" && s = signature -> false
    | Some _ ->
      failwith
        (Printf.sprintf
           "two different top-level bindings would both be emitted as `%s`; \
            refusing to emit a script in which one replaces the other (#801)"
           name)
  in
  (* #832: every runtime name is in [top_names] by now and no program name
     is yet, so membership means "the runtime binds it". *)
  refuse_unprovided_builtins
    ~runtime_provides:(fun n -> Hashtbl.mem top_names (binding_name ctx n)) program;
  List.iter (fun top ->
      match top with
      | TopFn fd ->
        ignore (claim (binding_name ctx fd.fd_name.name) "");
        gen_top_level ctx top
      | TopConst { tc_name; _ } ->
        ignore (claim (binding_name ctx tc_name.name) "");
        gen_top_level ctx top
      | TopType ({ td_body = TyEnum variants; _ } as td) ->
        let fresh =
          List.filter (fun (vd : variant_decl) ->
              preamble_ctor_shared td vd
              || claim (binding_name ctx vd.vd_name.name)
                   (* The source name too: `class` and `class_` both emit
                      as `class_` but tag their values differently. *)
                   ("ctor/" ^ vd.vd_name.name ^ "/"
                    ^ string_of_int (List.length vd.vd_fields)))
            variants
        in
        gen_top_level ctx (TopType { td with td_body = TyEnum fresh })
      | _ -> gen_top_level ctx top)
    program.prog_decls;
  (* If a `main` function exists, invoke it so `node foo.js` actually runs. *)
  let has_main = List.exists (function
    | TopFn fd -> fd.fd_name.name = "main"
    | _ -> false
  ) program.prog_decls in
  if has_main then emit_line ctx "main();";
  Buffer.contents ctx.output

let codegen_js (program : program) (symbols : Symbol.t) : (string, string) result =
  try Ok (generate program symbols)
  with
  | Failure msg -> Error ("JS codegen error: " ^ msg)
  | e           -> Error ("JS codegen error: " ^ Printexc.to_string e)
