(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell *)

(** Direct ESM emit (issue #122 origin; Bun-ESM is the only JS-host
    profile — `--deno-esm` retired, Refs #56).

    A *direct* AffineScript-AST → ES-module transpiler. Unlike
    {!Codegen_node} (which wraps a compiled [Wasm.wasm_module] in a CJS
    shim), this backend emits standalone ES2020 module source — no wasm,
    no [require], no handle table — so the output is a drop-in [.js] /
    [.mjs] ES module a Bun (or Node ESM) consumer can [import] directly.

    Why a direct transpiler and not a wasm-wrapping ESM shim: the
    motivating consumer ([hyperpolymath/ubicity]'s [storage.ts] /
    [wasm-bridge.ts]) is pure JS-value orchestration — it [JSON.stringify]s
    arbitrary opaque objects, [JSON.parse]s file contents back into JS
    objects, and returns those objects to JS callers. AffineScript's wasm
    ABI is i32-only ([Codegen]: params/ret all [I32]); an opaque JS object
    and [JSON.stringify(obj)] cannot cross that boundary. There is
    essentially no computation here that belongs in wasm. The correct tool
    is therefore source-to-source emission, where [extern fn]s lower to
    direct host calls ([Deno.writeTextFileSync], [JSON.stringify], ...) and
    a struct + its [impl] block lower to a real [export class].

    Relationship to the other JS-ish backends:
    - {!Js_codegen} — standalone ES2020 from AST, but CommonJS-flavoured,
      uses [require("fs")], and *erases* [impl] blocks
      ([// impl block (erased)]). This module reuses its proven
      expression/statement/pattern lowering shape but: emits ESM
      ([export] / no [require]); emits [export class] for struct+impl;
      and lowers [extern fn] to direct Deno/JS host calls.
    - {!Codegen_node} — wasm-wrapping CJS shim (issue #35). Distinct track.

    Out of scope (documented future work on #122 / #103): an async-extern
    ABI. Not needed here — every Deno FS op used by the motivating consumer
    has a synchronous form ([*Sync]); [await] on a synchronously-returned
    value is valid JS so [async]-looking consumer code keeps working. *)

open Ast

type host_profile = Deno | Bun

(* ============================================================================
   Code-generation context
   ============================================================================ *)

type codegen_ctx = {
  host : host_profile;
  output : Buffer.t;
  indent : int;
  symbols : Symbol.t;
  (* Names declared as [extern fn] (after import flattening these arrive as
     [TopExternFn]). A call to one of these lowers via {!deno_builtin}
     rather than as an ordinary AffineScript function call. *)
  externs : (string, int) Hashtbl.t;  (* name -> arity *)
  (* When emitting a method body, the receiver parameter is rewritten to
     [this]; this holds that parameter's source name (if any). *)
  self_name : string option;
  (* Associated-function name -> emitted method name. A call to one of
     these whose first argument is the active receiver lowers to
     [this.<method>(rest)]; with any other first argument it lowers to
     [(<arg0>).<method>(rest)] (a call on another instance). Lets the
     receiver-first free-function source style (the only form the current
     grammar accepts — no [self]/inherent-[impl]) read as real methods. *)
  assoc : (string, string) Hashtbl.t;
  (* Top-level functions/consts defined in this program. A user
     definition shadows a same-named host intrinsic ({!deno_builtins}),
     so e.g. a user `fn len(xs: IntList)` is NOT lowered to `.length`. *)
  local_fns : (string, unit) Hashtbl.t;
  (* Top-level functions declared with an `Async` effect row. A call to
     one of these is a Promise; from an async context the call site must
     `await` it (e.g. `get(u).status` would otherwise read `.status` off
     a pending Promise). Populated in {!generate}. *)
  async_fns : (string, unit) Hashtbl.t;
  (* Top-level functions whose declared return type is [Int]. Used by
     {!expr_is_int} so a call like [gcd(a, b)] counts as an integer
     operand — needed to truncate e.g. [abs(a*b) / gcd(a,b)]. Populated
     in {!generate}. *)
  int_fns : (string, unit) Hashtbl.t;
  (* Variant constructors of enums declared in this program; each is
     emitted as a same-named binding (an object when nullary, a factory
     otherwise), so a qualified `Enum::Ctor` lowers to that binding. *)
  ctors : (string, unit) Hashtbl.t;
  (* Names bound to a provably-[Int] value in the *current function*:
     [Int]-typed params plus [let]/assignments whose value is an integer
     expression. Mutated in source order as statements are emitted (the
     existing per-statement {!List.iter} makes this order-correct), and
     reset per function so names never leak across functions. Drives the
     [Int / Int -> Math.trunc(a / b)] lowering (issue #478); an unknown
     operand keeps plain [/], so float division is never affected. *)
  mutable int_vars : (string, unit) Hashtbl.t;
  (* Names provably bound to an [Array<Int>] (i.e. `[Int]`) in the
     *current function*: array-typed params. Lets a `for x in xs` over an
     int array seed [x] as [Int], and an `xs[i]` element read count as an
     integer operand, so divisions over them truncate (#478). Reset per
     function alongside {!int_vars}. *)
  int_array_vars : (string, unit) Hashtbl.t;
  (* The current function and its `mut`-mode parameters (#848). A JS
     parameter is a copy, so a callee that reassigns one loses the write the
     caller is owed. {!gen_stmt} records such callees in [mut_reassigners];
     {!gen_expr} records every called name in [called]. A callee that is in
     both fails {!generate} loudly. Defining such a function stays legal
     (stdlib/option.affine's [take] is one); only calling it is fenced. *)
  cur_fn : string;
  mut_params : string list;
  mut_reassigners : (string, string) Hashtbl.t;
  called : (string, unit) Hashtbl.t;
  (* Value names bound locally at the current emission point: parameters,
     `let`, `for`, lambda and match-arm binders. A local shadows a host
     intrinsic of the same name, so `fn f(get: ...) { get(x) }` calls the
     parameter instead of the ref-cell builtin `get`. Reset per function;
     scoped constructs restore it on exit (see {!with_locals}). *)
  locals : (string, unit) Hashtbl.t;
  (* Locals whose declared type is a function returning [Int] (a parameter
     `len: fn(String) -> Int`). A call to one is an [Int], like a call to an
     [Int]-returning intrinsic, but it is classified by its own type: a local
     shadowing an intrinsic does not inherit the intrinsic's classification.
     Reset per function alongside {!locals}. *)
  int_callables : (string, unit) Hashtbl.t;
  (* Names a statement `let` declared in the block being emitted. On block
     exit, an [Int] classification gained by an assignment to any other
     (enclosing) name is kept; see {!with_locals_scope}. *)
  block_decls : (string, unit) Hashtbl.t;
  (* Source name -> emitted JS name, for a `let` binder emitted under a
     fresh name (see {!let_renames}). Consulted by {!resolve_var}; scoped
     like {!locals}. *)
  renames : (string, string) Hashtbl.t;
  (* Binder renames {!gen_pattern} applies to the pattern being declared
     right now; empty otherwise. *)
  pat_renames : (string, string) Hashtbl.t;
  (* True while emitting a synthesised `async` method body. The
     expression-position IIFE wrappers (block/try/match/let/return) must
     then be `async` and awaited, because they may contain an awaited
     associated call (`(await this.m(...))`) — `await` inside a plain
     `(() => {...})()` is a SyntaxError ("Unexpected reserved word"). *)
  in_async : bool;
  (* Every top-level JS binding emitted so far (runtime preamble included),
     with a signature: [""] for a function, constant or class, the binding
     text for an enum constructor. Shared by every copy of the context.
     See {!claim_top} (#801). *)
  top_names : (string, string) Hashtbl.t;
  (* Constructor names some public enum declares: a constructor shared by a
     private and a public enum is emitted once, exported (#801). *)
  public_ctors : (string, unit) Hashtbl.t;
  (* #478: the program's [prog_typed_div]. When true every [ExprBinary]
     `/` is an Int division and every Float one is an [ExprFloatBinary];
     when false a `/` cannot be lowered, so it is refused. *)
  typed_div : bool;
}

(** Create an empty emission context for [host], sharing [symbols] and
    allocating fresh output and name tables. *)
let create_ctx host symbols = {
  host;
  output = Buffer.create 1024;
  indent = 0;
  symbols;
  externs = Hashtbl.create 32;
  self_name = None;
  assoc = Hashtbl.create 32;
  local_fns = Hashtbl.create 64;
  async_fns = Hashtbl.create 32;
  int_fns = Hashtbl.create 64;
  ctors = Hashtbl.create 32;
  int_vars = Hashtbl.create 16;
  int_array_vars = Hashtbl.create 16;
  cur_fn = "";
  mut_params = [];
  mut_reassigners = Hashtbl.create 8;
  called = Hashtbl.create 64;
  locals = Hashtbl.create 16;
  int_callables = Hashtbl.create 8;
  block_decls = Hashtbl.create 8;
  renames = Hashtbl.create 8;
  pat_renames = Hashtbl.create 4;
  in_async = false;
  top_names = Hashtbl.create 128;
  public_ctors = Hashtbl.create 32;
  typed_div = false;
}

(* #478: refuse a `/` in a program whose divisions are not typed. JS has one
   number type, so nothing at this point tells `7 / 2` on Int (3) from
   `7.0 / 2.0` on Float (3.5); only {!Typecheck.elaborate_division} does. *)
let require_typed_div ctx =
  if not ctx.typed_div then
    failwith
      "a division needs a type-checked program: run \
       Typecheck.elaborate_division on it before code generation (#478)"

(* Expression-position IIFE wrapper. In an async method body it must be
   `(await (async () => { ... })())` so a contained `await` is legal;
   elsewhere a plain `(() => { ... })()`. *)
let iife ctx (inner : string) : string =
  if ctx.in_async then "(await (async () => { " ^ inner ^ " })())"
  else "(() => { " ^ inner ^ " })()"

let emit ctx str = Buffer.add_string ctx.output str

let emit_line ctx str =
  Buffer.add_string ctx.output (String.make (ctx.indent * 2) ' ');
  Buffer.add_string ctx.output str;
  Buffer.add_char ctx.output '\n'

let increase_indent ctx = { ctx with indent = ctx.indent + 1 }

(* True if an effect row mentions `Async`. A function whose declared
   effect row includes Async compiles to an `async function`, and its
   body is emitted in async context (`in_async`) so an awaited host
   call (e.g. the `http_request` -> `await fetch(...)` lowering for
   issue #160) is legal JS. This is the free-function analogue of the
   unconditionally-async synthesised methods (`gen_class`). *)
let rec eff_has_async : effect_expr -> bool = function
  | EffVar id | EffCon (id, _) -> id.name = "Async"
  | EffUnion (a, b) -> eff_has_async a || eff_has_async b

let fd_is_async (fd : fn_decl) : bool =
  match fd.fd_eff with Some e -> eff_has_async e | None -> false

(* ============================================================================
   Runtime prelude (ESM, Deno-flavoured)

   Emitted once at the top of every module. No library deps, no [require]:
   `deno run foo.js` / an ESM `import` is enough. `print` uses Deno.stdout
   (Node ESM also exposes a `Deno` global only under compat, so consumers
   that need Node should target the .cjs backend instead).
   ============================================================================ *)

let deno_host_prelude = {|// ---- AffineScript Deno-ESM runtime ----
const print   = (s) => { Deno.stdout.writeSync(new TextEncoder().encode(String(s))); };
const println = (s) => { console.log(String(s)); };
// ---- Deno host shims (extern fn lowering targets, issue #122) ----
// Kept tiny + inlined so emitted modules are genuinely drop-in (no extra
// package to publish or resolve). The same surface is mirrored, for
// standalone `deno test`, by packages/affine-deno/mod.js.
const __as_ensureDir = (p) => {
  try { Deno.mkdirSync(p, { recursive: true }); }
  catch (e) { if (!(e instanceof Deno.errors.AlreadyExists)) throw e; }
};
const __as_pathJoin = (a, b) => {
  if (a.length === 0) return b;
  const sep = a.endsWith("/") || a.endsWith("\\") ? "" : "/";
  return a + sep + b;
};
const __as_readDirNames = (p) => {
  const names = [];
  for (const entry of Deno.readDirSync(p)) {
    if (entry.isFile) names.push(entry.name);
  }
  return names;
};
const __as_isNotFound = (e) => (e instanceof Deno.errors.NotFound);
const __as_walkRecursive = (root) => {
  const out = [];
  const rec = (dir) => {
    for (const entry of Deno.readDirSync(dir)) {
      const full = __as_pathJoin(dir, entry.name);
      if (entry.isFile) out.push(full);
      else if (entry.isDirectory) rec(full);
    }
  };
  rec(root);
  return out;
};
|}

let bun_host_prelude = {|// ---- AffineScript Bun-ESM runtime ----
const print = (s) => {
  const stdout = globalThis.process?.stdout;
  if (stdout) stdout.write(String(s)); else console.log(String(s));
};
const println = (s) => { console.log(String(s)); };
// ---- Bun host shims (extern fn lowering targets) ----
// Resolve Node-compatible builtins lazily. This keeps pure/browser-facing
// generated modules importable where no filesystem host is present, while
// Bun executions receive its synchronous compatibility implementation.
const __as_fs = () => {
  const getBuiltinModule = globalThis.process?.getBuiltinModule;
  if (!getBuiltinModule) throw new Error("Bun filesystem host is unavailable");
  return getBuiltinModule("node:fs");
};
const __as_process = () => {
  const process = globalThis.process;
  if (!process) throw new Error("Bun process host is unavailable");
  return process;
};
const __as_childProcess = () => {
  const getBuiltinModule = globalThis.process?.getBuiltinModule;
  if (!getBuiltinModule) throw new Error("Bun subprocess host is unavailable");
  return getBuiltinModule("node:child_process");
};
const __as_path = () => {
  const getBuiltinModule = globalThis.process?.getBuiltinModule;
  if (!getBuiltinModule) throw new Error("Bun path host is unavailable");
  return getBuiltinModule("node:path");
};
const __as_ensureDir = (p) => { __as_fs().mkdirSync(p, { recursive: true }); };
const __as_pathJoin = (a, b) => __as_path().join(a, b);
const __as_readDirNames = (p) => {
  const names = [];
  for (const entry of __as_fs().readdirSync(p, { withFileTypes: true })) {
    if (entry.isFile()) names.push(entry.name);
  }
  return names;
};
const __as_isNotFound = (e) => Boolean(e && e.code === "ENOENT");
const __as_walkRecursive = (root) => {
  const out = [];
  const rec = (dir) => {
    for (const entry of __as_fs().readdirSync(dir, { withFileTypes: true })) {
      const full = __as_pathJoin(dir, entry.name);
      if (entry.isFile()) out.push(full);
      else if (entry.isDirectory()) rec(full);
    }
  };
  rec(root);
  return out;
};
|}

let common_prelude = {|
const Some = (value) => ({ tag: "Some", value });
const None = { tag: "None" };
const Ok   = (value) => ({ tag: "Ok",  value });
const Err  = (value) => ({ tag: "Err", value });
const Unit = null;
// ---- crypto (#746): node:crypto via getBuiltinModule (Node, Bun) ----
// snip: host crypto only; typed-wasm has no lowering for these externs yet.
const __as_crypto = () => {
  const getBuiltinModule = globalThis.process?.getBuiltinModule;
  if (!getBuiltinModule) throw new Error("crypto host (node:crypto) is unavailable");
  return getBuiltinModule("node:crypto");
};
// snip:prod - trust boundary: reject non-byte Ints instead of wrapping mod 256.
const __as_bytes = (a) => {
  for (const x of a) {
    if (!Number.isInteger(x) || x < 0 || x > 255) throw new RangeError(`not a byte: ${x}`);
  }
  return Uint8Array.from(a);
};
// snip:prod - only RSA keys; an EC/Ed key would silently give a non-RS256 signature.
const __as_rsaKey = (pem, priv) => {
  const c = __as_crypto();
  const k = priv ? c.createPrivateKey(pem) : c.createPublicKey(pem);
  if (k.asymmetricKeyType !== "rsa") throw new Error(`expected an RSA key, got ${k.asymmetricKeyType}`);
  return k;
};
const __as_sha256 = (b) => Array.from(__as_crypto().createHash("sha256").update(__as_bytes(b)).digest());
const __as_hmacSha256 = (k, m) => Array.from(__as_crypto().createHmac("sha256", __as_bytes(k)).update(__as_bytes(m)).digest());
const __as_b64urlEncode = (b) => globalThis.Buffer.from(__as_bytes(b)).toString("base64url");
// snip:prod - Buffer's base64url decoder skips bad characters silently; reject them.
const __as_b64urlDecode = (s) => {
  if (!/^[A-Za-z0-9_-]*$/.test(s) || s.length % 4 === 1) throw new Error("invalid base64url");
  return Array.from(globalThis.Buffer.from(s, "base64url"));
};
const __as_rsaSign = (pem, m) => Array.from(__as_crypto().sign("sha256", __as_bytes(m), __as_rsaKey(pem, true)));
const __as_rsaVerify = (pem, m, sig) => __as_crypto().verify("sha256", __as_bytes(m), __as_rsaKey(pem, false), __as_bytes(sig));
const __as_regexMatch = (s, pat) => new RegExp(pat).test(String(s));
const __as_wasmInstance = (bytes) =>
  new WebAssembly.Instance(new WebAssembly.Module(bytes),
    { wasi_snapshot_preview1: { fd_write: () => 0 } }).exports;
const __as_wasmCall = (exports, name, args) => Number(exports[name](...(args || [])));
// ---- WasmValue host bindings (#455 — Tier 1 #5, Option B) ----
// Opaque tagged value crossing the AS/JS boundary as `{ kind, v }`.
// `kind` is one of "i32" | "i64" | "f32" | "f64". The `v` payload is
// `BigInt` for i64 (preserves precision beyond 2^53), `Number` otherwise.
const __as_wv_i32 = (n) => ({ kind: "i32", v: (Number(n) | 0) });
const __as_wv_i64 = (n) => ({ kind: "i64", v: BigInt(n) });
const __as_wv_f32 = (f) => ({ kind: "f32", v: Math.fround(Number(f)) });
const __as_wv_f64 = (f) => ({ kind: "f64", v: Number(f) });
const __as_wv_as_int = (v) => {
  if (v == null) return 0;
  if (typeof v.v === "bigint") {
    // i64: truncate to safe-integer Number; caller's responsibility for
    // precision-sensitive paths (use wv_kind to detect).
    return Number(v.v);
  }
  // i32 / f32 / f64: truncate toward zero per AS Int semantics.
  return (Number(v.v) | 0);
};
const __as_wv_as_float = (v) => {
  if (v == null) return 0;
  return typeof v.v === "bigint" ? Number(v.v) : Number(v.v);
};
const __as_wv_kind = (v) => (v && typeof v.kind === "string") ? v.kind : "";
const __as_wasm_export_call = (exports, name, args) => {
  // Unmarshal AS-side [WasmValue] to raw JS scalars for the wasm call.
  const rawArgs = (args || []).map((wv) => {
    if (wv == null) return 0;
    // i64 payload is BigInt; wasm i64 imports accept BigInt directly.
    return wv.v;
  });
  const result = exports[name](...rawArgs);
  // Wrap return as f64 (lossless for any numeric; callers expecting i32/i64
  // can rebuild via wv_i32(wv_as_int(result)) or inspect wv_kind).
  if (typeof result === "bigint") {
    return { kind: "i64", v: result };
  }
  return { kind: "f64", v: Number(result) };
};
// ---- motion (bindings #4): consumer-provided import ----
// Host JS environment must expose globalThis.__as_motion (the motion
// library or a compatible mock). Tests set it in the harness before
// importing the generated module; production consumers typically do
// `import * as m from "motion"; globalThis.__as_motion = m;` once at
// module-init time. The AffineScript-side externs (stdlib/Motion.affine)
// don't see this indirection — they call __as_motion* helpers directly.
const __as_motionAnimate = (target, keyframes, options) =>
  globalThis.__as_motion.animate(target, keyframes, options);
const __as_motionAwait = (controls) =>
  Promise.resolve(controls).then(() => 0);
const __as_motionCancel = (controls) => {
  if (controls && typeof controls.cancel === "function") controls.cancel();
  return 0;
};
// `animateMini` / `tween` / `spring` / `ease` — bindings #4 follow-up
// surface. Each helper resolves the host method on globalThis.__as_motion
// at call time so a mock that only stubs a subset still works for the
// rest (the smoke harness exercises every variant).
const __as_motionAnimateMini = (target, keyframes, options) =>
  globalThis.__as_motion.animateMini(target, keyframes, options);
const __as_motionTween = (target, from, to, options) =>
  globalThis.__as_motion.tween(target, from, to, options);
const __as_motionSpring = (target, keyframes, springConfig) =>
  globalThis.__as_motion.spring(target, keyframes, springConfig);
const __as_motionEase = (name) =>
  globalThis.__as_motion.ease(name);
// ---- pixi.js (bindings #1): consumer-provided import ----
// Host JS environment exposes globalThis.__as_pixi (the PIXI namespace
// from `import * as PIXI from "pixi.js"`). Tests set it in the harness
// before importing the generated module.
const __as_pixiAppInit = async (options) => {
  const app = new globalThis.__as_pixi.Application();
  await app.init(options);
  return app;
};
const __as_pixiAppCanvas = (app) => app.canvas;
const __as_pixiAppStage = (app) => app.stage;
const __as_pixiAppTicker = (app) => app.ticker;
const __as_pixiAppDestroy = (app) => { app.destroy(); return 0; };
const __as_pixiContainerNew = () => new globalThis.__as_pixi.Container();
const __as_pixiContainerAddChild = (p, c) => { p.addChild(c); return 0; };
const __as_pixiContainerRemoveChild = (p, c) => { p.removeChild(c); return 0; };
const __as_pixiContainerSetPosition = (c, x, y) => { c.x = x; c.y = y; return 0; };
const __as_pixiContainerSetScale = (c, x, y) => { c.scale.set(x, y); return 0; };
const __as_pixiContainerSetPivot = (c, x, y) => { c.pivot.set(x, y); return 0; };
const __as_pixiContainerSetRotation = (c, rad) => { c.rotation = rad; return 0; };
const __as_pixiContainerSetAlpha = (c, a) => { c.alpha = a; return 0; };
const __as_pixiContainerSetZIndex = (c, z) => { c.zIndex = z; return 0; };
const __as_pixiContainerSetSortableChildren = (c, v) => { c.sortableChildren = v; return 0; };
const __as_pixiContainerSetEventMode = (c, mode) => { c.eventMode = mode; return 0; };
const __as_pixiContainerSetCursor = (c, cursor) => { c.cursor = cursor; return 0; };
const __as_pixiContainerSetVisible = (c, v) => { c.visible = v; return 0; };
const __as_pixiContainerOn = (c, event, handler) => { c.on(event, handler); return 0; };
const __as_pixiContainerOff = (c, event, handler) => { c.off(event, handler); return 0; };
const __as_pixiContainerDestroy = (c) => { c.destroy(); return 0; };
const __as_pixiSpriteFrom = (t) => new globalThis.__as_pixi.Sprite(t);
const __as_pixiSpriteSetAnchor = (s, x, y) => { s.anchor.set(x, y); return 0; };
// Upcasts are identity — PIXI's class hierarchy makes Sprite/Graphics/
// Text actual Container subclasses, so the JS object is the same.
const __as_pixiSpriteAsContainer = (s) => s;
const __as_pixiTextureFromUrl = (url) => globalThis.__as_pixi.Texture.from(url);
const __as_pixiGraphicsNew = () => new globalThis.__as_pixi.Graphics();
const __as_pixiGraphicsRect = (g, x, y, w, h) => { g.rect(x, y, w, h); return 0; };
const __as_pixiGraphicsFill = (g, color) => { g.fill({ color }); return 0; };
const __as_pixiGraphicsClear = (g) => { g.clear(); return 0; };
const __as_pixiGraphicsAsContainer = (g) => g;
const __as_pixiTextNew = (options) => new globalThis.__as_pixi.Text(options);
const __as_pixiTextSetText = (t, content) => { t.text = content; return 0; };
const __as_pixiTextAsContainer = (t) => t;
const __as_pixiTickerAdd = (t, cb) => { t.add(cb); return 0; };
const __as_pixiTickerStart = (t) => { t.start(); return 0; };
const __as_pixiTickerStop = (t) => { t.stop(); return 0; };
const __as_pixiPointNew = (x, y) => new globalThis.__as_pixi.Point(x, y);
const __as_pixiRectangleNew = (x, y, w, h) => new globalThis.__as_pixi.Rectangle(x, y, w, h);
const __as_pixiCircleNew = (x, y, r) => new globalThis.__as_pixi.Circle(x, y, r);
const __as_pixiSpriteSetTint = (s, color) => { s.tint = color; return 0; };
const __as_pixiSpriteSetBlendMode = (s, mode) => { s.blendMode = mode; return 0; };
const __as_pixiContainerSetHitArea = (c, area) => { c.hitArea = area; return 0; };
const __as_pixiContainerSetMask = (c, mask) => { c.mask = mask; return 0; };
const __as_pixiBlurFilterNew = (strength) => new globalThis.__as_pixi.BlurFilter({ strength });
const __as_pixiContainerSetFilter = (c, filter) => { c.filters = [filter]; return 0; };
const __as_pixiNineSliceSpriteFrom = (t) => new globalThis.__as_pixi.NineSliceSprite(t);
const __as_pixiNineSliceSpriteAsContainer = (s) => s;
const __as_pixiAssetsLoad = async (url) => globalThis.__as_pixi.Assets.load(url);
const __as_pixiEventGlobalX = (e) => Number(e && e.global ? e.global.x : 0);
const __as_pixiEventGlobalY = (e) => Number(e && e.global ? e.global.y : 0);
const __as_pixiContainerX = (c) => Number(c.x) || 0;
const __as_pixiContainerY = (c) => Number(c.y) || 0;
const __as_pixiContainerSetX = (c, x) => { c.x = x; return 0; };
const __as_pixiContainerSetY = (c, y) => { c.y = y; return 0; };
const __as_pixiContainerWidth = (c) => Number(c.width) || 0;
const __as_pixiContainerHeight = (c) => Number(c.height) || 0;
const __as_pixiContainerParent = (c) => (c.parent == null ? None : Some(c.parent));
const __as_pixiContainerSetInteractiveChildren = (c, v) => { c.interactiveChildren = v; return 0; };
const __as_pixiContainerRemoveChildren = (c) => { c.removeChildren(); return 0; };
const __as_pixiContainerAddChildAt = (p, c, i) => { p.addChildAt(c, i); return 0; };
const __as_pixiContainerSetHitAreaCircle = (c, area) => { c.hitArea = area; return 0; };
const __as_pixiContainerScale = (c) => c.scale;
const __as_pixiContainerPivot = (c) => c.pivot;
const __as_pixiContainerAnchor = (c) => c.anchor;
const __as_pixiObservablePointSet = (p, x, y) => { p.set(x, y); return 0; };
const __as_pixiObservablePointX = (p) => Number(p.x) || 0;
const __as_pixiObservablePointY = (p) => Number(p.y) || 0;
const __as_pixiObservablePointSetX = (p, x) => { p.x = x; return 0; };
const __as_pixiObservablePointSetY = (p, y) => { p.y = y; return 0; };
const __as_pixiGraphicsCircle = (g, x, y, r) => { g.circle(x, y, r); return 0; };
const __as_pixiGraphicsRoundRect = (g, x, y, w, h, radius) => { g.roundRect(x, y, w, h, radius); return 0; };
const __as_pixiGraphicsStroke = (g, options) => { g.stroke(options); return 0; };
const __as_pixiGraphicsMoveTo = (g, x, y) => { g.moveTo(x, y); return 0; };
const __as_pixiGraphicsLineTo = (g, x, y) => { g.lineTo(x, y); return 0; };
const __as_pixiGraphicsQuadraticCurveTo = (g, cpx, cpy, x, y) => { g.quadraticCurveTo(cpx, cpy, x, y); return 0; };
const __as_pixiTextAnchor = (t) => t.anchor;
const __as_pixiSpriteSetWidth = (s, w) => { s.width = w; return 0; };
const __as_pixiSpriteSetHeight = (s, h) => { s.height = h; return 0; };
const __as_pixiSpriteWidth = (s) => Number(s.width) || 0;
const __as_pixiSpriteHeight = (s) => Number(s.height) || 0;
const __as_pixiSpriteSetInteractive = (s, v) => { s.interactive = v; return 0; };
const __as_pixiSpritePosition = (s) => s.position;
const __as_pixiTextureWhite = () => globalThis.__as_pixi.Texture.WHITE;
const __as_pixiTickerDeltaTime = (t) => Number(t.deltaTime) || 0;
const __as_pixiTickerRemove = (t, cb) => { t.remove(cb); return 0; };
const __as_pixiAppRenderer = (app) => app.renderer;
const __as_pixiRendererResize = (r, w, h) => { r.resize(w, h); return 0; };
const __as_pixiAssetsInit = async (options) => { await globalThis.__as_pixi.Assets.init(options); return 0; };
const __as_pixiAssetsLoadBundle = async (name) => { await globalThis.__as_pixi.Assets.loadBundle(name); return 0; };
const __as_pixiAssetsBackgroundLoadBundle = (name) => { globalThis.__as_pixi.Assets.backgroundLoadBundle([name]); return 0; };
const __as_pixiEventPreventDefault = (e) => { if (e && typeof e.preventDefault === "function") e.preventDefault(); return 0; };
// ---- @pixi/ui (bindings #3): consumer-provided import ----
// Host JS environment exposes globalThis.__as_pixi_ui (the namespace
// from `import * as PixiUI from "@pixi/ui"`). Tests set it in the
// harness before importing the generated module; production
// consumers typically do once at module-init time. The
// AffineScript-side externs (stdlib/PixiUI.affine) don't see this
// indirection — they call __as_pixiUi* helpers directly.
//
// Upcasts to Container are identity — @pixi/ui's Button /
// FancyButton / Slider / Switch are all real PIXI.Container
// subclasses, so the JS object is the same.
const __as_pixiUiButtonNew         = (options) => new globalThis.__as_pixi_ui.Button(options);
const __as_pixiUiButtonOnPress     = (b, cb)   => { b.onPress.connect(cb); return 0; };
const __as_pixiUiButtonAsContainer = (b)       => b;
const __as_pixiUiFancyButtonNew         = (options) => new globalThis.__as_pixi_ui.FancyButton(options);
const __as_pixiUiFancyButtonAsContainer = (b)       => b;
const __as_pixiUiSliderNew         = (options) => new globalThis.__as_pixi_ui.Slider(options);
const __as_pixiUiSliderOnUpdate    = (s, cb)   => { s.onUpdate.connect(cb); return 0; };
const __as_pixiUiSliderAsContainer = (s)       => s;
const __as_pixiUiSwitchNew         = (options) => new globalThis.__as_pixi_ui.Switch(options);
const __as_pixiUiSwitchOnChange    = (sw, cb)  => { sw.onChange.connect(cb); return 0; };
const __as_pixiUiSwitchAsContainer = (sw)      => sw;
const __as_pixiUiProgressBarNew         = (options) => new globalThis.__as_pixi_ui.ProgressBar(options);
const __as_pixiUiProgressBarAsContainer = (p)       => p;
const __as_pixiUiListNew                = (options) => new globalThis.__as_pixi_ui.List(options);
const __as_pixiUiListAsContainer        = (l)       => l;
const __as_pixiUiInputNew               = (options) => new globalThis.__as_pixi_ui.Input(options);
const __as_pixiUiInputAsContainer       = (i)       => i;
const __as_pixiUiFancyButtonOnPress = (b, cb) => { b.onPress.connect(cb); return 0; };
const __as_pixiUiFancyButtonOnDown = (b, cb) => { b.onDown.connect(cb); return 0; };
const __as_pixiUiFancyButtonOnHover = (b, cb) => { b.onHover.connect(cb); return 0; };
const __as_pixiUiSliderValue = (s) => Number(s.value) || 0;
const __as_pixiUiSliderSetValue = (s, v) => { s.value = v; return 0; };
const __as_pixiUiSliderAddChild = (s, child) => { s.addChild(child); return 0; };
const __as_pixiUiListAddChild = (l, child) => { l.addChild(child); return 0; };
const __as_pixiUiInputValue = (i) => String(i.value ?? "");
const __as_pixiUiInputSetValue = (i, v) => { i.value = v; return 0; };
const __as_pixiUiInputOnEnter = (i, cb) => { i.onEnter.connect(cb); return 0; };
const __as_pixiUiInputOnChange = (i, cb) => { i.onChange.connect(cb); return 0; };
const __as_pixiUiProgressBarProgress = (p) => Number(p.progress) || 0;
const __as_pixiUiProgressBarSetProgress = (p, v) => { p.progress = v; return 0; };
// ---- @pixi/sound (bindings #2): consumer-provided import ----
// Host JS environment exposes globalThis.__as_pixi_sound (the `Sound`
// named export from `@pixi/sound`). Tests set it in the harness before
// importing the generated module; production consumers typically do
// `import { Sound } from "@pixi/sound"; globalThis.__as_pixi_sound = Sound;`
// once at module-init time. The AffineScript-side externs
// (stdlib/PixiSound.affine) don't see this indirection — they call
// __as_pixiSound* helpers directly.
const __as_pixiSoundFrom = (url) => globalThis.__as_pixi_sound.from(url);
const __as_pixiSoundPlay = (s) => { s.play(); return 0; };
const __as_pixiSoundStop = (s) => { s.stop(); return 0; };
const __as_pixiSoundPause = (s) => { s.pause(); return 0; };
const __as_pixiSoundResume = (s) => { s.resume(); return 0; };
const __as_pixiSoundSetVolume = (s, vol) => { s.volume = vol; return 0; };
const __as_pixiSoundSetLoop = (s, loop) => { s.loop = loop; return 0; };
const __as_pixiSoundIsPlaying = (s) => Boolean(s.isPlaying);
const __as_pixiSoundDuration = (s) => Number(s.duration) || 0;
const __as_pixiSoundPlayOptions = (s, options) => { s.play(options); return 0; };
const __as_pixiSoundPauseAll = () => { globalThis.__as_pixi_sound_lib.pauseAll(); return 0; };
const __as_pixiSoundResumeAll = () => { globalThis.__as_pixi_sound_lib.resumeAll(); return 0; };
const __as_pixiSoundMuteAll = () => { globalThis.__as_pixi_sound_lib.muteAll(); return 0; };
const __as_pixiSoundUnmuteAll = () => { globalThis.__as_pixi_sound_lib.unmuteAll(); return 0; };
const __as_pixiSoundVolumeAll = () => Number(globalThis.__as_pixi_sound_lib.volumeAll) || 0;
const __as_pixiSoundSetVolumeAll = (vol) => { globalThis.__as_pixi_sound_lib.volumeAll = vol; return 0; };
const __as_pixiSoundFind = (name) => globalThis.__as_pixi_sound_lib.find(name);
const __as_pixiSoundPlayName = (name, options) => { globalThis.__as_pixi_sound_lib.play(name, options); return 0; };
// ---- Ipc (bindings #9): web-platform MessageChannel/MessagePort ----
// Uses standard web globals (MessageChannel, structuredClone) — no
// consumer-side init required. Available unmodified in modern JS runtimes,
// browsers, and Web Workers.
const __as_messageChannelNew = () => new MessageChannel();
const __as_messageChannelPort1 = (ch) => ch.port1;
const __as_messageChannelPort2 = (ch) => ch.port2;
const __as_messagePortPostMessage = (p, data) => { p.postMessage(data); return 0; };
const __as_messagePortOnMessage = (p, handler) => { p.onmessage = handler; return 0; };
const __as_messagePortStart = (p) => { p.start(); return 0; };
const __as_messagePortClose = (p) => { p.close(); return 0; };
const __as_targetPostMessage = (t, msg) => { t.postMessage(msg); return 0; };
const __as_structuredCloneValue = (v) => structuredClone(v);
// ---- Canvas (bindings #8): HTML5 Canvas 2D rendering context ----
// `canvas` arg is the consumer-supplied HTMLCanvasElement; helpers
// dispatch directly to the standard CanvasRenderingContext2D
// methods. Available unmodified in browsers and jsdom,
// idaptik's WebView host, and any DOM emulator.
const __as_canvasGetContext2D = (canvas) => canvas.getContext("2d");
const __as_canvasFillStyle = (ctx, color) => { ctx.fillStyle = color; return 0; };
const __as_canvasStrokeStyle = (ctx, color) => { ctx.strokeStyle = color; return 0; };
const __as_canvasLineWidth = (ctx, w) => { ctx.lineWidth = w; return 0; };
const __as_canvasGlobalAlpha = (ctx, a) => { ctx.globalAlpha = a; return 0; };
const __as_canvasFillRect = (ctx, x, y, w, h) => { ctx.fillRect(x, y, w, h); return 0; };
const __as_canvasStrokeRect = (ctx, x, y, w, h) => { ctx.strokeRect(x, y, w, h); return 0; };
const __as_canvasClearRect = (ctx, x, y, w, h) => { ctx.clearRect(x, y, w, h); return 0; };
const __as_canvasBeginPath = (ctx) => { ctx.beginPath(); return 0; };
const __as_canvasClosePath = (ctx) => { ctx.closePath(); return 0; };
const __as_canvasMoveTo = (ctx, x, y) => { ctx.moveTo(x, y); return 0; };
const __as_canvasLineTo = (ctx, x, y) => { ctx.lineTo(x, y); return 0; };
const __as_canvasArc = (ctx, x, y, r, s, e) => { ctx.arc(x, y, r, s, e); return 0; };
const __as_canvasFill = (ctx) => { ctx.fill(); return 0; };
const __as_canvasStroke = (ctx) => { ctx.stroke(); return 0; };
const __as_canvasSave = (ctx) => { ctx.save(); return 0; };
const __as_canvasRestore = (ctx) => { ctx.restore(); return 0; };
const __as_canvasTranslate = (ctx, x, y) => { ctx.translate(x, y); return 0; };
const __as_canvasRotate = (ctx, rad) => { ctx.rotate(rad); return 0; };
const __as_canvasScale = (ctx, x, y) => { ctx.scale(x, y); return 0; };
const __as_canvasFont = (ctx, font) => { ctx.font = font; return 0; };
const __as_canvasTextAlign = (ctx, align) => { ctx.textAlign = align; return 0; };
const __as_canvasTextBaseline = (ctx, baseline) => { ctx.textBaseline = baseline; return 0; };
const __as_canvasFillText = (ctx, text, x, y) => { ctx.fillText(text, x, y); return 0; };
const __as_canvasStrokeText = (ctx, text, x, y) => { ctx.strokeText(text, x, y); return 0; };
const __as_canvasMeasureText = (ctx, text) => ctx.measureText(text);
const __as_canvasDrawImage = (ctx, img, x, y) => { ctx.drawImage(img, x, y); return 0; };
const __as_canvasDrawImageScaled = (ctx, img, x, y, w, h) => { ctx.drawImage(img, x, y, w, h); return 0; };
// `++` is overloaded (string concat / array concat); `a + b` would
// stringify arrays. Dispatch on shape so stdlib/string.affine's
// `result ++ [x]` and `a ++ b` are both correct.
const __as_concat = (a, b) => Array.isArray(a) ? a.concat(b) : (a + b);
// Honest host/runtime primitives underpinning the AffineScript-level
// stdlib/string.affine (its is_empty/starts_with/ends_with/split/join/
// replace/... are real AffineScript on top of these).
|} ^ Js_codegen.scalar_index_runtime ^ {|// Unicode / UTF-8 octet primitives (docs/UNICODE-STRINGS.adoc). A JS string
// is UTF-16; these view it as its Unicode scalar values and count the octets
// of its UTF-8 encoding, so they agree with the interpreter and wasm (which
// store UTF-8). A lone surrogate is not a scalar value and has no UTF-8
// encoding: every primitive throws on one rather than substitute U+FFFD.
const __as_codePoints = (s, who) => {
  s = String(s);
  const out = [];
  for (let i = 0; i < s.length; i++) {
    const c = s.charCodeAt(i);
    if (c >= 0xD800 && c <= 0xDBFF && i + 1 < s.length) {
      const d = s.charCodeAt(i + 1);
      if (d >= 0xDC00 && d <= 0xDFFF) {
        out.push(((c - 0xD800) << 10) + (d - 0xDC00) + 0x10000); i++; continue;
      }
    }
    if (c >= 0xD800 && c <= 0xDFFF) {
      throw new Error(`${who ?? "code_points"}: lone surrogate at UTF-16 index ${i} (the string is not a sequence of Unicode scalar values)`);
    }
    out.push(c);
  }
  return out;
};
const __as_utf8Width = (cp) => (cp < 0x80 ? 1 : cp < 0x800 ? 2 : cp < 0x10000 ? 3 : 4);
const __as_utf8ByteLength = (s) => {
  let n = 0;
  for (const cp of __as_codePoints(s, "utf8_byte_length")) n += __as_utf8Width(cp);
  return n;
};
const __as_stringFromCodePoints = (cps) => {
  let s = "";
  for (let i = 0; i < cps.length; i++) {
    const n = cps[i];
    if (!Number.isInteger(n) || n < 0 || n > 0x10FFFF || (n >= 0xD800 && n <= 0xDFFF)) {
      throw new Error(`string_from_code_points: ${n} at index ${i} is not a Unicode scalar value (0..0x10FFFF excluding surrogates)`);
    }
    s += String.fromCodePoint(n);
  }
  return s;
};
const __as_parseInt = (s) => {
  const n = parseInt(String(s), 10);
  return Number.isNaN(n) ? None : Some(n);
};
const __as_scalarText = (s) => (String(s).isWellFormed() ? Some(String(s)) : None);
const __as_parseFloat = (s) => {
  const n = parseFloat(String(s));
  return Number.isNaN(n) ? None : Some(n);
};
const __as_show = (v) => (typeof v === "string" ? v : JSON.stringify(v));
// ---- Http (issue #160): portable fetch round-trip ----
// `headers` crosses the boundary as an AffineScript [(String, String)]
// assoc list == JS array of [name, value] pairs. `body` is an
// AffineScript Option<String> == { tag: "Some", value } | { tag: "None" }.
// The result is the `Response` record shape { status, headers, body }.
const __as_httpHeadersToObject = (pairs) => {
  const o = {};
  for (const kv of (pairs || [])) o[kv[0]] = kv[1];
  return o;
};
const __as_httpHeadersFromResponse = (res) => {
  const out = [];
  res.headers.forEach((value, key) => out.push([key, value]));
  return out;
};
// ---- hpm-json-rsr Zig FFI shims (stdlib/json.affine v0.3) ----
// `HpmJsonValue` is opaque to AffineScript; on direct ESM it's just the
// underlying JS value from JSON.parse. The shims mirror the sentinel
// conventions of the Zig exports so the AffineScript-side wrappers
// (`to_json`, `parse`) behave identically across backends.
const __as_hpmJsonParse = (s) => {
  try { return Some(JSON.parse(String(s))); } catch (_e) { return None; }
};
const __as_hpmJsonFree = (_v) => 0;
const __as_hpmJsonType = (v) => {
  if (v === null || v === undefined) return 0;
  if (typeof v === "boolean") return 1;
  if (typeof v === "number")  return Number.isInteger(v) ? 2 : 3;
  if (typeof v === "string")  return 4;
  if (Array.isArray(v))       return 5;
  if (typeof v === "object")  return 6;
  return -1;
};
const __as_hpmJsonBool = (v) => (typeof v === "boolean" ? (v ? 1 : 0) : -1);
const __as_hpmJsonInt = (v) =>
  (typeof v === "number" ? Math.trunc(v) : Number.MIN_SAFE_INTEGER);
const __as_hpmJsonFloat = (v) => (typeof v === "number" ? v : NaN);
const __as_hpmJsonString = (v) => (typeof v === "string" ? v : "");
const __as_hpmJsonObjectGet = (v, k) => {
  if (v === null || typeof v !== "object" || Array.isArray(v)) return None;
  return Object.prototype.hasOwnProperty.call(v, String(k))
    ? Some(v[String(k)]) : None;
};
// ---- Url (stdlib/Url.affine): WHATWG URL via the host's URL constructor ----
// `globalThis.URL`, because a program may declare its own `URL` (a variant,
// say), which would shadow the host constructor in this module.
const __as_urlResolve = (href, base) => {
  try {
    return Some(new globalThis.URL(String(href), base === "" ? undefined : String(base)).href);
  } catch (_e) { return None; }
};
const __as_urlParse = (s) => {
  let u;
  try { u = new globalThis.URL(String(s)); } catch (_e) { return None; }
  return Some({ href: u.href, protocol: u.protocol, username: u.username,
    password: u.password, host: u.host, hostname: u.hostname, port: u.port,
    pathname: u.pathname, search: u.search, hash: u.hash });
};
// Object-key enumeration mirrors the planned hpm-json-rsr Zig exports
// `hpm_json_object_len` / `hpm_json_object_key`: own enumerable string keys
// in insertion order (std.json's ObjectMap is an ordered ArrayHashMap).
// JavaScript lists integer-like keys first and the native backend will not,
// so callers must not rely on the relative order of such keys.
const __as_hpmJsonObjectKeys = (v) =>
  (v === null || typeof v !== "object" || Array.isArray(v)) ? [] : Object.keys(v);
const __as_hpmJsonObjectLen = (v) => __as_hpmJsonObjectKeys(v).length;
// Keys are read from the live object on every call, so an index agrees with
// hpm_json_object_len even if the host changes the object during a walk: an
// index past the current keys is None, never a deleted key. (A cached key
// list would serve stale names; the walk is linear per key, quadratic per
// object, which is acceptable for JSON-sized objects.)
const __as_hpmJsonObjectKey = (v, i) => {
  if (v === null || typeof v !== "object" || Array.isArray(v)) return None;
  const idx = Number(i);
  if (!Number.isInteger(idx) || idx < 0) return None;
  const ks = Object.keys(v);
  return idx < ks.length ? Some(ks[idx]) : None;
};
const __as_hpmJsonArrayLen = (v) => (Array.isArray(v) ? v.length : 0);
const __as_hpmJsonArrayGet = (v, i) => {
  if (!Array.isArray(v)) return None;
  const idx = Number(i);
  return (idx >= 0 && idx < v.length) ? Some(v[idx]) : None;
};
const __as_hpmJsonEscapeString = (s) => {
  let out = "";
  const src = String(s);
  for (let i = 0; i < src.length; i++) {
    const c = src.charCodeAt(i);
    if (c === 0x22) out += "\\\"";
    else if (c === 0x5c) out += "\\\\";
    else if (c === 0x0a) out += "\\n";
    else if (c === 0x0d) out += "\\r";
    else if (c === 0x09) out += "\\t";
    else if (c === 0x08) out += "\\b";
    else if (c === 0x0c) out += "\\f";
    else if (c < 0x20) out += "\\u00" + c.toString(16).padStart(2, "0");
    else out += src[i];
  }
  return out;
};
// ---- Sqlite (db-theory #1a / stdlib/Sqlite.affine): SQL via host adapter ----
// Host JS environment must expose globalThis.__as_sqlite, a namespace
// implementing the small adapter contract below. Consumers init once
// (host runtime):
//   import * as s from "jsr:@db/sqlite";
//   globalThis.__as_sqlite = {
//     open: (p) => new s.Database(p),
//     close: (db) => db.close(),
//     execute: (db, sql) => db.exec(sql),
//     query: (db, sql, params) => db.prepare(sql).all(...params),
//     queryOne: (db, sql, params) => db.prepare(sql).get(...params),
//     queryInt: (db, sql, params) => db.prepare(sql).value(...params),
//   };
// or (Node + better-sqlite3): adapt the same shape. The smoke harness
// installs an in-memory mock that implements the same contract.
//
// Parameter marshalling is intentionally simple: the AffineScript side
// hands the adapter a JSON-encoded `params` string (`"[]"` for none);
// rows + single-row results come back as JSON strings for caller-side
// decoding via `json::parse`. This matches the existing 6-extern
// stdlib/Sqlite.affine surface; richer typed bindings (prepared
// statements, schema introspection, bulk I/O) land in db-theory #1b.
const __as_dbOpen = (path) => globalThis.__as_sqlite.open(path);
const __as_dbClose = (h) => { globalThis.__as_sqlite.close(h); return 0; };
const __as_dbExecute = (h, sql) => { globalThis.__as_sqlite.execute(h, sql); return 0; };
const __as_dbQuery = (h, sql, paramsJson) => {
  const params = paramsJson === "" || paramsJson === "[]" ? [] : JSON.parse(paramsJson);
  const rows = globalThis.__as_sqlite.query(h, sql, params);
  return JSON.stringify(rows);
};
const __as_dbQueryOne = (h, sql, paramsJson) => {
  const params = paramsJson === "" || paramsJson === "[]" ? [] : JSON.parse(paramsJson);
  const row = globalThis.__as_sqlite.queryOne(h, sql, params);
  return JSON.stringify(row);
};
const __as_dbQueryInt = (h, sql, paramsJson) => {
  const params = paramsJson === "" || paramsJson === "[]" ? [] : JSON.parse(paramsJson);
  const v = globalThis.__as_sqlite.queryInt(h, sql, params);
  return Number(v) | 0;
};
// ---- Sqlite prepared statements (db-theory #1b) ----
// Layered on top of the convenience surface above. The host adapter
// gains nine extra methods (`prepare`, `bindInt`, `bindText`, `bindNull`,
// `step`, `columnCount`, `columnInt`, `columnText`, `reset`, `finalize`);
// the smoke harness's mock implements them, and both `jsr:@db/sqlite`
// and `better-sqlite3` provide direct one-line wrappers (each library
// already exposes a `prepare()` + iterator-style step + typed column
// accessors). Bind-index convention is sqlite3's 1-indexed; column-index
// convention is 0-indexed (matches both adapter libraries).
const __as_dbPrepare      = (h, sql) => globalThis.__as_sqlite.prepare(h, sql);
const __as_dbBindInt      = (s, idx, v) => { globalThis.__as_sqlite.bindInt(s, idx, v); return 0; };
const __as_dbBindText     = (s, idx, v) => { globalThis.__as_sqlite.bindText(s, idx, v); return 0; };
const __as_dbBindNull     = (s, idx) => { globalThis.__as_sqlite.bindNull(s, idx); return 0; };
const __as_dbStep         = (s) => (globalThis.__as_sqlite.step(s) ? 1 : 0);
const __as_dbColumnCount  = (s) => Number(globalThis.__as_sqlite.columnCount(s)) | 0;
const __as_dbColumnInt    = (s, idx) => {
  const v = globalThis.__as_sqlite.columnInt(s, idx);
  return v == null ? 0 : (Number(v) | 0);
};
const __as_dbColumnText   = (s, idx) => {
  const v = globalThis.__as_sqlite.columnText(s, idx);
  return v == null ? "" : String(v);
};
const __as_dbReset        = (s) => { globalThis.__as_sqlite.reset(s); return 0; };
const __as_dbFinalize     = (s) => { globalThis.__as_sqlite.finalize(s); return 0; };
// ---- Sqlite schema introspection + bulk I/O + error inspection (db-theory #1c) ----
// Five more adapter methods (`schemaTables`, `schemaColumns`,
// `tableExists`, `importCsv`, `exportCsv`, `lastError`); each
// real-world adapter backs them with a small query or file operation.
const __as_dbSchemaTables  = (h) => String(globalThis.__as_sqlite.schemaTables(h));
const __as_dbSchemaColumns = (h, table) => String(globalThis.__as_sqlite.schemaColumns(h, table));
const __as_dbTableExists   = (h, table) => Boolean(globalThis.__as_sqlite.tableExists(h, table));
const __as_dbImportCsv     = (h, table, path, hasHeader) =>
  Number(globalThis.__as_sqlite.importCsv(h, table, path, Boolean(hasHeader))) | 0;
const __as_dbExportCsv     = (h, sql, paramsJson, path) => {
  const params = paramsJson === "" || paramsJson === "[]" ? [] : JSON.parse(paramsJson);
  return Number(globalThis.__as_sqlite.exportCsv(h, sql, params, path)) | 0;
};
const __as_dbLastError     = (h) => {
  const v = globalThis.__as_sqlite.lastError(h);
  return v == null ? "" : String(v);
};
// ---- Sqlite transactions (db-theory #2) ----
// `Tx` is an opaque handle; the host adapter is required to
// invalidate it on `commit` / `rollback` so that subsequent calls
// throw a host-side `Error` (the affine type system's
// at-most-one-use guarantee is enforced statically on the AS side;
// this host invariant catches FFI-side aliasing bugs in tests).
const __as_txBegin       = (h) => globalThis.__as_sqlite.txBegin(h);
const __as_txCommit      = (t) => { globalThis.__as_sqlite.txCommit(t); return 0; };
const __as_txRollback    = (t) => { globalThis.__as_sqlite.txRollback(t); return 0; };
const __as_txSavepoint   = (t, n) => { globalThis.__as_sqlite.txSavepoint(t, n); return 0; };
const __as_txRelease     = (t, n) => { globalThis.__as_sqlite.txRelease(t, n); return 0; };
const __as_txRollbackTo  = (t, n) => { globalThis.__as_sqlite.txRollbackTo(t, n); return 0; };
const __as_txDb          = (t) => globalThis.__as_sqlite.txDb(t);
const __as_txIsLive      = (t) => (globalThis.__as_sqlite.txIsLive(t) ? 1 : 0);
// ---- Sqlite aggregation (db-theory #3 / stdlib/Aggregate.affine) ----
// Each scalar aggregator delegates to a host adapter method that runs
// the SQL, expects a single-row result, and unwraps column 0. `groupBy`
// / `groupCount` return JSON strings (caller parses).
const __as_dbCount       = (h, sql, params) => Number(globalThis.__as_sqlite.aggCount(h, sql, params)) | 0;
const __as_dbSum         = (h, sql, params) => Number(globalThis.__as_sqlite.aggSum(h, sql, params)) | 0;
const __as_dbMinInt      = (h, sql, params) => Number(globalThis.__as_sqlite.aggMinInt(h, sql, params)) | 0;
const __as_dbMaxInt      = (h, sql, params) => Number(globalThis.__as_sqlite.aggMaxInt(h, sql, params)) | 0;
const __as_dbAvg         = (h, sql, params) => Number(globalThis.__as_sqlite.aggAvg(h, sql, params));
const __as_dbGroupBy     = (h, sql, params) => String(globalThis.__as_sqlite.groupBy(h, sql, params));
const __as_dbGroupCount  = (h, table, keyCol) => String(globalThis.__as_sqlite.groupCount(h, table, keyCol));
// ---- Dom (#56 PR 4): Window / Document / utility ----
// Host is `globalThis.window` when present (browser, jsdom, idaptik
// WebView); otherwise `globalThis` so a Node/Bun harness can install
// document/window mocks on the global. No consumer-side init required
// beyond providing those web-platform objects.
const __as_domWin = () =>
  (typeof globalThis.window !== "undefined" ? globalThis.window : globalThis);
const __as_domDoc = () => {
  const d = __as_domWin().document;
  if (!d) throw new Error("DOM document host is unavailable");
  return d;
};
const __as_addEventListener = (event, handler) => {
  __as_domWin().addEventListener(event, handler); return 0;
};
const __as_removeEventListener = (event, handler) => {
  __as_domWin().removeEventListener(event, handler); return 0;
};
const __as_matchMedia = (query) => __as_domWin().matchMedia(query);
const __as_windowOpen = (url, target) => {
  __as_domWin().open(url, target); return 0;
};
const __as_innerWidth = () => Number(__as_domWin().innerWidth) | 0;
const __as_innerHeight = () => Number(__as_domWin().innerHeight) | 0;
const __as_devicePixelRatio = () => Number(__as_domWin().devicePixelRatio) || 1;
const __as_setTimeout = (handler, ms) => __as_domWin().setTimeout(handler, ms);
const __as_setInterval = (handler, ms) => __as_domWin().setInterval(handler, ms);
const __as_clearInterval = (id) => { __as_domWin().clearInterval(id); return 0; };
const __as_clearTimeout = (id) => { __as_domWin().clearTimeout(id); return 0; };
const __as_createElement = (tag) => __as_domDoc().createElement(tag);
const __as_getElementById = (id) => __as_domDoc().getElementById(id);
const __as_bodyAppendChild = (child) => { __as_domDoc().body.appendChild(child); return 0; };
const __as_bodyRemoveChild = (child) => { __as_domDoc().body.removeChild(child); return 0; };
const __as_bodyFirstChild = () => __as_domDoc().body.firstChild;
const __as_bodySetInnerHTML = (html) => { __as_domDoc().body.innerHTML = html; return 0; };
const __as_bodyInnerHTML = () => String(__as_domDoc().body.innerHTML);
const __as_elementAsNode = (el) => el;
const __as_domDateNow = () => Date.now();
const __as_numberIsFinite = (n) => Number.isFinite(Number(n));
const __as_numberIsNaN = (n) => Number.isNaN(Number(n));
const __as_btoa = (s) => {
  if (typeof globalThis.btoa === "function") return globalThis.btoa(String(s));
  return Buffer.from(String(s), "binary").toString("base64");
};
const __as_httpFetch = async (url, method, headers, bodyOpt) => {
  const init = { method, headers: __as_httpHeadersToObject(headers) };
  if (bodyOpt && bodyOpt.tag === "Some") init.body = bodyOpt.value;
  // `globalThis.fetch` explicitly: the stdlib `Http.fetch` compiles to a
  // module-level `function fetch`, which would otherwise shadow the host.
  const res = await globalThis.fetch(url, init);
  const text = await res.text();
  return {
    status: res.status,
    headers: __as_httpHeadersFromResponse(res),
    body: text,
  };
};
// ---- end runtime ----

|}

(* Lowering table: extern-fn name -> a function from rendered-arg list to a
   JS expression string. Covers the Deno FS / JSON / Wasm / string surface
   declared by stdlib/Deno.affine (issue #122). An extern not in this table
   is assumed to be a host symbol of the same name already in scope (e.g.
   imported by a hand-written shim); it lowers as a plain call. *)
let deno_builtins :
  (string, string list -> string) Hashtbl.t = Hashtbl.create 32

let () =
  let b name f = Hashtbl.replace deno_builtins name f in
  let arg n a = List.nth a n in
  (* ---- filesystem (synchronous; see module docstring re: async) ---- *)
  b "writeTextFile" (fun a -> Printf.sprintf "Deno.writeTextFileSync(%s, %s)" (arg 0 a) (arg 1 a));
  b "readTextFile"  (fun a -> Printf.sprintf "Deno.readTextFileSync(%s)" (arg 0 a));
  b "readFileBytes" (fun a -> Printf.sprintf "Deno.readFileSync(%s)" (arg 0 a));
  b "removePath"    (fun a -> Printf.sprintf "Deno.removeSync(%s)" (arg 0 a));
  b "mkdirRecursive" (fun a -> Printf.sprintf "Deno.mkdirSync(%s, { recursive: true })" (arg 0 a));
  b "ensureDir"     (fun a -> Printf.sprintf "__as_ensureDir(%s)" (arg 0 a));
  b "readDirNames"  (fun a -> Printf.sprintf "__as_readDirNames(%s)" (arg 0 a));
  b "statSize"      (fun a -> Printf.sprintf "Deno.statSync(%s).size" (arg 0 a));
  b "statIsFile"      (fun a -> Printf.sprintf "Deno.statSync(%s).isFile" (arg 0 a));
  b "statIsDirectory" (fun a -> Printf.sprintf "Deno.statSync(%s).isDirectory" (arg 0 a));
  b "bytesLength"     (fun a -> Printf.sprintf "(%s).length" (arg 0 a));
  b "bytesByteAt"     (fun a -> Printf.sprintf "(%s)[%s]" (arg 0 a) (arg 1 a));
  b "bytesAsciiSlice" (fun a -> Printf.sprintf "String.fromCharCode(...(%s).slice(%s, %s))" (arg 0 a) (arg 1 a) (arg 2 a));
  (* `import.meta.url` — only legal at module top level, which the
     Deno-ESM backend's output already is. *)
  b "importMetaUrl"   (fun _ -> "import.meta.url");
  b "pathJoin"      (fun a -> Printf.sprintf "__as_pathJoin(%s, %s)" (arg 0 a) (arg 1 a));
  b "isNotFound"    (fun a -> Printf.sprintf "__as_isNotFound(%s)" (arg 0 a));
  (* ---- JSON ---- *)
  b "jsonStringify"       (fun a -> Printf.sprintf "JSON.stringify(%s)" (arg 0 a));
  b "jsonStringifyPretty" (fun a -> Printf.sprintf "JSON.stringify(%s, null, 2)" (arg 0 a));
  b "jsonParse"           (fun a -> Printf.sprintf "JSON.parse(%s)" (arg 0 a));
  b "jsonNull"            (fun _ -> "null");
  (* Opaque-object field/index read (the boundary primitive for treating
     an arbitrary JS value as data — ubicity's `experience.id` etc.). *)
  b "jsonGet"     (fun a -> Printf.sprintf "(%s)[%s]" (arg 0 a) (arg 1 a));
  b "jsonGetStr"  (fun a -> Printf.sprintf "String((%s)[%s])" (arg 0 a) (arg 1 a));
  (* Nullish default — preserves a JS default parameter when the arg is
     omitted (`new ExperienceStorage()` -> './ubicity-data'). *)
  b "orDefault"   (fun a -> Printf.sprintf "(%s ?? %s)" (arg 0 a) (arg 1 a));
  (* Kilobyte display string: `(n/1024).toFixed(2)` — runtime number
     formatting is an honest host primitive in every language. *)
  b "kbString"    (fun a -> Printf.sprintf "(Number(%s) / 1024).toFixed(2)" (arg 0 a));
  (* String suffix predicates + numeric formatter (#470). Originally
     intended to ride on stdlib bodies; without extern->stdlib linkage
     they need explicit lowering entries. *)
  b "endsWith"    (fun a -> Printf.sprintf "String(%s).endsWith(%s)" (arg 0 a) (arg 1 a));
  b "stripSuffix" (fun a -> Printf.sprintf "((__s, __x) => __s.endsWith(__x) ? __s.slice(0, -__x.length) : __s)(%s, %s)" (arg 0 a) (arg 1 a));
  b "numToFixed2" (fun a -> Printf.sprintf "Number(%s).toFixed(2)" (arg 0 a));
  (* ---- misc host ---- *)
  b "dateNow"     (fun _ -> "Date.now()");
  (* `new Date().toISOString()` — UTC ISO-8601 timestamp string. Distinct
     from `dateNow()` which returns epoch millis as Int. *)
  b "dateNowIso"  (fun _ -> "(new Date().toISOString())");
  (* `performance.now()` — high-resolution sub-millisecond timer. *)
  b "performance_now" (fun _ -> "performance.now()");
  (* ---- crypto (#746): helpers in common_prelude ---- *)
  b "sha256"                  (fun a -> Printf.sprintf "__as_sha256(%s)" (arg 0 a));
  b "hmac_sha256"             (fun a -> Printf.sprintf "__as_hmacSha256(%s, %s)" (arg 0 a) (arg 1 a));
  b "base64url_encode"        (fun a -> Printf.sprintf "__as_b64urlEncode(%s)" (arg 0 a));
  b "base64url_decode"        (fun a -> Printf.sprintf "__as_b64urlDecode(%s)" (arg 0 a));
  b "rsa_sign_pkcs1_sha256"   (fun a -> Printf.sprintf "__as_rsaSign(%s, %s)" (arg 0 a) (arg 1 a));
  b "rsa_verify_pkcs1_sha256" (fun a -> Printf.sprintf "__as_rsaVerify(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  (* Math.random + derived integer-range helpers (campaign #239 STEP
     4-B / standards#327). Non-crypto PRNG. *)
  b "math_random"     (fun _ -> "Math.random()");
  b "random_u32"      (fun _ -> "((Math.random() * 4294967296) >>> 0)");
  b "random_in_range" (fun a -> Printf.sprintf "(Math.floor(Math.random() * ((%s) - (%s))) + (%s))" (arg 1 a) (arg 0 a) (arg 0 a));
  (* `Deno.args` — CLI argument vector (excludes argv[0]). *)
  b "args"        (fun _ -> "Deno.args");
  (* `Deno.exit(code)` — terminate process. Never returns. *)
  b "exit"        (fun a -> Printf.sprintf "Deno.exit(%s)" (arg 0 a));
  (* `console.error(s)` — stderr write. Returns 0 for chaining; the
     comma-expression preserves the AffineScript Int contract. *)
  b "consoleError" (fun a -> Printf.sprintf "(console.error(%s), 0)" (arg 0 a));
  (* Recursive file walk — depth-first, returns every file path under
     `root`. Filtering by extension is the caller's responsibility. *)
  b "walkRecursive" (fun a -> Printf.sprintf "__as_walkRecursive(%s)" (arg 0 a));
  (* Bytes I/O — construction + LE getters/setters (campaign #239 STEP
     4-A / standards#326). Setters return 0 so they compose in an
     expression-statement position. All multi-byte ints are LE. *)
  b "bytes_new"        (fun a -> Printf.sprintf "new Uint8Array(%s)" (arg 0 a));
  b "bytes_fill"       (fun a -> Printf.sprintf "(new Uint8Array(%s)).fill((%s) & 0xFF)" (arg 0 a) (arg 1 a));
  b "bytes_set_u8"     (fun a -> Printf.sprintf "((new DataView((%s).buffer, (%s).byteOffset, (%s).byteLength)).setUint8(%s, (%s) & 0xFF), 0)" (arg 0 a) (arg 0 a) (arg 0 a) (arg 1 a) (arg 2 a));
  b "bytes_set_u16_le" (fun a -> Printf.sprintf "((new DataView((%s).buffer, (%s).byteOffset, (%s).byteLength)).setUint16(%s, (%s) & 0xFFFF, true), 0)" (arg 0 a) (arg 0 a) (arg 0 a) (arg 1 a) (arg 2 a));
  b "bytes_set_u32_le" (fun a -> Printf.sprintf "((new DataView((%s).buffer, (%s).byteOffset, (%s).byteLength)).setUint32(%s, (%s) >>> 0, true), 0)" (arg 0 a) (arg 0 a) (arg 0 a) (arg 1 a) (arg 2 a));
  b "bytes_set_i32_le" (fun a -> Printf.sprintf "((new DataView((%s).buffer, (%s).byteOffset, (%s).byteLength)).setInt32(%s, (%s) | 0, true), 0)" (arg 0 a) (arg 0 a) (arg 0 a) (arg 1 a) (arg 2 a));
  b "bytes_get_u8"     (fun a -> Printf.sprintf "(new DataView((%s).buffer, (%s).byteOffset, (%s).byteLength)).getUint8(%s)" (arg 0 a) (arg 0 a) (arg 0 a) (arg 1 a));
  b "bytes_get_u16_le" (fun a -> Printf.sprintf "(new DataView((%s).buffer, (%s).byteOffset, (%s).byteLength)).getUint16(%s, true)" (arg 0 a) (arg 0 a) (arg 0 a) (arg 1 a));
  b "bytes_get_u32_le" (fun a -> Printf.sprintf "(new DataView((%s).buffer, (%s).byteOffset, (%s).byteLength)).getUint32(%s, true)" (arg 0 a) (arg 0 a) (arg 0 a) (arg 1 a));
  b "bytes_get_i32_le" (fun a -> Printf.sprintf "(new DataView((%s).buffer, (%s).byteOffset, (%s).byteLength)).getInt32(%s, true)" (arg 0 a) (arg 0 a) (arg 0 a) (arg 1 a));
  (* `new RegExp(pat).test(s)` — minimal regex surface. Invalid `pat`
     throws at call time (RegExp constructor error). *)
  b "regexMatch"   (fun a -> Printf.sprintf "__as_regexMatch(%s, %s)" (arg 0 a) (arg 1 a));
  b "wasmInstance" (fun a -> Printf.sprintf "__as_wasmInstance(%s)" (arg 0 a));
  b "wasmCall"     (fun a -> Printf.sprintf "__as_wasmCall(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  (* WasmValue constructors / accessors / typed export call — #455. *)
  b "wv_i32"           (fun a -> Printf.sprintf "__as_wv_i32(%s)" (arg 0 a));
  b "wv_i64"           (fun a -> Printf.sprintf "__as_wv_i64(%s)" (arg 0 a));
  b "wv_f32"           (fun a -> Printf.sprintf "__as_wv_f32(%s)" (arg 0 a));
  b "wv_f64"           (fun a -> Printf.sprintf "__as_wv_f64(%s)" (arg 0 a));
  b "wv_as_int"        (fun a -> Printf.sprintf "__as_wv_as_int(%s)" (arg 0 a));
  b "wv_as_float"      (fun a -> Printf.sprintf "__as_wv_as_float(%s)" (arg 0 a));
  b "wv_kind"          (fun a -> Printf.sprintf "__as_wv_kind(%s)" (arg 0 a));
  b "wasm_export_call" (fun a -> Printf.sprintf "__as_wasm_export_call(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  (* ---- motion (bindings #4) ---- *)
  b "motionAnimate" (fun a -> Printf.sprintf "__as_motionAnimate(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "motionAwait"   (fun a -> Printf.sprintf "(await __as_motionAwait(%s))" (arg 0 a));
  b "motionCancel"  (fun a -> Printf.sprintf "__as_motionCancel(%s)" (arg 0 a));
  (* ---- pixi.js (bindings #1) ---- *)
  b "pixiAppInit"              (fun a -> Printf.sprintf "(await __as_pixiAppInit(%s))" (arg 0 a));
  b "pixiAppCanvas"            (fun a -> Printf.sprintf "__as_pixiAppCanvas(%s)" (arg 0 a));
  b "pixiAppStage"             (fun a -> Printf.sprintf "__as_pixiAppStage(%s)" (arg 0 a));
  b "pixiAppTicker"            (fun a -> Printf.sprintf "__as_pixiAppTicker(%s)" (arg 0 a));
  b "pixiAppDestroy"           (fun a -> Printf.sprintf "__as_pixiAppDestroy(%s)" (arg 0 a));
  b "pixiContainerNew"         (fun _ -> "__as_pixiContainerNew()");
  b "pixiContainerAddChild"    (fun a -> Printf.sprintf "__as_pixiContainerAddChild(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerRemoveChild" (fun a -> Printf.sprintf "__as_pixiContainerRemoveChild(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetPosition" (fun a -> Printf.sprintf "__as_pixiContainerSetPosition(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiContainerSetScale"    (fun a -> Printf.sprintf "__as_pixiContainerSetScale(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiContainerSetPivot"    (fun a -> Printf.sprintf "__as_pixiContainerSetPivot(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiContainerSetRotation" (fun a -> Printf.sprintf "__as_pixiContainerSetRotation(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetAlpha"    (fun a -> Printf.sprintf "__as_pixiContainerSetAlpha(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetZIndex"   (fun a -> Printf.sprintf "__as_pixiContainerSetZIndex(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetSortableChildren" (fun a -> Printf.sprintf "__as_pixiContainerSetSortableChildren(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetEventMode" (fun a -> Printf.sprintf "__as_pixiContainerSetEventMode(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetCursor"   (fun a -> Printf.sprintf "__as_pixiContainerSetCursor(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetVisible"  (fun a -> Printf.sprintf "__as_pixiContainerSetVisible(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerOn"          (fun a -> Printf.sprintf "__as_pixiContainerOn(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiContainerOff"         (fun a -> Printf.sprintf "__as_pixiContainerOff(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiContainerDestroy"     (fun a -> Printf.sprintf "__as_pixiContainerDestroy(%s)" (arg 0 a));
  b "pixiSpriteFrom"           (fun a -> Printf.sprintf "__as_pixiSpriteFrom(%s)" (arg 0 a));
  b "pixiSpriteSetAnchor"      (fun a -> Printf.sprintf "__as_pixiSpriteSetAnchor(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiSpriteAsContainer"    (fun a -> Printf.sprintf "__as_pixiSpriteAsContainer(%s)" (arg 0 a));
  b "pixiTextureFromUrl"       (fun a -> Printf.sprintf "__as_pixiTextureFromUrl(%s)" (arg 0 a));
  b "pixiGraphicsNew"          (fun _ -> "__as_pixiGraphicsNew()");
  b "pixiGraphicsRect"         (fun a -> Printf.sprintf "__as_pixiGraphicsRect(%s, %s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a) (arg 4 a));
  b "pixiGraphicsFill"         (fun a -> Printf.sprintf "__as_pixiGraphicsFill(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiGraphicsClear"        (fun a -> Printf.sprintf "__as_pixiGraphicsClear(%s)" (arg 0 a));
  b "pixiGraphicsAsContainer"  (fun a -> Printf.sprintf "__as_pixiGraphicsAsContainer(%s)" (arg 0 a));
  b "pixiTextNew"              (fun a -> Printf.sprintf "__as_pixiTextNew(%s)" (arg 0 a));
  b "pixiTextSetText"          (fun a -> Printf.sprintf "__as_pixiTextSetText(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiTextAsContainer"      (fun a -> Printf.sprintf "__as_pixiTextAsContainer(%s)" (arg 0 a));
  b "pixiTickerAdd"            (fun a -> Printf.sprintf "__as_pixiTickerAdd(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiTickerStart"          (fun a -> Printf.sprintf "__as_pixiTickerStart(%s)" (arg 0 a));
  b "pixiTickerStop"           (fun a -> Printf.sprintf "__as_pixiTickerStop(%s)" (arg 0 a));
  b "pixiPointNew"             (fun a -> Printf.sprintf "__as_pixiPointNew(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiRectangleNew"         (fun a -> Printf.sprintf "__as_pixiRectangleNew(%s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  b "pixiCircleNew"            (fun a -> Printf.sprintf "__as_pixiCircleNew(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiSpriteSetTint"        (fun a -> Printf.sprintf "__as_pixiSpriteSetTint(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiSpriteSetBlendMode"   (fun a -> Printf.sprintf "__as_pixiSpriteSetBlendMode(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetHitArea"  (fun a -> Printf.sprintf "__as_pixiContainerSetHitArea(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetMask"     (fun a -> Printf.sprintf "__as_pixiContainerSetMask(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiBlurFilterNew"        (fun a -> Printf.sprintf "__as_pixiBlurFilterNew(%s)" (arg 0 a));
  b "pixiContainerSetFilter"   (fun a -> Printf.sprintf "__as_pixiContainerSetFilter(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiNineSliceSpriteFrom"  (fun a -> Printf.sprintf "__as_pixiNineSliceSpriteFrom(%s)" (arg 0 a));
  b "pixiNineSliceSpriteAsContainer" (fun a -> Printf.sprintf "__as_pixiNineSliceSpriteAsContainer(%s)" (arg 0 a));
  b "pixiAssetsLoad"           (fun a -> Printf.sprintf "(await __as_pixiAssetsLoad(%s))" (arg 0 a));
  b "pixiEventGlobalX"         (fun a -> Printf.sprintf "__as_pixiEventGlobalX(%s)" (arg 0 a));
  b "pixiEventGlobalY"         (fun a -> Printf.sprintf "__as_pixiEventGlobalY(%s)" (arg 0 a));
  b "pixiContainerX"            (fun a -> Printf.sprintf "__as_pixiContainerX(%s)" (arg 0 a));
  b "pixiContainerY"            (fun a -> Printf.sprintf "__as_pixiContainerY(%s)" (arg 0 a));
  b "pixiContainerSetX"         (fun a -> Printf.sprintf "__as_pixiContainerSetX(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerSetY"         (fun a -> Printf.sprintf "__as_pixiContainerSetY(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerWidth"        (fun a -> Printf.sprintf "__as_pixiContainerWidth(%s)" (arg 0 a));
  b "pixiContainerHeight"       (fun a -> Printf.sprintf "__as_pixiContainerHeight(%s)" (arg 0 a));
  b "pixiContainerParent"       (fun a -> Printf.sprintf "__as_pixiContainerParent(%s)" (arg 0 a));
  b "pixiContainerSetInteractiveChildren" (fun a -> Printf.sprintf "__as_pixiContainerSetInteractiveChildren(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerRemoveChildren" (fun a -> Printf.sprintf "__as_pixiContainerRemoveChildren(%s)" (arg 0 a));
  b "pixiContainerAddChildAt"   (fun a -> Printf.sprintf "__as_pixiContainerAddChildAt(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiContainerSetHitAreaCircle" (fun a -> Printf.sprintf "__as_pixiContainerSetHitAreaCircle(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiContainerScale"        (fun a -> Printf.sprintf "__as_pixiContainerScale(%s)" (arg 0 a));
  b "pixiContainerPivot"        (fun a -> Printf.sprintf "__as_pixiContainerPivot(%s)" (arg 0 a));
  b "pixiContainerAnchor"       (fun a -> Printf.sprintf "__as_pixiContainerAnchor(%s)" (arg 0 a));
  b "pixiObservablePointSet"    (fun a -> Printf.sprintf "__as_pixiObservablePointSet(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiObservablePointX"      (fun a -> Printf.sprintf "__as_pixiObservablePointX(%s)" (arg 0 a));
  b "pixiObservablePointY"      (fun a -> Printf.sprintf "__as_pixiObservablePointY(%s)" (arg 0 a));
  b "pixiObservablePointSetX"   (fun a -> Printf.sprintf "__as_pixiObservablePointSetX(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiObservablePointSetY"   (fun a -> Printf.sprintf "__as_pixiObservablePointSetY(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiGraphicsCircle"        (fun a -> Printf.sprintf "__as_pixiGraphicsCircle(%s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  b "pixiGraphicsRoundRect"     (fun a -> Printf.sprintf "__as_pixiGraphicsRoundRect(%s, %s, %s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a) (arg 4 a) (arg 5 a));
  b "pixiGraphicsStroke"        (fun a -> Printf.sprintf "__as_pixiGraphicsStroke(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiGraphicsMoveTo"        (fun a -> Printf.sprintf "__as_pixiGraphicsMoveTo(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiGraphicsLineTo"        (fun a -> Printf.sprintf "__as_pixiGraphicsLineTo(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiGraphicsQuadraticCurveTo" (fun a -> Printf.sprintf "__as_pixiGraphicsQuadraticCurveTo(%s, %s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a) (arg 4 a));
  b "pixiTextAnchor"            (fun a -> Printf.sprintf "__as_pixiTextAnchor(%s)" (arg 0 a));
  b "pixiSpriteSetWidth"        (fun a -> Printf.sprintf "__as_pixiSpriteSetWidth(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiSpriteSetHeight"       (fun a -> Printf.sprintf "__as_pixiSpriteSetHeight(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiSpriteWidth"           (fun a -> Printf.sprintf "__as_pixiSpriteWidth(%s)" (arg 0 a));
  b "pixiSpriteHeight"          (fun a -> Printf.sprintf "__as_pixiSpriteHeight(%s)" (arg 0 a));
  b "pixiSpriteSetInteractive"  (fun a -> Printf.sprintf "__as_pixiSpriteSetInteractive(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiSpritePosition"        (fun a -> Printf.sprintf "__as_pixiSpritePosition(%s)" (arg 0 a));
  b "pixiTextureWhite"          (fun _ -> "__as_pixiTextureWhite()");
  b "pixiTickerDeltaTime"       (fun a -> Printf.sprintf "__as_pixiTickerDeltaTime(%s)" (arg 0 a));
  b "pixiTickerRemove"          (fun a -> Printf.sprintf "__as_pixiTickerRemove(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiAppRenderer"           (fun a -> Printf.sprintf "__as_pixiAppRenderer(%s)" (arg 0 a));
  b "pixiRendererResize"        (fun a -> Printf.sprintf "__as_pixiRendererResize(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "pixiAssetsInit"            (fun a -> Printf.sprintf "(await __as_pixiAssetsInit(%s))" (arg 0 a));
  b "pixiAssetsLoadBundle"      (fun a -> Printf.sprintf "(await __as_pixiAssetsLoadBundle(%s))" (arg 0 a));
  b "pixiAssetsBackgroundLoadBundle" (fun a -> Printf.sprintf "__as_pixiAssetsBackgroundLoadBundle(%s)" (arg 0 a));
  b "pixiEventPreventDefault"   (fun a -> Printf.sprintf "__as_pixiEventPreventDefault(%s)" (arg 0 a));
  (* ---- @pixi/ui (bindings #3) ---- *)
  b "pixiUiButtonNew"              (fun a -> Printf.sprintf "__as_pixiUiButtonNew(%s)" (arg 0 a));
  b "pixiUiButtonOnPress"          (fun a -> Printf.sprintf "__as_pixiUiButtonOnPress(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiButtonAsContainer"      (fun a -> Printf.sprintf "__as_pixiUiButtonAsContainer(%s)" (arg 0 a));
  b "pixiUiFancyButtonNew"         (fun a -> Printf.sprintf "__as_pixiUiFancyButtonNew(%s)" (arg 0 a));
  b "pixiUiFancyButtonAsContainer" (fun a -> Printf.sprintf "__as_pixiUiFancyButtonAsContainer(%s)" (arg 0 a));
  b "pixiUiSliderNew"              (fun a -> Printf.sprintf "__as_pixiUiSliderNew(%s)" (arg 0 a));
  b "pixiUiSliderOnUpdate"         (fun a -> Printf.sprintf "__as_pixiUiSliderOnUpdate(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiSliderAsContainer"      (fun a -> Printf.sprintf "__as_pixiUiSliderAsContainer(%s)" (arg 0 a));
  b "pixiUiSwitchNew"              (fun a -> Printf.sprintf "__as_pixiUiSwitchNew(%s)" (arg 0 a));
  b "pixiUiSwitchOnChange"         (fun a -> Printf.sprintf "__as_pixiUiSwitchOnChange(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiSwitchAsContainer"      (fun a -> Printf.sprintf "__as_pixiUiSwitchAsContainer(%s)" (arg 0 a));
  b "pixiUiProgressBarNew"         (fun a -> Printf.sprintf "__as_pixiUiProgressBarNew(%s)" (arg 0 a));
  b "pixiUiProgressBarAsContainer" (fun a -> Printf.sprintf "__as_pixiUiProgressBarAsContainer(%s)" (arg 0 a));
  b "pixiUiListNew"                (fun a -> Printf.sprintf "__as_pixiUiListNew(%s)" (arg 0 a));
  b "pixiUiListAsContainer"        (fun a -> Printf.sprintf "__as_pixiUiListAsContainer(%s)" (arg 0 a));
  b "pixiUiInputNew"               (fun a -> Printf.sprintf "__as_pixiUiInputNew(%s)" (arg 0 a));
  b "pixiUiInputAsContainer"       (fun a -> Printf.sprintf "__as_pixiUiInputAsContainer(%s)" (arg 0 a));
  b "pixiUiFancyButtonOnPress" (fun a -> Printf.sprintf "__as_pixiUiFancyButtonOnPress(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiFancyButtonOnDown"  (fun a -> Printf.sprintf "__as_pixiUiFancyButtonOnDown(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiFancyButtonOnHover" (fun a -> Printf.sprintf "__as_pixiUiFancyButtonOnHover(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiSliderValue"        (fun a -> Printf.sprintf "__as_pixiUiSliderValue(%s)" (arg 0 a));
  b "pixiUiSliderSetValue"     (fun a -> Printf.sprintf "__as_pixiUiSliderSetValue(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiSliderAddChild"     (fun a -> Printf.sprintf "__as_pixiUiSliderAddChild(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiListAddChild"       (fun a -> Printf.sprintf "__as_pixiUiListAddChild(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiInputValue"         (fun a -> Printf.sprintf "__as_pixiUiInputValue(%s)" (arg 0 a));
  b "pixiUiInputSetValue"      (fun a -> Printf.sprintf "__as_pixiUiInputSetValue(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiInputOnEnter"       (fun a -> Printf.sprintf "__as_pixiUiInputOnEnter(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiInputOnChange"      (fun a -> Printf.sprintf "__as_pixiUiInputOnChange(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiUiProgressBarProgress" (fun a -> Printf.sprintf "__as_pixiUiProgressBarProgress(%s)" (arg 0 a));
  b "pixiUiProgressBarSetProgress" (fun a -> Printf.sprintf "__as_pixiUiProgressBarSetProgress(%s, %s)" (arg 0 a) (arg 1 a));
  (* ---- motion extras (bindings #4 follow-up) ---- *)
  b "motionAnimateMini" (fun a -> Printf.sprintf "__as_motionAnimateMini(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "motionTween"   (fun a -> Printf.sprintf "__as_motionTween(%s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  b "motionSpring"  (fun a -> Printf.sprintf "__as_motionSpring(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "motionEase"    (fun a -> Printf.sprintf "__as_motionEase(%s)" (arg 0 a));
  (* ---- @pixi/sound (bindings #2) ---- *)
  b "pixiSoundFrom"      (fun a -> Printf.sprintf "__as_pixiSoundFrom(%s)" (arg 0 a));
  b "pixiSoundPlay"      (fun a -> Printf.sprintf "__as_pixiSoundPlay(%s)" (arg 0 a));
  b "pixiSoundStop"      (fun a -> Printf.sprintf "__as_pixiSoundStop(%s)" (arg 0 a));
  b "pixiSoundPause"     (fun a -> Printf.sprintf "__as_pixiSoundPause(%s)" (arg 0 a));
  b "pixiSoundResume"    (fun a -> Printf.sprintf "__as_pixiSoundResume(%s)" (arg 0 a));
  b "pixiSoundSetVolume" (fun a -> Printf.sprintf "__as_pixiSoundSetVolume(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiSoundSetLoop"   (fun a -> Printf.sprintf "__as_pixiSoundSetLoop(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiSoundIsPlaying"  (fun a -> Printf.sprintf "__as_pixiSoundIsPlaying(%s)" (arg 0 a));
  b "pixiSoundDuration"   (fun a -> Printf.sprintf "__as_pixiSoundDuration(%s)" (arg 0 a));
  b "pixiSoundPlayOptions"(fun a -> Printf.sprintf "__as_pixiSoundPlayOptions(%s, %s)" (arg 0 a) (arg 1 a));
  b "pixiSoundPauseAll"   (fun _ -> "__as_pixiSoundPauseAll()");
  b "pixiSoundResumeAll"  (fun _ -> "__as_pixiSoundResumeAll()");
  b "pixiSoundMuteAll"    (fun _ -> "__as_pixiSoundMuteAll()");
  b "pixiSoundUnmuteAll"  (fun _ -> "__as_pixiSoundUnmuteAll()");
  b "pixiSoundVolumeAll"  (fun _ -> "__as_pixiSoundVolumeAll()");
  b "pixiSoundSetVolumeAll" (fun a -> Printf.sprintf "__as_pixiSoundSetVolumeAll(%s)" (arg 0 a));
  b "pixiSoundFind"       (fun a -> Printf.sprintf "__as_pixiSoundFind(%s)" (arg 0 a));
  b "pixiSoundPlayName"   (fun a -> Printf.sprintf "__as_pixiSoundPlayName(%s, %s)" (arg 0 a) (arg 1 a));
  (* ---- Ipc (bindings #9): MessageChannel/MessagePort + structuredClone ---- *)
  b "messageChannelNew"        (fun _ -> "__as_messageChannelNew()");
  b "messageChannelPort1"      (fun a -> Printf.sprintf "__as_messageChannelPort1(%s)" (arg 0 a));
  b "messageChannelPort2"      (fun a -> Printf.sprintf "__as_messageChannelPort2(%s)" (arg 0 a));
  b "messagePortPostMessage"   (fun a -> Printf.sprintf "__as_messagePortPostMessage(%s, %s)" (arg 0 a) (arg 1 a));
  b "messagePortOnMessage"     (fun a -> Printf.sprintf "__as_messagePortOnMessage(%s, %s)" (arg 0 a) (arg 1 a));
  b "messagePortStart"         (fun a -> Printf.sprintf "__as_messagePortStart(%s)" (arg 0 a));
  b "messagePortClose"         (fun a -> Printf.sprintf "__as_messagePortClose(%s)" (arg 0 a));
  b "targetPostMessage"        (fun a -> Printf.sprintf "__as_targetPostMessage(%s, %s)" (arg 0 a) (arg 1 a));
  b "structuredCloneValue"     (fun a -> Printf.sprintf "__as_structuredCloneValue(%s)" (arg 0 a));
  (* ---- Canvas (bindings #8): HTML5 Canvas 2D rendering context ---- *)
  b "canvasGetContext2D"   (fun a -> Printf.sprintf "__as_canvasGetContext2D(%s)" (arg 0 a));
  b "canvasFillStyle"      (fun a -> Printf.sprintf "__as_canvasFillStyle(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasStrokeStyle"    (fun a -> Printf.sprintf "__as_canvasStrokeStyle(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasLineWidth"      (fun a -> Printf.sprintf "__as_canvasLineWidth(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasGlobalAlpha"    (fun a -> Printf.sprintf "__as_canvasGlobalAlpha(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasFillRect"       (fun a -> Printf.sprintf "__as_canvasFillRect(%s, %s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a) (arg 4 a));
  b "canvasStrokeRect"     (fun a -> Printf.sprintf "__as_canvasStrokeRect(%s, %s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a) (arg 4 a));
  b "canvasClearRect"      (fun a -> Printf.sprintf "__as_canvasClearRect(%s, %s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a) (arg 4 a));
  b "canvasBeginPath"      (fun a -> Printf.sprintf "__as_canvasBeginPath(%s)" (arg 0 a));
  b "canvasClosePath"      (fun a -> Printf.sprintf "__as_canvasClosePath(%s)" (arg 0 a));
  b "canvasMoveTo"         (fun a -> Printf.sprintf "__as_canvasMoveTo(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "canvasLineTo"         (fun a -> Printf.sprintf "__as_canvasLineTo(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "canvasArc"            (fun a -> Printf.sprintf "__as_canvasArc(%s, %s, %s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a) (arg 4 a) (arg 5 a));
  b "canvasFill"           (fun a -> Printf.sprintf "__as_canvasFill(%s)" (arg 0 a));
  b "canvasStroke"         (fun a -> Printf.sprintf "__as_canvasStroke(%s)" (arg 0 a));
  b "canvasSave"           (fun a -> Printf.sprintf "__as_canvasSave(%s)" (arg 0 a));
  b "canvasRestore"        (fun a -> Printf.sprintf "__as_canvasRestore(%s)" (arg 0 a));
  b "canvasTranslate"      (fun a -> Printf.sprintf "__as_canvasTranslate(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "canvasRotate"         (fun a -> Printf.sprintf "__as_canvasRotate(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasScale"          (fun a -> Printf.sprintf "__as_canvasScale(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "canvasFont"           (fun a -> Printf.sprintf "__as_canvasFont(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasTextAlign"      (fun a -> Printf.sprintf "__as_canvasTextAlign(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasTextBaseline"   (fun a -> Printf.sprintf "__as_canvasTextBaseline(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasFillText"       (fun a -> Printf.sprintf "__as_canvasFillText(%s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  b "canvasStrokeText"     (fun a -> Printf.sprintf "__as_canvasStrokeText(%s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  b "canvasMeasureText"    (fun a -> Printf.sprintf "__as_canvasMeasureText(%s, %s)" (arg 0 a) (arg 1 a));
  b "canvasDrawImage"      (fun a -> Printf.sprintf "__as_canvasDrawImage(%s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  b "canvasDrawImageScaled" (fun a -> Printf.sprintf "__as_canvasDrawImageScaled(%s, %s, %s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a) (arg 4 a) (arg 5 a));
  (* ---- Dom (#56 PR 4): Window / Document / utility ---- *)
  b "addEventListener"    (fun a -> Printf.sprintf "__as_addEventListener(%s, %s)" (arg 0 a) (arg 1 a));
  b "removeEventListener" (fun a -> Printf.sprintf "__as_removeEventListener(%s, %s)" (arg 0 a) (arg 1 a));
  b "matchMedia"          (fun a -> Printf.sprintf "__as_matchMedia(%s)" (arg 0 a));
  b "windowOpen"          (fun a -> Printf.sprintf "__as_windowOpen(%s, %s)" (arg 0 a) (arg 1 a));
  b "innerWidth"          (fun _ -> "__as_innerWidth()");
  b "innerHeight"         (fun _ -> "__as_innerHeight()");
  b "devicePixelRatio"    (fun _ -> "__as_devicePixelRatio()");
  b "setTimeout"          (fun a -> Printf.sprintf "__as_setTimeout(%s, %s)" (arg 0 a) (arg 1 a));
  b "setInterval"         (fun a -> Printf.sprintf "__as_setInterval(%s, %s)" (arg 0 a) (arg 1 a));
  b "clearInterval"       (fun a -> Printf.sprintf "__as_clearInterval(%s)" (arg 0 a));
  b "clearTimeout"        (fun a -> Printf.sprintf "__as_clearTimeout(%s)" (arg 0 a));
  b "createElement"       (fun a -> Printf.sprintf "__as_createElement(%s)" (arg 0 a));
  b "getElementById"      (fun a -> Printf.sprintf "__as_getElementById(%s)" (arg 0 a));
  b "bodyAppendChild"     (fun a -> Printf.sprintf "__as_bodyAppendChild(%s)" (arg 0 a));
  b "bodyRemoveChild"     (fun a -> Printf.sprintf "__as_bodyRemoveChild(%s)" (arg 0 a));
  b "bodyFirstChild"      (fun _ -> "__as_bodyFirstChild()");
  b "bodySetInnerHTML"    (fun a -> Printf.sprintf "__as_bodySetInnerHTML(%s)" (arg 0 a));
  b "bodyInnerHTML"       (fun _ -> "__as_bodyInnerHTML()");
  b "elementAsNode"       (fun a -> Printf.sprintf "__as_elementAsNode(%s)" (arg 0 a));
  b "domDateNow"          (fun _ -> "__as_domDateNow()");
  b "numberIsFinite"      (fun a -> Printf.sprintf "__as_numberIsFinite(%s)" (arg 0 a));
  b "numberIsNaN"         (fun a -> Printf.sprintf "__as_numberIsNaN(%s)" (arg 0 a));
  b "btoa"                (fun a -> Printf.sprintf "__as_btoa(%s)" (arg 0 a));
  (* Generic JS array push helper (returns the array, fluent). *)
  b "arrayPush" (fun a -> Printf.sprintf "(%s.push(%s), %s)" (arg 0 a) (arg 1 a) (arg 0 a));
  (* ---- honest string/number primitives underpinning the
     AffineScript-level stdlib/string.affine. These are intrinsics (no
     AffineScript definition exists; the interpreter binds them too),
     not externs — endsWith/stripSuffix/pathJoin/etc. are NOT here:
     they are real AffineScript built on `ends_with`/`substring`/`++`. *)
  (* ---- numeric builtins (stdlib/math.affine header) ----
     Interpreter builtins with no Bun-ESM lowering compiled to calls of
     undefined JS globals (`float(n)` -> ReferenceError). floor/ceil/
     round/trunc return Int, which on JS is a Number with no fraction. *)
  b "float"     (fun a -> Printf.sprintf "Number(%s)" (arg 0 a));
  List.iter (fun (name, js) ->
    b name (fun a -> Printf.sprintf "%s(%s)" js (arg 0 a)))
    [ ("floor", "Math.floor"); ("ceil", "Math.ceil"); ("round", "Math.round");
      ("trunc", "Math.trunc"); ("sqrt", "Math.sqrt"); ("cbrt", "Math.cbrt");
      ("sin", "Math.sin"); ("cos", "Math.cos"); ("tan", "Math.tan");
      ("asin", "Math.asin"); ("acos", "Math.acos"); ("atan", "Math.atan");
      ("exp", "Math.exp"); ("log", "Math.log"); ("log10", "Math.log10");
      ("log2", "Math.log2") ];
  b "atan2"     (fun a -> Printf.sprintf "Math.atan2(%s, %s)" (arg 0 a) (arg 1 a));
  b "pow_float" (fun a -> Printf.sprintf "Math.pow(%s, %s)" (arg 0 a) (arg 1 a));
  (* #831 / ADR-0029: String indices count Unicode scalar values (the
     `__as_scalarView` helpers); arrays keep `.length` / `.slice`. *)
  b "len"            (fun a -> Printf.sprintf "__as_len(%s)" (arg 0 a));
  b "slice"          (fun a -> Printf.sprintf "__as_slice(%s, %s, %s)"
                                 (arg 0 a) (arg 1 a) (arg 2 a));
  b "string_length"  (fun a -> Printf.sprintf "__as_strLen(%s)" (arg 0 a));
  b "string_get"     (fun a -> Printf.sprintf "__as_strGet(%s, %s)" (arg 0 a) (arg 1 a));
  b "string_sub"     (fun a -> Printf.sprintf "__as_strSub(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "string_find"    (fun a -> Printf.sprintf "__as_strFind(%s, %s)" (arg 0 a) (arg 1 a));
  (* Unicode / UTF-8 octet primitives (docs/UNICODE-STRINGS.adoc): the
     explicit octet view (`utf8_byte_length`) and the scalar sequence. *)
  b "utf8_byte_length" (fun a -> Printf.sprintf "__as_utf8ByteLength(%s)" (arg 0 a));
  b "code_points"      (fun a -> Printf.sprintf "__as_codePoints(%s)" (arg 0 a));
  b "string_from_code_points"
    (fun a -> Printf.sprintf "__as_stringFromCodePoints(%s)" (arg 0 a));
  b "to_lowercase"   (fun a -> Printf.sprintf "String(%s).toLowerCase()" (arg 0 a));
  b "to_uppercase"   (fun a -> Printf.sprintf "String(%s).toUpperCase()" (arg 0 a));
  b "trim"           (fun a -> Printf.sprintf "String(%s).trim()" (arg 0 a));
  b "int_to_string"  (fun a -> Printf.sprintf "String(%s)" (arg 0 a));
  b "float_to_string" (fun a -> Printf.sprintf "String(%s)" (arg 0 a));
  (* STDLIB-04e (Refs #332): `string_to_int` is the typed-alias of
     `parse_int` declared in stdlib/effects.affine. Same `__as_parseInt`
     host shim, returns Option<Int>. *)
  b "string_to_int"  (fun a -> Printf.sprintf "__as_parseInt(%s)" (arg 0 a));
  b "parse_int"      (fun a -> Printf.sprintf "__as_parseInt(%s)" (arg 0 a));
  b "parse_float"    (fun a -> Printf.sprintf "__as_parseFloat(%s)" (arg 0 a));
  b "char_to_int"    (fun a -> Printf.sprintf "__as_charToInt(%s)" (arg 0 a));
  b "int_to_char"    (fun a -> Printf.sprintf "__as_intToChar(%s)" (arg 0 a));
  (* A Char is a JS string of one code point, so this is the identity. *)
  b "char_to_string" (fun a -> Printf.sprintf "String(%s)" (arg 0 a));
  (* ADR-0029: a host string may hold a lone surrogate; isWellFormed is the
     total check. A ScalarText is the string itself at run time. *)
  b "scalar_text"    (fun a -> Printf.sprintf "__as_scalarText(%s)" (arg 0 a));
  b "scalar_text_to_string" (fun a -> Printf.sprintf "String(%s)" (arg 0 a));
  b "string_char_code_at"
    (fun a -> Printf.sprintf "__as_strCharCodeAt(%s, %s)" (arg 0 a) (arg 1 a));
  b "string_from_char_code"
    (fun a -> Printf.sprintf "__as_strFromCharCode(%s)" (arg 0 a));
  b "show"           (fun a -> Printf.sprintf "__as_show(%s)" (arg 0 a));
  b "panic"          (fun a -> Printf.sprintf "(() => { throw new Error(%s); })()" (arg 0 a));
  (* STDLIB-04b (Refs #329): `error<T>` is panic's polymorphic sibling.
     Same divergent runtime semantics (throw); the polymorphic return
     type is unobservable. *)
  b "error"          (fun a -> Printf.sprintf "(() => { throw new Error(%s); })()" (arg 0 a));
  (* Mut effect builtins (STDLIB-04a, Refs #328) — runtime mutable cells.
     Distinct from borrow-checker [&]/[&mut] references: these back the
     [stdlib/effects.affine] [Ref<T>] type declared `/ Mut`. Lowered as
     a single-field object so [get]/[set] are O(1) field access; comma-
     expression in [set] returns Unit (null) to match the extern's
     signature `(Ref<T>, T) -> Unit / Mut`. *)
  b "make_ref"       (fun a -> Printf.sprintf "({__cell: %s})" (arg 0 a));
  b "get"            (fun a -> Printf.sprintf "((%s).__cell)" (arg 0 a));
  b "set"            (fun a -> Printf.sprintf "(((%s).__cell = %s), null)"
                                 (arg 0 a) (arg 1 a));
  (* ---- Http (issue #160) ---- *)
  (* `await` is legal: every caller of `http_request` is declared
     `/ Net, Async` and so is emitted as an `async function`
     (see {!fd_is_async}). *)
  b "http_request" (fun a ->
    Printf.sprintf "(await __as_httpFetch(%s, %s, %s, %s))"
      (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  (* ---- hpm-json-rsr Zig FFI surface (stdlib/json.affine v0.3) ---- *)
  b "hpm_json_parse"         (fun a -> Printf.sprintf "__as_hpmJsonParse(%s)" (arg 0 a));
  b "hpm_json_free"          (fun a -> Printf.sprintf "__as_hpmJsonFree(%s)" (arg 0 a));
  b "hpm_json_type"          (fun a -> Printf.sprintf "__as_hpmJsonType(%s)" (arg 0 a));
  b "hpm_json_bool"          (fun a -> Printf.sprintf "__as_hpmJsonBool(%s)" (arg 0 a));
  b "hpm_json_int"           (fun a -> Printf.sprintf "__as_hpmJsonInt(%s)" (arg 0 a));
  b "hpm_json_float"         (fun a -> Printf.sprintf "__as_hpmJsonFloat(%s)" (arg 0 a));
  b "hpm_json_string"        (fun a -> Printf.sprintf "__as_hpmJsonString(%s)" (arg 0 a));
  b "hpm_json_object_get"    (fun a -> Printf.sprintf "__as_hpmJsonObjectGet(%s, %s)" (arg 0 a) (arg 1 a));
  b "url_resolve"            (fun a -> Printf.sprintf "__as_urlResolve(%s, %s)" (arg 0 a) (arg 1 a));
  b "url_parse"              (fun a -> Printf.sprintf "__as_urlParse(%s)" (arg 0 a));
  b "hpm_json_object_len"    (fun a -> Printf.sprintf "__as_hpmJsonObjectLen(%s)" (arg 0 a));
  b "hpm_json_object_key"    (fun a -> Printf.sprintf "__as_hpmJsonObjectKey(%s, %s)" (arg 0 a) (arg 1 a));
  b "hpm_json_array_len"     (fun a -> Printf.sprintf "__as_hpmJsonArrayLen(%s)" (arg 0 a));
  b "hpm_json_array_get"     (fun a -> Printf.sprintf "__as_hpmJsonArrayGet(%s, %s)" (arg 0 a) (arg 1 a));
  b "hpm_json_escape_string" (fun a -> Printf.sprintf "__as_hpmJsonEscapeString(%s)" (arg 0 a));
  (* ---- Sqlite (db-theory #1a / stdlib/Sqlite.affine): SQL via host adapter ---- *)
  b "db_open"      (fun a -> Printf.sprintf "__as_dbOpen(%s)" (arg 0 a));
  b "db_close"     (fun a -> Printf.sprintf "__as_dbClose(%s)" (arg 0 a));
  b "db_execute"   (fun a -> Printf.sprintf "__as_dbExecute(%s, %s)" (arg 0 a) (arg 1 a));
  b "db_query"     (fun a -> Printf.sprintf "__as_dbQuery(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_query_one" (fun a -> Printf.sprintf "__as_dbQueryOne(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_query_int" (fun a -> Printf.sprintf "__as_dbQueryInt(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  (* ---- Sqlite prepared statements (db-theory #1b) ---- *)
  b "db_prepare"     (fun a -> Printf.sprintf "__as_dbPrepare(%s, %s)" (arg 0 a) (arg 1 a));
  b "db_bind_int"    (fun a -> Printf.sprintf "__as_dbBindInt(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_bind_text"   (fun a -> Printf.sprintf "__as_dbBindText(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_bind_null"   (fun a -> Printf.sprintf "__as_dbBindNull(%s, %s)" (arg 0 a) (arg 1 a));
  b "db_step"        (fun a -> Printf.sprintf "__as_dbStep(%s)" (arg 0 a));
  b "db_column_count" (fun a -> Printf.sprintf "__as_dbColumnCount(%s)" (arg 0 a));
  b "db_column_int"  (fun a -> Printf.sprintf "__as_dbColumnInt(%s, %s)" (arg 0 a) (arg 1 a));
  b "db_column_text" (fun a -> Printf.sprintf "__as_dbColumnText(%s, %s)" (arg 0 a) (arg 1 a));
  b "db_reset"       (fun a -> Printf.sprintf "__as_dbReset(%s)" (arg 0 a));
  b "db_finalize"    (fun a -> Printf.sprintf "__as_dbFinalize(%s)" (arg 0 a));
  (* ---- Sqlite schema/bulk/error inspection (db-theory #1c) ---- *)
  b "db_schema_tables"  (fun a -> Printf.sprintf "__as_dbSchemaTables(%s)" (arg 0 a));
  b "db_schema_columns" (fun a -> Printf.sprintf "__as_dbSchemaColumns(%s, %s)" (arg 0 a) (arg 1 a));
  b "db_table_exists"   (fun a -> Printf.sprintf "__as_dbTableExists(%s, %s)" (arg 0 a) (arg 1 a));
  b "db_import_csv"     (fun a -> Printf.sprintf "__as_dbImportCsv(%s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  b "db_export_csv"     (fun a -> Printf.sprintf "__as_dbExportCsv(%s, %s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a) (arg 3 a));
  b "db_last_error"     (fun a -> Printf.sprintf "__as_dbLastError(%s)" (arg 0 a));
  (* ---- Sqlite transactions (db-theory #2 / stdlib/Transaction.affine) ---- *)
  b "tx_begin"        (fun a -> Printf.sprintf "__as_txBegin(%s)" (arg 0 a));
  b "tx_commit"       (fun a -> Printf.sprintf "__as_txCommit(%s)" (arg 0 a));
  b "tx_rollback"     (fun a -> Printf.sprintf "__as_txRollback(%s)" (arg 0 a));
  b "tx_savepoint"    (fun a -> Printf.sprintf "__as_txSavepoint(%s, %s)" (arg 0 a) (arg 1 a));
  b "tx_release"      (fun a -> Printf.sprintf "__as_txRelease(%s, %s)" (arg 0 a) (arg 1 a));
  b "tx_rollback_to"  (fun a -> Printf.sprintf "__as_txRollbackTo(%s, %s)" (arg 0 a) (arg 1 a));
  b "tx_db"           (fun a -> Printf.sprintf "__as_txDb(%s)" (arg 0 a));
  b "tx_is_live"      (fun a -> Printf.sprintf "__as_txIsLive(%s)" (arg 0 a));
  (* ---- Sqlite aggregation (db-theory #3 / stdlib/Aggregate.affine) ---- *)
  b "db_count"        (fun a -> Printf.sprintf "__as_dbCount(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_sum"          (fun a -> Printf.sprintf "__as_dbSum(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_min_int"      (fun a -> Printf.sprintf "__as_dbMinInt(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_max_int"      (fun a -> Printf.sprintf "__as_dbMaxInt(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_avg"          (fun a -> Printf.sprintf "__as_dbAvg(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_group_by"     (fun a -> Printf.sprintf "__as_dbGroupBy(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a));
  b "db_group_count"  (fun a -> Printf.sprintf "__as_dbGroupCount(%s, %s, %s)" (arg 0 a) (arg 1 a) (arg 2 a))

(* ============================================================================
   Identifier sanitisation (JS reserved words -> trailing underscore)
   ============================================================================ *)

(* Real ECMAScript reserved words + strict-mode (ES modules are strict)
   future-reserved words + restricted names. Deliberately excludes the
   Java-ism primitives ([double], [int], [boolean], [byte], [char],
   [float], [long], [short], [abstract], [final], [native], ...) that
   {!Js_codegen} carries: those are valid JS identifiers, and mangling
   them would silently corrupt a consumer's required ESM export surface
   (issue #122 requires the *exact* surface, e.g. ubicity). *)
let js_reserved = [
  "arguments"; "await"; "break"; "case"; "catch"; "class"; "const";
  "continue"; "debugger"; "default"; "delete"; "do"; "else"; "enum";
  "eval"; "export"; "extends"; "false"; "finally"; "for"; "function";
  "if"; "implements"; "import"; "in"; "instanceof"; "interface"; "let";
  "new"; "null"; "package"; "private"; "protected"; "public"; "return";
  "static"; "super"; "switch"; "this"; "throw"; "true"; "try"; "typeof";
  "var"; "void"; "while"; "with"; "yield";
]

let mangle (name : string) : string =
  if List.mem name js_reserved then name ^ "_" else name


(* ============================================================================
   Top-level name uniqueness (#801)

   An ES module may declare a top-level name once.  Import flattening gives
   every module's declarations distinct names, and {!mangle} is not
   injective (`class` and a user's `class_` both emit `class_`), so this is
   the last check before the text exists: a second binding of a name is a
   compile error, never a module where one binding silently replaces another
   (#801) or fails only when it is loaded.  An enum constructor emitted twice
   with the same text (two enums of one program each with a nullary `Red`)
   is the same runtime value, a `{ tag }` object or factory, so it is emitted
   once.
   ============================================================================ *)

(** Reserve the top-level JS name [name].  [signature] is [""] for a
    binding that must be unique (a function, constant or class), or the
    binding's text for one that may be shared when identical (an enum
    constructor).  Returns [false] when an identical shared binding has
    already been emitted, so the caller emits nothing.
    @raise Failure on any other second binding of [name]. *)
let claim_top ctx (name : string) (signature : string) : bool =
  match Hashtbl.find_opt ctx.top_names name with
  | None -> Hashtbl.replace ctx.top_names name signature; true
  | Some s when s <> "" && s = signature -> false
  | Some _ ->
    failwith
      (Printf.sprintf
         "two different top-level bindings would both be emitted as `%s`; \
          refusing to emit a module in which one replaces the other (#801)"
         name)

(** The name a column-0 line of emitted runtime text declares at top
    level ([const x], [let x], [function x], [class x], optionally
    [export]ed or [async]), if any. *)
let top_binding_name (line : string) : string option =
  let strip p s =
    if String.starts_with ~prefix:p s then
      Some (String.sub s (String.length p) (String.length s - String.length p))
    else None
  in
  let s = Option.value (strip "export " line) ~default:line in
  let s = Option.value (strip "async " s) ~default:s in
  List.find_map (fun kw -> strip (kw ^ " ") s)
    [ "const"; "let"; "var"; "function"; "class" ]
  |> Fun.flip Option.bind (fun r ->
      let is_id c =
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || c = '_' || c = '$'
      in
      let n = ref 0 in
      while !n < String.length r && is_id r.[!n] do incr n done;
      if !n = 0 then None else Some (String.sub r 0 !n))

(** Reserve every top-level name the runtime text [js] declares. *)
(** A variant named like a runtime-preamble constructor ([Some]/[Ok]/[Err]
    of one field, [None] of none) is that constructor: the preamble's
    binding builds the same [{ tag, value }] value, and references to the
    name are lowered to it, so the variant is not emitted again (this is how
    a program declaring its own [Option]/[Result], such as
    stdlib/prelude.affine, compiles).  One of another arity would silently
    become the preamble's factory (a nullary [Choice::Some] evaluating to a
    function), so it is refused (#801).  Returns [true] when the variant is
    the preamble's. *)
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

let claim_runtime ctx (js : string) : unit =
  List.iter (fun line ->
      Option.iter (fun n -> Hashtbl.replace ctx.top_names n "")
        (top_binding_name line))
    (String.split_on_char '\n' js)

(* Resolve a variable reference, honouring the active [self] rename. *)
let resolve_var ctx (name : string) : string =
  match ctx.self_name with
  | Some s when s = name -> "this"
  | _ ->
      (match Hashtbl.find_opt ctx.renames name with
       | Some js -> js
       | None -> mangle name)

(* ============================================================================
   Integer-operand inference for division (issue #478)

   The Deno-ESM backend is type-erased, but JS `/` is floating-point, so a
   naive `OpDiv -> "/"` turns `255 / 16` into `15.9375`. We lower an
   `Int / Int` to `Math.trunc(a / b)` (truncate-toward-zero, matching the
   interpreter's OCaml `/` and wasm's `i32.div_s`) and leave every other
   `/` as plain float division. The classifier below is deliberately
   conservative: it reports [true] only when an operand is *provably* an
   integer, so a value of unknown type keeps `/` and float division is
   never silently truncated.
   ============================================================================ *)

(* [Int] head of a (possibly ref/own/mut) type expression. Only the
   nominal [Int] constructor counts; type variables / applications do not. *)
let rec type_head_is_int : type_expr -> bool = function
  | TyCon id -> id.name = "Int"
  | TyOwn t | TyRef (_, t) | TyMut (_, t) -> type_head_is_int t
  | _ -> false

(* Is [t] a function type whose result has an [Int] head (`fn(A) -> Int`)?
   Classifies calls to a callable local by its own declared type. *)
let rec type_returns_int : type_expr -> bool = function
  | TyArrow (_, _, ret, _) -> type_head_is_int ret
  | TyOwn t | TyRef (_, t) | TyMut (_, t) -> type_returns_int t
  | _ -> false

(* Is [t] an [Array<Int>] (surface `[Int]`, which the parser desugars to
   `Array[Int]`)? Used to seed for-loop variables and recognise indexed
   element reads as integers (#478). *)
let rec type_is_int_array : type_expr -> bool = function
  | TyApp (id, [ TyArg elem ]) -> id.name = "Array" && type_head_is_int elem
  | TyOwn t | TyRef (_, t) | TyMut (_, t) -> type_is_int_array t
  | _ -> false

(* Simple-variable pattern name, if [pat] binds exactly one name. *)
let pat_var_name : pattern -> string option = function
  | (PatVar id | PatBind (_, id)) -> Some id.name
  | _ -> None

(* Builtins whose return type is unambiguously [Int]. Calls to these count
   as integer operands. (Excludes e.g. [parse_int], which is Option<Int>.) *)
let bun_builtins :
  (string, string list -> string) Hashtbl.t = Hashtbl.copy deno_builtins

let () =
  let b name f = Hashtbl.replace bun_builtins name f in
  let arg n a = List.nth a n in
  b "writeTextFile"
    (fun a -> Printf.sprintf "(__as_fs().writeFileSync(%s, %s, \"utf8\"), 0)"
        (arg 0 a) (arg 1 a));
  b "readTextFile"
    (fun a -> Printf.sprintf "__as_fs().readFileSync(%s, \"utf8\")" (arg 0 a));
  b "readFileBytes"
    (fun a -> Printf.sprintf "new Uint8Array(__as_fs().readFileSync(%s))" (arg 0 a));
  b "removePath"
    (fun a -> Printf.sprintf "(__as_fs().rmSync(%s), 0)" (arg 0 a));
  b "mkdirRecursive"
    (fun a -> Printf.sprintf "(__as_fs().mkdirSync(%s, { recursive: true }), 0)"
        (arg 0 a));
  b "statSize"
    (fun a -> Printf.sprintf "__as_fs().statSync(%s).size" (arg 0 a));
  b "statIsFile"
    (fun a -> Printf.sprintf "__as_fs().statSync(%s).isFile()" (arg 0 a));
  b "statIsDirectory"
    (fun a -> Printf.sprintf "__as_fs().statSync(%s).isDirectory()" (arg 0 a));
  (* Total existence test: false for a missing path, never a throw. The stat
     predicates above keep their ENOENT contract (host_profile pins it); this
     is the check to make before them (added for kyX). *)
  b "pathExists"
    (fun a -> Printf.sprintf "__as_fs().existsSync(%s)" (arg 0 a));
  (* Total write and rename: true on success, false on any host error
     (permission, missing directory, disk full), never a throw. They let a
     program stage outputs and publish them all or none (added for kyX). *)
  b "tryWriteTextFile"
    (fun a -> Printf.sprintf "((p, c) => { try { __as_fs().writeFileSync(p, c, \"utf8\"); return true; } catch (_e) { return false; } })(%s, %s)" (arg 0 a) (arg 1 a));
  b "tryRenamePath"
    (fun a -> Printf.sprintf "((f, t) => { try { __as_fs().renameSync(f, t); return true; } catch (_e) { return false; } })(%s, %s)" (arg 0 a) (arg 1 a));
  b "args" (fun _ -> "(globalThis.process?.argv?.slice(2) ?? [])");
  b "exit"
    (fun a -> Printf.sprintf "__as_process().exit(%s)" (arg 0 a));
  b "bun_env_get"
    (fun a ->
      Printf.sprintf
        "((__v) => __v === undefined ? None : Some(__v))(__as_process().env[%s])"
        (arg 0 a));
  b "bun_run"
    (fun a ->
      Printf.sprintf
        "(__as_childProcess().spawnSync(%s, %s, { stdio: \"inherit\" }).status ?? 1)"
        (arg 0 a) (arg 1 a));
  (* Captured run: stdin closed, stdout/stderr piped as UTF-8. [cwd] is an
     AffineScript Option ({ tag, value }). A host spawn error (ENOENT,
     ENOBUFS) has no status, so it maps to 1 with its message on stderr. Bun
     also THROWS synchronously for an invalid argument (e.g. an empty command,
     ERR_INVALID_ARG_VALUE); that is caught and mapped the same way so the
     function never throws. *)
  b "bun_run_capture"
    (fun a ->
      Printf.sprintf
        "((__go) => { try { const __r = __go(); \
         return { status: __r.status ?? 1, stdout: __r.stdout ?? \"\", \
         stderr: (__r.stderr ?? \"\") + (__r.error ? String(__r.error.message) : \"\") }; } \
         catch (__e) { return { status: 1, stdout: \"\", stderr: String(__e?.message ?? __e) }; } })\
         (() => __as_childProcess().spawnSync(%s, %s, { encoding: \"utf8\", \
         stdio: [\"ignore\", \"pipe\", \"pipe\"], \
         cwd: ((__c) => __c.tag === \"Some\" ? __c.value : undefined)(%s) }))"
        (arg 0 a) (arg 1 a) (arg 2 a));
  b "bun_stdin_text"
    (fun _ -> "__as_fs().readFileSync(0, \"utf8\")");
  b "bun_stdout_write"
    (fun a -> Printf.sprintf "(__as_process().stdout.write(String(%s)), 0)" (arg 0 a));
  b "bun_stderr_write"
    (fun a -> Printf.sprintf "(__as_process().stderr.write(String(%s)), 0)" (arg 0 a));
  b "bun_exit"
    (fun a -> Printf.sprintf "__as_process().exit(%s)" (arg 0 a));
  (* File / argv surface for file-rewriting CLIs: `bun_`-named aliases of the
     lowerings registered above, so no JS is duplicated. *)
  List.iter (fun (alias, target) ->
      Hashtbl.replace bun_builtins alias (Hashtbl.find bun_builtins target))
    [ "bun_read_text_file", "readTextFile";
      "bun_write_text_file", "writeTextFile";
      "bun_try_write_text_file", "tryWriteTextFile";
      "bun_path_exists", "pathExists";
      "bun_args", "args" ]

let builtins_for ctx =
  match ctx.host with Deno -> deno_builtins | Bun -> bun_builtins

let int_returning_builtins =
  [ "len"; "string_find"; "string_char_code_at"; "char_to_int";
    "string_length"; "utf8_byte_length" ]

(* Conservative "is this expression provably an [Int]?" Used only to decide
   whether a `/` should truncate; a [false] is always safe (keeps `/`). *)
let rec expr_is_int ctx (e : expr) : bool =
  match e with
  | ExprLit (LitInt _) -> true
  | ExprLit _ -> false
  | ExprSpan (e, _) -> expr_is_int ctx e
  | ExprVar id -> Hashtbl.mem ctx.int_vars id.name
  (* Integer-closed arithmetic: result is [Int] iff both operands are.
     [OpDiv] is included because the emission below makes `Int / Int`
     truncate, so it too yields an [Int]. *)
  | ExprBinary (a, (OpAdd | OpSub | OpMul | OpDiv | OpMod), b) ->
      expr_is_int ctx a && expr_is_int ctx b
  (* JS bitwise operators coerce to a 32-bit integer regardless of input,
     so the result is always an integer. *)
  | ExprBinary (_, (OpBitAnd | OpBitOr | OpBitXor | OpShl | OpShr), _) -> true
  | ExprUnary (OpNeg, e) -> expr_is_int ctx e
  | ExprUnary (OpBitNot, _) -> true
  | ExprIf { ei_then; ei_else = Some e; _ } ->
      expr_is_int ctx ei_then && expr_is_int ctx e
  | ExprApp (ExprVar id, _) ->
      (* A call to a local binding is not the intrinsic or top-level
         function of the same name (see the intrinsic dispatch in
         {!gen_expr}): it is an [Int] only by its own declared type. *)
      if Hashtbl.mem ctx.locals id.name then
        Hashtbl.mem ctx.int_callables id.name
      else
        Hashtbl.mem ctx.int_fns id.name
        || (not (Hashtbl.mem ctx.local_fns id.name)
            && List.mem id.name int_returning_builtins)
  (* An element read from a provably-[Array<Int>] value is an [Int]
     (covers `xs[i] / 2` where xs: [Int]) — issue #478 finding 2. *)
  | ExprIndex (arr, _) -> expr_is_int_array ctx arr
  | _ -> false

(* Conservative "is this expression provably an [Array<Int>]?" Recognises
   int-array params/locals and array literals whose every element is an
   integer. As with {!expr_is_int}, a [false] is always safe. *)
and expr_is_int_array ctx (e : expr) : bool =
  match e with
  | ExprSpan (e, _) -> expr_is_int_array ctx e
  | ExprVar id -> Hashtbl.mem ctx.int_array_vars id.name
  | ExprArray elems -> elems <> [] && List.for_all (expr_is_int ctx) elems
  | _ -> false

(* Record/forget whether [name] currently holds an [Int], after a binding
   or assignment of [value] to it. Keeps {!ctx.int_vars} in sync as a
   function body is emitted top-to-bottom. *)
let track_int_binding ctx (name : string) (value : expr) : unit =
  if expr_is_int ctx value then Hashtbl.replace ctx.int_vars name ()
  else Hashtbl.remove ctx.int_vars name

(* Fresh temporaries and binder names (`$`-suffixed, so never a source
   identifier) for `let` lowering. *)
let let_tmp_counter = ref 0

(* Does [js] contain [ident] as an identifier token (not a property after
   `.`)? Over-approximates: a string literal or an object key also counts,
   which only costs an unneeded rename. *)
let mentions_ident (js : string) (ident : string) : bool =
  let n = String.length js and m = String.length ident in
  let is_id c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
    || c = '_' || c = '$'
  in
  let rec go i =
    if i + m > n then false
    else if String.sub js i m = ident
         && (i = 0 || (not (is_id js.[i - 1]) && js.[i - 1] <> '.'))
         && (i + m = n || not (is_id js.[i + m]))
    then true
    else go (i + 1)
  in
  m > 0 && go 0

(* The binders of a `let` that must be emitted under a fresh name. A JS
   `const x` is in its temporal dead zone for its whole block, so
   `const x = x + 1` throws when the initializer reads the outer `x`;
   and `function f(x) { const x = ... }` is a SyntaxError. So a binder is
   renamed when its initializer mentions the name, or when it shadows a
   name already bound in this function. `$` cannot occur in a source
   identifier, so a fresh name cannot collide with one. *)
let let_renames ctx (binders : string list) (init_js : string) :
    (string * string) list =
  List.filter_map
    (fun n ->
      if Hashtbl.mem ctx.locals n || mentions_ident init_js (mangle n) then begin
        incr let_tmp_counter;
        Some (n, Printf.sprintf "%s$%d" (mangle n) !let_tmp_counter)
      end else None)
    binders

(* Reset [int_vars] / [int_array_vars] for a new function body and seed
   them from [Int]- and [Array<Int>]-typed params. Returns [ctx] with the
   fresh tables installed. *)
let enter_fn_scope ctx (params : param list) : codegen_ctx =
  let tbl = Hashtbl.create 16 in
  let arr_tbl = Hashtbl.create 16 in
  List.iter
    (fun (p : param) ->
      if type_head_is_int p.p_ty then Hashtbl.replace tbl p.p_name.name ()
      else if type_is_int_array p.p_ty then
        Hashtbl.replace arr_tbl p.p_name.name ())
    params;
  let locals = Hashtbl.create 16 in
  List.iter (fun (p : param) -> Hashtbl.replace locals p.p_name.name ()) params;
  let int_callables = Hashtbl.create 8 in
  List.iter
    (fun (p : param) ->
      if type_returns_int p.p_ty then Hashtbl.replace int_callables p.p_name.name ())
    params;
  { ctx with int_vars = tbl; int_array_vars = arr_tbl; locals; int_callables;
             mut_params =
               List.filter_map
                 (fun (p : param) ->
                   if p.p_ownership = Some Mut then Some p.p_name.name else None)
                 params;
             block_decls = Hashtbl.create 8; renames = Hashtbl.create 8 }

(* Run [f] with [names] bound as locals, then restore the previous bindings,
   so a scoped binder (let body, lambda, match arm, loop) cannot shadow an
   intrinsic outside its scope. *)
let with_locals : 'a. codegen_ctx -> string list -> (unit -> 'a) -> 'a =
  fun ctx names f ->
  let mem t n = Hashtbl.mem t n in
  let had =
    List.map
      (fun n ->
        (n, mem ctx.locals n, mem ctx.int_vars n, mem ctx.int_callables n,
         Hashtbl.find_opt ctx.renames n))
      names
  in
  (* A binder of no declared callable type shadows any [Int]-returning
     callable of the same name. *)
  List.iter
    (fun n ->
      Hashtbl.replace ctx.locals n ();
      Hashtbl.remove ctx.int_callables n;
      (* The binder is emitted under its own name. *)
      Hashtbl.remove ctx.renames n)
    names;
  let set t n b = if b then Hashtbl.replace t n () else Hashtbl.remove t n in
  (* Restore every table the binders could change: an [Int] recorded for a
     binder inside [f] must not reach a same-named outer binding. *)
  let restore () =
    List.iter
      (fun (n, l, i, c, r) ->
        set ctx.locals n l; set ctx.int_vars n i; set ctx.int_callables n c;
        match r with
        | Some js -> Hashtbl.replace ctx.renames n js
        | None -> Hashtbl.remove ctx.renames n)
      had
  in
  match f () with
  | v -> restore (); v
  | exception e -> restore (); raise e

(* Snapshot locals and integer metadata around [f]: statement `let`s
   inside a nested block must not change the enclosing bindings.

   An assignment inside the block to a name the block did not declare
   changes the enclosing variable, so an [Int] classification it gained is
   kept: the variable's type is static, so it holds after the block too
   (`let mut n = match ..; { n = 5; } n / 2` truncates). *)
let with_locals_scope : 'a. codegen_ctx -> (unit -> 'a) -> 'a = fun ctx f ->
  let saved = Hashtbl.copy ctx.locals in
  let saved_ints = Hashtbl.copy ctx.int_vars in
  let saved_callables = Hashtbl.copy ctx.int_callables in
  let saved_decls = Hashtbl.copy ctx.block_decls in
  let saved_renames = Hashtbl.copy ctx.renames in
  Hashtbl.reset ctx.block_decls;
  let refill t src = Hashtbl.reset t; Hashtbl.iter (Hashtbl.replace t) src in
  let restore () =
    let gained =
      Hashtbl.fold
        (fun n () acc ->
          if Hashtbl.mem saved_ints n || Hashtbl.mem ctx.block_decls n then acc
          else n :: acc)
        ctx.int_vars []
    in
    refill ctx.locals saved;
    refill ctx.int_vars saved_ints;
    List.iter (fun n -> Hashtbl.replace ctx.int_vars n ()) gained;
    refill ctx.int_callables saved_callables;
    refill ctx.block_decls saved_decls;
    refill ctx.renames saved_renames
  in
  match f () with
  | v -> restore (); v
  | exception e -> restore (); raise e

(* ============================================================================
   Expression code generation

   Shape adapted from {!Js_codegen}; the divergences are: variable
   resolution goes through {!resolve_var} (for [self] -> [this]); and a
   call whose head is a known [extern fn] lowers via {!deno_builtins}.
   ============================================================================ *)

(* Initializer shapes {!gen_assign_tail} can lower to statements. *)
let rec lowers_to_statements = function
  | ExprSpan (e, _) -> lowers_to_statements e
  | ExprMatch _ | ExprIf _ | ExprBlock _ -> true
  | _ -> false

(** Arity of each builtin, read from its type in the type checker's
    builtin table ([Typecheck.register_builtins]): one source of truth, so
    no arity list is kept here by hand. A builtin used as a value is wrapped
    in an arrow of this many parameters (owner ruling 2026-12-01:
    first-class intrinsics on Bun). *)
let builtin_arity : (string, int) Hashtbl.t Lazy.t = lazy (
  let tctx = Typecheck.create_context (Symbol.create ()) in
  Typecheck.register_builtins tctx;
  let arities = Hashtbl.create 128 in
  let rec arrows = function
    | Types.TArrow (_, _, r, _) -> 1 + arrows r
    | _ -> 0
  in
  Hashtbl.iter (fun name (sc : Types.scheme) ->
      Hashtbl.replace arities name (arrows sc.sc_body))
    tctx.Typecheck.name_types;
  arities)

(* A builtin lowering wrapped as a JS arrow of [arity] parameters, or
   [None] when its lowering awaits: an async wrapper would also need every
   call through the value awaited, which the value's callers do not do. *)
let wrap_builtin_value (lower : string list -> string) (arity : int) : string option =
  let ps = List.init arity (Printf.sprintf "__a%d") in
  let body = lower ps in
  if (try ignore (Str.search_forward (Str.regexp "\\bawait\\b") body 0); true
      with Not_found -> false)
  then None
  else Some (Printf.sprintf "((%s) => %s)" (String.concat ", " ps) body)

(** Render an expression as JavaScript using the names and host in [ctx].
    Lambdas are synchronous arrows; known qualified constructors refer to
    their emitted bindings. Nested statements can update integer tracking.

    @raise Failure for unsupported handlers, resumptions or Bun host calls,
    or when a builtin lowering receives too few arguments. *)
let rec gen_expr ctx (expr : expr) : string =
  match expr with
  | ExprLit lit -> gen_literal lit
  | ExprVar id
    when Hashtbl.mem ctx.externs id.name
         && Hashtbl.mem (builtins_for ctx) id.name
         && not (Hashtbl.mem ctx.local_fns id.name)
         && not (Hashtbl.mem ctx.locals id.name) ->
      (* #818: an extern used as a value has no JS binding of its own name;
         wrap its builtin lowering in an arrow of the declared arity. *)
      (* An await-based lowering keeps the bare name (as before #818): an
         async wrapper also needs awaited calls through the value. *)
      (match wrap_builtin_value (Hashtbl.find (builtins_for ctx) id.name)
               (Hashtbl.find ctx.externs id.name) with
       | Some js -> js
       | None -> resolve_var ctx id.name)
  | ExprVar id
    when Hashtbl.mem (builtins_for ctx) id.name
         && not (Hashtbl.mem ctx.local_fns id.name)
         && not (Hashtbl.mem ctx.locals id.name) ->
      (* A non-extern intrinsic (`len`, `string_sub`, `char_to_string`, ...)
         used as a value. It has no JS binding of its own name, so it used
         to be emitted bare and failed with a ReferenceError when called.
         Wrap its lowering like an extern's (#818), at the arity its type
         gives. *)
      (match Hashtbl.find_opt (Lazy.force builtin_arity) id.name with
       | Some k when k > 0 ->
         (match wrap_builtin_value (Hashtbl.find (builtins_for ctx) id.name) k with
          | Some js -> js
          | None -> resolve_var ctx id.name)
       | _ -> resolve_var ctx id.name)
  | ExprVar name -> resolve_var ctx name.name
  | ExprApp (func, args) ->
      (match unspan func with
       | ExprVar id -> Hashtbl.replace ctx.called id.name ()
       | _ -> ());
      (match func with
       | ExprVar id when Hashtbl.mem ctx.assoc id.name && args <> [] ->
           (* Receiver-first associated call -> method call. *)
           let m = Hashtbl.find ctx.assoc id.name in
           let recv =
             match List.hd args with
             | ExprVar v
               when (match ctx.self_name with Some s -> s = v.name | None -> false) ->
                 "this"
             | other -> "(" ^ gen_expr ctx other ^ ")"
           in
           let rest = List.map (gen_expr ctx) (List.tl args) in
           (* Synthesised methods are all [async]; an associated call is
              an expression sub-term, so await it (valid: it only occurs
              inside the [async] method bodies we emit). *)
           "(await " ^ recv ^ "." ^ m ^ "(" ^ String.concat ", " rest ^ "))"
       | ExprVar id
         when Hashtbl.mem (builtins_for ctx) id.name
              && not (Hashtbl.mem ctx.local_fns id.name)
              && not (Hashtbl.mem ctx.locals id.name) ->
           (* Honest host/runtime intrinsic (FS/JSON/Date/Wasm extern or
              a string/number primitive underpinning stdlib/string.affine).
              Applied to ANY matching call head, not only declared externs,
              so AffineScript-level stdlib compiled here resolves — but a
              same-named user definition shadows it (e.g. a user `len`). *)
           (Hashtbl.find (builtins_for ctx) id.name)
             (List.map (gen_expr ctx) args)
       | ExprVar id
         when Hashtbl.mem ctx.externs id.name
              && not (Hashtbl.mem ctx.locals id.name) ->
           if ctx.host = Bun && String.starts_with ~prefix:"bun_" id.name then
             failwith
               (Printf.sprintf
                  "unsupported Bun host operation `%s`: add an explicit lowering before using it"
                  id.name);
           (* Declared extern with no intrinsic lowering: assume a
              same-named host symbol is in scope. *)
           let arg_strs = List.map (gen_expr ctx) args in
           mangle id.name ^ "(" ^ String.concat ", " arg_strs ^ ")"
       | _ ->
           let arg_strs = List.map (gen_expr ctx) args in
           let call =
             gen_expr ctx func ^ "(" ^ String.concat ", " arg_strs ^ ")" in
           (match func with
            | ExprVar id
              when Hashtbl.mem ctx.async_fns id.name && ctx.in_async ->
                (* Async free fn returns a Promise; await at the call
                   site so `get(u).status` reads the resolved value. *)
                "(await " ^ call ^ ")"
            | _ -> call))
  | ExprBinary (e1, OpConcat, e2) ->
      (* `++` is string- OR array-concat; dispatch on shape at runtime so
         `a ++ b` (string) and `acc ++ [x]` (array) are both correct. *)
      "__as_concat(" ^ gen_expr ctx e1 ^ ", " ^ gen_expr ctx e2 ^ ")"
  | ExprBinary (e1, OpDiv, e2) ->
      (* #478: in a program whose divisions are typed, an unmarked `/` is
         an Int division. It truncates toward zero, as the interpreter's
         OCaml `/` and wasm's `i32.div_s` do; JS `/` alone is Float. *)
      require_typed_div ctx;
      "Math.trunc((" ^ gen_expr ctx e1 ^ ") / (" ^ gen_expr ctx e2 ^ "))"
  | ExprFloatBinary (e1, op, e2) | ExprBinary (e1, op, e2) ->
      let op_str = match op with
        | OpAdd -> "+" | OpSub -> "-" | OpMul -> "*" | OpDiv -> "/"
        | OpMod -> "%" | OpEq -> "===" | OpNe -> "!==" | OpLt -> "<"
        | OpLe -> "<=" | OpGt -> ">" | OpGe -> ">=" | OpAnd -> "&&"
        | OpOr -> "||" | OpBitAnd -> "&" | OpBitOr -> "|" | OpBitXor -> "^"
        | OpShl -> "<<" | OpShr -> ">>" | OpConcat -> "+" (* unreachable *)
      in
      "(" ^ gen_expr ctx e1 ^ " " ^ op_str ^ " " ^ gen_expr ctx e2 ^ ")"
  | ExprUnary (op, e) ->
      (match op with
       | OpNeg    -> "(-" ^ gen_expr ctx e ^ ")"
       | OpNot    -> "(!" ^ gen_expr ctx e ^ ")"
       | OpBitNot -> "(~" ^ gen_expr ctx e ^ ")"
       | OpRef    -> "({ get: () => " ^ gen_expr ctx e ^ ", set: (_) => {} })"
       | OpMutRef ->
           failwith
             "`&mut` reference expressions are not supported on the Bun-ESM \
              backend: a write through the reference would not reach the borrowed \
              place (#848). Use a `mut` parameter on WebAssembly, or run with \
              `--interp` / `-i`."
       | OpDeref  -> "(" ^ gen_expr ctx e ^ ".get())")
  | ExprIf { ei_cond; ei_then; ei_else } ->
      let else_str = match ei_else with
        | Some e -> gen_expr ctx e | None -> "Unit"
      in
      "(" ^ gen_expr ctx ei_cond ^ " ? " ^ gen_expr ctx ei_then ^ " : "
      ^ else_str ^ ")"
  | ExprLet { el_pat; el_value; el_body; el_mut; el_quantity = _; el_ty = _ } ->
      let val_str = gen_expr ctx el_value in
      let binders = pattern_binders el_pat in
      let renames = let_renames ctx binders val_str in
      let pat_str = gen_let_pattern ctx renames el_pat in
      let kw = if el_mut then "let" else "const" in
      (* `let x = v in body` is lexically scoped, so track [x]'s int-ness
         only for [body] and restore afterward — a leaked binding could
         wrongly truncate a same-named outer Float (#478). *)
      let body_str =
        match el_body with
        | Some body ->
            let restore =
              match pat_var_name el_pat with
              | Some n ->
                  let had = Hashtbl.mem ctx.int_vars n in
                  track_int_binding ctx n el_value;
                  fun () ->
                    if had then Hashtbl.replace ctx.int_vars n ()
                    else Hashtbl.remove ctx.int_vars n
              | None -> fun () -> ()
            in
            let b =
              with_locals ctx binders (fun () ->
                List.iter (fun (n, r) -> Hashtbl.replace ctx.renames n r) renames;
                gen_expr ctx body)
            in
            restore ();
            kw ^ " " ^ pat_str ^ " = " ^ val_str ^ "; return " ^ b ^ ";"
        | None -> kw ^ " " ^ pat_str ^ " = " ^ val_str ^ "; return Unit;"
      in
      iife ctx body_str
  | ExprTuple exprs | ExprArray exprs ->
      "[" ^ String.concat ", " (List.map (gen_expr ctx) exprs) ^ "]"
  | ExprIndex (arr, idx) ->
      gen_expr ctx arr ^ "[" ^ gen_expr ctx idx ^ "]"
  | ExprTupleIndex (e, n) ->
      gen_expr ctx e ^ "[" ^ string_of_int n ^ "]"
  | ExprRecord { er_fields; er_spread } ->
      let field_strs = List.map (fun (name, e_opt) ->
        let v = match e_opt with
          | Some e -> gen_expr ctx e
          | None   -> gen_expr ctx (ExprVar name)
        in
        mangle name.name ^ ": " ^ v
      ) er_fields in
      let spread_str = match er_spread with
        | Some e -> "...(" ^ gen_expr ctx e ^ "), " | None -> ""
      in
      "({ " ^ spread_str ^ String.concat ", " field_strs ^ " })"
  | ExprField (record, field) ->
      gen_expr ctx record ^ "." ^ mangle field.name
  | ExprMatch { em_scrutinee; em_arms } ->
      gen_match ctx em_scrutinee em_arms
  | ExprBlock block -> gen_block_expr ctx block
  | ExprReturn (Some e) -> iife ctx ("return " ^ gen_expr ctx e ^ ";")
  | ExprReturn None     -> iife ctx "return Unit;"
  (* #459: break/continue lower to the corresponding JS keywords. The
     wrapping IIFE pattern used for `return` doesn't work here — JS's
     `break`/`continue` only target the nearest enclosing loop and an
     IIFE wraps the keyword in a new function frame. Emit a bare
     statement and rely on the parent block-flatten machinery. *)
  | ExprBreak _    -> iife ctx "break;"
  | ExprContinue _ -> iife ctx "continue;"
  | ExprLambda { elam_params; elam_body; elam_ret_ty = _ } ->
      let ps = List.map (fun (p : param) -> mangle p.p_name.name) elam_params in
      (* A lambda is a plain (non-async) arrow, so its body must not inherit
         the enclosing async context: inside a synthesised (async) method,
         `(x) => (await ...)` is a SyntaxError in browsers — Bun's parser
         happens to accept it, which hid the bug. *)
      let lctx = { ctx with in_async = false } in
      let names = List.map (fun (p : param) -> p.p_name.name) elam_params in
      with_locals lctx names (fun () ->
        (* Typed parameters are classified by their own types, as in
           {!enter_fn_scope}; an untyped or non-Int one shadows an outer
           Int of the same name. *)
        List.iter
          (fun (p : param) ->
            let n = p.p_name.name in
            if type_head_is_int p.p_ty then Hashtbl.replace lctx.int_vars n ()
            else Hashtbl.remove lctx.int_vars n;
            if type_returns_int p.p_ty then Hashtbl.replace lctx.int_callables n ())
          elam_params;
        with_locals_scope lctx (fun () ->
          if lowers_to_statements elam_body && expr_contains_return elam_body then
            (* A `return` in the body returns from the lambda: emit a block
               body so it is not swallowed by an IIFE (see {!gen_match}). *)
            "((" ^ String.concat ", " ps ^ ") => { "
            ^ gen_return_tail lctx elam_body ^ " })"
          else
            "((" ^ String.concat ", " ps ^ ") => "
            ^ gen_expr lctx elam_body ^ ")"))
  | ExprTry { et_body; et_catch; et_finally } ->
      gen_try ctx et_body et_catch et_finally
  | ExprVariant (ty, ctor) ->
      (match ty.name, ctor.name with
       | _, "None" -> "None" | _, "Some" -> "Some"
       | _, "Ok"   -> "Ok"   | _, "Err"  -> "Err"
       | _, name when Hashtbl.mem ctx.ctors name ->
           (* The emitted binding: correct for nullary (`Msg::Inc`) and
              for payload ctors applied as calls (`Msg::SetName(s)`). *)
           mangle name
       | _, name   -> Printf.sprintf "({ tag: %S })" name)
  | ExprSpan (inner, _) -> gen_expr ctx inner
  | ExprRowRestrict (e, _) -> gen_expr ctx e
  | ExprHandle _ ->
      (* Was: silent erasure (body-only, handler arms dropped) — wrong-value
         miscompiles even for effects-free return arms (issue #555).  Fail
         loudly at compile time; `Failure` is converted to `Error` by
         [codegen_deno]'s entry wrapper.  Declared `/ Async` rows are
         unaffected — they lower via `async function` (fd_is_async), not
         via `handle` expressions. *)
      failwith
        "effect handler (handle { ... }) is not supported by the direct ESM \
         backend — handler arms cannot be dispatched (Refs #555); \
         use `--interp` / `-i`"
  | ExprResume _ ->
      failwith
        "`resume` is not supported by the direct ESM backend — only valid \
         inside a `handle` block (Refs #555); use `--interp` / `-i`"
  | ExprUnsafe _ ->
      iife ctx "throw new Error('unsafe op not supported in direct ESM backend');"

and gen_literal (lit : literal) : string =
  match lit with
  | LitInt (n, _)      -> string_of_int n
  | LitFloat (f, _)    ->
      Float_lit.to_source f
  | LitBool (true, _)  -> "true"
  | LitBool (false, _) -> "false"
  | LitString (s, _)   -> Js_codegen.js_string_lit s
  | LitChar (c, _)     -> Js_codegen.js_string_lit (String.make 1 c)
  | LitUnit _          -> "Unit"

and pattern_binder_js ctx (name : string) : string =
  match Hashtbl.find_opt ctx.pat_renames name with
  | Some js -> js
  | None -> mangle name

(* The JS for a `let` pattern whose binders [renames] are declared under
   fresh names. *)
and gen_let_pattern ctx (renames : (string * string) list) (pat : pattern) =
  List.iter (fun (n, js) -> Hashtbl.replace ctx.pat_renames n js) renames;
  let js = gen_pattern ctx pat in
  Hashtbl.reset ctx.pat_renames;
  js

and gen_pattern ctx (pat : pattern) : string =
  match pat with
  | PatWildcard _ -> "_"
  | (PatVar name | PatBind (_, name))   -> pattern_binder_js ctx name.name
  | PatLit _      -> "_"
  | PatTuple pats ->
      "[" ^ String.concat ", " (List.map (gen_pattern ctx) pats) ^ "]"
  | PatRecord (fields, _) ->
      let strs = List.map (fun (n, sub) ->
        match sub with
        | None ->
            (* A punned field binds the field's own name. *)
            (match Hashtbl.find_opt ctx.pat_renames n.name with
             | Some js -> mangle n.name ^ ": " ^ js
             | None -> mangle n.name)
        | Some sub -> mangle n.name ^ ": " ^ gen_pattern ctx sub
      ) fields in
      "{ " ^ String.concat ", " strs ^ " }"
  | PatAs (id, _)  -> pattern_binder_js ctx id.name
  | PatCon (id, _) -> mangle id.name
  | PatOr (p, _)   -> gen_pattern ctx p

and gen_match ctx scrutinee arms =
  (* As an expression the match is an IIFE, so a `return` in an arm would
     leave the IIFE, not the enclosing function, and the function would
     carry on with the returned value as the match's result: silently wrong
     output.  `let` initializers and tail/statement position are lowered to
     statements and handled correctly; any other position (an argument, an
     operand) is refused here rather than miscompiled. *)
  if List.exists (fun arm ->
       expr_contains_return arm.ma_body
       || (match arm.ma_guard with
           | Some g -> expr_contains_return g | None -> false)) arms
  then
    failwith
      "a `return` inside a match arm is not supported when the match is \
       used as a sub-expression (an argument or operand); bind the match \
       to a `let` first";
  let scrutinee_str = gen_expr ctx scrutinee in
  let scrut_var = "__scrut" in
  let rec gen_arms = function
    | [] -> "throw new Error(\"non-exhaustive match\");"
    | arm :: rest ->
        let cond = gen_pattern_test scrut_var arm.ma_pat in
        let bindings = gen_pattern_bindings scrut_var arm.ma_pat in
        (* This arm's binders scope its guard and body only; the arms after
           it are generated outside that scope. *)
        let arm_js = with_locals ctx (pattern_binders arm.ma_pat) @@ fun () ->
        let body = gen_expr ctx arm.ma_body in
          if bindings = "" then
            let guard = match arm.ma_guard with
              | Some g -> " && (" ^ gen_expr ctx g ^ ")" | None -> ""
            in
            "if (" ^ cond ^ guard ^ ") { return " ^ body ^ "; }"
          else if arm.ma_guard = None then
            "if (" ^ cond ^ ") { " ^ bindings ^ " return " ^ body ^ "; }"
          else
            "if (" ^ cond ^ ") { " ^ bindings ^ " if ("
            ^ (match arm.ma_guard with Some g -> gen_expr ctx g | None -> "true")
            ^ ") { return " ^ body ^ "; } }"
        in
        arm_js ^ " " ^ gen_arms rest
  in
  if ctx.in_async then
    "(await (async (" ^ scrut_var ^ ") => { " ^ gen_arms arms ^ " })("
    ^ scrutinee_str ^ "))"
  else
    "((" ^ scrut_var ^ ") => { " ^ gen_arms arms ^ " })(" ^ scrutinee_str ^ ")"

and gen_pattern_test scrut pat =
  match pat with
  | PatWildcard _ | (PatVar _ | PatBind (_, _)) -> "true"
  | PatLit lit -> scrut ^ " === " ^ gen_literal lit
  (* Descend into the sub-patterns. This used to be [PatCon (id, _)], testing
     only the OUTERMOST tag and discarding the arguments -- so [Some(Circle(n))]
     and [Some(Square(n))] emitted the SAME guard, the second arm was
     unreachable, and the first arm's body ran for both. It type-checked; only
     the emitted JavaScript was wrong, which is the worst place for it to be.

     The paths mirror gen_pattern_bindings below, which was already descending
     correctly -- that asymmetry is why the bug was invisible: bindings landed
     on the right values, so the output looked plausible. *)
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
      (* A variable or wildcard sub-pattern tests "true"; dropping those keeps
         the guard readable rather than "tag === X && true && true". *)
      let meaningful = List.filter (fun s -> s <> "true") sub_tests in
      String.concat " && " (tag_test :: meaningful)
  | PatTuple pats ->
      let conds = List.mapi (fun i p ->
        gen_pattern_test (scrut ^ "[" ^ string_of_int i ^ "]") p) pats in
      String.concat " && " (("Array.isArray(" ^ scrut ^ ")") :: conds)
  | PatRecord (fields, _) ->
      let conds = List.map (fun (n, sub) ->
        match sub with
        | None -> "true"
        | Some sub -> gen_pattern_test (scrut ^ "." ^ mangle n.name) sub
      ) fields in
      String.concat " && " conds
  | PatAs (_, p) -> gen_pattern_test scrut p
  | PatOr (p1, p2) ->
      "((" ^ gen_pattern_test scrut p1 ^ ") || ("
      ^ gen_pattern_test scrut p2 ^ "))"

and gen_pattern_bindings scrut pat =
  let buf = Buffer.create 64 in
  let rec walk path = function
    | PatWildcard _ | PatLit _ -> ()
    | (PatVar id | PatBind (_, id)) ->
        Buffer.add_string buf ("const " ^ mangle id.name ^ " = " ^ path ^ "; ")
    | PatTuple pats ->
        List.iteri (fun i p -> walk (path ^ "[" ^ string_of_int i ^ "]") p) pats
    | PatRecord (fields, _) ->
        List.iter (fun (n, sub) ->
          let sub_path = path ^ "." ^ mangle n.name in
          match sub with
          | None -> Buffer.add_string buf
                      ("const " ^ mangle n.name ^ " = " ^ sub_path ^ "; ")
          | Some sub -> walk sub_path sub
        ) fields
    | PatCon (_, args) ->
        (match args with
         | [] -> ()
         | [single] -> walk (path ^ ".value") single
         | many -> List.iteri (fun i p ->
             walk (path ^ ".values[" ^ string_of_int i ^ "]") p) many)
    | PatAs (id, sub) ->
        Buffer.add_string buf ("const " ^ mangle id.name ^ " = " ^ path ^ "; ");
        walk path sub
    | PatOr (p, _) -> walk path p
  in
  walk scrut pat;
  Buffer.contents buf

and gen_block_expr ctx block =
  with_locals_scope ctx @@ fun () ->
  let body = Buffer.create 64 in
  List.iter (fun s ->
    Buffer.add_string body (gen_stmt ctx s);
    Buffer.add_string body " ") block.blk_stmts;
  let result = match block.blk_expr with
    | Some e -> "return " ^ gen_expr ctx e ^ ";"
    | None   -> "return Unit;"
  in
  iife ctx (Buffer.contents body ^ result)

and gen_try ctx body catch finally =
  let body_str = gen_block_expr ctx body in
  let catch_str = match catch with
    | None | Some [] -> "catch (__e) { throw __e; }"
    | Some (arm :: _) ->
        let bind = match arm.ma_pat with
          | (PatVar id | PatBind (_, id)) -> "const " ^ mangle id.name ^ " = __e; "
          | _ -> ""
        in
        "catch (__e) { " ^ bind ^ "return "
        ^ with_locals ctx (pattern_binders arm.ma_pat) (fun () -> gen_expr ctx arm.ma_body)
        ^ "; }"
  in
  let finally_str = match finally with
    | None -> ""
    | Some blk -> " finally { " ^ gen_block_expr ctx blk ^ "; }"
  in
  iife ctx ("try { return " ^ body_str ^ "; } " ^ catch_str ^ finally_str)

(* Unwrap span markers to inspect an expression's real head. *)
and unspan = function
  | ExprSpan (e, _) -> unspan e
  | e -> e

(* Lower an expression in STATEMENT position, where `return` and control
   flow are real JS statements (not IIFE-wrapped — that was the inherited
   js_codegen bug: a statement-position `return e;` became
   `(() => { return e; })();`, discarding the value, so the enclosing
   function returned undefined). [gen_expr] keeps the IIFE form for the
   genuine expression-position cases. *)
and gen_stmt_expr ctx (e : expr) : string =
  match unspan e with
  | ExprReturn (Some e) -> "return " ^ gen_expr ctx e ^ ";"
  | ExprReturn None     -> "return;"
  | ExprBreak _    -> "break;"
  | ExprContinue _ -> "continue;"
  | ExprIf { ei_cond; ei_then; ei_else } ->
      let elseb = match ei_else with
        | Some e -> " else { " ^ gen_branch ctx e ^ " }"
        | None   -> ""
      in
      "if (" ^ gen_expr ctx ei_cond ^ ") { " ^ gen_branch ctx ei_then
      ^ " }" ^ elseb
  (* A source block is a scope: keep its braces, so its declarations do
     not land in the enclosing JS scope. *)
  | ExprBlock blk -> "{ " ^ gen_stmt_seq ctx blk ^ " }"
  | ExprMatch { em_scrutinee; em_arms } ->
      gen_match_stmt ctx em_scrutinee em_arms
  | ExprTry { et_body; et_catch; et_finally } ->
      gen_try_stmt ctx et_body et_catch et_finally
  | other -> gen_expr ctx other ^ ";"

(* An if/try/match branch body: splice a block's statements, else treat
   the expression as a single statement. *)
and gen_branch ctx e =
  match unspan e with
  | ExprBlock blk -> gen_stmt_seq ctx blk
  | other -> gen_stmt_expr ctx other

(* The statements of a block whose braces the caller emits. Its `let`s are
   local to it, so a binder declared inside cannot shadow an intrinsic
   called after it. *)
and gen_stmt_seq ctx blk =
  with_locals_scope ctx @@ fun () ->
  let b = Buffer.create 64 in
  List.iter (fun s ->
    Buffer.add_string b (gen_stmt ctx s);
    Buffer.add_char b ' ') blk.blk_stmts;
  (match blk.blk_expr with
   | Some e -> Buffer.add_string b (gen_stmt_expr ctx e)
   | None   -> ());
  Buffer.contents b

and gen_match_stmt ctx scrut arms =
  let sv = "__scrut" in
  incr let_tmp_counter;
  (* A labelled block, as in {!gen_tail_to}: an arm binds its pattern
     variables before its guard reads them, and an arm whose guard fails
     falls through to the next. A guard used to run in the pattern test,
     before the bindings existed. `$` cannot occur in a source identifier. *)
  let label = Printf.sprintf "$smatch_%d" !let_tmp_counter in
  let arm_js arm =
    let cond = gen_pattern_test sv arm.ma_pat in
    let binds = gen_pattern_bindings sv arm.ma_pat in
    with_locals ctx (pattern_binders arm.ma_pat) (fun () ->
      let guard = Option.map (gen_expr ctx) arm.ma_guard in
      let body = gen_branch ctx arm.ma_body ^ " break " ^ label ^ ";" in
      let guarded = match guard with
        | None -> body
        | Some g -> "if (" ^ g ^ ") { " ^ body ^ " }"
      in
      "if (" ^ cond ^ ") { " ^ binds ^ guarded ^ " }")
  in
  label ^ ": { const " ^ sv ^ " = " ^ gen_expr ctx scrut ^ "; "
  ^ String.concat " " (List.map arm_js arms)
  ^ " throw new Error(\"non-exhaustive match\"); }"

(* Statements that evaluate [e] and hand its value to [sink], which turns a
   JS expression into a statement (`x = v;` or `return v;`).  A `return`
   anywhere along a tail path stays a real function return, which the IIFE
   expression form cannot express.  Used for `let` initializers and for
   function and lambda bodies that contain an early return. *)
and gen_tail_to ctx (sink : string -> string) e =
  match e with
  | ExprSpan (inner, _) -> gen_tail_to ctx sink inner
  | ExprReturn _ -> gen_stmt_expr ctx e
  | ExprBlock blk ->
      (* The block is a JS block scope: its `let`s must not change the
         integer tracking of the code after it (a guard, a later arm). *)
      with_int_scope ctx (fun () ->
        with_locals_scope ctx @@ fun () ->
        let b = Buffer.create 64 in
        List.iter (fun s ->
          Buffer.add_string b (gen_stmt ctx s);
          Buffer.add_char b ' ') blk.blk_stmts;
        (match blk.blk_expr with
         | Some tail -> Buffer.add_string b (gen_tail_to ctx sink tail)
         | None -> Buffer.add_string b (sink "Unit"));
        "{ " ^ Buffer.contents b ^ " }")
  | ExprIf { ei_cond; ei_then; ei_else } ->
      (* The condition is emitted as an expression, where a `return` would
         leave an IIFE instead of the function. *)
      if expr_contains_return ei_cond then
        refuse_return "an `if` condition";
      let elseb = match ei_else with
        | Some el -> gen_tail_to ctx sink el
        | None -> sink "Unit"
      in
      "if (" ^ gen_expr ctx ei_cond ^ ") { " ^ gen_tail_to ctx sink ei_then
      ^ " } else { " ^ elseb ^ " }"
  | ExprMatch { em_scrutinee; em_arms } ->
      if expr_contains_return em_scrutinee then
        refuse_return "a match scrutinee";
      if List.exists (fun arm ->
           match arm.ma_guard with
           | Some g -> expr_contains_return g
           | None -> false) em_arms
      then refuse_return "a match guard";
      incr let_tmp_counter;
      (* `$` cannot occur in an AffineScript identifier, so these names
         cannot collide with, or shadow, a source binding. *)
      let sv = Printf.sprintf "$scrut_%d" !let_tmp_counter in
      let label = Printf.sprintf "$match_%d" !let_tmp_counter in
      (* A labelled block: each arm binds its pattern variables before its
         guard reads them, and an arm whose guard fails falls through to
         the next arm. *)
      let arm_js arm =
        let cond = gen_pattern_test sv arm.ma_pat in
        let binds = gen_pattern_bindings sv arm.ma_pat in
        with_locals ctx (pattern_binders arm.ma_pat) @@ fun () ->
        (* The guard is emitted before the body, against the integer
           tracking the guard actually runs under. *)
        let guard = Option.map (gen_expr ctx) arm.ma_guard in
        let body =
          with_int_scope ctx (fun () -> gen_tail_to ctx sink arm.ma_body)
          ^ " break " ^ label ^ ";"
        in
        let guarded = match guard with
          | None -> body
          | Some g -> "if (" ^ g ^ ") { " ^ body ^ " }"
        in
        "if (" ^ cond ^ ") { " ^ binds ^ guarded ^ " }"
      in
      label ^ ": { const " ^ sv ^ " = " ^ gen_expr ctx em_scrutinee ^ "; "
      ^ String.concat " " (List.map arm_js em_arms)
      ^ " throw new Error(\"non-exhaustive match\"); }"
  | other ->
      (* Any other form is emitted as an expression, where a nested block
         becomes an IIFE and a `return` in it would leave only the IIFE
         (`[{ return 7; 0 }]`). Refuse it rather than drop the return. *)
      if expr_contains_return other then refuse_return "this expression";
      sink (gen_expr ctx other)

(* Run [f] in a nested scope of [ctx]'s integer tracking: bindings it records
   are dropped afterwards, so they cannot leak into the code that follows. *)
and with_int_scope : 'a. codegen_ctx -> (unit -> 'a) -> 'a = fun ctx f ->
  let saved = Hashtbl.copy ctx.int_vars in
  let restore () =
    Hashtbl.reset ctx.int_vars;
    Hashtbl.iter (Hashtbl.replace ctx.int_vars) saved
  in
  match with_locals_scope ctx f with
  | v -> restore (); v
  | exception e -> restore (); raise e

(* Fail loudly where a `return` would otherwise be compiled into an IIFE and
   leave it instead of the enclosing function. *)
and refuse_return what =
  failwith
    ("a `return` inside " ^ what ^ " is not supported by the Bun-ESM \
      backend; bind the value to a `let` first")

and gen_assign_tail ctx target e =
  gen_tail_to ctx (fun v -> target ^ " = " ^ v ^ ";") e

(* A function or lambda body's tail: statements when it holds an early
   return, else the plain `return <expr>;`. *)
and gen_return_tail ctx e =
  if lowers_to_statements e && expr_contains_return e then
    gen_tail_to ctx (fun v -> "return " ^ v ^ ";") e
  else "return " ^ gen_expr ctx e ^ ";"

and gen_try_stmt ctx body catch finally =
  let b = gen_stmt_seq ctx body in
  let c = match catch with
    | None | Some [] -> "catch (__e) { throw __e; }"
    | Some (arm :: _) ->
        let bind = match arm.ma_pat with
          | (PatVar id | PatBind (_, id)) -> "const " ^ mangle id.name ^ " = __e; " | _ -> ""
        in
        "catch (__e) { " ^ bind
        ^ with_locals ctx (pattern_binders arm.ma_pat) (fun () -> gen_branch ctx arm.ma_body)
        ^ " }"
  in
  let f = match finally with
    | None -> "" | Some blk -> " finally { " ^ gen_stmt_seq ctx blk ^ " }"
  in
  "try { " ^ b ^ " } " ^ c ^ f

(** Render a JavaScript statement and update [ctx]'s integer tracking for
    subsequent statements. Loop bodies are processed before their tails so
    integer division uses the bindings available at each point.
    Exceptions from [gen_expr] propagate to the caller. *)
and gen_stmt ctx (stmt : stmt) : string =
  match stmt with
  | StmtLet { sl_pat = PatWildcard _; sl_value; _ } ->
      (* `let _ = X` evaluates X for side effects and drops the value.
         Emitting `const _ = X;` produces a JS SyntaxError on the second
         occurrence in the same scope ("Identifier '_' has already been
         declared"). Drop the binding entirely; the bare expression
         statement keeps the semantics. *)
      if lowers_to_statements sl_value && expr_contains_return sl_value then
        (* As below for named bindings: lower to statements so an early
           `return` leaves the function; the value itself is discarded. *)
        gen_tail_to ctx (fun v -> "void (" ^ v ^ ");") sl_value
      else
        gen_expr ctx sl_value ^ ";"
  | StmtLet { sl_pat; sl_value; sl_mut; sl_quantity = _; sl_ty } ->
      let kw = if sl_mut then "let" else "const" in
      let binders = pattern_binders sl_pat in
      let js =
        if lowers_to_statements sl_value && expr_contains_return sl_value then begin
          (* `let x = match e { A(v) => v, B(err) => return f(err) };`
             As an expression the match is an IIFE, and the arm's `return`
             left the IIFE, not the function: the IIFE's result was then
             bound to `x` and the function carried on.  Lower the
             initializer to statements that assign a temporary, so the
             `return` is a real function return. *)
          incr let_tmp_counter;
          let tmp = Printf.sprintf "$let_tmp_%d" !let_tmp_counter in
          let init = "let " ^ tmp ^ "; " ^ gen_assign_tail ctx tmp sl_value in
          let renames = let_renames ctx binders init in
          let pat = gen_let_pattern ctx renames sl_pat in
          (init ^ " " ^ kw ^ " " ^ pat ^ " = " ^ tmp ^ ";", renames)
        end else begin
          let init = gen_expr ctx sl_value in
          let renames = let_renames ctx binders init in
          let pat = gen_let_pattern ctx renames sl_pat in
          (kw ^ " " ^ pat ^ " = " ^ init ^ ";", renames)
        end
      in
      let js, renames = js in
      (* Track an [Int]-bound name for the rest of this block (#478).
         {!with_locals_scope} restores the enclosing binding on exit. *)
      (match pat_var_name sl_pat with
       | Some n -> track_int_binding ctx n sl_value
       | None -> ());
      (* Bound after its initializer is emitted: `let len = len(s);` still
         calls the intrinsic. Lasts to the end of the enclosing scope. *)
      List.iter
        (fun n ->
          (match List.assoc_opt n renames with
           | Some r -> Hashtbl.replace ctx.renames n r
           | None -> Hashtbl.remove ctx.renames n);
          Hashtbl.replace ctx.locals n ();
          Hashtbl.replace ctx.block_decls n ();
          Hashtbl.remove ctx.int_callables n)
        binders;
      (* `let f: fn(String) -> Int = ...`: calls to [f] are [Int]s. *)
      (match pat_var_name sl_pat, sl_ty with
       | Some n, Some t when type_returns_int t ->
           Hashtbl.replace ctx.int_callables n ()
       | _ -> ());
      js
  | StmtExpr e -> gen_stmt_expr ctx e
  | StmtAssign (lhs, op, rhs) ->
      (match unspan lhs with
       | ExprVar id
         when List.mem id.name ctx.mut_params
              && not (Hashtbl.mem ctx.mut_reassigners ctx.cur_fn) ->
           Hashtbl.replace ctx.mut_reassigners ctx.cur_fn id.name
       | _ -> ());
      (* #478: {!Typecheck.elaborate_division} rewrites every `x /= y` to
         `x = x / y`, so one that is left was never elaborated. *)
      if op = AssignDiv then begin
        require_typed_div ctx;
        failwith "internal: a compound division survived elaboration (#478)"
      end;
      let div_int = false in
      let js =
          let op_str = match op with
            | AssignEq -> "=" | AssignAdd -> "+=" | AssignSub -> "-="
            | AssignMul -> "*=" | AssignDiv -> "/="
          in
          gen_expr ctx lhs ^ " " ^ op_str ^ " " ^ gen_expr ctx rhs ^ ";"
      in
      (* Keep int-tracking current across reassignment of a simple var. *)
      (match lhs, op with
       | ExprVar id, AssignEq -> track_int_binding ctx id.name rhs
       | ExprVar id, AssignDiv ->
           if div_int then Hashtbl.replace ctx.int_vars id.name ()
           else Hashtbl.remove ctx.int_vars id.name
       | ExprVar id, (AssignAdd | AssignSub | AssignMul) ->
           if not (expr_is_int ctx rhs) then
             Hashtbl.remove ctx.int_vars id.name
       | _ -> ());
      js
  | StmtWhile (cond, body) ->
      (* Generate strictly in source order: OCaml evaluates `^` operands
         right to left, which generated the block's tail before its
         statements — so int-tracking (#478) saw the tail's assignments
         before the `let`s they depend on, and `(lo + hi) / 2` lost its
         truncation. *)
      let cond_js = gen_expr ctx cond in
      let stmts_js, tail_js =
        with_locals_scope ctx (fun () ->
          let s = String.concat " " (List.map (gen_stmt ctx) body.blk_stmts) in
          let t = match body.blk_expr with
            | Some e -> " " ^ gen_stmt_expr ctx e | None -> "" in
          (s, t))
      in
      "while (" ^ cond_js ^ ") { " ^ stmts_js ^ tail_js ^ " }"
  | StmtFor (pat, iter, body) ->
      (* The iterable is evaluated in the outer scope, so emit it first. *)
      let iter_str = gen_expr ctx iter in
      let pat_str = gen_pattern ctx pat in
      (* #478: a `for x in xs` over a provably-[Array<Int>] binds [x] to an
         [Int] each iteration, so `x / 2` in the body must truncate. The
         loop variable is loop-scoped, so save/restore its [int_vars] entry
         to avoid leaking onto a same-named outer binding after the loop. *)
      let restore =
        match pat_var_name pat with
        | Some n when expr_is_int_array ctx iter ->
            let had = Hashtbl.mem ctx.int_vars n in
            Hashtbl.replace ctx.int_vars n ();
            fun () ->
              if had then Hashtbl.replace ctx.int_vars n ()
              else Hashtbl.remove ctx.int_vars n
        | _ -> fun () -> ()
      in
      let body_js =
        with_locals ctx (pattern_binders pat) @@ fun () ->
        with_locals_scope ctx @@ fun () ->
        (* Source order (see StmtWhile): statements before the tail. *)
        let stmts_js = String.concat " " (List.map (gen_stmt ctx) body.blk_stmts) in
        let tail_js = match body.blk_expr with
          | Some e -> " " ^ gen_stmt_expr ctx e | None -> "" in
        stmts_js ^ tail_js
      in
      restore ();
      (* In `for (const x of e)`, `e` runs with `x` already in its temporal
         dead zone, so `for f in f()` threw. Evaluate `e` first. *)
      incr let_tmp_counter;
      let it = Printf.sprintf "$iter_%d" !let_tmp_counter in
      "{ const " ^ it ^ " = " ^ iter_str ^ "; for (const " ^ pat_str ^ " of "
      ^ it ^ ") { " ^ body_js ^ " } }"

(* ============================================================================
   Top-level declarations + class emission
   ============================================================================ *)

let visibility_is_public = function
  | Public | PubCrate | PubSuper | PubIn _ -> true
  | Private -> false

(* Render a method/function body (block or expr) into [ctx]. *)
let gen_body ctx (fb : fn_body) : unit =
  match fb with
  | FnExpr e ->
      emit_line ctx (gen_return_tail ctx e)
  | FnBlock block ->
      List.iter (fun s -> emit_line ctx (gen_stmt ctx s)) block.blk_stmts;
      (match block.blk_expr with
       | Some e -> emit_line ctx (gen_return_tail ctx e)
       | None   -> ())
  | FnExtern -> ()

let gen_function ctx (fd : fn_decl) : unit =
  let name = mangle fd.fd_name.name in
  ignore (claim_top ctx name "");
  let params =
    List.map (fun (p : param) -> mangle p.p_name.name) fd.fd_params in
  let is_async = fd_is_async fd in
  let async_kw = if is_async then "async " else "" in
  let kw =
    if visibility_is_public fd.fd_vis
    then "export " ^ async_kw ^ "function"
    else async_kw ^ "function" in
  emit_line ctx
    (Printf.sprintf "%s %s(%s) {" kw name (String.concat ", " params));
  let body_ctx =
    { (enter_fn_scope (increase_indent ctx) fd.fd_params) with cur_fn = fd.fd_name.name } in
  let body_ctx =
    if is_async then { body_ctx with in_async = true } else body_ctx in
  gen_body body_ctx fd.fd_body;
  emit_line ctx "}";
  emit ctx "\n"

(* Head name of a (possibly ref/own/mut/applied) type expression. *)
let rec type_expr_name : type_expr -> string option = function
  | TyCon id | TyVar id -> Some id.name
  | TyApp (id, _)       -> Some id.name
  | TyOwn t | TyRef (_, t) | TyMut (_, t) -> type_expr_name t
  | _ -> None

(* The struct (if any, among [known]) that [fd]'s first parameter is typed
   as — i.e. [fd] is a receiver-first method of that struct. *)
let receiver_struct ~(known : (string, 'a) Hashtbl.t) (fd : fn_decl)
  : (string * string) option =
  match fd.fd_params with
  | p :: _ ->
      (match type_expr_name p.p_ty with
       | Some s when Hashtbl.mem known s -> Some (s, p.p_name.name)
       | _ -> None)
  | [] -> None

(* The struct (if any, among [known]) that [fd] returns — a constructor
   candidate for that struct. *)
let returns_struct ~(known : (string, 'a) Hashtbl.t) (fd : fn_decl)
  : string option =
  match fd.fd_ret_ty with
  | Some t ->
      (match type_expr_name t with
       | Some s when Hashtbl.mem known s -> Some s | _ -> None)
  | None -> None

let ctor_name_hint (n : string) : bool =
  let n = String.lowercase_ascii n in
  List.exists (fun k ->
    let kl = String.length k and nl = String.length n in
    n = k
    || (nl > kl && String.sub n 0 (kl + 1) = k ^ "_")
    || (nl > kl && String.sub n (nl - kl - 1) (kl + 1) = "_" ^ k))
    ["new"; "make"; "create"; "init"; "from"]

(* Emitted method name: strip a leading "<Struct>_" prefix (case-insensitive
   on the struct name) from the source fn name if present. *)
let method_js_name ~(struct_name : string) (fn : string) : string =
  let pfx = struct_name ^ "_" in
  let lc = String.lowercase_ascii in
  if String.length fn > String.length pfx
     && lc (String.sub fn 0 (String.length pfx)) = lc pfx then
    String.sub fn (String.length pfx) (String.length fn - String.length pfx)
  else fn

(* Emit a class method from a receiver-first free function: the receiver
   parameter is dropped from the JS signature and rewritten to [this].
   All methods are emitted [async] — the motivating consumer's surface is
   entirely [async] and callers [await]; [await] on a synchronously
   returned value is valid JS, so this preserves the exact consumer API
   with no async ABI (issue #122 scope; async-extern #103 not required). *)
let gen_method ctx ~(recv_name : string) ~(js_name : string)
    (fd : fn_decl) : unit =
  let rest_params = match fd.fd_params with _ :: t -> t | [] -> [] in
  let params =
    List.map (fun (p : param) -> mangle p.p_name.name) rest_params in
  let ctx_m = { ctx with self_name = Some recv_name; in_async = true } in
  emit_line ctx_m
    (Printf.sprintf "async %s(%s) {" (mangle js_name)
       (String.concat ", " params));
  gen_body
    { (enter_fn_scope (increase_indent ctx_m) fd.fd_params) with cur_fn = fd.fd_name.name }
    fd.fd_body;
  emit_line ctx_m "}";
  emit ctx_m ""

(* Constructor from a free function returning the struct: a returned record
   literal becomes [this.f = e;] assignments. *)
let gen_constructor ctx (fd : fn_decl) : unit =
  let params =
    List.map (fun (p : param) -> mangle p.p_name.name) fd.fd_params in
  emit_line ctx
    (Printf.sprintf "constructor(%s) {" (String.concat ", " params));
  let body_ctx =
    { (enter_fn_scope (increase_indent ctx) fd.fd_params) with cur_fn = fd.fd_name.name } in
  let rec assign_record e =
    match e with
    | ExprSpan (inner, _) -> assign_record inner
    | ExprRecord { er_fields; er_spread = _ } ->
        List.iter (fun (name, e_opt) ->
          let v = match e_opt with
            | Some e -> gen_expr body_ctx e
            | None   -> gen_expr body_ctx (ExprVar name)
          in
          emit_line body_ctx
            (Printf.sprintf "this.%s = %s;" (mangle name.name) v)
        ) er_fields;
        true
    | _ -> false
  in
  let handled =
    match fd.fd_body with
    | FnExpr e -> assign_record e
    | FnBlock { blk_stmts; blk_expr = Some e } ->
        List.iter (fun s -> emit_line body_ctx (gen_stmt body_ctx s)) blk_stmts;
        assign_record e
    | _ -> false
  in
  if not handled then gen_body body_ctx fd.fd_body;
  emit_line ctx "}";
  emit ctx ""

(* Synthesised constructor when the struct has methods but no fn returns
   it: one parameter per field, assigned positionally. *)
let gen_default_constructor ctx (fields : struct_field list) : unit =
  let ps = List.map (fun (sf : struct_field) -> mangle sf.sf_name.name) fields in
  emit_line ctx (Printf.sprintf "constructor(%s) {" (String.concat ", " ps));
  let b = increase_indent ctx in
  List.iter (fun (sf : struct_field) ->
    let f = mangle sf.sf_name.name in
    emit_line b (Printf.sprintf "this.%s = %s;" f f)) fields;
  emit_line ctx "}";
  emit ctx ""

(* Emit `export class Name { ... }`. [ctor] is the constructor fn (or a
   field-wise default is synthesised); [methods] are (recv_name, js_name,
   fn) receiver-first associated functions. *)
let gen_class ctx ~(name : string) ~(fields : struct_field list)
    ~(ctor : fn_decl option)
    ~(methods : (string * string * fn_decl) list) : unit =
  ignore (claim_top ctx name "");
  emit_line ctx (Printf.sprintf "export class %s {" name);
  let cls = increase_indent ctx in
  (match ctor with
   | Some fd -> gen_constructor cls fd
   | None    -> gen_default_constructor cls fields);
  List.iter (fun (recv_name, js_name, fd) ->
    gen_method cls ~recv_name ~js_name fd) methods;
  emit_line ctx "}";
  emit ctx "\n"

let gen_type_decl ctx (td : type_decl) : unit =
  match td.td_body with
  | TyEnum variants ->
      let exp = if visibility_is_public td.td_vis then "export " else "" in
      (* The runtime preamble (see [prelude]) already declares the foundational
         Option/Result constructors Some/None/Ok/Err. Re-emitting them here for
         a program that *declares* `type Option`/`type Result` (e.g.
         stdlib/prelude.affine) redeclared the same `const` and crashed the
         emitted module under node with `SyntaxError: Identifier 'Some' has
         already been declared`. Skip any variant the preamble already provides.
         (The #136 AOT smoke never caught this — it only checks the output is
         non-empty, never runs it.) *)
      List.iter (fun (vd : variant_decl) ->
        if preamble_ctor_shared td vd then ()
        else begin
        let name = mangle vd.vd_name.name in
        let arity = List.length vd.vd_fields in
        let binding =
          if arity = 0 then
            Printf.sprintf "const %s = { tag: \"%s\" };" name vd.vd_name.name
          else if arity = 1 then
            Printf.sprintf "const %s = (value) => ({ tag: \"%s\", value });"
              name vd.vd_name.name
          else
            let ps = List.init arity (fun i -> "v" ^ string_of_int i) in
            Printf.sprintf
              "const %s = (%s) => ({ tag: \"%s\", values: [%s] });"
              name (String.concat ", " ps) vd.vd_name.name
              (String.concat ", " ps)
        in
        (* Two enums' identical constructors are one binding (#801), exported
           when any enum that declares it is public. *)
        let exp =
          if Hashtbl.mem ctx.public_ctors vd.vd_name.name then "export " else exp
        in
        if claim_top ctx name binding then emit_line ctx (exp ^ binding)
        end
      ) variants;
      emit ctx "\n"
  | TyStruct _ | TyAlias _ | TyExtern _ ->
      (* Struct shape surfaces via {!gen_class} when an impl block exists;
         a bare struct/alias/extern type carries no runtime value. *)
      emit_line ctx (Printf.sprintf "// type %s" td.td_name.name)

(** Return a complete JavaScript ES module with the selected host runtime.
    Imports must already be flattened. Enum bindings precede other
    declarations, and synthesised classes supplement the free functions;
    a receiver parameter alone does not make a free function asynchronous.
    If a top-level function is named [main], the module awaits its invocation.
    Emission exceptions, including [Failure] from [gen_expr], propagate;
    [codegen_bun] and [codegen_deno] convert them to [Error] results. *)
(* ---- Runtime pruning ----------------------------------------------------

   The runtime preludes hold every host helper any program might need (DOM,
   Pixi, Sqlite, ...). Emitting all of them made every module carry ~300
   helpers it never calls, among them a `document.body.innerHTML` setter that
   add-on linters rightly flag. [prune_runtime] keeps a helper only if the
   module's own code, or a kept helper, names it.

   The runtime is a sequence of top-level `const` declarations (checked by
   [test/test_runtime_prune.ml]); continuation lines are indented or close a
   bracket, and comment lines attach to the declaration that follows them.
   A helper is reachable when its name occurs as an identifier anywhere in
   the reaching text, comments and strings included, so pruning can only err
   towards keeping. No runtime helper is reached by a computed name. Kept
   helpers stay in their original order, so evaluation order is unchanged. *)

let is_ident_start c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = '$'

let is_ident_char c = is_ident_start c || (c >= '0' && c <= '9')

(** Every identifier-shaped word in [s]. *)
let identifiers (s : string) : string list =
  let n = String.length s in
  let rec go i acc =
    if i >= n then acc
    else if is_ident_start s.[i] && (i = 0 || not (is_ident_char s.[i - 1])) then begin
      let j = ref i in
      while !j < n && is_ident_char s.[!j] do incr j done;
      go !j (String.sub s i (!j - i) :: acc)
    end else go (i + 1) acc
  in
  go 0 []

(** The name a runtime line declares, if it starts a top-level `const`. *)
let declared_name (line : string) : string option =
  let p = "const " in
  let lp = String.length p in
  if String.length line > lp && String.sub line 0 lp = p
     && is_ident_start line.[lp] then begin
    let j = ref lp in
    while !j < String.length line && is_ident_char line.[!j] do incr j done;
    Some (String.sub line lp (!j - lp))
  end else None

let is_comment_or_blank (line : string) : bool =
  let t = String.trim line in
  t = "" || (String.length t >= 2 && String.sub t 0 2 = "//")

(** Split [runtime] into chunks: [(Some name, text)] per declaration (with
    the comment lines before it), and [(None, text)] for lines that belong
    to no declaration, which are always kept. *)
let runtime_chunks (runtime : string) : (string option * string) list =
  let lines = String.split_on_char '\n' runtime in
  let chunks = ref [] in
  let current = ref None in        (* (name, lines rev) of the open declaration *)
  let pending = ref [] in          (* comment lines awaiting a declaration *)
  let close () =
    (match !current with
     | Some (name, ls) -> chunks := (Some name, String.concat "\n" (List.rev ls)) :: !chunks
     | None -> ());
    current := None
  in
  List.iter (fun line ->
    match declared_name line with
    | Some name ->
        close ();
        current := Some (name, line :: !pending);
        pending := []
    | None ->
        if is_comment_or_blank line then pending := line :: !pending
        else begin
          (* A continuation line: comments seen since belong to it too. *)
          match !current with
          | Some (name, ls) -> current := Some (name, line :: (!pending @ ls)); pending := []
          | None -> chunks := (None, String.concat "\n" (List.rev (line :: !pending))) :: !chunks;
                    pending := []
        end) lines;
  close ();
  if !pending <> [] then
    chunks := (None, String.concat "\n" (List.rev !pending)) :: !chunks;
  List.rev !chunks

(** [runtime] without the declarations [body] cannot reach. *)
let prune_runtime (runtime : string) ~(body : string) : string =
  let chunks = runtime_chunks runtime in
  let by_name = Hashtbl.create 512 in
  List.iter (fun (n, text) ->
    match n with Some name -> Hashtbl.replace by_name name text | None -> ()) chunks;
  let kept = Hashtbl.create 512 in
  let rec visit = function
    | [] -> ()
    | id :: rest ->
        if Hashtbl.mem by_name id && not (Hashtbl.mem kept id) then begin
          Hashtbl.replace kept id ();
          visit (identifiers (Hashtbl.find by_name id) @ rest)
        end else visit rest
  in
  visit (identifiers body);
  List.iter (fun (n, text) -> if n = None then visit (identifiers text)) chunks;
  let out = List.filter_map (fun (n, text) ->
      match n with
      | None -> Some text
      | Some name -> if Hashtbl.mem kept name then Some text else None) chunks in
  String.concat "\n" out ^ "\n"

let generate (host : host_profile) (program : program) (symbols : Symbol.t) : string =
  let ctx = { (create_ctx host symbols) with typed_div = program.prog_typed_div } in
  (* Register extern names so calls lower via the builtin table, and
     user-defined top-level names so they shadow host intrinsics. *)
  List.iter (function
    | TopExternFn { ef_name; ef_params; _ } ->
        Hashtbl.replace ctx.externs ef_name.name (List.length ef_params)
    | TopFn fd when fd.fd_body = FnExtern ->
        Hashtbl.replace ctx.externs fd.fd_name.name (List.length fd.fd_params)
    | TopFn fd ->
        Hashtbl.replace ctx.local_fns fd.fd_name.name ();
        if fd_is_async fd then
          Hashtbl.replace ctx.async_fns fd.fd_name.name ();
        (* Record [Int]-returning fns so calls to them count as integer
           operands for the truncating-division lowering (#478). *)
        (match fd.fd_ret_ty with
         | Some t when type_head_is_int t ->
             Hashtbl.replace ctx.int_fns fd.fd_name.name ()
         | _ -> ())
    | TopConst { tc_name; _ } ->
        Hashtbl.replace ctx.local_fns tc_name.name ()
    | TopType { td_body = TyEnum variants; td_vis; _ } ->
        List.iter (fun (vd : variant_decl) ->
          Hashtbl.replace ctx.ctors vd.vd_name.name ();
          if visibility_is_public td_vis then
            Hashtbl.replace ctx.public_ctors vd.vd_name.name ()) variants
    | TopImpl ib ->
        List.iter (function
          | ImplFn fd ->
              Hashtbl.replace ctx.local_fns fd.fd_name.name ();
              (match fd.fd_ret_ty with
               | Some t when type_head_is_int t ->
                   Hashtbl.replace ctx.int_fns fd.fd_name.name ()
               | _ -> ())
          | ImplType _ -> ()) ib.ib_items
    | _ -> ()) program.prog_decls;

  emit_line ctx
    (match host with
     | Deno -> "// Generated by AffineScript compiler (Deno-ESM target, issue #122)"
     | Bun -> "// Generated by AffineScript compiler (Bun-ESM target, issue #734)");
  emit_line ctx "// SPDX-License-Identifier: MPL-2.0";
  (* The runtime is spliced in after the body is generated, pruned to what
     the body reaches (see [prune_runtime]). *)
  let runtime_at = Buffer.length ctx.output in
  let runtime =
    (match host with Deno -> deno_host_prelude | Bun -> bun_host_prelude)
    ^ common_prelude in
  (* Every runtime helper name is claimed, also one pruning later drops, so
     a program binding of a helper's name is refused (#801) whichever helpers
     the body reaches. *)
  claim_runtime ctx runtime;
  (* An extern with no intrinsic lowering is called by its emitted name,
     which must then be the host symbol: when [mangle] escapes it (an extern
     `class` is called as `class_`), reserve that name, so a program binding
     emitted as `class_` is refused (#801) instead of receiving the call. *)
  Hashtbl.iter (fun e _ ->
    let js = mangle e in
    if js <> e && not (Hashtbl.mem (builtins_for ctx) e)
       && not (Hashtbl.mem ctx.local_fns e)
    then ignore (claim_top ctx js ("extern/" ^ e))) ctx.externs;

  (* Collect structs. AffineScript's grammar accepts neither inherent
     [impl Type {}] nor a [self] expression (SELF_KW has no expression
     production — even stdlib/traits.affine fails to parse), so an
     "instance method" is necessarily a free function taking the struct
     as its first parameter. We synthesise `export class` from a struct
     plus its receiver-first / struct-returning free functions. *)
  let structs = Hashtbl.create 16 in
  List.iter (function
    | TopType ({ td_body = TyStruct fields; _ } as td) ->
        Hashtbl.replace structs td.td_name.name fields
    | _ -> ()) program.prog_decls;

  (* methods_of : struct -> (recv_name, js_name, fd) list (decl order)
     ctors_of   : struct -> fd list (struct-returning candidates)
     consumed   : fn names emitted inside a class, not as free functions *)
  let methods_of = Hashtbl.create 16 in
  let ctors_of   = Hashtbl.create 16 in
  let consumed   = Hashtbl.create 32 in
  let push tbl k v =
    Hashtbl.replace tbl k (v :: (try Hashtbl.find tbl k with Not_found -> [])) in
  List.iter (function
    | TopFn fd when fd.fd_body <> FnExtern ->
        (* The synthesised class is an *additional* JS-facing surface
           (`new Point(..)`, `await p.sum_ref()`). Every fn is still
           emitted as a plain synchronous export, and AffineScript-level
           calls go to that free fn — never rewritten to an async method
           call. Struct literals are plain objects, so the old rewrite broke
           chained calls (`acc.update(..)` on a literal has no method) and
           leaked `await` into sync callers (e.g. a TEA `update`). *)
        (match receiver_struct ~known:structs fd with
         | Some (s, rn) ->
             let js = method_js_name ~struct_name:s fd.fd_name.name in
             push methods_of s (rn, js, fd)
         | None ->
             (match returns_struct ~known:structs fd with
              | Some s -> push ctors_of s fd
              | None -> ()))
    | _ -> ()) program.prog_decls;
  let methods_for s =
    List.rev (try Hashtbl.find methods_of s with Not_found -> []) in
  let ctor_for s =
    match (try Hashtbl.find ctors_of s with Not_found -> []) with
    | [] -> None
    | cs ->
        let cs = List.rev cs in
        (match List.find_opt
                 (fun fd -> ctor_name_hint fd.fd_name.name) cs with
         | Some fd -> Some fd
         | None -> Some (List.hd cs))
  in
  let is_class s =
    Hashtbl.mem methods_of s || Hashtbl.mem ctors_of s in

  let emitted_class = Hashtbl.create 16 in
  let emit_class_for s fields =
    if not (Hashtbl.mem emitted_class s) then begin
      gen_class ctx ~name:s ~fields ~ctor:(ctor_for s)
        ~methods:(methods_for s);
      Hashtbl.replace emitted_class s ()
    end
  in
  (* Enum constructor bindings first: a qualified constructor lowers to its
     binding (`Msg::Inc` -> `Inc`), and the checker lets a top-level `const`
     name a variant declared later in the file — emitting in source order
     would read the binding in its temporal dead zone (ReferenceError). *)
  List.iter (function
    | TopType ({ td_body = TyEnum _; _ } as td) -> gen_type_decl ctx td
    | _ -> ()) program.prog_decls;
  List.iter (fun top ->
    match top with
    | TopType { td_body = TyEnum _; _ } -> ()  (* emitted above *)
    | TopFn fd when fd.fd_body <> FnExtern ->
        if not (Hashtbl.mem consumed fd.fd_name.name) then
          gen_function ctx fd
    | TopFn _ -> ()  (* extern-as-fn: lowered at call sites *)
    | TopExternFn _ | TopExternType _ -> ()  (* lowered at call sites *)
    | TopType td ->
        (match td.td_body with
         | TyStruct fields when is_class td.td_name.name ->
             emit_class_for td.td_name.name fields
         | _ -> gen_type_decl ctx td)
    | TopImpl ib ->
        (* Impl methods are emitted as free functions under their own
           names (trait dispatch is not lowered here), so two impls of one
           trait give two bindings of one name: {!gen_function}'s
           {!claim_top} refuses that rather than letting Bun keep the
           last (#801). *)
        List.iter (function
          | ImplFn fd -> gen_function ctx fd
          | ImplType _ -> ()) ib.ib_items
    | TopConst { tc_vis; tc_mut; tc_name; tc_value; _ } ->
        let exp = if visibility_is_public tc_vis then "export " else "" in
        (* #548: `const mut` (tc_mut=true) lowers to JS `let` so the
           binding is mutable; writes are plain assignment statements.
           Plain `const` (tc_mut=false) keeps the existing `const`
           emission and JS-enforces immutability. *)
        let kw = if tc_mut then "let" else "const" in
        ignore (claim_top ctx (mangle tc_name.name) "");
        emit_line ctx
          (Printf.sprintf "%s%s %s = %s;" exp kw (mangle tc_name.name)
             (gen_expr ctx tc_value))
    | TopEffect _ -> emit_line ctx "// effect declaration (erased)"
    | TopTrait _  -> emit_line ctx "// trait declaration (erased)"
  ) program.prog_decls;

  (* If a `main` exists, invoke it (await — it may be async-shaped). *)
  let has_main = List.exists (function
    | TopFn fd -> fd.fd_name.name = "main" | _ -> false)
    program.prog_decls in
  if has_main then emit_line ctx "await main();";
  (* #848: a call to a function that reassigns a `mut` parameter would
     silently lose the write on return; refuse the program by name. *)
  Hashtbl.iter
    (fun fn param ->
      if Hashtbl.mem ctx.called fn then
        failwith
          (Printf.sprintf
             "`%s` assigns to its `mut` parameter `%s`, and the program calls it; \
              the Bun-ESM backend cannot write that back to the caller (a JS \
              parameter is a copy), so the write would be lost (#848). Compile \
              to WebAssembly (`.wasm`), or run with `--interp` / `-i`."
             fn param))
    ctx.mut_reassigners;
  let all = Buffer.contents ctx.output in
  let header = String.sub all 0 runtime_at in
  let body = String.sub all runtime_at (String.length all - runtime_at) in
  header ^ prune_runtime runtime ~body ^ body

(* Deno-ESM host profile is retired; the ESM emitter is Bun-only. The
   name is kept so existing library callers compile. *)
let codegen_deno (program : program) (symbols : Symbol.t)
  : (string, string) result =
  try Ok (generate Bun program symbols)
  with
  | Failure msg -> Error ("Bun-ESM codegen error: " ^ msg)
  | e           -> Error ("Bun-ESM codegen error: " ^ Printexc.to_string e)

let codegen_bun (program : program) (symbols : Symbol.t)
  : (string, string) result =
  try Ok (generate Bun program symbols)
  with
  | Failure msg -> Error ("Bun-ESM codegen error: " ^ msg)
  | e           -> Error ("Bun-ESM codegen error: " ^ Printexc.to_string e)
