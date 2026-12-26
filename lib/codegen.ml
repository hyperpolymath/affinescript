(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2024-2025 hyperpolymath *)

(** WebAssembly code generation from AffineScript AST.

    This module translates type-checked and borrow-checked AffineScript
    programs into WebAssembly modules.
*)

open Ast
open Wasm

(** Ownership kind for typed-wasm schema annotations.
    Maps AffineScript ownership qualifiers to typed-wasm Level 7/10 verification. *)
type ownership_kind =
  | Unrestricted  (** Plain value, no ownership constraint (Wasm i32/f64 etc.) *)
  | Linear        (** TyOwn / own — consumed exactly once (typed-wasm Level 10 linearity) *)
  | SharedBorrow  (** TyRef / ref — read-only aliasing safety (typed-wasm Level 7) *)
  | ExclBorrow    (** TyMut / mut — exclusive mutable aliasing safety (typed-wasm Level 7) *)

(** Code generation context *)
type context = {
  types : func_type list;            (** type section *)
  funcs : func list;                 (** function definitions (cons-accumulated, reversed at emission) *)
  num_funcs : int;                   (** length of [funcs] — O(1) index assignment (issue-draft 07; List.length per fn was O(n²)) *)
  exports : export list;             (** exports *)
  imports : import list;             (** imports *)
  globals : global list;             (** global variables *)
  locals : (string * int) list;      (** local variable name to index map *)
  next_local : int;                  (** next available local index *)
  local_types : (int * value_type) list;
  (** Float wall: local index -> wasm value type, for indices whose value is
      f64 (Float params and Float-bound `let`s). Indices absent here default to
      i32. Drives the typed [f_locals] emission so a float bound to a local is
      declared f64 rather than failing wasm validation. *)
  fn_ret_types : (string * value_type) list;
  (** Float wall: function name -> wasm result value type, so a call site
      `let x = f(...)` can infer whether x is f64. *)
  unit_fns : string list;
  (** Top-level functions, externs and effect operations declared to return
      Unit. A block whose tail is a call to one emits the same code as the
      statement form `f(..);` (#601); see [expr_is_unit]. *)
  user_fns : string list;
  (** #836: top-level names the program itself *defines*: a [TopFn] with a
      body or a [TopConst], here or imported from another module. An
      `extern fn` (a declaration without a body) is deliberately absent:
      several intrinsic arms of [gen_expr] are the lowering of such a
      declaration. See [user_binds]. *)
  loop_depth : int;                  (** current loop nesting depth *)
  func_indices : (string * int) list;
  (** Top-level name environment shared by functions and constants.
      - [k >= 0]: Wasm function index (imports + defined functions).
                  Populated by both [TopFn] (defined function) and
                  [TopFn _ with fd_body = FnExtern] (host-supplied import).
      - [k < 0]:  Constant (global): actual global index is [-(k+1)].
                  Populated by [TopConst].
      Entries are inserted in source declaration order by [gen_decl]. *)
  lambda_funcs : func list;          (** lifted lambda functions *)
  next_lambda_id : int;              (** next lambda function ID *)
  heap_ptr : int option;             (** global index for heap pointer, if initialized *)
  field_layouts : (string * (string * int) list) list;  (** variable name -> [(field, offset)] *)
  struct_layouts : (string * (string * int) list) list;
  (** Struct type name -> [(field, offset)]. Registered from TopType(TyStruct)
      at decl time so function-parameter and call-result field accesses can
      recover the field layout by type, not by let-binding shape. *)
  fn_param_structs : (string * string option list) list;
  (** #817: function name -> the struct type of each parameter (if any), so a
      record literal passed directly as an argument takes that layout. *)
  ret_layout : (string * int) list option;
  (** #817: the current function's return-struct layout, for `return #{..}`
      and a record literal in tail position. *)
  fn_ret_structs : (string * string) list;
  (** Function name -> struct type name it returns (if any). Lets a
      `let s = make()` call site register s's field layout in field_layouts
      when the callee's return type is a known struct. *)
  variant_tags : (string * int) list;  (** constructor name -> tag (int) *)
  string_data : (string * int) list; (** string content -> memory offset *)
  next_string_offset : int;          (** next available offset for string data *)
  datas : data list;                 (** data segments *)
  ownership_annots : (int * ownership_kind list * ownership_kind) list;
  (** Collected ownership annotations: (func_index, param_kinds, return_kind).
      Emitted as the [typedwasm.ownership] Wasm custom section for typed-wasm
      Level 7/10 verification. Kind encoding: 0=Unrestricted, 1=Linear, 2=SharedBorrow, 3=ExclBorrow. *)
  wasi_func_indices : (string * int) list;
  (** ADR-015 S4 (#180): WASI preview1 import name → wasm func index.
      Populated at module-assembly time from the optional-imports
      pre-scan. `fd_write` is always present at 0; other entries
      (`clock_time_get`, `environ_sizes_get`, `args_sizes_get`, …) are
      added on-demand in a canonical order, with indices computed by
      position. WASI builtin special-cases look up their own import
      index by name from this map. *)
  global_inits : (int * instr list * value_type list * bool) list;
  (** #561: module-level consts whose initialiser is not a wasm constant
      expression (a call, a string build, a read of another const):
      (global index, init code, the init code's local types, declared
      `mut`). The global is declared zero-initialised and mutable, and a
      start function runs each init in declaration order at instantiation.
      Most recent first. *)
  mut_outs : (string * (int * int) list) list;
  (** #848: a function with `mut` parameters (a mutable borrow of the
      caller's place) -> [(parameter position, global index)]. The callee
      stores each such parameter's final value in its global at every exit,
      and a direct caller copies it back into the place it passed. *)
  mut_param_imports : string list;
  (** #848: imported functions with a `mut` parameter. Their write-back
      global lives in the other module, so a call cannot copy it back. *)
}

(** Code generation error *)
type codegen_error =
  | UnsupportedFeature of string
  | UnboundVariable of string
  | TypeMismatch of string
[@@deriving show]

type 'a result = ('a, codegen_error) Result.t

(** Result bind operator *)
let ( let* ) = Result.bind

(* issue-draft 05 / task #8 — Float-through-heap guard.
   The core-wasm backend stores every heap cell (array element, tuple element,
   record field) as a uniform 4-byte i32 slot. A Float is f64 (8 bytes), so any
   Float that transits the heap is mismodeled: invalid wasm on load, silent
   32-of-64-bit truncation on store. Until the type-directed heap layout lands
   (task #8) we reject such a value loudly rather than emit corrupt bytes.
   Scalar Float (which stays in an f64 local) is unaffected — only Float *inside
   an aggregate*. The interpreter (-i), the Julia backend (-julia), and the GPU
   kernel backends (WGSL/CUDA/Metal/OpenCL) all lower f64 aggregates correctly. *)
let rec ty_strip_own (te : type_expr) : type_expr =
  match te with TyOwn t | TyRef (_, t) | TyMut (_, t) -> ty_strip_own t | t -> t

let rec ty_mentions_float (te : type_expr) : bool =
  match ty_strip_own te with
  | TyCon id -> id.name = "Float"
  | TyApp (_, args) -> List.exists (function TyArg t -> ty_mentions_float t) args
  | TyTuple ts -> List.exists ty_mentions_float ts
  | TyRecord (fields, _) ->
      List.exists (fun (rf : row_field) -> ty_mentions_float rf.rf_ty) fields
  | _ -> false

let rec ty_float_in_heap (te : type_expr) : bool =
  match ty_strip_own te with
  | TyApp (id, args) when id.name = "Array" ->
      (* Array[Float] is handled: the Float heap wall lowers the literal to
         [ExprFloatArray] (8-byte f64 cells) and each `Float`-yielding index to
         [ExprFloatIndex]. Only flag arrays whose ELEMENT is itself a still-
         unhandled float aggregate (e.g. Array of Float records); Array[Float],
         nested Array[Array[Float]], and Array[(Float,Float)] are fine. *)
      List.exists (function TyArg t -> ty_float_in_heap t) args
  | TyTuple _ ->
      (* Tuples are fully handled: a float-bearing tuple uses uniform 8-byte
         cells (ExprCellTuple/ExprCellTupleIndex), per-cell i32/f64 op, so field
         offsets stay i*8 regardless of the field-type mix. Any unhandled INNER
         aggregate (e.g. a Float record field) loud-fails at its own
         construction site, not here (issue-draft 05). *)
      false
  | TyRecord (fields, rowvar) ->
      (* Closed float-bearing records are handled: sorted-by-name uniform-8 cells
         (ExprCellRecord/ExprCellField). An OPEN record row (has a row variable)
         cannot have its layout fixed, so it still loud-fails. Nested float
         aggregates in fields self-handle at their own sites. *)
      rowvar <> None && List.exists (fun (rf : row_field) -> ty_mentions_float rf.rf_ty) fields
  | _ -> false

let float_in_heap_msg (what : string) : string =
  Printf.sprintf
    "Float inside %s is not supported by the core-wasm backend: its uniform \
     4-byte heap cells truncate f64 (issue-draft 05). Use the interpreter (-i), \
     the Julia backend (-julia), or a GPU kernel backend (e.g. -o foo.wgsl) — \
     all lower f64 aggregates correctly. Type-directed heap layout is task #8."
    what

let guard_no_heap_float (te : type_expr) : unit result =
  if ty_float_in_heap te
  then Error (UnsupportedFeature (float_in_heap_msg "an aggregate (Array/tuple/record)"))
  else Ok ()

let guard_fn_no_heap_float (fd : fn_decl) : unit result =
  let* () =
    List.fold_left
      (fun acc (p : param) -> let* () = acc in guard_no_heap_float p.p_ty)
      (Ok ()) fd.fd_params
  in
  match fd.fd_ret_ty with Some t -> guard_no_heap_float t | None -> Ok ()

(** Count imported functions (for index offsets) *)
let import_func_count (ctx : context) : int =
  List.fold_left (fun acc imp ->
    match imp.i_desc with
    | ImportFunc _ -> acc + 1
    | _ -> acc
  ) 0 ctx.imports

(* ── Linear-memory layout (core-wasm) ──────────────────────────────────

   Every core-wasm module this backend emits uses one linear memory, laid
   out in three disjoint regions:

     [0, scratch_end)               runtime scratch: the WASI iovec /
                                    nwritten words and the int-to-string
                                    buffer that [Wasi_runtime] writes at
                                    fixed low addresses
     [static_data_base, data_end)   static data: every active data
                                    segment (string literals), laid out
                                    contiguously by [gen_literal]
     [heap_base, …)                 heap: the bump allocator behind the
                                    heap-pointer global

   with heap_base = align8 (max scratch_end data_end).

   INVARIANT (no allocation overlaps a static data segment): the heap
   pointer is initialised to heap_base and only ever increases, so every
   heap address is >= data_end. [finalise_memory_layout] computes
   heap_base from the data segments actually emitted, after the whole
   module has been generated, and refuses (compile-time error) a module
   whose segments overlap one another, dip into the scratch region, or
   reach heap_base. There is no `memory.grow` path; heap exhaustion past
   the module's pages is a wasm out-of-bounds trap (loud), never a write
   into the static region.

   Before this, the heap global was initialised to a fixed 1024 while
   literals were laid out from a fixed 2048, so any program that bump-
   allocated more than ~1 KiB overwrote its own string literals (60
   concatenated `println`s printed 21 correct lines, then
   `label_number_22abe`, then trapped). *)

(** End of the fixed-address runtime scratch region. *)
let scratch_end = 1024

(** First address of the static data (string literal) region. *)
let static_data_base = scratch_end

(** Heap alignment, in bytes. 8 keeps f64 boxes and i64 scratch aligned. *)
let heap_align = 8

let wasm_page_size = 65536

let align_up (n : int) (a : int) : int = (n + a - 1) / a * a

(** Computed layout of a module's linear memory. *)
type memory_layout = {
  ml_data_end : int;   (** one past the last byte of any data segment *)
  ml_heap_base : int;  (** initial heap pointer; >= ml_data_end, aligned *)
  ml_min_pages : int;  (** initial memory size, covering [0, heap_base) *)
}

(** Compute the layout from the data segments a module will carry, and
    check the invariant. [Error] means the backend produced an
    overlapping layout: an internal compiler bug, reported loudly rather
    than emitted as a module that corrupts itself. *)
let memory_layout_of_datas (datas : data list) : memory_layout result =
  let segs =
    List.sort compare
      (List.map (fun d -> (d.d_offset, d.d_offset + Bytes.length d.d_data)) datas)
  in
  let rec check_disjoint = function
    | (_, e1) :: (((s2, _) :: _) as rest) ->
      if s2 < e1 then
        Error (UnsupportedFeature (Printf.sprintf
          "internal error (wasm memory layout): data segments overlap at \
           offset %d" s2))
      else check_disjoint rest
    | _ -> Ok ()
  in
  let* () = check_disjoint segs in
  let* () =
    match segs with
    | (s, _) :: _ when s < scratch_end ->
      Error (UnsupportedFeature (Printf.sprintf
        "internal error (wasm memory layout): data segment at offset %d lies \
         in the runtime scratch region [0, %d)" s scratch_end))
    | _ -> Ok ()
  in
  let data_end = List.fold_left (fun acc (_, e) -> max acc e) 0 segs in
  let heap_base = align_up (max scratch_end data_end) heap_align in
  let min_pages = max 1 ((heap_base + wasm_page_size - 1) / wasm_page_size) in
  if heap_base < data_end then
    (* Unreachable by construction; kept as the named, tested check. *)
    Error (UnsupportedFeature (Printf.sprintf
      "internal error (wasm memory layout): heap base %d is below the end of \
       static data %d" heap_base data_end))
  else Ok { ml_data_end = data_end; ml_heap_base = heap_base;
            ml_min_pages = min_pages }

(** Check an emitted module against the layout invariant: the heap
    pointer global (if any) starts at or above the end of every data
    segment, and the initial memory covers all static data. This is the
    check the regression suite runs over compiled fixtures. *)
let check_memory_layout ?heap_global (m : wasm_module) : unit result =
  let* layout = memory_layout_of_datas m.datas in
  let* () =
    match heap_global with
    | None -> Ok ()
    | Some idx ->
      (match List.nth_opt m.globals idx with
       | Some { g_init = [I32Const base]; _ } ->
         let base = Int32.to_int base in
         if base < layout.ml_data_end then
           Error (UnsupportedFeature (Printf.sprintf
             "internal error (wasm memory layout): heap base %d is below the \
              end of static data %d; allocations would overwrite literals"
             base layout.ml_data_end))
         else Ok ()
       | _ ->
         Error (UnsupportedFeature
           "internal error (wasm memory layout): heap pointer global is not \
            an i32 constant"))
  in
  match m.mems with
  | [{ mem_type = { lim_min; _ } }] when lim_min * wasm_page_size < layout.ml_data_end ->
    Error (UnsupportedFeature (Printf.sprintf
      "internal error (wasm memory layout): %d page(s) of memory do not hold \
       static data ending at %d" lim_min layout.ml_data_end))
  | _ -> Ok ()

(** Create initial context *)
let create_context () : context = {
  types = [];
  funcs = [];
  num_funcs = 0;
  exports = [];
  imports = [];
  globals = [];
  locals = [];
  next_local = 0;
  local_types = [];
  fn_ret_types = [];
  unit_fns = [];
  user_fns = [];
  loop_depth = 0;
  func_indices = [];
  lambda_funcs = [];
  next_lambda_id = 0;
  heap_ptr = None;
  field_layouts = [];
  struct_layouts = [];
  fn_param_structs = [];
  ret_layout = None;
  fn_ret_structs = [];
  variant_tags = [];
  string_data = [];
  next_string_offset = static_data_base;  (* literals: see "Linear-memory layout" *)
  datas = [];
  ownership_annots = [];
  wasi_func_indices = [];
  global_inits = [];
  mut_outs = [];
  mut_param_imports = [];
}

(** Extract ownership kind from a parameter declaration.
    Checks p_ownership first; falls back to the shape of p_ty. *)
let ownership_kind_of_param (p : param) : ownership_kind =
  match p.p_ownership with
  | Some Own -> Linear
  | Some Ref -> SharedBorrow
  | Some Mut -> ExclBorrow
  | None ->
    match p.p_ty with
    | TyOwn _ -> Linear
    | TyRef _ -> SharedBorrow
    | TyMut _ -> ExclBorrow
    | _ -> Unrestricted

(** If [ty] names a known struct (through any number of own/ref/mut wrappers),
    return that struct's name. Lets us recover a struct's field layout from
    parameter and return-type annotations so `.field_N` reads use the correct
    offset instead of defaulting to 0. *)
let rec struct_name_of_ty (ty : type_expr) : string option =
  match ty with
  | TyCon id -> Some id.name
  | TyApp (id, _) -> Some id.name
  | TyOwn inner | TyRef (_, inner) | TyMut (_, inner) -> struct_name_of_ty inner
  | _ -> None

(** Extract ownership kind from an optional return type expression *)
let ownership_kind_of_ret (ret : type_expr option) : ownership_kind =
  match ret with
  | Some (TyOwn _) -> Linear
  | Some (TyRef _) -> SharedBorrow
  | Some (TyMut _) -> ExclBorrow
  | _ -> Unrestricted

(** Encode an ownership_kind as a single byte (0–3) *)
let ownership_kind_byte = function
  | Unrestricted -> 0 | Linear -> 1 | SharedBorrow -> 2 | ExclBorrow -> 3

(** Build the payload for the [typedwasm.ownership] Wasm custom section.
    Encoding (all little-endian):
      u32  entry_count
      per entry:
        u32  func_index
        u8   param_count
        u8*  param_kind  (one per param, see kind encoding above)
        u8   return_kind *)
let build_ownership_section (annots : (int * ownership_kind list * ownership_kind) list) : bytes =
  Tw_section.Encode.ownership
    (List.map (fun (func_idx, param_kinds, ret_kind) ->
       (func_idx,
        List.map ownership_kind_byte param_kinds,
        ownership_kind_byte ret_kind))
       annots)

(** Map AffineScript type to WASM value type *)
let type_to_wasm (ty : type_expr) : value_type result =
  match ty with
  | TyCon id when id.name = "Float" -> Ok F64
  | TyCon id when id.name = "Bool" -> Ok I32
  | TyCon id when id.name = "Int" -> Ok I32
  | TyCon id when id.name = "Char" -> Ok I32
  | TyCon id when id.name = "String" -> Ok I32  (* pointer to heap *)
  | TyCon id when id.name = "Nat" -> Ok I32
  | TyCon _ -> Ok I32  (* default for user types — heap pointer *)
  | TyApp _ | TyTuple _ | TyRecord _ | TyArrow _ -> Ok I32
  | _ -> Ok I32  (* conservative default *)

(** Allocate a new local variable *)
let alloc_local (ctx : context) (name : string) : (context * int) =
  let idx = ctx.next_local in
  let locals' = (name, idx) :: ctx.locals in
  (* A new binding shadows any record layout tracked under the same name
     (a module const's, #561); the binder registers its own after this. *)
  let field_layouts =
    List.filter (fun (n, _) -> n <> name) ctx.field_layouts in
  ({ ctx with locals = locals'; next_local = idx + 1; field_layouts }, idx)

(** Look up local variable index *)
let lookup_local (ctx : context) (name : string) : int result =
  match List.assoc_opt name ctx.locals with
  | Some idx -> Ok idx
  | None -> Error (UnboundVariable name)

(** A declared return type that is Unit: omitted, `()` or `Unit`. *)
let rec ret_ty_is_unit : type_expr option -> bool = function
  | None | Some (TyTuple []) -> true
  | Some (TyCon id) -> id.name = "Unit"
  | Some (TyOwn t | TyRef (_, t) | TyMut (_, t)) -> ret_ty_is_unit (Some t)
  | Some _ -> false

(** Names of the program's top-level functions, externs and effect
    operations declared to return Unit (#601). *)
let unit_fn_names (prog : program) : string list =
  List.concat_map
    (function
      | TopFn fd when ret_ty_is_unit fd.fd_ret_ty -> [ fd.fd_name.name ]
      | TopExternFn { ef_name; ef_ret_ty; _ } when ret_ty_is_unit ef_ret_ty ->
          [ ef_name.name ]
      | TopEffect ed ->
          List.filter_map
            (fun (op : effect_op_decl) ->
              if ret_ty_is_unit op.eod_ret_ty then Some op.eod_name.name else None)
            ed.ed_ops
      | _ -> [])
    prog.prog_decls

(** #836: names this module defines with a body ([TopFn] other than
    `extern fn`) or as a constant. Imported definitions are added by
    [gen_imports]. *)
let user_fn_names (prog : program) : string list =
  List.filter_map
    (function
      | TopFn fd when fd.fd_body <> FnExtern -> Some fd.fd_name.name
      | TopConst tc -> Some tc.tc_name.name
      | _ -> None)
    prog.prog_decls

(** #836: does the program itself define [name] — as a function with a body
    or a constant (here or imported), or as a local? The intrinsic arms of
    [gen_expr]'s [ExprApp] dispatch match a callee by spelling; a callee for
    which this holds is the program's own and takes the ordinary call
    instead, as it does on the interpreter and Bun-ESM. A name that is only
    *declared* (`extern fn`, an effect operation) is not user-bound, so the
    WASI lowerings of the stdlib externs keep working. *)
let user_binds (ctx : context) (name : string) : bool =
  List.mem name ctx.user_fns || List.mem_assoc name ctx.locals

(** #836: the callee of a call, if it may be lowered as a compiler
    intrinsic: a bare name the program does not itself bind. Every
    name-matched intrinsic arm dispatches on this, never on the raw callee,
    so an arm added later cannot reintroduce the hijack. *)
let intrinsic_callee (ctx : context) (func_expr : expr) : ident option =
  match func_expr with
  | ExprVar id when not (user_binds ctx id.name) -> Some id
  | _ -> None

(** Is [e] provably Unit-valued? Conservative: a [false] keeps the tail
    value as emitted. A call whose callee name is a local (a closure) is
    not the top-level declaration of that name. *)
let rec expr_is_unit (ctx : context) (e : expr) : bool =
  match e with
  | ExprSpan (e, _) -> expr_is_unit ctx e
  | ExprLit (LitUnit _) -> true
  | ExprApp (ExprVar id, _) ->
      List.mem id.name ctx.unit_fns && not (List.mem_assoc id.name ctx.locals)
  | _ -> false

(** Generate code to bind a pattern to the value on the WASM stack.
    Assumes the RHS value is already on the stack.
    Returns instructions that consume the stack value and bind locals. *)
let rec gen_pattern_bind (ctx : context) (pat : pattern) : (context * instr list) result =
  match pat with
  | (PatVar id | PatBind (_, id)) ->
    let (ctx', idx) = alloc_local ctx id.name in
    Ok (ctx', [LocalSet idx])
  | PatWildcard _ ->
    (* Discard the value *)
    Ok (ctx, [Drop])
  | PatTuple pats ->
    (* Value is a heap pointer to the tuple. Store it in a temp, then
       load each element at its offset and bind the sub-pattern. *)
    let (ctx', tmp_idx) = alloc_local ctx "__tuple_tmp" in
    let n = List.length pats in
    let* (ctx_final, elem_codes) = List.fold_left (fun acc (i, sub_pat) ->
      let* (c, codes) = acc in
      (* Load tuple element: memory[tmp + i*4] *)
      let load_code = [
        LocalGet tmp_idx;
        I32Const (Int32.of_int (i * 4));
        I32Add;
        I32Load (2, 0);
      ] in
      let* (c', bind_code) = gen_pattern_bind c sub_pat in
      Ok (c', codes @ load_code @ bind_code)
    ) (Ok (ctx', [])) (List.mapi (fun i p -> (i, p)) pats) in
    let _ = n in
    Ok (ctx_final, [LocalSet tmp_idx] @ elem_codes)
  | PatAs (id, sub_pat) ->
    (* Bind the whole value to id, then also match sub-pattern *)
    let (ctx', idx) = alloc_local ctx id.name in
    (* Duplicate value: store to local, get it back for sub-pattern *)
    let* (ctx'', sub_code) = gen_pattern_bind ctx' sub_pat in
    Ok (ctx'', [LocalTee idx] @ sub_code)
  | _ ->
    (* Other patterns (literals, constructors, records, or) need runtime
       checking which is complex in WASM. For now, treat as a variable
       bind of the whole value with a generated name. *)
    let (ctx', idx) = alloc_local ctx "__pat_bind" in
    Ok (ctx', [LocalSet idx])

(** Index of [ft] in the module's type section, adding it if absent.
    A [call_indirect] needs its signature in the type section; looking it up
    without adding it returned the *next free* index when the signature had
    not been seen yet (the caller compiled before any function of that type),
    and a later, different type then took that slot — invalid wasm. *)
let intern_type (ctx : context) (ft : func_type) : (context * int) =
  let rec find i = function
    | [] -> ({ ctx with types = ctx.types @ [ft] }, List.length ctx.types)
    | t :: _ when t = ft -> (ctx, i)
    | _ :: rest -> find (i + 1) rest
  in
  find 0 ctx.types

(** Ensure heap pointer global is initialized.
    Returns (context, heap_global_idx). *)
let ensure_heap_ptr (ctx : context) : (context * int) =
  match ctx.heap_ptr with
  | Some idx -> (ctx, idx)
  | None ->
    (* Create the heap pointer global. Its initialiser is a placeholder:
       [finalise_memory_layout] overwrites it with the real heap base
       (the aligned end of the static data region) once every literal
       has been laid out. See "Linear-memory layout". *)
    let idx = List.length ctx.globals in
    let heap_global = {
      g_type = I32;
      g_mutable = true;
      g_init = [I32Const (Int32.of_int static_data_base)];
    } in
    ({ ctx with
       globals = ctx.globals @ [heap_global];
       heap_ptr = Some idx }, idx)

(** Generate code to allocate memory on the heap.
    Returns instructions that leave the allocated address on the stack.
    size_in_bytes: number of bytes to allocate *)
let gen_heap_alloc (ctx : context) (size_in_bytes : int) : (context * instr list) =
  let (ctx', heap_idx) = ensure_heap_ptr ctx in
  (* Get current heap pointer, then increment it *)
  let alloc_code = [
    GlobalGet heap_idx;           (* Get current heap address *)
    GlobalGet heap_idx;           (* Get it again *)
    I32Const (Int32.of_int size_in_bytes);  (* Size to allocate *)
    I32Add;                       (* Calculate new heap pointer *)
    GlobalSet heap_idx;           (* Update heap pointer *)
    (* Stack now has the allocated address *)
  ] in
  (ctx', alloc_code)

(** Find free variables in an expression.
    The walker itself lives in {!Ast} so every pass shares one definition
    instead of keeping a private copy (module inlining needs the same
    answer when it closes over a transitive helper a `use` list never
    names). Re-exported here for the existing call sites. *)
let find_free_vars = Ast.find_free_vars

(** Remove duplicates from list *)
let dedup (lst : string list) : string list =
  List.fold_left (fun acc x ->
    if List.mem x acc then acc else x :: acc
  ) [] lst |> List.rev

(** PHASE-F string-wall slice 8 (guard half). Syntactic recogniser for a
    string-typed operand of `++`. The wasm `OpConcat` handler lowers `++` as
    *list* concatenation (4-byte element stride); applied to a string's
    `[len][utf8]` layout it silently miscompiles (a source string's length
    word leaks in as a payload byte — see proposals/DESIGN-string-concat.adoc).
    Codegen is type-blind, so until the type-directed lowering lands (slice 8
    full fix) this recogniser lets the handler reject the *obvious* string `++`
    cases with a loud error instead of emitting garbage.

    It is a *sound-rejection* heuristic: it only returns true for operands that
    are unambiguously strings — a string literal, a call to a String-returning
    builtin, or a nested string `++`. List `++` operands (arrays / array
    literals / bare variables) are never matched, so genuine list
    concatenation is unaffected. It is deliberately *incomplete*: a pure
    variable-to-variable string `++` (e.g. `a ++ b` with both string-typed
    vars) is not recognised syntactically and still slips through; closing that
    gap needs the type channel and is the slice-8 full fix. *)
let rec is_string_concat_operand (e : expr) : bool =
  match e with
  | ExprLit (LitString _) -> true
  | ExprApp (ExprVar id, _) ->
    (* String-returning builtins (Int/Char-returning ones are excluded). *)
    List.mem id.name
      [ "int_to_string"; "float_to_string"; "to_lowercase"; "to_uppercase";
        "trim"; "string_sub"; "string_slice"; "string_from_char_code"; "show";
        (* #836: the names Typecheck.elab_poly_builtin gives `slice`/`show`. *)
        "__builtin:string_slice"; "__builtin:int_to_string" ]
  | ExprBinary (a, OpConcat, b) ->
    is_string_concat_operand a || is_string_concat_operand b
  | _ -> false

(** Generate code for a literal *)
let gen_literal (ctx : context) (lit : literal) : (context * instr) result =
  match lit with
  | LitUnit _ -> Ok (ctx, I32Const 0l)  (* Unit represented as 0 *)
  | LitBool (b, _) -> Ok (ctx, I32Const (if b then 1l else 0l))
  | LitInt (n, _) -> Ok (ctx, I32Const (Int32.of_int n))
  | LitFloat (f, _) -> Ok (ctx, F64Const f)
  | LitChar (c, _) -> Ok (ctx, I32Const (Int32.of_int (Char.code c)))
  | LitString (s, _) ->
    (* Check if string already exists *)
    begin match List.assoc_opt s ctx.string_data with
      | Some offset ->
        (* String already in memory, return pointer *)
        Ok (ctx, I32Const (Int32.of_int offset))
      | None ->
        (* Add new string to data section *)
        let offset = ctx.next_string_offset in
        let str_bytes = Bytes.of_string s in
        let str_len = Bytes.length str_bytes in
        (* String layout: [length: i32][...utf8 bytes...] *)
        let len_bytes = Bytes.create 4 in
        Bytes.set_int32_le len_bytes 0 (Int32.of_int str_len);
        let full_data = Bytes.cat len_bytes str_bytes in
        let data_segment = { d_data = full_data; d_offset = offset } in
        let ctx' = {
          ctx with
          string_data = (s, offset) :: ctx.string_data;
          next_string_offset = offset + 4 + str_len;
          datas = data_segment :: ctx.datas;
        } in
        Ok (ctx', I32Const (Int32.of_int offset))
    end

(** Float wall: structurally infer the wasm value type an expression yields,
    AFTER elaboration (Float ops are [ExprFloatBinary]). Used to decide whether
    a `let`-bound local must be declared f64. Conservative — anything not seen
    to be f64 defaults to i32, matching the pre-float-wall world. *)
let rec expr_val_type (ctx : context) (e : expr) : value_type =
  match e with
  | ExprLit (LitFloat _) -> F64
  | ExprFloatBinary (_, (OpAdd | OpSub | OpMul | OpDiv), _) -> F64
  | ExprFloatBinary (_, _, _) -> I32          (* comparisons yield Bool/i32 *)
  | ExprFloatIndex _ -> F64                   (* Float heap wall: a[i] : Float *)
  | ExprCellTupleIndex (_, _, is_f64) -> if is_f64 then F64 else I32  (* t.i cell *)
  | ExprCellField (_, _, is_f64) -> if is_f64 then F64 else I32       (* r.f cell *)
  | ExprUnary (OpNeg, e1) -> expr_val_type ctx e1
  | ExprSpan (e1, _) -> expr_val_type ctx e1
  | ExprVar id ->
    (match lookup_local ctx id.name with
     | Ok idx ->
       (match List.assoc_opt idx ctx.local_types with Some t -> t | None -> I32)
     | Error _ ->
       (* #561: a module-level const is a global of its declared type. *)
       (match List.assoc_opt id.name ctx.func_indices with
        | Some k when k < 0 && -(k + 1) < List.length ctx.globals ->
          (List.nth ctx.globals (-(k + 1))).g_type
        | _ -> I32))
  | ExprApp (ExprVar id, _) when List.mem_assoc id.name ctx.locals ->
    I32  (* a local closure shadows a same-named top-level fn *)
  | ExprApp (ExprVar id, _) ->
    (match List.assoc_opt id.name ctx.fn_ret_types with Some t -> t | None -> I32)
  | ExprIf r -> expr_val_type ctx r.ei_then
  | ExprBlock blk ->
    (match blk.blk_expr with Some e1 -> expr_val_type ctx e1 | None -> I32)
  | ExprLet lb ->
    (match lb.el_body with Some e1 -> expr_val_type ctx e1 | None -> I32)
  | _ -> I32

(* Companion to [guard_no_heap_float] for aggregate *literals*, whose element
   types are not annotated: reject if any element lowers to f64 (issue-draft 05
   / task #8). Conservative — only catches statically-known f64 elements. *)
let guard_no_float_elems (ctx : context) (elems : expr list) (what : string)
    : unit result =
  if List.exists (fun e -> expr_val_type ctx e = F64) elems
  then Error (UnsupportedFeature (float_in_heap_msg ("a " ^ what ^ " literal")))
  else Ok ()

(** Float wall: run-length-encode local value types (in index order) into the
    wasm [local] group list (default i32). *)
let rle_locals (vts : value_type list) : local list =
  List.fold_right (fun vt acc ->
    match acc with
    | { l_count; l_type } :: rest when l_type = vt ->
      { l_count = l_count + 1; l_type = vt } :: rest
    | _ -> { l_count = 1; l_type = vt } :: acc)
    vts []

(** #561: is [code] a wasm constant expression, valid as a global's
    initialiser? (Numeric constants and the extended-const i32 ops.) *)
let is_const_init (code : instr list) : bool =
  List.for_all (function
      | I32Const _ | I64Const _ | F32Const _ | F64Const _
      | I32Add | I32Sub | I32Mul -> true
      | _ -> false) code

(** Generate code for binary operation *)
let gen_binop (op : binary_op) : instr =
  match op with
  | OpAdd -> I32Add
  | OpSub -> I32Sub
  | OpMul -> I32Mul
  | OpDiv -> I32DivS
  | OpMod -> I32RemS
  | OpEq -> I32Eq
  | OpNe -> I32Ne
  | OpLt -> I32LtS
  | OpLe -> I32LeS
  | OpGt -> I32GtS
  | OpGe -> I32GeS
  | OpAnd -> I32And
  | OpOr -> I32Or
  | OpBitAnd -> I32And
  | OpBitOr -> I32Or
  | OpBitXor -> I32Xor
  | OpShl -> I32Shl
  | OpShr -> I32ShrS
  | OpConcat ->
    (* Unreachable: `++` never reaches [gen_binop]. String `++` is lowered by
       the [ExprStringConcat] arm (slice 8b) or rejected by the slice-8a guard;
       list `++` is lowered by its own [ExprBinary (_, OpConcat, _)] arm; and
       compound-assign only maps `+= -= *= /=`. The former placeholder returned
       [I32Add], which would have *silently* summed two pointers if ever
       reached — fail loudly instead so a regression surfaces immediately. *)
    failwith "gen_binop: OpConcat must be lowered via ExprStringConcat or the \
              list-concat arm, never through gen_binop"

(** Generate code for unary operation *)
let gen_unop (op : unary_op) : instr result =
  match op with
  | OpNeg -> Ok I32Sub  (* 0 - x *)
  | OpNot -> Ok I32Eqz  (* x == 0 *)
  | OpBitNot -> Ok I32Xor (* -1 ^ x *)
  | OpRef | OpMutRef -> Error (UnsupportedFeature "OpRef/OpMutRef handled in ExprUnary")
  | OpDeref -> Error (UnsupportedFeature "OpDeref handled in ExprUnary")

(** ADR-013 #225 PR3c — recursive CPS hook. The async-boundary transform
    ([detect_async_base_case] + [gen_async_base_case]) is defined below
    [gen_expr] but must be reachable from *inside* the continuation
    lambda's body generation so that a continuation which is itself an
    async boundary is transformed too (Async→Async chaining). A forward
    reference, populated once at module init, breaks the definition-order
    cycle without relocating the whole transform into the rec group.
    Returns [Some result] when [expr] matched the async shape (and
    `thenableThen` is importable), else [None] ⇒ caller lowers normally.
    Recursion terminates: each application peels exactly one async
    boundary off a finite, strictly-smaller continuation. *)
let async_transform_hook
  : (context -> expr -> (context * instr list) result option) ref
  = ref (fun _ _ -> None)

(* #607: box a zero-argument variant as a heap [tag] so that EVERY variant
   value is uniformly a heap pointer (args-variants are [tag][field...]).
   Previously zero-arg variants were raw i32 tags while args-variants were
   pointers, so a `match` over a value that can be either form (Option/Result)
   mis-read one as the other — e.g. `match None { Some(v) => v, None => d }`
   dereferenced the raw tag `1` as a pointer and returned garbage instead of
   `d`. Leaves the variant pointer on the stack. The match side
   (gen_pattern's zero-arg PatCon) dereferences `[ptr+0]` to read the tag, to
   stay symmetric with this representation. *)
let gen_box_zero_arg_variant (ctx : context) (tag : int) : (context * instr list) =
  let (ctx1, alloc_code) = gen_heap_alloc ctx 4 in
  let (ctx2, ptr) = alloc_local ctx1 "__zvariant_ptr" in
  (ctx2,
   alloc_code @ [
     LocalTee ptr;
     I32Const (Int32.of_int tag);
     I32Store (2, 0);
     LocalGet ptr;
   ])

(** Strict UTF-8 decoding loop over the AS string at local [src]
    ([len: i32][utf8 bytes...]), for the Unicode / UTF-8 octet primitives
    (docs/UNICODE-STRINGS.adoc). For each scalar value it leaves it in local
    [cp] and runs [on_cp] (straight-line code: it must not branch out of the
    loop). An ill-formed sequence — a stray continuation or 0xC0/0xC1/0xF5+
    lead byte, a truncated sequence, a bad continuation byte, an overlong
    form, a surrogate or a value above U+10FFFF — traps ([unreachable]),
    exactly the inputs on which the interpreter's [String.get_utf_8_uchar]
    and the JS lone-surrogate check fail. Returns the code and the context
    with the loop's scratch locals allocated. When [?i] is given, the loop
    keeps its byte position in that local, so [on_cp] can read the offset at
    which the current scalar starts (#831: code-point indexing). *)
let gen_utf8_decode_loop ?i (ctx : context) ~(src : int) ~(cp : int)
    ~(on_cp : instr list) : context * instr list =
  let (c1, slen) = alloc_local ctx "__u8_slen" in
  let (c2, i) = match i with
    | Some i -> (c1, i)
    | None -> alloc_local c1 "__u8_i" in
  let (c3, b)    = alloc_local c2  "__u8_b"    in
  let (c4, n)    = alloc_local c3  "__u8_n"    in
  let (c5, k)    = alloc_local c4  "__u8_k"    in
  let trap_if cond = cond @ [ If (BtEmpty, [ Unreachable ], []) ] in
  let byte_at off = [ LocalGet src; LocalGet i; I32Add ] @ off @ [ I32Load8U (0, 4) ] in
  (* lead byte -> (cp := payload bits; n := sequence length), else trap *)
  let lead =
    [ LocalGet b; I32Const 0x80l; I32LtU;
      If (BtEmpty,
        [ LocalGet b; LocalSet cp; I32Const 1l; LocalSet n ],
        trap_if [ LocalGet b; I32Const 0xC2l; I32LtU ] @
        [ LocalGet b; I32Const 0xE0l; I32LtU;
          If (BtEmpty,
            [ LocalGet b; I32Const 0x1Fl; I32And; LocalSet cp;
              I32Const 2l; LocalSet n ],
            [ LocalGet b; I32Const 0xF0l; I32LtU;
              If (BtEmpty,
                [ LocalGet b; I32Const 0x0Fl; I32And; LocalSet cp;
                  I32Const 3l; LocalSet n ],
                trap_if [ LocalGet b; I32Const 0xF5l; I32GeU ] @
                [ LocalGet b; I32Const 0x07l; I32And; LocalSet cp;
                  I32Const 4l; LocalSet n ]) ]) ]) ]
  in
  let continuation =
    (* the whole sequence must lie inside the string *)
    trap_if [ LocalGet i; LocalGet n; I32Add; LocalGet slen; I32GtU ] @
    [ I32Const 1l; LocalSet k;
      Block (BtEmpty, [ Loop (BtEmpty, [
        LocalGet k; LocalGet n; I32GeU; BrIf 1;
        LocalGet src; LocalGet i; I32Add; LocalGet k; I32Add;
        I32Load8U (0, 4); LocalSet b;
        LocalGet b; I32Const 0xC0l; I32And; I32Const 0x80l; I32Ne;
        If (BtEmpty, [ Unreachable ], []);
        LocalGet cp; I32Const 6l; I32Shl;
        LocalGet b; I32Const 0x3Fl; I32And; I32Or; LocalSet cp;
        LocalGet k; I32Const 1l; I32Add; LocalSet k;
        Br 0 ]) ]) ]
  in
  let range_checks =
    (* overlong 3-byte, surrogates *)
    trap_if [ LocalGet n; I32Const 3l; I32Eq;
              LocalGet cp; I32Const 0x800l; I32LtU; I32And ] @
    trap_if [ LocalGet cp; I32Const 0xD800l; I32GeU;
              LocalGet cp; I32Const 0xDFFFl; I32LeU; I32And ] @
    (* overlong 4-byte, above U+10FFFF *)
    trap_if [ LocalGet n; I32Const 4l; I32Eq;
              LocalGet cp; I32Const 0x10000l; I32LtU; I32And ] @
    trap_if [ LocalGet cp; I32Const 0x10FFFFl; I32GtU ]
  in
  let code =
    [ LocalGet src; I32Load (2, 0); LocalSet slen;
      I32Const 0l; LocalSet i;
      Block (BtEmpty, [ Loop (BtEmpty,
        [ LocalGet i; LocalGet slen; I32GeU; BrIf 1 ] @
        byte_at [] @ [ LocalSet b ] @
        lead @ continuation @ range_checks @ on_cp @
        [ LocalGet i; LocalGet n; I32Add; LocalSet i; Br 0 ]) ]) ]
  in
  (c5, code)

(** #831 / ADR-0029 (owner ruling relayed 2026-12-07): a String index counts
    Unicode scalar values on every backend. A core-wasm String is its UTF-8
    octets, so each index operation first decodes it strictly
    ([gen_utf8_decode_loop]: ill-formed UTF-8 traps, never guesses) — O(n)
    per call, correctness first. These helpers build those passes.

    [gen_scalar_count]: validate the string at [src] and leave its number of
    scalar values in [cnt]. *)
let gen_scalar_count (ctx : context) ~(src : int) ~(cnt : int)
    : context * instr list =
  let (c1, cp) = alloc_local ctx "__sc_cp" in
  let (c2, scan) =
    gen_utf8_decode_loop c1 ~src ~cp
      ~on_cp:[ LocalGet cnt; I32Const 1l; I32Add; LocalSet cnt ] in
  (c2, [ I32Const 0l; LocalSet cnt ] @ scan)

(** The scalar value at code-point index [idx] of the string at [src], or -1
    when [idx] is out of range, left in [res]; one strict decode pass. *)
let gen_scalar_at (ctx : context) ~(src : int) ~(idx : int) ~(res : int)
    : context * instr list =
  let (c1, cp) = alloc_local ctx "__sa_cp" in
  let (c2, j)  = alloc_local c1 "__sa_j" in
  let (c3, scan) =
    gen_utf8_decode_loop c2 ~src ~cp
      ~on_cp:[ LocalGet j; LocalGet idx; I32Eq;
               If (BtEmpty, [ LocalGet cp; LocalSet res ], []);
               LocalGet j; I32Const 1l; I32Add; LocalSet j ] in
  (c3, [ I32Const (-1l); LocalSet res; I32Const 0l; LocalSet j ] @ scan)

(** Byte offsets of code-point indices [a] and [b]
    ([0 <= a <= b <= count]) of the string at [src], into [boff] / [eoff]. An
    index equal to the count maps to the byte length. One strict pass. *)
let gen_scalar_offsets (ctx : context) ~(src : int) ~(a : int) ~(b : int)
    ~(boff : int) ~(eoff : int) : context * instr list =
  let (c1, cp) = alloc_local ctx "__so_cp" in
  let (c2, i)  = alloc_local c1 "__so_i" in
  let (c3, j)  = alloc_local c2 "__so_j" in
  let (c4, scan) =
    gen_utf8_decode_loop ~i c3 ~src ~cp
      ~on_cp:[ LocalGet j; LocalGet a; I32Eq;
               If (BtEmpty, [ LocalGet i; LocalSet boff ], []);
               LocalGet j; LocalGet b; I32Eq;
               If (BtEmpty, [ LocalGet i; LocalSet eoff ], []);
               LocalGet j; I32Const 1l; I32Add; LocalSet j ] in
  (c4, [ LocalGet src; I32Load (2, 0); LocalTee boff; LocalSet eoff;
         I32Const 0l; LocalSet j ] @ scan)

(** A fresh String holding bytes [boff, eoff) of the string at [src]
    (`[len: i32][bytes...]`, bump-allocated); leaves its pointer. *)
let gen_byte_range_string (ctx : context) ~(src : int) ~(boff : int)
    ~(eoff : int) : context * instr list =
  let (c1, heap_idx) = ensure_heap_ptr ctx in
  let (c2, dst) = alloc_local c1 "__brs_dst" in
  let (c3, n)   = alloc_local c2 "__brs_n" in
  let (c4, k)   = alloc_local c3 "__brs_k" in
  (c4,
   [ LocalGet eoff; LocalGet boff; I32Sub; LocalSet n;
     GlobalGet heap_idx; LocalSet dst;
     GlobalGet heap_idx; I32Const 4l; LocalGet n; I32Add; I32Add;
     GlobalSet heap_idx;
     LocalGet dst; LocalGet n; I32Store (2, 0);
     I32Const 0l; LocalSet k;
     Block (BtEmpty, [ Loop (BtEmpty, [
       LocalGet k; LocalGet n; I32GeS; BrIf 1;
       LocalGet dst; LocalGet k; I32Add;
       LocalGet src; LocalGet boff; I32Add; LocalGet k; I32Add;
       I32Load8U (0, 4);
       I32Store8 (0, 4);
       LocalGet k; I32Const 1l; I32Add; LocalSet k;
       Br 0 ]) ]);
     LocalGet dst ])

(** Trap unless [v] is a Unicode scalar value (0..0x10FFFF, no surrogates). *)
let trap_unless_scalar (v : int) : instr list =
  [ LocalGet v; I32Const 0l; I32LtS;
    LocalGet v; I32Const 0x10FFFFl; I32GtS; I32Or;
    LocalGet v; I32Const 0xD800l; I32GeS;
    LocalGet v; I32Const 0xDFFFl; I32LeS; I32And; I32Or;
    If (BtEmpty, [ Unreachable ], []) ]

(** The 1..4 octet UTF-8 encoding of the scalar in [v], written at
    [dst + 4 + pos]; advances [pos]. *)
let utf8_encode_scalar ~(v : int) ~(dst : int) ~(pos : int) : instr list =
  let put off byte =
    [ LocalGet dst; LocalGet pos; I32Add ] @ byte @ [ I32Store8 (0, 4 + off) ] in
  let cont shift =
    [ LocalGet v; I32Const (Int32.of_int shift); I32ShrU;
      I32Const 0x3Fl; I32And; I32Const 0x80l; I32Or ] in
  let lead mark shift =
    [ LocalGet v; I32Const (Int32.of_int shift); I32ShrU;
      I32Const mark; I32Or ] in
  let advance k = [ LocalGet pos; I32Const k; I32Add; LocalSet pos ] in
  [ LocalGet v; I32Const 0x80l; I32LtU;
    If (BtEmpty, put 0 [ LocalGet v ] @ advance 1l,
      [ LocalGet v; I32Const 0x800l; I32LtU;
        If (BtEmpty, put 0 (lead 0xC0l 6) @ put 1 (cont 0) @ advance 2l,
          [ LocalGet v; I32Const 0x10000l; I32LtU;
            If (BtEmpty,
              put 0 (lead 0xE0l 12) @ put 1 (cont 6) @ put 2 (cont 0)
              @ advance 3l,
              put 0 (lead 0xF0l 18) @ put 1 (cont 12) @ put 2 (cont 6)
              @ put 3 (cont 0) @ advance 4l) ]) ]) ]

(** Generate code for an expression, returning instructions and updated context *)
let rec gen_expr (ctx : context) (expr : expr) : (context * instr list) result =
  match expr with
  | ExprLit lit ->
    let* (ctx', instr) = gen_literal ctx lit in
    Ok (ctx', [instr])

  | ExprVar id ->
    begin match lookup_local ctx id.name with
      | Ok idx -> Ok (ctx, [LocalGet idx])
      | Error _ ->
        (* Fallback: bare identifier that names a zero-arity enum variant.
           Matches the ExprCall resolution at line 658 so that both
           `Initialised` and `Initialised()` work as expressions when the
           name is known as a variant constructor. Without this, a match
           arm body of the form `Uninitialised => Initialised` fails with
           UnboundVariable even though the parser accepts it. *)
        begin match List.assoc_opt id.name ctx.variant_tags with
          | Some tag ->
            (* #607: heap-box the zero-arg variant (uniform pointer rep). *)
            let (ctx_box, box_code) = gen_box_zero_arg_variant ctx tag in
            Ok (ctx_box, box_code)
          | None ->
            (* Top-level const bindings are stored in func_indices with a
               negative sentinel: actual global index = -(k+1). *)
            begin match List.assoc_opt id.name ctx.func_indices with
              | Some k when k < 0 -> Ok (ctx, [GlobalGet (-(k + 1))])
              | _ -> Error (UnboundVariable id.name)
            end
        end
    end

  | ExprBinary (left, OpConcat, right)
    when is_string_concat_operand left || is_string_concat_operand right ->
    (* PHASE-F string-wall slice 8 (guard half). String `++` reaching the
       *list*-concat lowering below would silently miscompile (the source
       string's `[len][utf8]` is copied as 4-byte elements — see
       proposals/DESIGN-string-concat.adoc, where `"ab" ++ "cd"` yields byte
       2 = 2 instead of 'c'). Codegen is type-blind, so we reject the
       syntactically-obvious string `++` cases with a loud error rather than
       emit garbage; the type-directed lowering is the slice-8 full fix. *)
    let _ = (left, right) in
    Error (UnsupportedFeature
      "string `++` (concatenation) is not yet lowered to wasm. The list-concat \
       lowering would silently miscompile a string's [len][utf8] bytes as i32 \
       elements. See proposals/DESIGN-string-concat.adoc (string-wall slice 8); \
       the type-directed string-concat lowering is the follow-up fix.")

  | ExprBinary (left, OpConcat, right) ->
    (* List concatenation `a ++ b`. `OpConcat` was a placeholder `I32Add`
       (it just summed the two list pointers), so every `++` produced a
       garbage/zero-length list. Real implementation, in the canonical
       list layout fixed by #255: `[len@+0][elem i @ +4 + i*4]`.
       Allocate len(a)+len(b), copy a's then b's elements. *)
    let* (ctx1, left_code)  = gen_expr ctx  left  in
    let* (ctx2, right_code) = gen_expr ctx1 right in
    let (ctx3, heap_idx) = ensure_heap_ptr ctx2 in
    let (ctx4, a)   = alloc_local ctx3 "__cat_a"   in
    let (ctx5, b)   = alloc_local ctx4 "__cat_b"   in
    let (ctx6, la)  = alloc_local ctx5 "__cat_la"  in
    let (ctx7, lb)  = alloc_local ctx6 "__cat_lb"  in
    let (ctx8, dst) = alloc_local ctx7 "__cat_dst" in
    let (ctx9, k)   = alloc_local ctx8 "__cat_k"   in
    let copy_loop src_ptr count dst_base_off =
      (* for k in 0..count: dst[dst_base_off + k] = src[k]
         element addr = ptr + idx*4, value/store via static +4 offset
         (skips the length word) — exactly the #255 convention. *)
      [ I32Const 0l; LocalSet k;
        Block (BtEmpty, [ Loop (BtEmpty, [
          LocalGet k; LocalGet count; I32GeS; BrIf 1;
          (* dst slot: dst + (dst_base_off + k)*4 *)
          LocalGet dst;
          LocalGet dst_base_off; LocalGet k; I32Add;
          I32Const 4l; I32Mul; I32Add;
          (* value: src[k] = *(src + k*4 + 4) *)
          LocalGet src_ptr; LocalGet k; I32Const 4l; I32Mul; I32Add;
          I32Load (2, 4);
          I32Store (2, 4);
          LocalGet k; I32Const 1l; I32Add; LocalSet k;
          Br 0 ]) ]) ]
    in
    let (ctxA, zero) = alloc_local ctx9 "__cat_zero" in
    let code =
      left_code @ [LocalSet a] @ right_code @ [LocalSet b] @
      [ LocalGet a; I32Load (2, 0); LocalSet la;
        LocalGet b; I32Load (2, 0); LocalSet lb;
        I32Const 0l; LocalSet zero;
        (* dst = heap; heap += 4 + (la+lb)*4 *)
        GlobalGet heap_idx; LocalSet dst;
        GlobalGet heap_idx;
        I32Const 4l;
        LocalGet la; LocalGet lb; I32Add; I32Const 4l; I32Mul;
        I32Add; I32Add;
        GlobalSet heap_idx;
        (* dst length = la + lb *)
        LocalGet dst; LocalGet la; LocalGet lb; I32Add; I32Store (2, 0) ]
      @ copy_loop a la zero   (* dst[0..la)  := a *)
      @ copy_loop b lb la     (* dst[la..)   := b *)
      @ [ LocalGet dst ]
    in
    Ok (ctxA, code)

  | ExprStringConcat (left, right) ->
    (* String byte-concatenation `a ++ b` (both `String`). String-wall slice
       8b — the type-directed lowering the slice-8a guard stood in for.
       Introduced by Typecheck.elaborate_string_concat for the String case of
       the polymorphic `++`, so codegen no longer has to guess string-vs-list.

       String layout (slices 1-7): `[len@+0][utf8 byte i @ +4+i]`. This
       mirrors the list-concat handler above but copies *1-byte* elements past
       a *single* length word, instead of 4-byte i32 elements — which is
       exactly the bug the guard caught: the list path copied a string's
       [len][utf8] as i32 elements, so `"ab" ++ "cd"` read byte 2 as the
       length word of "cd" (= 2) instead of 'c' (= 99). Allocate 4 + la + lb
       bytes, write the length word, copy a's then b's bytes. *)
    let* (ctx1, left_code)  = gen_expr ctx  left  in
    let* (ctx2, right_code) = gen_expr ctx1 right in
    let (ctx3, heap_idx) = ensure_heap_ptr ctx2 in
    let (ctx4, a)    = alloc_local ctx3 "__scat_a"    in
    let (ctx5, b)    = alloc_local ctx4 "__scat_b"    in
    let (ctx6, la)   = alloc_local ctx5 "__scat_la"   in
    let (ctx7, lb)   = alloc_local ctx6 "__scat_lb"   in
    let (ctx8, dst)  = alloc_local ctx7 "__scat_dst"  in
    let (ctx9, k)    = alloc_local ctx8 "__scat_k"    in
    let (ctxA, zero) = alloc_local ctx9 "__scat_zero" in
    let copy_bytes src_ptr count dst_base_off =
      (* for k in 0..count: dst[4 + dst_base_off + k] = src[4 + k]
         (the +4 that skips the length word is folded into the load/store
         static offset, matching the slice-1..7 byte idiom). *)
      [ I32Const 0l; LocalSet k;
        Block (BtEmpty, [ Loop (BtEmpty, [
          LocalGet k; LocalGet count; I32GeS; BrIf 1;
          (* dst slot addr (pre-+4): dst + dst_base_off + k *)
          LocalGet dst; LocalGet dst_base_off; I32Add; LocalGet k; I32Add;
          (* value: byte at src + k (+4 via the load offset) *)
          LocalGet src_ptr; LocalGet k; I32Add;
          I32Load8U (0, 4);
          I32Store8 (0, 4);
          LocalGet k; I32Const 1l; I32Add; LocalSet k;
          Br 0 ]) ]) ]
    in
    let code =
      left_code @ [LocalSet a] @ right_code @ [LocalSet b] @
      [ LocalGet a; I32Load (2, 0); LocalSet la;
        LocalGet b; I32Load (2, 0); LocalSet lb;
        I32Const 0l; LocalSet zero;
        (* dst = heap; heap += 4 + (la + lb) *)
        GlobalGet heap_idx; LocalSet dst;
        GlobalGet heap_idx;
        I32Const 4l;
        LocalGet la; LocalGet lb; I32Add;
        I32Add; I32Add;
        GlobalSet heap_idx;
        (* dst length word = la + lb *)
        LocalGet dst; LocalGet la; LocalGet lb; I32Add; I32Store (2, 0) ]
      @ copy_bytes a la zero   (* dst[0..la)  := a's bytes *)
      @ copy_bytes b lb la     (* dst[la..)   := b's bytes *)
      @ [ LocalGet dst ]
    in
    Ok (ctxA, code)

  | ExprStringEq (left, right, negate) ->
    (* String (dis)equality `a == b` / `a != b` (both `String`). String-wall
       slice 9 — the type-directed lowering Typecheck.elaborate_string_concat
       emits for the String case of polymorphic `==`/`!=`. Codegen for `==`
       was [I32Eq] (gen_binop), comparing the two `[len][utf8]` *pointers*:
       two equal-valued strings at distinct heap addresses (e.g. a literal vs
       a built string) compared unequal — the root of the string-wall.

       Layout (slices 1-7): `[len@+0][utf8 byte i @ +4+i]`. Equality =
       lengths equal AND every byte equal. The byte loop runs ONLY after the
       length check passes, so it never reads past either string's bytes
       (no out-of-bounds linear-memory trap when lengths differ). Leaves one
       i32 (1=equal / 0=not) on the stack; `!=` flips it with [I32Eqz]. *)
    let* (ctx1, left_code)  = gen_expr ctx  left  in
    let* (ctx2, right_code) = gen_expr ctx1 right in
    let (ctx3, pa)  = alloc_local ctx2 "__seq_a"   in
    let (ctx4, pb)  = alloc_local ctx3 "__seq_b"   in
    let (ctx5, la)  = alloc_local ctx4 "__seq_la"  in
    let (ctx6, k)   = alloc_local ctx5 "__seq_k"   in
    let (ctx7, res) = alloc_local ctx6 "__seq_res" in
    let byte_loop =
      (* for k in 0..la: if a[k] != b[k] then res := 0; break.
         Falls through with res unchanged (= 1) when all bytes match. *)
      [ I32Const 0l; LocalSet k;
        Block (BtEmpty, [ Loop (BtEmpty, [
          LocalGet k; LocalGet la; I32GeS; BrIf 1;   (* k >= len → all matched *)
          (* byte k of each: *(ptr + k) loaded at static +4 (skips len word) *)
          LocalGet pa; LocalGet k; I32Add; I32Load8U (0, 4);
          LocalGet pb; LocalGet k; I32Add; I32Load8U (0, 4);
          I32Ne;
          (* on mismatch: res := 0 and break the Block (label 2: If→Loop→Block) *)
          If (BtEmpty, [ I32Const 0l; LocalSet res; Br 2 ], []);
          LocalGet k; I32Const 1l; I32Add; LocalSet k;
          Br 0 ]) ]) ]
    in
    let code =
      left_code @ [LocalSet pa] @ right_code @ [LocalSet pb] @
      [ LocalGet pa; I32Load (2, 0); LocalSet la;
        I32Const 1l; LocalSet res;                 (* optimistic: equal *)
        (* length check: differ → res := 0; equal → run the byte loop *)
        LocalGet la; LocalGet pb; I32Load (2, 0); I32Ne;
        If (BtEmpty, [ I32Const 0l; LocalSet res ], byte_loop);
        LocalGet res ]
      @ (if negate then [ I32Eqz ] else [])
    in
    Ok (ctx7, code)

  | ExprStringRel (left, right, op) ->
    (* String relational `a < b` / `<=` / `>` / `>=` (both `String`), #458.
       String-wall slice 10. Byte-wise lexicographic, matching JS/Lua/Rust:
       compare the common prefix byte-by-byte (UNSIGNED), and on a tie the
       shorter string is the smaller. Computes cmp in {-1,0,1} into [res], then
       maps the operator onto `res <signed-op> 0`. As in slice 9 the loop is
       bounded at min(la,lb), so it never reads past either string's bytes. *)
    let* (ctx1, left_code)  = gen_expr ctx  left  in
    let* (ctx2, right_code) = gen_expr ctx1 right in
    let (ctx3, pa)  = alloc_local ctx2 "__srl_a"   in
    let (ctx4, pb)  = alloc_local ctx3 "__srl_b"   in
    let (ctx5, la)  = alloc_local ctx4 "__srl_la"  in
    let (ctx6, lb)  = alloc_local ctx5 "__srl_lb"  in
    let (ctx7, n)   = alloc_local ctx6 "__srl_n"   in
    let (ctx8, k)   = alloc_local ctx7 "__srl_k"   in
    let (ctx9, ca)  = alloc_local ctx8 "__srl_ca"  in
    let (ctxA, cb)  = alloc_local ctx9 "__srl_cb"  in
    let (ctxB, res) = alloc_local ctxA "__srl_res" in
    let final_op = match op with
      | OpLt -> I32LtS | OpLe -> I32LeS
      | OpGt -> I32GtS | OpGe -> I32GeS
      | _    -> I32LtS  (* unreachable: only OpLt/OpLe/OpGt/OpGe are recorded *)
    in
    let code =
      left_code @ [LocalSet pa] @ right_code @ [LocalSet pb] @
      [ LocalGet pa; I32Load (2, 0); LocalSet la;
        LocalGet pb; I32Load (2, 0); LocalSet lb;
        (* n = min(la, lb): select la when (la < lb), else lb *)
        LocalGet la; LocalGet lb; LocalGet la; LocalGet lb; I32LtS; Select;
        LocalSet n;
        I32Const 0l; LocalSet res;   (* default: common prefix so far is equal *)
        I32Const 0l; LocalSet k;
        Block (BtEmpty, [            (* OUTER (label 3 from inside the If) *)
          Block (BtEmpty, [          (* INNER: break here → fall to length tiebreak *)
            Loop (BtEmpty, [
              LocalGet k; LocalGet n; I32GeS; BrIf 1;   (* k >= min → tiebreak *)
              LocalGet pa; LocalGet k; I32Add; I32Load8U (0, 4); LocalSet ca;
              LocalGet pb; LocalGet k; I32Add; I32Load8U (0, 4); LocalSet cb;
              LocalGet ca; LocalGet cb; I32LtU;
              If (BtEmpty, [ I32Const (-1l); LocalSet res; Br 3 ], []);  (* a<b *)
              LocalGet ca; LocalGet cb; I32GtU;
              If (BtEmpty, [ I32Const 1l; LocalSet res; Br 3 ], []);     (* a>b *)
              LocalGet k; I32Const 1l; I32Add; LocalSet k;
              Br 0 ]) ]);
          (* prefixes equal over min(la,lb): the shorter string is the smaller *)
          LocalGet la; LocalGet lb; I32LtS;
          If (BtEmpty, [ I32Const (-1l); LocalSet res ],
            [ LocalGet la; LocalGet lb; I32GtS;
              If (BtEmpty, [ I32Const 1l; LocalSet res ], []) ]) ]);
        LocalGet res; I32Const 0l; final_op ]
    in
    Ok (ctxB, code)

  | ExprFloatBinary (left, op, right) ->
    (* Float wall: lower a Float binop to the f64 instruction family. Arith
       (+,-,*,/) yields an f64 value; the six comparisons yield an i32 bool.
       Operands are f64 (float literals -> F64Const, Float params -> f64 param
       slots, nested ExprFloatBinary arith -> f64), so this validates. *)
    let* (ctx1, left_code)  = gen_expr ctx  left  in
    let* (ctx2, right_code) = gen_expr ctx1 right in
    let* f64_op = match op with
      | OpAdd -> Ok F64Add | OpSub -> Ok F64Sub
      | OpMul -> Ok F64Mul | OpDiv -> Ok F64Div
      | OpLt  -> Ok F64Lt  | OpLe  -> Ok F64Le
      | OpGt  -> Ok F64Gt  | OpGe  -> Ok F64Ge
      | OpEq  -> Ok F64Eq  | OpNe  -> Ok F64Ne
      | _ -> Error (UnsupportedFeature
               "Float wall: only + - * / and the six comparisons lower to f64; \
                Float OpMod / bitwise are unsupported")
    in
    Ok (ctx2, left_code @ right_code @ [f64_op])

  | ExprBinary (left, op, right) ->
    let* (ctx', left_code) = gen_expr ctx left in
    let* (ctx'', right_code) = gen_expr ctx' right in
    let op_instr = gen_binop op in
    Ok (ctx'', left_code @ right_code @ [op_instr])

  | ExprUnary (op, operand) ->
    begin match op with
      | OpMutRef ->
        (* #848: `&mut e` was lowered like `&e`, as a fresh heap cell holding
           a copy of the value, so a write through the reference
           (`*r = v`) never reached the original place and the program
           silently kept the old value. There is no write-through lowering
           yet, and ADR-028 recommends withdrawing reference expressions for
           v1, so refuse it by name, as #555 does for handlers. *)
        Error (UnsupportedFeature
          "`&mut` reference expressions are not supported on the core-WASM \
           backend: a write through the reference would not reach the \
           borrowed place (#848). Use a `mut` parameter instead \
           (`fn f(mut x: T)`), or run with `--interp` / `-i`.")
      | OpRef ->
        (* Take reference: &expr / &mut expr — same pointer representation;
           exclusivity is a static borrow property (CORE-01 pt2 / #177). *)
        (* Allocate heap memory, store the value, return pointer *)
        let* (ctx', operand_code) = gen_expr ctx operand in
        let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx' 4 in
        let (ctx_with_ptr, ptr_idx) = alloc_local ctx_with_heap "__ref_ptr" in
        let (ctx_with_val, val_idx) = alloc_local ctx_with_ptr "__ref_val" in

        (* Strategy: alloc, save ptr, eval operand, save val, store val at ptr, return ptr *)
        let ref_code = alloc_code @ [
          LocalSet ptr_idx;     (* Save allocated pointer *)
        ] @ operand_code @ [    (* Evaluate operand (value on stack) *)
          LocalSet val_idx;     (* Save value *)
          LocalGet ptr_idx;     (* Load pointer *)
          LocalGet val_idx;     (* Load value *)
          I32Store (2, 0);      (* Store: mem[ptr+0] = value *)
          LocalGet ptr_idx;     (* Return pointer *)
        ] in
        Ok (ctx_with_val, ref_code)

      | OpDeref ->
        (* Dereference: *ptr *)
        (* Load value from pointer *)
        let* (ctx', ptr_code) = gen_expr ctx operand in
        let deref_code = [
          I32Load (2, 0);  (* Load i32 from pointer *)
        ] in
        Ok (ctx', ptr_code @ deref_code)

      | _ ->
        (* Other unary ops *)
        let* (ctx', operand_code) = gen_expr ctx operand in
        let* op_instr = gen_unop op in
        let prefix = match op with
          | OpNeg -> [I32Const 0l]  (* 0 - operand *)
          | _ -> []
        in
        Ok (ctx', prefix @ operand_code @ [op_instr])
    end

  | ExprIf ei ->
    let* (ctx', cond_code) = gen_expr ctx ei.ei_cond in
    let* (ctx'', then_code) = gen_expr ctx' ei.ei_then in
    let else_result = match ei.ei_else with
      | Some e -> gen_expr ctx'' e
      | None -> Ok (ctx'', [I32Const 0l])  (* Default to 0 if no else *)
    in
    let* (ctx_final, else_code) = else_result in
    Ok (ctx_final, cond_code @ [If (BtType I32, then_code, else_code)])

  | ExprBlock blk ->
    gen_block ctx blk

  | ExprReturn e_opt ->
    begin match e_opt with
      | Some e ->
        let* (ctx', code) = gen_expr_laid ctx ctx.ret_layout e in
        Ok (ctx', code @ [Return])
      | None ->
        Ok (ctx, [Return])
    end

  | ExprLet lb ->
    let* (ctx', rhs_code) = gen_expr ctx lb.el_value in
    (* Infer the initialiser's type before binding: in `let x = x` the new
       local would otherwise shadow the f64 source it reads (#561). *)
    let rhs_vt = expr_val_type ctx' lb.el_value in
    let* (ctx'', pat_code) = gen_pattern_bind ctx' lb.el_pat in
    (* Float wall: record a float-bound local's f64 type (see StmtLet). *)
    let ctx'' = match lb.el_pat with
      | (PatVar id | PatBind (_, id)) ->
        (match lookup_local ctx'' id.name with
         | Ok idx when rhs_vt = F64 ->
           { ctx'' with local_types = (idx, F64) :: ctx''.local_types }
         | _ -> ctx'')
      | _ -> ctx''
    in
    begin match lb.el_body with
      | Some body ->
        let* (ctx_final, body_code) = gen_expr ctx'' body in
        Ok (ctx_final, rhs_code @ pat_code @ body_code)
      | None ->
        Ok (ctx'', rhs_code @ pat_code @ [I32Const 0l])
    end

  | ExprLambda lam ->
    (* Detect free variables (captured from enclosing scope) *)
    let param_names = List.map (fun p -> p.p_name.name) lam.elam_params in
    let all_free = find_free_vars param_names lam.elam_body in
    (* Filter to only variables currently in scope *)
    let captured_vars = List.filter (fun name ->
      List.mem_assoc name ctx.locals
    ) (dedup all_free) in

    (* Float wall: f64 in a closure — a captured Float, a Float parameter, or a
       Float result — needs an f64-aware closure calling convention (env cells,
       lambda param/result/local types, and the matching CallIndirect type),
       which the uniform-4-byte-i32 closure ABI does not yet provide. Loud-fail
       honestly rather than emit invalid wasm or mis-lower (issue-draft 05, task
       #8 closures). Conservative: any of the three triggers rejects. *)
    let* () =
      let captures_float = List.exists (fun name ->
        match lookup_local ctx name with
        | Ok idx -> (match List.assoc_opt idx ctx.local_types with Some F64 -> true | _ -> false)
        | Error _ -> false) captured_vars in
      let param_float = List.exists (fun p -> ty_mentions_float p.p_ty) lam.elam_params in
      let body_float = (expr_val_type ctx lam.elam_body = F64) in
      if captures_float || param_float || body_float
      then Error (UnsupportedFeature
        "Float in a closure (captured Float, Float parameter, or Float result) is \
         not yet supported by the core-wasm backend: the closure ABI uses uniform \
         4-byte env/parameter cells (issue-draft 05, task #8 closures). Use the \
         interpreter (-i) or the Julia backend (-julia).")
      else Ok ()
    in
    (* #848: a closure is called indirectly, so a write to a `mut`
       parameter could not be copied back to the caller's place. *)
    let* () =
      if List.exists (fun (p : param) -> p.p_ownership = Some Mut) lam.elam_params
      then Error (UnsupportedFeature
        "a closure with a `mut` parameter is not supported on the core-WASM \
         backend: it is called indirectly, so its write to the argument \
         would not reach the caller (#848). Use a named `fn`.")
      else Ok ()
    in

    let lambda_id = ctx.next_lambda_id in

    (* If there are captured variables, create closure environment *)
    let (ctx_after_env, env_code) = if List.length captured_vars > 0 then
      (* Create environment tuple with captured values *)
      let num_captured = List.length captured_vars in
      let env_size = num_captured * 4 in
      let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx env_size in
      let (ctx_with_temp, env_idx) = alloc_local ctx_with_heap "__closure_env" in

      let save_code = [LocalTee env_idx] in

      (* Store each captured variable in environment *)
      (* Note: Each store consumes env_ptr and value, but we push env_ptr before each store,
         so after all stores, one env_ptr remains on stack *)
      let store_code = List.mapi (fun i var_name ->
        let var_idx = List.assoc var_name ctx.locals in
        [
          LocalGet env_idx;
          LocalGet var_idx;
          I32Store (2, i * 4);
        ]
      ) captured_vars |> List.concat in

      (* Don't push env_idx again - one is already on stack after stores *)
      (ctx_with_temp, alloc_code @ save_code @ store_code)
    else
      (* No captures - environment is null (0) *)
      (ctx, [I32Const 0l])
    in

    (* Create fresh context for lambda function. [next_lambda_id] is
       advanced *before* body generation so a nested lambda created
       while lowering this body (e.g. a chained CPS continuation, #225
       PR3c) gets a distinct id rather than re-using [lambda_id]. *)
    let lambda_ctx =
      { ctx_after_env with
        locals = []; next_local = 0; loop_depth = 0;
        next_lambda_id = lambda_id + 1; ret_layout = None } in

    (* Environment is always first parameter (even if unused) for uniform calling convention *)
    let (ctx_with_env, _) = alloc_local lambda_ctx "__env" in
    let env_param_offset = 1 in

    (* Regular parameters come after environment *)
    let (ctx_with_params, _) = List.fold_left (fun (c, _) param ->
      alloc_local c param.p_name.name
    ) (ctx_with_env, 0) lam.elam_params in

    (* Add captured variables to local scope (load from environment) *)
    let (ctx_with_captured, load_captured_code) = if List.length captured_vars > 0 then
      let (c, code) = List.fold_left (fun (c_acc, code_acc) (i, var_name) ->
        let (c', var_idx) = alloc_local c_acc var_name in
        let load_code = [
          LocalGet 0;  (* Environment pointer *)
          I32Load (2, i * 4);
          LocalSet var_idx;
        ] in
        (c', code_acc @ load_code)
      ) (ctx_with_params, []) (List.mapi (fun i v -> (i, v)) captured_vars) in
      (c, code)
    else
      (ctx_with_params, [])
    in

    let param_count = env_param_offset + List.length lam.elam_params in

    (* Generate lambda body *)
    (* #225 PR3c: if the lambda body is itself an async boundary (a
       continuation that chains another async call), transform it so
       Thenables compose up the chain; otherwise lower normally. *)
    let* (ctx_final, body_code) =
      match !async_transform_hook ctx_with_captured lam.elam_body with
      | Some r -> r
      | None -> gen_expr ctx_with_captured lam.elam_body
    in

    (* Compute additional locals (beyond parameters and captured vars) *)
    let local_count = ctx_final.next_local - param_count in
    let locals = if local_count > 0 then
      [{ l_count = local_count; l_type = I32 }]
    else
      []
    in

    (* Create function type for lambda (env param always included + regular params) *)
    let param_types = I32 :: List.map (fun _ -> I32) lam.elam_params in
    let result_type = [I32] in
    let func_type = { ft_params = param_types; ft_results = result_type } in

    (* Thread the POST-body module-level state forward while keeping the
       enclosing scope's local state. The body may have mutated module
       accumulators (a nested lambda + its types/globals/datas, #225
       PR3c chaining); rebuilding from [ctx_after_env] would silently
       drop them. Enclosing locals/next_local/loop_depth/field_layouts
       stay from [ctx_after_env] (the lambda's inner locals must not
       leak out). For a non-nested body these module fields equal
       [ctx_after_env]'s, so behaviour is unchanged. *)
    let ctx_post = { ctx_after_env with
      types = ctx_final.types;
      funcs = ctx_final.funcs;
      exports = ctx_final.exports;
      imports = ctx_final.imports;
      globals = ctx_final.globals;
      func_indices = ctx_final.func_indices;
      lambda_funcs = ctx_final.lambda_funcs;
      next_lambda_id = ctx_final.next_lambda_id;
      heap_ptr = ctx_final.heap_ptr;
      struct_layouts = ctx_final.struct_layouts;
      fn_ret_structs = ctx_final.fn_ret_structs;
      variant_tags = ctx_final.variant_tags;
      string_data = ctx_final.string_data;
      next_string_offset = ctx_final.next_string_offset;
      datas = ctx_final.datas;
      ownership_annots = ctx_final.ownership_annots;
    } in

    (* Add type to types list *)
    let type_idx = List.length ctx_post.types in
    let ctx_with_type = { ctx_post with types = ctx_post.types @ [func_type] } in

    (* Create lambda function *)
    let lambda_func = {
      f_type = type_idx;
      f_locals = locals;
      f_body = load_captured_code @ body_code;
    } in

    (* The closure's stored function id MUST be this lambda's index in
       the final [lambda_funcs] list, because the element segment maps
       table slot i -> the i-th lambda's wasm func (see gen_module), and
       wrapHandler dispatches via `table.get(fnId)`. The pre-reserved
       [lambda_id] equals the list position ONLY for non-nested lambdas
       (id order == append order). A nested lambda (e.g. a chained CPS
       continuation, #225 PR3c) is appended *before* its enclosing
       lambda yet has a *higher* id, so id ≠ position there. Use the
       append position (= current list length) instead. *)
    let lambda_slot = List.length ctx_with_type.lambda_funcs in
    let ctx_with_lambda = {
      ctx_with_type with
      lambda_funcs = ctx_with_type.lambda_funcs @ [lambda_func];
    } in

    (* Return a closure: (function_id, env_pointer) as a 2-element tuple *)
    let closure_size = 8 in  (* 2 * 4 bytes *)
    let (ctx_final2, closure_alloc) = gen_heap_alloc ctx_with_lambda closure_size in
    let (ctx_final3, closure_idx) = alloc_local ctx_final2 "__closure" in

    (* `LocalSet`, not `LocalTee`: the alloc'd pointer must be consumed
       into the local, NOT left on the stack — every subsequent use
       re-fetches it via `LocalGet closure_idx`, and the comments below
       ("Stack is now [closure_idx, env_ptr]") assume an empty stack
       here. With `LocalTee` the dangling pointer made `closure_code`
       leave TWO values; this never failed before only because the #199
       closure path had never been validated by a real wasm engine
       end-to-end (static-only until #225 PR2). *)
    let closure_code = closure_alloc @ [LocalSet closure_idx] @ [
      (* Store function ID at offset 0 *)
      LocalGet closure_idx;
      I32Const (Int32.of_int lambda_slot);
      I32Store (2, 0);
    ] @ [
      (* Store environment pointer at offset 4 *)
      LocalGet closure_idx;
    ] @ env_code @ [
      (* env_code left env_ptr on stack, closure_idx is below it *)
      (* Stack is now [closure_idx, env_ptr] with env_ptr on top *)
      I32Store (2, 4);
      (* Return closure pointer *)
      LocalGet closure_idx;
    ] in

    Ok (ctx_final3, closure_code)

  | ExprApp (func_expr, args) ->
    (* Check for built-in WASI functions first. The intrinsic arms match on
       [intrinsic_callee], which is [None] for a name the program defines
       itself (#836). *)
    begin match intrinsic_callee ctx func_expr, func_expr with
      | Some id, _ when id.name = "print" && List.length args = 1 ->
        (* print(x) - print integer without newline *)
        let* (ctx_with_arg, arg_code) = gen_expr ctx (List.hd args) in

        (* Allocate temp local to hold the value *)
        let (ctx_with_temp, value_temp) = alloc_local ctx_with_arg "__print_value" in

        (* Ensure heap pointer is initialized *)
        let (ctx_with_heap, heap_idx) = ensure_heap_ptr ctx_with_temp in

        (* Get or create fd_write import - assume it's at index 0 for now *)
        let fd_write_idx = 0 in

        (* Generate WASI print code *)
        let print_code = arg_code @ [LocalSet value_temp] @
          Wasi_runtime.gen_print_int heap_idx value_temp fd_write_idx in

        Ok (ctx_with_heap, print_code)

      | Some id, _ when id.name = "println" && List.length args = 0 ->
        (* println() - print newline *)
        let (ctx_with_temp, temp_local) = alloc_local ctx "__println_temp" in
        (* Ensure heap pointer is initialized *)
        let (ctx_with_heap, heap_idx) = ensure_heap_ptr ctx_with_temp in
        let fd_write_idx = 0 in
        let println_code = Wasi_runtime.gen_println heap_idx fd_write_idx temp_local in
        Ok (ctx_with_heap, println_code)

      | Some id, _ when id.name = "println" && List.length args = 1 ->
        (* println(s) - print string and newline *)
        let* (ctx_with_arg, arg_code) = gen_expr ctx (List.hd args) in
        let (ctx_with_ptr, str_ptr) = alloc_local ctx_with_arg "__println_str_ptr" in
        let (ctx_with_temp, temp_local) = alloc_local ctx_with_ptr "__println_temp" in
        let (ctx_with_heap, heap_idx) = ensure_heap_ptr ctx_with_temp in
        let fd_write_idx = 0 in
        let print_code =
          arg_code @
          [LocalSet str_ptr] @
          Wasi_runtime.gen_print_str heap_idx str_ptr fd_write_idx temp_local @
          [Drop] @
          Wasi_runtime.gen_println heap_idx fd_write_idx temp_local
        in
        Ok (ctx_with_heap, print_code)

      | Some id, _ when id.name = "clock_now_ms" && List.length args = 1 ->
        (* ADR-015 S4a (#180): clock_now_ms(clock_id) -> Int ms. Lowers
           to a `wasi_snapshot_preview1.clock_time_get` call; the import
           is added on-demand at module assembly (S4b refactor), and the
           index lives in [ctx.wasi_func_indices] (no hardcoded idx).
           Under the S3 component path the reactor adapter bridges this
           to wasi:clocks. Effect row is `Time` (tracking-only). *)
        let* (ctx_with_arg, arg_code) = gen_expr ctx (List.hd args) in
        let (ctx_with_arg2, clock_arg_local) =
          alloc_local ctx_with_arg "__clock_id" in
        let (ctx_with_scratch, scratch_local) =
          alloc_local ctx_with_arg2 "__clock_scratch" in
        let (ctx_with_heap, heap_idx) = ensure_heap_ptr ctx_with_scratch in
        let clock_func_idx =
          try List.assoc "clock_time_get" ctx.wasi_func_indices
          with Not_found -> 1 (* defensive; pre-scan guarantees presence *)
        in
        let code =
          arg_code @ [LocalSet clock_arg_local] @
          Wasi_runtime.gen_clock_now_ms
            heap_idx clock_arg_local scratch_local clock_func_idx
        in
        Ok (ctx_with_heap, code)

      | Some id, _ when id.name = "net_shutdown" && List.length args = 2 ->
        (* ADR-015 S6b (#180): net_shutdown(fd, how) -> Int errno.
           Lowers to a `wasi_snapshot_preview1.sock_shutdown` import
           (on-demand, via the same Effect_sites pre-scan as the S4
           builtins). The command adapter bridges to `wasi:sockets/tcp`
           at runtime. Pure pass-through: push both args, call. *)
        let* (ctx_fd,  fd_code)  = gen_expr ctx     (List.nth args 0) in
        let* (ctx_how, how_code) = gen_expr ctx_fd  (List.nth args 1) in
        let sock_func_idx =
          try List.assoc "sock_shutdown" ctx.wasi_func_indices
          with Not_found -> 1
        in
        let code = fd_code @ how_code @ [Call sock_func_idx] in
        Ok (ctx_how, code)

      | Some id, _ when id.name = "file_open" && List.length args = 2 ->
        (* ADR-015 S5 (#485): file_open(path, oflags) -> Int fd.
           Lowers to wasi_snapshot_preview1.path_open against dirfd 3
           (first --dir preopen). Failure returns -errno. *)
        let* (ctx_p, path_code) = gen_expr ctx (List.nth args 0) in
        let* (ctx_o, oflags_code) = gen_expr ctx_p (List.nth args 1) in
        let (ctx1, path_local) = alloc_local ctx_o "__file_open_path" in
        let (ctx2, oflags_local) = alloc_local ctx1 "__file_open_oflags" in
        let (ctx3, opened_fd_local) = alloc_local ctx2 "__file_open_fd" in
        let (ctx4, errno_local) = alloc_local ctx3 "__file_open_errno" in
        let (ctx_h, heap_idx) = ensure_heap_ptr ctx4 in
        let path_open_idx =
          try List.assoc "path_open" ctx.wasi_func_indices
          with Not_found -> 1
        in
        let code =
          path_code @ [LocalSet path_local] @
          oflags_code @ [LocalSet oflags_local] @
          Wasi_runtime.gen_file_open
            heap_idx path_local oflags_local
            opened_fd_local errno_local path_open_idx
        in
        Ok (ctx_h, code)

      | Some id, _ when id.name = "file_fd_write" && List.length args = 2 ->
        (* ADR-015 S5 (#485): file_fd_write(fd, data) -> Int errno.
           Reuses the always-present fd_write import with a caller fd. *)
        let* (ctx_fd, fd_code) = gen_expr ctx (List.nth args 0) in
        let* (ctx_s, str_code) = gen_expr ctx_fd (List.nth args 1) in
        let (ctx1, fd_local) = alloc_local ctx_s "__file_fd_write_fd" in
        let (ctx2, str_local) = alloc_local ctx1 "__file_fd_write_str" in
        let (ctx3, temp_local) = alloc_local ctx2 "__file_fd_write_iov" in
        let (ctx_h, heap_idx) = ensure_heap_ptr ctx3 in
        let fd_write_idx =
          try List.assoc "fd_write" ctx.wasi_func_indices
          with Not_found -> 0
        in
        let code =
          fd_code @ [LocalSet fd_local] @
          str_code @ [LocalSet str_local] @
          Wasi_runtime.gen_file_fd_write
            heap_idx fd_local str_local fd_write_idx temp_local
        in
        Ok (ctx_h, code)

      | Some id, _ when id.name = "file_read" && List.length args = 2 ->
        (* ADR-015 S5 (#485): file_read(fd, max_len) -> String. *)
        let* (ctx_fd, fd_code) = gen_expr ctx (List.nth args 0) in
        let* (ctx_n, n_code) = gen_expr ctx_fd (List.nth args 1) in
        let (ctx1, fd_local) = alloc_local ctx_n "__file_read_fd" in
        let (ctx2, max_local) = alloc_local ctx1 "__file_read_max" in
        let (ctx3, iov_local) = alloc_local ctx2 "__file_read_iov" in
        let (ctx4, buf_local) = alloc_local ctx3 "__file_read_buf" in
        let (ctx5, n_local) = alloc_local ctx4 "__file_read_n" in
        let (ctx6, src_local) = alloc_local ctx5 "__file_read_src" in
        let (ctx7, dst_local) = alloc_local ctx6 "__file_read_dst" in
        let (ctx8, result_local) = alloc_local ctx7 "__file_read_res" in
        let (ctx_h, heap_idx) = ensure_heap_ptr ctx8 in
        let fd_read_idx =
          try List.assoc "fd_read" ctx.wasi_func_indices
          with Not_found -> 1
        in
        let code =
          fd_code @ [LocalSet fd_local] @
          n_code @ [LocalSet max_local] @
          Wasi_runtime.gen_file_read
            heap_idx fd_local max_local iov_local buf_local
            n_local src_local dst_local result_local fd_read_idx
        in
        Ok (ctx_h, code)

      | Some id, _ when id.name = "file_close" && List.length args = 1 ->
        (* ADR-015 S5 (#485): file_close(fd) -> Int errno. *)
        let* (ctx_fd, fd_code) = gen_expr ctx (List.hd args) in
        let fd_close_idx =
          try List.assoc "fd_close" ctx.wasi_func_indices
          with Not_found -> 1
        in
        let code = fd_code @ Wasi_runtime.gen_file_close fd_close_idx in
        Ok (ctx_fd, code)

      | Some id, _ when id.name = "net_recv" && List.length args = 2 ->
        (* #487: net_recv(fd, max_len) -> String. *)
        let* (ctx_fd, fd_code) = gen_expr ctx (List.nth args 0) in
        let* (ctx_n, n_code) = gen_expr ctx_fd (List.nth args 1) in
        let (ctx1, fd_local) = alloc_local ctx_n "__net_recv_fd" in
        let (ctx2, max_local) = alloc_local ctx1 "__net_recv_max" in
        let (ctx3, iov_local) = alloc_local ctx2 "__net_recv_iov" in
        let (ctx4, buf_local) = alloc_local ctx3 "__net_recv_buf" in
        let (ctx5, n_local) = alloc_local ctx4 "__net_recv_n" in
        let (ctx6, src_local) = alloc_local ctx5 "__net_recv_src" in
        let (ctx7, dst_local) = alloc_local ctx6 "__net_recv_dst" in
        let (ctx8, result_local) = alloc_local ctx7 "__net_recv_res" in
        let (ctx_h, heap_idx) = ensure_heap_ptr ctx8 in
        let sock_recv_idx =
          try List.assoc "sock_recv" ctx.wasi_func_indices
          with Not_found -> 1
        in
        let code =
          fd_code @ [LocalSet fd_local] @
          n_code @ [LocalSet max_local] @
          Wasi_runtime.gen_net_recv
            heap_idx fd_local max_local iov_local buf_local
            n_local src_local dst_local result_local sock_recv_idx
        in
        Ok (ctx_h, code)

      | Some id, _ when id.name = "net_send" && List.length args = 2 ->
        (* #487: net_send(fd, data) -> Int errno. *)
        let* (ctx_fd, fd_code) = gen_expr ctx (List.nth args 0) in
        let* (ctx_s, str_code) = gen_expr ctx_fd (List.nth args 1) in
        let (ctx1, fd_local) = alloc_local ctx_s "__net_send_fd" in
        let (ctx2, str_local) = alloc_local ctx1 "__net_send_str" in
        let (ctx3, temp_local) = alloc_local ctx2 "__net_send_iov" in
        let (ctx_h, heap_idx) = ensure_heap_ptr ctx3 in
        let sock_send_idx =
          try List.assoc "sock_send" ctx.wasi_func_indices
          with Not_found -> 1
        in
        let code =
          fd_code @ [LocalSet fd_local] @
          str_code @ [LocalSet str_local] @
          Wasi_runtime.gen_net_send
            heap_idx fd_local str_local temp_local sock_send_idx
        in
        Ok (ctx_h, code)

      | Some id, _ when id.name = "net_accept" && List.length args = 1 ->
        (* #487: net_accept(fd) -> Int new_fd (or -errno). *)
        let* (ctx_fd, fd_code) = gen_expr ctx (List.hd args) in
        let (ctx1, fd_local) = alloc_local ctx_fd "__net_accept_fd" in
        let (ctx2, opened_fd_local) = alloc_local ctx1 "__net_accept_out" in
        let (ctx3, errno_local) = alloc_local ctx2 "__net_accept_errno" in
        let (ctx_h, heap_idx) = ensure_heap_ptr ctx3 in
        let sock_accept_idx =
          try List.assoc "sock_accept" ctx.wasi_func_indices
          with Not_found -> 1
        in
        let code =
          fd_code @ [LocalSet fd_local] @
          Wasi_runtime.gen_net_accept
            heap_idx fd_local opened_fd_local errno_local sock_accept_idx
        in
        Ok (ctx_h, code)

      | Some id, _ when (id.name = "env_count" || id.name = "arg_count")
                        && List.length args = 1 ->
        (* ADR-015 S4b (#180): env_count(u: Unit) / arg_count(u: Unit)
           — i32 count returns. Lower to the matching
           `wasi_snapshot_preview1.{environ,args}_sizes_get` import
           (added on-demand at module assembly; idx looked up in
           [ctx.wasi_func_indices]). The Unit arg satisfies the
           zero-param-fn collapse wart; it is evaluated but its value
           is unused. String accessors env_at/arg_at are below. *)
        let wasi_name =
          if id.name = "env_count" then "environ_sizes_get"
          else "args_sizes_get"
        in
        let sizes_func_idx =
          try List.assoc wasi_name ctx.wasi_func_indices
          with Not_found -> 1
        in
        let* (ctx_with_arg, arg_code) = gen_expr ctx (List.hd args) in
        let (ctx_with_scratch, scratch_local) =
          alloc_local ctx_with_arg ("__" ^ id.name ^ "_scratch") in
        let (ctx_with_heap, heap_idx) = ensure_heap_ptr ctx_with_scratch in
        let code =
          arg_code @ [Drop] @
          Wasi_runtime.gen_count_via_sizes_get
            heap_idx scratch_local sizes_func_idx
        in
        Ok (ctx_with_heap, code)

      | Some id, _ when (id.name = "string_length"
                         || id.name = "__builtin:string_len")
                        && List.length args = 1 ->
        (* #831 / ADR-0029: a String's length is its number of Unicode
           scalar values. `string_length` is String-only; `len` on a String
           reaches here as `__builtin:string_len`
           (Typecheck.elab_poly_builtin), while `len` on an array keeps the
           length-word read below. Validates the string (traps on ill-formed
           UTF-8) and counts. *)
        let* (c1, s_code) = gen_expr ctx (List.hd args) in
        let (c2, src) = alloc_local c1 "__slen_src" in
        let (c3, cnt) = alloc_local c2 "__slen_cnt" in
        let (c4, count) = gen_scalar_count c3 ~src ~cnt in
        Ok (c4, s_code @ [ LocalSet src ] @ count @ [ LocalGet cnt ])

      | Some id, _ when id.name = "len" && List.length args = 1 ->
        (* `len` on an array (or on a value whose type the checker did not
           resolve to String; see docs/UNICODE-STRINGS.adoc).
           STDLIB-04e (#332) wasm-backend lowering. AS string layout is
           `[len: i32][bytes...]` at the pointer the arg evaluates to —
           reading the length is one i32.load at offset 0. The interp
           binding (lib/interp.ml) was wired in #362; this handler is
           the codegen sibling so tests/codegen/*.affine fixtures that
           call string_length (env_at / arg_at / env_count_and_at) can
           compile end-to-end.

           `len` (the polymorphic length, issue #135) lowers identically:
           AS arrays share the same `[len: i32][elems...]` header (the
           list-concat handler above relies on exactly this), so reading
           length is the same single i32.load whether `len` is applied to a
           String or an array. Sharing the arm unblocks the stdlib string
           layer (starts_with/ends_with/substring/split/join, which call
           `len` on both strings and arrays) for the wasm backend — the
           string-wall slice-8 residual flagged in the migration ledger. *)
        let* (ctx_with_arg, arg_code) = gen_expr ctx (List.hd args) in
        Ok (ctx_with_arg, arg_code @ [I32Load (2, 0)])

      | Some id, _ when id.name = "utf8_byte_length" && List.length args = 1 ->
        (* Unicode / UTF-8 octet primitives (docs/UNICODE-STRINGS.adoc).
           A wasm String *is* its UTF-8 octets, so the count is the length
           word — but only for a well-formed string, so validate first
           (trapping like the interpreter errors) and then read it. *)
        let* (c1, s_code) = gen_expr ctx (List.hd args) in
        let (c2, src) = alloc_local c1 "__u8len_src" in
        let (c3, cp)  = alloc_local c2 "__u8len_cp"  in
        let (c4, scan) = gen_utf8_decode_loop c3 ~src ~cp ~on_cp:[] in
        Ok (c4, s_code @ [ LocalSet src ] @ scan @ [ LocalGet src; I32Load (2, 0) ])

      | Some id, _ when id.name = "code_points" && List.length args = 1 ->
        (* Two strict decode passes: count the scalar values, allocate the
           `[len: i32][i32 cells...]` array (the ExprArray layout), fill it. *)
        let* (c1, s_code) = gen_expr ctx (List.hd args) in
        let (c2, heap_idx) = ensure_heap_ptr c1 in
        let (c3, src) = alloc_local c2 "__cps_src" in
        let (c4, cp)  = alloc_local c3 "__cps_cp"  in
        let (c5, cnt) = alloc_local c4 "__cps_cnt" in
        let (c6, dst) = alloc_local c5 "__cps_dst" in
        let (c7, j)   = alloc_local c6 "__cps_j"   in
        let (c8, count_pass) =
          gen_utf8_decode_loop c7 ~src ~cp
            ~on_cp:[ LocalGet cnt; I32Const 1l; I32Add; LocalSet cnt ] in
        let (c9, fill_pass) =
          gen_utf8_decode_loop c8 ~src ~cp
            ~on_cp:[ LocalGet dst; LocalGet j; I32Const 4l; I32Mul; I32Add;
                     LocalGet cp; I32Store (2, 4);
                     LocalGet j; I32Const 1l; I32Add; LocalSet j ] in
        Ok (c9,
            s_code @ [ LocalSet src; I32Const 0l; LocalSet cnt ] @ count_pass @
            [ GlobalGet heap_idx; LocalSet dst;
              GlobalGet heap_idx; I32Const 4l;
              LocalGet cnt; I32Const 4l; I32Mul; I32Add; I32Add;
              GlobalSet heap_idx;
              LocalGet dst; LocalGet cnt; I32Store (2, 0);
              I32Const 0l; LocalSet j ] @ fill_pass @ [ LocalGet dst ])

      | Some id, _ when id.name = "string_from_code_points"
                        && List.length args = 1 ->
        (* Inverse of code_points: validate every cell is a Unicode scalar
           value (trap otherwise, like the interpreter's error), sum the
           UTF-8 widths, allocate `[len][bytes]`, encode. *)
        let* (c1, a_code) = gen_expr ctx (List.hd args) in
        let (c2, heap_idx) = ensure_heap_ptr c1 in
        let (c3, arr) = alloc_local c2 "__sfc_arr" in
        let (c4, cnt) = alloc_local c3 "__sfc_cnt" in
        let (c5, j)   = alloc_local c4 "__sfc_j"   in
        let (c6, v)   = alloc_local c5 "__sfc_v"   in
        let (c7, w)   = alloc_local c6 "__sfc_w"   in
        let (c8, dst) = alloc_local c7 "__sfc_dst" in
        let (c9, pos) = alloc_local c8 "__sfc_pos" in
        let over_cells body =
          [ I32Const 0l; LocalSet j;
            Block (BtEmpty, [ Loop (BtEmpty,
              [ LocalGet j; LocalGet cnt; I32GeS; BrIf 1;
                LocalGet arr; LocalGet j; I32Const 4l; I32Mul; I32Add;
                I32Load (2, 4); LocalSet v ] @ body @
              [ LocalGet j; I32Const 1l; I32Add; LocalSet j; Br 0 ]) ]) ] in
        let validate = trap_unless_scalar v in
        (* width = 1 + [v >= 0x80] + [v >= 0x800] + [v >= 0x10000] *)
        let add_width =
          [ LocalGet w; I32Const 1l; I32Add;
            LocalGet v; I32Const 0x80l; I32GeS; I32Add;
            LocalGet v; I32Const 0x800l; I32GeS; I32Add;
            LocalGet v; I32Const 0x10000l; I32GeS; I32Add; LocalSet w ] in
        let encode = utf8_encode_scalar ~v ~dst ~pos in
        Ok (c9,
            a_code @ [ LocalSet arr; LocalGet arr; I32Load (2, 0); LocalSet cnt;
                       I32Const 0l; LocalSet w ] @
            over_cells (validate @ add_width) @
            [ GlobalGet heap_idx; LocalSet dst;
              GlobalGet heap_idx; I32Const 4l; LocalGet w; I32Add; I32Add;
              GlobalSet heap_idx;
              LocalGet dst; LocalGet w; I32Store (2, 0);
              I32Const 0l; LocalSet pos ] @
            over_cells encode @ [ LocalGet dst ])

      | Some id, _ when id.name = "string_char_code_at"
                        && List.length args = 2 ->
        (* #831 / ADR-0029: the Unicode scalar value at code-point index
           `i`, or -1 out of range (the sentinel the interpreter and the JS
           backends share). One strict decode pass; ill-formed UTF-8 traps.
           (Before #831 this read the octet at byte offset `i`; octets are
           now `utf8_byte_length` and stdlib/utf8.affine.) *)
        let* (ctx1, s_code) = gen_expr ctx  (List.nth args 0) in
        let* (ctx2, i_code) = gen_expr ctx1 (List.nth args 1) in
        let (c3, src) = alloc_local ctx2 "__scca_src" in
        let (c4, idx) = alloc_local c3 "__scca_idx" in
        let (c5, res) = alloc_local c4 "__scca_res" in
        let (c6, scan) = gen_scalar_at c5 ~src ~idx ~res in
        Ok (c6, s_code @ [ LocalSet src ] @ i_code @ [ LocalSet idx ] @ scan
                @ [ LocalGet res ])

      | Some id, _ when id.name = "string_get" && List.length args = 2 ->
        (* #831 / ADR-0029: the scalar at code-point index `i` as a Char (an
           i32 holding the scalar value); out of range traps, as the
           interpreter raises IndexOutOfBounds and the JS backends throw. *)
        let* (ctx1, s_code) = gen_expr ctx  (List.nth args 0) in
        let* (ctx2, i_code) = gen_expr ctx1 (List.nth args 1) in
        let (c3, src) = alloc_local ctx2 "__sget_src" in
        let (c4, idx) = alloc_local c3 "__sget_idx" in
        let (c5, res) = alloc_local c4 "__sget_res" in
        let (c6, scan) = gen_scalar_at c5 ~src ~idx ~res in
        Ok (c6, s_code @ [ LocalSet src ] @ i_code @ [ LocalSet idx ] @ scan
                @ [ LocalGet res; I32Const (-1l); I32Eq;
                    If (BtEmpty, [ Unreachable ], []);
                    LocalGet res ])

      | Some id, _ when id.name = "int_to_char" && List.length args = 1 ->
        (* #831 / ADR-0029: a Char is a Unicode scalar value held in an i32,
           so this is the identity on scalars and traps on anything else
           (the interpreter errors and the JS backends throw). *)
        let* (c1, n_code) = gen_expr ctx (List.hd args) in
        let (c2, v) = alloc_local c1 "__i2c_v" in
        Ok (c2, n_code @ [ LocalSet v ] @ trap_unless_scalar v @ [ LocalGet v ])

      | Some id, _ when id.name = "char_to_int"
                        && List.length args = 1 ->
        (* PHASE-F string-wall slice 1. `char_to_int` is identity on the
           wasm value lattice: a Char is already an i32 byte code (cf. the
           `LitChar` lowering to `I32Const (Char.code c)`), and
           `string_char_code_at` likewise yields the raw code. Evaluate the
           argument and leave its value in place — no conversion
           instruction is required. Faithful to the interp oracle
           (`Char.code`) for every value the wasm backend can produce. *)
        let* (ctx_with_arg, arg_code) = gen_expr ctx (List.hd args) in
        Ok (ctx_with_arg, arg_code)

      | Some id, _ when (id.name = "string_from_char_code"
                         || id.name = "char_to_string")
                        && List.length args = 1 ->
        (* #831 / ADR-0029: the one-scalar String of `n`, the inverse of
           `string_char_code_at` (and, since a Char is an i32 holding a
           scalar value, `char_to_string` as well); traps unless `n` is a Unicode scalar value
           (the interpreter errors and the JS backends throw). Allocates
           `[len][1..4 octets]` (8 bytes covers every width). *)
        let* (ctx_n, n_code) = gen_expr ctx (List.hd args) in
        let (ctx_a, alloc_code) = gen_heap_alloc ctx_n 8 in
        let (c1, dst) = alloc_local ctx_a "__sfcc_ptr" in
        let (c2, v)   = alloc_local c1 "__sfcc_val" in
        let (c3, pos) = alloc_local c2 "__sfcc_pos" in
        Ok (c3,
            n_code @ [ LocalSet v ] @ trap_unless_scalar v @
            alloc_code @ [ LocalSet dst; I32Const 0l; LocalSet pos ] @
            utf8_encode_scalar ~v ~dst ~pos @
            [ LocalGet dst; LocalGet pos; I32Store (2, 0); LocalGet dst ])

      | Some id, _ when id.name = "__builtin:string_slice"
                        && List.length args = 3 ->
        (* #560: `slice(s, lo, hi)` on a String, after
           Typecheck.elaborate_string_concat picked the String case of the
           polymorphic builtin. Half-open [lo, hi); a negative index counts
           from the end; both are clamped. #831 / ADR-0029: the indices count
           Unicode scalar values, as on the interpreter and the JS backends:
             n      = scalar count
             norm i = i < 0 ? max 0 (n + i) : min i n
             hi'    = lo + max 0 (norm hi - norm lo)
           then the bytes between the two scalar offsets are copied. *)
        let* (ctx1, s_code)  = gen_expr ctx  (List.nth args 0) in
        let* (ctx2, lo_code) = gen_expr ctx1 (List.nth args 1) in
        let* (ctx3, hi_code) = gen_expr ctx2 (List.nth args 2) in
        let (c4, src)  = alloc_local ctx3 "__sslc_src"  in
        let (c5, n)    = alloc_local c4   "__sslc_n"    in
        let (c6, lo)   = alloc_local c5   "__sslc_lo"   in
        let (c7, hi)   = alloc_local c6   "__sslc_hi"   in
        let (c8, boff) = alloc_local c7   "__sslc_boff" in
        let (c9, eoff) = alloc_local c8   "__sslc_eoff" in
        let (c10, count) = gen_scalar_count c9 ~src ~cnt:n in
        let (c11, offs) =
          gen_scalar_offsets c10 ~src ~a:lo ~b:hi ~boff ~eoff in
        let (c12, copy) = gen_byte_range_string c11 ~src ~boff ~eoff in
        (* local := (local < 0) ? max(0, n + local) : min(local, n) *)
        let norm v =
          [ LocalGet v; I32Const 0l; I32LtS;
            If (BtEmpty,
              [ LocalGet n; LocalGet v; I32Add; I32Const 0l;
                LocalGet n; LocalGet v; I32Add; I32Const 0l; I32GtS;
                Select; LocalSet v ],
              [ LocalGet v; LocalGet n; LocalGet v; LocalGet n; I32LtS;
                Select; LocalSet v ]) ] in
        let code =
          s_code  @ [LocalSet src] @
          lo_code @ [LocalSet lo] @
          hi_code @ [LocalSet hi] @
          count @ norm lo @ norm hi @
          (* hi := max(lo, hi) *)
          [ LocalGet hi; LocalGet lo; LocalGet hi; LocalGet lo; I32GtS;
            Select; LocalSet hi ] @
          offs @ copy
        in
        Ok (c12, code)

      | Some id, _ when String.length id.name > 17
                        && String.sub id.name 0 17 = "__len_unresolved:" ->
        (* #831: `len` whose argument the checker did not resolve to a String
           or an array (e.g. a type parameter). Core wasm would have to pick
           the octet length word or the scalar count blind, so it refuses by
           name rather than risk the pre-#831 octet answer. *)
        let tname = String.sub id.name 17 (String.length id.name - 17) in
        Error (UnsupportedFeature (Printf.sprintf
          "len on %s is not lowered on the core-WASM backend: it cannot tell \
           a String (whose length counts Unicode scalar values, #831) from an \
           array here. Give the argument a concrete String or array type."
          tname))

      | Some id, _ when String.length id.name > 19
                        && String.sub id.name 0 19 = "__show_unsupported:" ->
        (* #560: `show` on a type whose rendering the backends do not agree
           on (the interpreter quotes Strings and Chars and prints Float 3.0
           as "3."; the Deno backend does not), so core WASM refuses it by
           name rather than pick one. Int and Bool are lowered. *)
        let tname = String.sub id.name 19 (String.length id.name - 19) in
        Error (UnsupportedFeature (Printf.sprintf
          "show on %s is not lowered on the core-WASM backend (its output \
           differs between backends; only Int and Bool are lowered). Use \
           the type's own to-string function, e.g. float_to_string. (#560)"
          tname))

      | Some id, _ when id.name = "string_sub"
                        && List.length args = 3 ->
        (* PHASE-F string-wall slice 3, re-based on code points by #831 /
           ADR-0029. `string_sub(s, start, length)` returns `length` Unicode
           scalar values from code-point index `start`, both clamped to the
           source, matching the interp oracle (lib/interp.ml):
             slen   = scalar count of s
             start' = max 0 (min start slen)
             length'= max 0 (min length (slen - start'))
           It therefore never cuts a character. One validating count pass,
           one pass for the two byte offsets, then the byte copy.
           `min`/`max` use `Select` over the operand pair (no side
           effects). *)
        let* (ctx1, s_code)     = gen_expr ctx  (List.nth args 0) in
        let* (ctx2, start_code) = gen_expr ctx1 (List.nth args 1) in
        let* (ctx3, len_code)   = gen_expr ctx2 (List.nth args 2) in
        let (c4, src)    = alloc_local ctx3 "__ssub_src"   in
        let (c5, slen)   = alloc_local c4   "__ssub_slen"  in
        let (c6, start_) = alloc_local c5   "__ssub_start" in
        let (c7, len_)   = alloc_local c6   "__ssub_len"   in
        let (c8, tmp)    = alloc_local c7   "__ssub_tmp"   in
        let (c9, boff)   = alloc_local c8   "__ssub_boff"  in
        let (c10, eoff)  = alloc_local c9   "__ssub_eoff"  in
        let (c11, count) = gen_scalar_count c10 ~src ~cnt:slen in
        let (c12, offs) =
          gen_scalar_offsets c11 ~src ~a:start_ ~b:len_ ~boff ~eoff in
        let (c13, copy) = gen_byte_range_string c12 ~src ~boff ~eoff in
        (* min(a,b) via Select: stack [a; b; a<b] -> a<b ? a : b *)
        let imin_into a_get b_get dst_local =
          a_get @ b_get @ a_get @ b_get @ [ I32LtS; Select; LocalSet dst_local ] in
        (* max(x, 0) via Select: stack [x; 0; x>0] -> x>0 ? x : 0 *)
        let imax0_into x_get dst_local =
          x_get @ [ I32Const 0l ] @ x_get @ [ I32Const 0l; I32GtS; Select; LocalSet dst_local ] in
        let code =
          s_code @ [LocalSet src] @
          start_code @ [LocalSet start_] @   (* start_ temporarily = raw start *)
          len_code @ [LocalSet len_] @       (* len_ temporarily = raw length *)
          count @
          (* start' = max(0, min(raw_start, slen)) *)
          imin_into [LocalGet start_] [LocalGet slen] tmp @
          imax0_into [LocalGet tmp] start_ @
          (* length' = max(0, min(raw_length, slen - start')) *)
          imin_into [LocalGet len_]
                    [LocalGet slen; LocalGet start_; I32Sub] tmp @
          imax0_into [LocalGet tmp] len_ @
          (* len_ := start' + length', the end index *)
          [ LocalGet start_; LocalGet len_; I32Add; LocalSet len_ ] @
          offs @ copy
        in
        Ok (c13, code)

      | Some id, _ when (id.name = "to_lowercase" || id.name = "to_uppercase")
                        && List.length args = 1 ->
        (* PHASE-F string-wall slice 4: ASCII case-folding — a copy-with-
           transform over the runtime-length idiom established in slice 3
           (`string_sub`). `to_lowercase` / `to_uppercase` allocate
           `4 + slen` bytes and copy each byte through a *branchless* ASCII
           case shift, matching the interp oracle (lib/interp.ml:
           `String.{lowercase,uppercase}_ascii`):
             lowercase c = c + 32 * ((c >= 'A') & (c <= 'Z'))   ['A'..'Z' -> +32]
             uppercase c = c - 32 * ((c >= 'a') & (c <= 'z'))   ['a'..'z' -> -32]
           The in-range test is a 0/1 product (`I32And` of two `I32{Ge,Le}S`),
           so bytes outside the letter range (incl. non-ASCII bytes >= 128
           read via `I32Load8U`) pass through unchanged — exactly the
           ASCII-only semantics. *)
        let lower = id.name = "to_lowercase" in
        let* (ctx1, s_code) = gen_expr ctx (List.hd args) in
        let (ctx2, heap_idx) = ensure_heap_ptr ctx1 in
        let (c3, src)  = alloc_local ctx2 "__scase_src"  in
        let (c4, slen) = alloc_local c3   "__scase_slen" in
        let (c5, dst)  = alloc_local c4   "__scase_dst"  in
        let (c6, k)    = alloc_local c5   "__scase_k"    in
        let (c7, c)    = alloc_local c6   "__scase_c"    in
        (* transform: leave the case-shifted byte on the stack from `c` *)
        let lo, hi, combine =
          if lower then 65l, 90l, I32Add    (* 'A'..'Z' -> +32 *)
          else          97l, 122l, I32Sub   (* 'a'..'z' -> -32 *)
        in
        let transform =
          [ LocalGet c;
            LocalGet c; I32Const lo; I32GeS;
            LocalGet c; I32Const hi; I32LeS;
            I32And; I32Const 32l; I32Mul;
            combine ]
        in
        let loop_body =
          [ LocalGet k; LocalGet slen; I32GeS; BrIf 1;
            (* c = src[4 + k] *)
            LocalGet src; LocalGet k; I32Add; I32Load8U (0, 4); LocalSet c;
            (* dst slot address (store uses static +4): dst + k *)
            LocalGet dst; LocalGet k; I32Add ]
          @ transform
          @ [ I32Store8 (0, 4);
              LocalGet k; I32Const 1l; I32Add; LocalSet k;
              Br 0 ]
        in
        let code =
          s_code @ [LocalSet src] @
          [ LocalGet src; I32Load (2, 0); LocalSet slen;
            (* dst = heap; heap += 4 + slen *)
            GlobalGet heap_idx; LocalSet dst;
            GlobalGet heap_idx; I32Const 4l; LocalGet slen; I32Add; I32Add;
            GlobalSet heap_idx;
            (* dst[0] = slen *)
            LocalGet dst; LocalGet slen; I32Store (2, 0);
            I32Const 0l; LocalSet k;
            Block (BtEmpty, [ Loop (BtEmpty, loop_body) ]);
            LocalGet dst ]
        in
        Ok (c7, code)

      | Some id, _ when id.name = "trim"
                        && List.length args = 1 ->
        (* PHASE-F string-wall slice 5: `trim` — scan-for-bounds then copy,
           over the slice-3 runtime-length idiom. Matches the interp oracle
           (lib/interp.ml: `String.trim`), whose whitespace set is
           {space 32, tab 9, newline 10, form-feed 12, carriage-return 13}.
           Two flat scans (front for `lo`, back for `hi` exclusive) bracket
           the non-whitespace core; then a slice-3-style byte copy of
           `[lo, hi)` into a freshly-allocated `4 + (hi - lo)` block. If the
           whole string is whitespace, `lo == hi` and the result is empty. *)
        let* (ctx1, s_code) = gen_expr ctx (List.hd args) in
        let (ctx2, heap_idx) = ensure_heap_ptr ctx1 in
        let (c3, src)  = alloc_local ctx2 "__trim_src"  in
        let (c4, slen) = alloc_local c3   "__trim_slen" in
        let (c5, lo)   = alloc_local c4   "__trim_lo"   in
        let (c6, hi)   = alloc_local c5   "__trim_hi"   in
        let (c7, c)    = alloc_local c6   "__trim_c"    in
        let (c8, dst)  = alloc_local c7   "__trim_dst"  in
        let (c9, k)    = alloc_local c8   "__trim_k"    in
        (* is_ws: leaves 0/1 on the stack from the byte in `c` *)
        let is_ws =
          [ LocalGet c; I32Const 32l; I32Eq;
            LocalGet c; I32Const 9l;  I32Eq; I32Or;
            LocalGet c; I32Const 10l; I32Eq; I32Or;
            LocalGet c; I32Const 12l; I32Eq; I32Or;
            LocalGet c; I32Const 13l; I32Eq; I32Or ] in
        let code =
          s_code @ [LocalSet src] @
          [ LocalGet src; I32Load (2, 0); LocalSet slen;
            (* lo = first non-whitespace index from the front *)
            I32Const 0l; LocalSet lo;
            Block (BtEmpty, [ Loop (BtEmpty,
              [ LocalGet lo; LocalGet slen; I32GeS; BrIf 1;
                LocalGet src; LocalGet lo; I32Add; I32Load8U (0, 4); LocalSet c ]
              @ is_ws @ [ I32Eqz; BrIf 1;       (* stop at first non-ws *)
                LocalGet lo; I32Const 1l; I32Add; LocalSet lo;
                Br 0 ]) ]);
            (* hi (exclusive) = scan back from slen past trailing whitespace *)
            LocalGet slen; LocalSet hi;
            Block (BtEmpty, [ Loop (BtEmpty,
              [ LocalGet hi; LocalGet lo; I32LeS; BrIf 1;
                LocalGet src; LocalGet hi; I32Const 1l; I32Sub; I32Add;
                I32Load8U (0, 4); LocalSet c ]
              @ is_ws @ [ I32Eqz; BrIf 1;       (* stop at first non-ws *)
                LocalGet hi; I32Const 1l; I32Sub; LocalSet hi;
                Br 0 ]) ]);
            (* dst = heap; heap += 4 + (hi - lo) *)
            GlobalGet heap_idx; LocalSet dst;
            GlobalGet heap_idx; I32Const 4l; LocalGet hi; LocalGet lo; I32Sub;
            I32Add; I32Add; GlobalSet heap_idx;
            (* dst[0] = hi - lo *)
            LocalGet dst; LocalGet hi; LocalGet lo; I32Sub; I32Store (2, 0);
            (* copy [lo, hi): for k in 0..(hi-lo): dst[4+k] = src[4+lo+k] *)
            I32Const 0l; LocalSet k;
            Block (BtEmpty, [ Loop (BtEmpty,
              [ LocalGet k; LocalGet hi; LocalGet lo; I32Sub; I32GeS; BrIf 1;
                LocalGet dst; LocalGet k; I32Add;
                LocalGet src; LocalGet lo; I32Add; LocalGet k; I32Add;
                I32Load8U (0, 4);
                I32Store8 (0, 4);
                LocalGet k; I32Const 1l; I32Add; LocalSet k;
                Br 0 ]) ]);
            LocalGet dst ]
        in
        Ok (c9, code)

      | Some id, _ when id.name = "string_find"
                        && List.length args = 2 ->
        (* PHASE-F string-wall slice 6: substring search (read-side, no
           allocation). `string_find(haystack, needle)` returns the index of
           the first occurrence of `needle` in `haystack`, or -1. Matches the
           interp oracle (lib/interp.ml, fixed in this same change so an empty
           needle returns 0 instead of crashing): nlen = 0 -> 0; nlen > hlen
           -> -1; otherwise the first start index whose `nlen`-byte window
           equals the needle, else -1.

           Control flow is kept *flat-safe* — no `Br` out of an `If`:
           * inner loop AND-accumulates a match flag over all `nlen` bytes
             (no early break);
           * outer loop exits at the top on "already found" (`res != -1`) or
             "past the last start" (`i > hlen - nlen`, which also covers
             nlen > hlen since the bound is then negative);
           * the result update is the branchless `res = m ? i : res` via
             `Select` (only fires once — the next outer iteration exits on the
             res-check, so `res` keeps the FIRST match).
           For nlen = 0 the inner loop runs zero times (m stays 1) and the
           first outer iteration yields res = 0, matching the oracle. *)
        let* (ctx1, h_code) = gen_expr ctx  (List.nth args 0) in
        let* (ctx2, n_code) = gen_expr ctx1 (List.nth args 1) in
        let (c3,  hay)  = alloc_local ctx2 "__sfind_hay"  in
        let (c4,  ndl)  = alloc_local c3   "__sfind_ndl"  in
        let (c5,  hlen) = alloc_local c4   "__sfind_hlen" in
        let (c6,  nlen) = alloc_local c5   "__sfind_nlen" in
        let (c7,  res)  = alloc_local c6   "__sfind_res"  in
        let (c8,  i)    = alloc_local c7   "__sfind_i"    in
        let (c9,  j)    = alloc_local c8   "__sfind_j"    in
        let (c10, m)    = alloc_local c9   "__sfind_m"    in
        (* #831 / ADR-0029: the byte search above is exact on well-formed
           UTF-8 (a well-formed needle can only match at a scalar boundary);
           validate both strings (trap on ill-formed) and map the byte offset
           of the match to its code-point index: the number of scalars that
           start before it. *)
        let (c11, cp)  = alloc_local c10 "__sfind_cp"  in
        let (c12, pos) = alloc_local c11 "__sfind_pos" in
        let (c13, k)   = alloc_local c12 "__sfind_k"   in
        let (c14, check_needle) =
          gen_utf8_decode_loop c13 ~src:ndl ~cp ~on_cp:[] in
        let (c15, to_index) =
          gen_utf8_decode_loop ~i:pos c14 ~src:hay ~cp
            ~on_cp:[ LocalGet pos; LocalGet res; I32LtS;
                     If (BtEmpty,
                       [ LocalGet k; I32Const 1l; I32Add; LocalSet k ], []) ] in
        (* inner: m := (haystack[i .. i+nlen) == needle), via AND-accumulation *)
        let inner =
          [ I32Const 1l; LocalSet m;
            I32Const 0l; LocalSet j;
            Block (BtEmpty, [ Loop (BtEmpty,
              [ LocalGet j; LocalGet nlen; I32GeS; BrIf 1;
                (* m = m & (hay[i+j] == ndl[j]) *)
                LocalGet m;
                LocalGet hay; LocalGet i; LocalGet j; I32Add; I32Add;
                I32Load8U (0, 4);
                LocalGet ndl; LocalGet j; I32Add; I32Load8U (0, 4);
                I32Eq; I32And; LocalSet m;
                LocalGet j; I32Const 1l; I32Add; LocalSet j;
                Br 0 ]) ]) ] in
        let code =
          h_code @ [LocalSet hay] @ n_code @ [LocalSet ndl] @
          [ LocalGet hay; I32Load (2, 0); LocalSet hlen;
            LocalGet ndl; I32Load (2, 0); LocalSet nlen;
            I32Const (-1l); LocalSet res;
            I32Const 0l; LocalSet i;
            Block (BtEmpty, [ Loop (BtEmpty,
              [ (* exit if already found *)
                LocalGet res; I32Const (-1l); I32Ne; BrIf 1;
                (* exit if i > hlen - nlen (covers nlen > hlen: bound < 0) *)
                LocalGet i; LocalGet hlen; LocalGet nlen; I32Sub; I32GtS; BrIf 1 ]
              @ inner @
              [ (* res = m ? i : res  (first match only) *)
                LocalGet i; LocalGet res; LocalGet m; Select; LocalSet res;
                LocalGet i; I32Const 1l; I32Add; LocalSet i;
                Br 0 ]) ]);
          ] @ check_needle @
          [ I32Const 0l; LocalSet k ] @ to_index @
          (* res < 0 ? -1 : k *)
          [ LocalGet k; I32Const (-1l);
            LocalGet res; I32Const 0l; I32GeS; Select ]
        in
        Ok (c15, code)

      | Some id, _ when (id.name = "int_to_string"
                         || id.name = "__builtin:int_to_string")
                        && List.length args = 1 ->
        (* PHASE-F string-wall slice 7: decimal rendering. `int_to_string(n)`
           produces the base-10 text of an i32 — matching the interp oracle
           (`string_of_int`). Built on the slice-3 allocation idiom.

           INT_MIN safety: the magnitude of `INT_MIN` (-2147483648) is not
           representable as a positive i32, so we never negate into positive
           space. Instead we work with the *non-positive* magnitude
           `m = (n < 0) ? n : -n` (m <= 0 for all inputs incl. INT_MIN), and
           each digit is `48 - (m % 10)` (i32 `rem_s` truncates toward zero,
           so `m % 10 <= 0`, and `48 - (m%10) = '0' + digit`). `m / 10`
           (`div_s`) never traps here (divisor 10 != 0, and the only trapping
           `div_s` case, INT_MIN / -1, never occurs).

           Both loops are *do-while* (`Loop [ body; cond; BrIf 0 ]`), so they
           run at least once — giving `n = 0` the digit count 1 and the single
           byte '0' with no special case. Digits come out least-significant
           first, so they are written *backwards* from the last byte. *)
        let* (ctx1, n_code) = gen_expr ctx (List.hd args) in
        let (ctx2, heap_idx) = ensure_heap_ptr ctx1 in
        let (c3,  n)    = alloc_local ctx2 "__i2s_n"    in
        let (c4,  neg)  = alloc_local c3   "__i2s_neg"  in
        let (c5,  m)    = alloc_local c4   "__i2s_m"    in
        let (c6,  dc)   = alloc_local c5   "__i2s_dc"   in
        let (c7,  tmp)  = alloc_local c6   "__i2s_tmp"  in
        let (c8,  len)  = alloc_local c7   "__i2s_len"  in
        let (c9,  dst)  = alloc_local c8   "__i2s_dst"  in
        let (c10, wpos) = alloc_local c9   "__i2s_wpos" in
        let code =
          n_code @ [LocalSet n] @
          [ (* neg = n < 0 *)
            LocalGet n; I32Const 0l; I32LtS; LocalSet neg;
            (* m = neg ? n : (0 - n)  — non-positive magnitude (INT_MIN-safe) *)
            LocalGet n;
            I32Const 0l; LocalGet n; I32Sub;
            LocalGet n; I32Const 0l; I32LtS;
            Select; LocalSet m;
            (* dc = decimal digit count (do-while: >= 1, so 0 -> one digit) *)
            LocalGet m; LocalSet tmp;
            I32Const 0l; LocalSet dc;
            Loop (BtEmpty, [
              LocalGet dc; I32Const 1l; I32Add; LocalSet dc;
              LocalGet tmp; I32Const 10l; I32DivS; LocalSet tmp;
              LocalGet tmp; BrIf 0 ]);
            (* len = dc + neg *)
            LocalGet dc; LocalGet neg; I32Add; LocalSet len;
            (* dst = heap; heap += 4 + len *)
            GlobalGet heap_idx; LocalSet dst;
            GlobalGet heap_idx; I32Const 4l; LocalGet len; I32Add; I32Add;
            GlobalSet heap_idx;
            (* dst[0] = len *)
            LocalGet dst; LocalGet len; I32Store (2, 0);
            (* write digits backwards: wpos = dst + 4 + len - 1 (absolute) *)
            LocalGet dst; I32Const 4l; I32Add; LocalGet len; I32Add;
            I32Const 1l; I32Sub; LocalSet wpos;
            Loop (BtEmpty, [
              (* [wpos] = '0' + digit = 48 - (m % 10) *)
              LocalGet wpos;
              I32Const 48l; LocalGet m; I32Const 10l; I32RemS; I32Sub;
              I32Store8 (0, 0);
              LocalGet m; I32Const 10l; I32DivS; LocalSet m;
              LocalGet wpos; I32Const 1l; I32Sub; LocalSet wpos;
              LocalGet m; BrIf 0 ]);
            (* leading '-' at dst+4 when negative (else-branch is a no-op) *)
            LocalGet neg;
            If (BtEmpty,
                [ LocalGet dst; I32Const 45l; I32Store8 (0, 4) ],
                [ Nop ]);
            LocalGet dst ]
        in
        Ok (c10, code)

      | Some id, _ when id.name = "float_to_string"
                        && List.length args = 1 ->
        (* #643: shortest round-trip rendering, the same text as Bun's
           `String(x)` and the interpreter. The printer is emitted once per
           module by [Wasm_dtoa]; this call is patched to its index when the
           module is assembled. It allocates from the bump heap. *)
        let* (ctx1, x_code) = gen_expr ctx (List.hd args) in
        let (ctx2, _heap_idx) = ensure_heap_ptr ctx1 in
        Ok (ctx2, x_code @ [Call Wasm_dtoa.call_sentinel])

      | Some id, _ when (id.name = "env_at" || id.name = "arg_at")
                        && List.length args = 1 ->
        (* ADR-015 S5 (#180): env_at(i) / arg_at(i) — fetch the i-th
           entry from the WASI environ/argv vector and return as a
           length-prefixed AS string. Lowers via [gen_str_at_via_get]
           which needs 8 fresh locals + two WASI imports (sizes_get
           paired with get). All locals are pre-allocated here and
           passed by index; the helper does not modify the type/scope
           context. The sizes_get import is shared with env_count /
           arg_count when both are used in the same module; dedup is
           done in the optional_wasi assembly below. *)
        let (sizes_name, get_name) =
          if id.name = "env_at"
          then ("environ_sizes_get", "environ_get")
          else ("args_sizes_get", "args_get")
        in
        let sizes_func_idx =
          try List.assoc sizes_name ctx.wasi_func_indices
          with Not_found -> 1
        in
        let get_func_idx =
          try List.assoc get_name ctx.wasi_func_indices
          with Not_found -> 1
        in
        let* (ctx_with_arg, arg_code) = gen_expr ctx (List.hd args) in
        let (ctx1, scratch_local)  = alloc_local ctx_with_arg ("__" ^ id.name ^ "_scratch") in
        let (ctx2, count_local)    = alloc_local ctx1 ("__" ^ id.name ^ "_count") in
        let (ctx3, bufsize_local)  = alloc_local ctx2 ("__" ^ id.name ^ "_bufsize") in
        let (ctx4, ptrvec_local)   = alloc_local ctx3 ("__" ^ id.name ^ "_ptrvec") in
        let (ctx5, src_local)      = alloc_local ctx4 ("__" ^ id.name ^ "_src") in
        let (ctx6, dst_local)      = alloc_local ctx5 ("__" ^ id.name ^ "_dst") in
        let (ctx7, result_local)   = alloc_local ctx6 ("__" ^ id.name ^ "_result") in
        let (ctx8, n_local)        = alloc_local ctx7 ("__" ^ id.name ^ "_n") in
        let (ctx_with_heap, heap_idx) = ensure_heap_ptr ctx8 in
        let code =
          arg_code @
          Wasi_runtime.gen_str_at_via_get
            heap_idx n_local scratch_local count_local
            bufsize_local ptrvec_local src_local dst_local result_local
            sizes_func_idx get_func_idx
        in
        Ok (ctx_with_heap, code)

      | _, ExprVar id when List.mem_assoc id.name ctx.variant_tags ->
        (* Enum constructor called as a function: Circle(5), Rect({x:1,y:2}), etc.
           Layout: [tag: i32][field1: i32][field2: i32]...
           Reuses the same heap-boxing approach as ExprVariant with args. *)
        let tag = List.assoc id.name ctx.variant_tags in
        let num_fields = List.length args in
        let size_in_bytes = 4 + (num_fields * 4) in

        let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx size_in_bytes in
        let (ctx_with_temp, variant_ptr) = alloc_local ctx_with_heap "__variant_ptr" in

        let store_tag = [
          LocalTee variant_ptr;
          I32Const (Int32.of_int tag);
          I32Store (2, 0);
        ] in

        let rec store_args ctx' offset arg_list =
          match arg_list with
          | [] -> Ok (ctx', [])
          | arg :: rest ->
            let* (ctx'', arg_code) = gen_expr ctx' arg in
            let store_code = [LocalGet variant_ptr] @ arg_code @ [I32Store (2, offset)] in
            let* (ctx''', rest_code) = store_args ctx'' (offset + 4) rest in
            Ok (ctx''', store_code @ rest_code)
        in

        let* (ctx_final, args_store_code) = store_args ctx_with_temp 4 args in
        Ok (ctx_final, alloc_code @ store_tag @ args_store_code @ [LocalGet variant_ptr])

      | _ ->
        (* Not a built-in, proceed with normal function call *)
        (* Generate code for arguments (left to right) *)
        let param_structs = match func_expr with
          | ExprVar id when not (List.mem_assoc id.name ctx.locals) ->
            Option.value ~default:[] (List.assoc_opt id.name ctx.fn_param_structs)
          | _ -> [] in
        let* (ctx_after_args, all_arg_code) = List.fold_left (fun acc (i, arg) ->
          let* (ctx', accumulated_code) = acc in
          let layout = Option.bind (List.nth_opt param_structs i) (fun so ->
            Option.bind so (fun s -> List.assoc_opt s ctx'.struct_layouts)) in
          let* (ctx'', arg_code) = gen_expr_laid ctx' layout arg in
          Ok (ctx'', accumulated_code @ arg_code)
        ) (Ok (ctx, [])) (List.mapi (fun i a -> (i, a)) args) in

        (* Generate code for function expression *)
        begin match func_expr with
          | ExprVar id ->
            (* Check if it's a named function or a variable holding a lambda.
               A local (parameter, let, pattern binder) shadows a top-level
               function of the same name, as it does on the interpreter and
               Bun-ESM: look in [ctx.locals] first. Matching [func_indices]
               first made `fn call(helper: fn(String) -> Int) { helper("x") }`
               call the top-level `helper`, silently ignoring the argument. *)
            let fn_index =
              if List.mem_assoc id.name ctx_after_args.locals then None
              else List.assoc_opt id.name ctx_after_args.func_indices
            in
            begin match fn_index with
          | Some func_idx when func_idx < 0 ->
            (* #561: a negative index is a top-level const (global
               sentinel), not a function. Calling a function-valued const
               would emit `call` with an invalid index; refuse it by name. *)
            Error (UnsupportedFeature
              (Printf.sprintf "calling the top-level constant `%s` is not \
                               supported on the core-WASM backend; declare it \
                               as a `fn` instead (#561)" id.name))
          | Some _ when List.mem id.name ctx_after_args.mut_param_imports ->
            Error (UnsupportedFeature
              (Printf.sprintf
                 "`%s` is imported from another module and has a `mut` \
                  parameter; on the core-WASM backend its write to the \
                  caller's argument cannot be copied back across the module \
                  boundary (#848). Define it in this module, or run with \
                  `--interp` / `-i`." id.name))
          | Some func_idx ->
            (* Direct function call *)
            let call_instr = Call func_idx in
            (* #848: copy each `mut` argument's final value back from the
               callee's write-back global into the place the caller passed.
               [global.get]/[local.set] are stack-neutral, so the call's
               result stays on top. *)
            let* writeback =
              match List.assoc_opt id.name ctx_after_args.mut_outs with
              | None -> Ok []
              | Some outs ->
                List.fold_left (fun acc (pos, gidx) ->
                  let* code = acc in
                  match List.nth_opt args pos with
                  | Some (ExprVar v) ->
                    begin match lookup_local ctx_after_args v.name with
                    | Ok lidx -> Ok (code @ [GlobalGet gidx; LocalSet lidx])
                    | Error _ ->
                      begin match List.assoc_opt v.name ctx_after_args.func_indices with
                      | Some k when k < 0
                                    && (List.nth ctx_after_args.globals (-(k + 1))).g_mutable
                                    && not (List.exists (fun (g, _, _, m) ->
                                              g = -(k + 1) && not m)
                                              ctx_after_args.global_inits) ->
                        Ok (code @ [GlobalGet gidx; GlobalSet (-(k + 1))])
                      | _ ->
                        Error (UnsupportedFeature
                          (Printf.sprintf
                             "argument %d of `%s` is a `mut` parameter, but \
                              `%s` is not a mutable variable this function \
                              can write back to (#848)" (pos + 1) id.name v.name))
                      end
                    end
                  | Some (ExprField _ | ExprIndex _ | ExprTupleIndex _
                         | ExprUnary (OpDeref, _)) ->
                    Error (UnsupportedFeature
                      (Printf.sprintf
                         "argument %d of `%s` is a `mut` parameter; on the \
                          core-WASM backend only a variable can be passed \
                          there, not a field, element or dereference: the \
                          callee's write would not reach it (#848). Bind it to \
                          a `let mut` first and assign it back."
                         (pos + 1) id.name))
                  | _ ->
                    (* A temporary (literal, call, arithmetic): nothing in the
                       caller can observe the write. *)
                    Ok code
                ) (Ok []) outs
            in
            Ok (ctx_after_args, all_arg_code @ [call_instr] @ writeback)
          | None ->
            (* Check if it's a local variable (could be a closure) *)
            begin match lookup_local ctx_after_args id.name with
              | Ok local_idx ->
                (* Closure is a tuple: (func_id, env_ptr) *)
                (* Load function ID and environment, then call indirect *)

                (* Allocate temp locals for closure components *)
                let (ctx_temp1, func_id_idx) = alloc_local ctx_after_args "__func_id" in
                let (ctx_temp2, env_ptr_idx) = alloc_local ctx_temp1 "__env_ptr" in

                (* Extract closure components *)
                let extract_closure = [
                  (* Load function ID from offset 0 *)
                  LocalGet local_idx;
                  I32Load (2, 0);
                  LocalSet func_id_idx;

                  (* Load environment pointer from offset 4 *)
                  LocalGet local_idx;
                  I32Load (2, 4);
                  LocalSet env_ptr_idx;
                ] in

                (* Create type signature: env + user args *)
                let param_types = I32 :: List.map (fun _ -> I32) args in
                let result_type = [I32] in
                let call_type = { ft_params = param_types; ft_results = result_type } in

                (* Find or add this type *)
                let (ctx_temp2, type_idx) = intern_type ctx_temp2 call_type in

                (* Call: push env, push user args, push func_id, call indirect *)
                let call_instrs = [
                  LocalGet env_ptr_idx;    (* Environment as first arg *)
                ] @ all_arg_code @ [       (* User arguments *)
                  LocalGet func_id_idx;    (* Function ID for indirect call *)
                  CallIndirect type_idx
                ] in

                Ok (ctx_temp2, extract_closure @ call_instrs)
              | Error _ ->
                Error (UnboundVariable ("Function or variable not found: " ^ id.name))
            end
        end
      | ExprLambda _ ->
        (* Lambda expression as function - generate lambda and call it *)
        let* (ctx_with_lambda, lambda_code) = gen_expr ctx_after_args func_expr in

        (* Create type signature for the call *)
        let param_types = List.map (fun _ -> I32) args in
        let result_type = [I32] in
        let call_type = { ft_params = param_types; ft_results = result_type } in

        (* Find or add the matching type *)
        let (ctx_with_lambda, type_idx) = intern_type ctx_with_lambda call_type in

        Ok (ctx_with_lambda, all_arg_code @ lambda_code @ [CallIndirect type_idx])

      | ExprVariant (_type_name, variant_name) ->
        (* Variant constructor with arguments: Type::Variant(arg1, arg2, ...) *)
        (* Layout: [tag: i32][field1: i32][field2: i32]... *)
        let num_fields = List.length args in
        let size_in_bytes = 4 + (num_fields * 4) in  (* tag + fields *)

        (* Allocate heap memory *)
        let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx_after_args size_in_bytes in
        let (ctx_with_temp, variant_ptr) = alloc_local ctx_with_heap "__variant_ptr" in

        (* Get or assign tag for this variant *)
        let (ctx_with_tag, tag) = match List.assoc_opt variant_name.name ctx_with_temp.variant_tags with
          | Some t -> (ctx_with_temp, t)
          | None ->
            let new_tag = List.length ctx_with_temp.variant_tags in
            ({ ctx_with_temp with variant_tags = (variant_name.name, new_tag) :: ctx_with_temp.variant_tags }, new_tag)
        in

        (* Store tag at offset 0 *)
        let store_tag = [
          LocalTee variant_ptr;  (* Save pointer *)
          I32Const (Int32.of_int tag);
          I32Store (2, 0);
        ] in

        (* Generate code to evaluate each arg and store it *)
        let rec store_args ctx offset arg_list =
          match arg_list with
          | [] -> Ok (ctx, [])
          | arg :: rest ->
            let* (ctx', arg_code) = gen_expr ctx arg in
            let store_code = [
              LocalGet variant_ptr;
            ] @ arg_code @ [
              I32Store (2, offset);
            ] in
            let* (ctx'', rest_code) = store_args ctx' (offset + 4) rest in
            Ok (ctx'', store_code @ rest_code)
        in

        let* (ctx_final, args_store_code) = store_args ctx_with_tag 4 args in

        (* Return the variant pointer *)
        let return_code = [LocalGet variant_ptr] in

        Ok (ctx_final, alloc_code @ store_tag @ args_store_code @ return_code)

      | _ ->
        (* Other expressions that evaluate to functions - treat as indirect call *)
        let* (ctx_final, func_code) = gen_expr ctx_after_args func_expr in

        (* Create type signature for the call *)
        let param_types = List.map (fun _ -> I32) args in
        let result_type = [I32] in
        let call_type = { ft_params = param_types; ft_results = result_type } in

        (* Find or add the matching type *)
        let (ctx_final, type_idx) = intern_type ctx_final call_type in

        Ok (ctx_final, all_arg_code @ func_code @ [CallIndirect type_idx])
        end
    end

  | ExprMatch match_expr ->
    (* Evaluate scrutinee and store in a temporary local *)
    let* (ctx_after_scrutinee, scrutinee_code) = gen_expr ctx match_expr.em_scrutinee in
    let (ctx_with_temp, temp_idx) = alloc_local ctx_after_scrutinee "__match_tmp" in

    (* Generate code for each match arm *)
    let rec gen_arms ctx arms =
      match arms with
      | [] ->
        (* No arms matched - this shouldn't happen with exhaustive patterns *)
        (* Return 0 as a fallback *)
        Ok (ctx, [I32Const 0l])
      | arm :: rest ->
        (* Generate pattern matching code *)
        let* (ctx_after_pat, pattern_test, _bindings) = gen_pattern ctx temp_idx arm.ma_pat in

        (* Generate body code with bindings *)
        let* (ctx_after_body, body_code) = gen_expr ctx_after_pat arm.ma_body in

        (* If there are more arms, generate else branch *)
        if List.length rest > 0 then
          let* (ctx_final, else_code) = gen_arms ctx_after_body rest in
          (* pattern_test leaves boolean on stack, then If uses it *)
          Ok (ctx_final,
              pattern_test @
              [If (BtType I32,
                   body_code,    (* Then: pattern matched, execute body *)
                   else_code)])  (* Else: try next arm *)
        else
          (* Last arm - just execute body if pattern matches *)
          (* If pattern doesn't match, return 0 (shouldn't happen) *)
          Ok (ctx_after_body,
              pattern_test @
              [If (BtType I32,
                   body_code,        (* Then: pattern matched, execute body *)
                   [I32Const 0l])])  (* Else: fallback (shouldn't reach) *)
    in

    let* (ctx_final, arms_code) = gen_arms ctx_with_temp match_expr.em_arms in

    (* Complete code: eval scrutinee, store in temp, then try arms *)
    Ok (ctx_final, scrutinee_code @ [LocalSet temp_idx] @ arms_code)

  | ExprTuple elements ->
    let* () = guard_no_float_elems ctx elements "tuple" in
    (* Tuple layout in memory: [elem0: I32][elem1: I32][elem2: I32]... *)
    (* No length field - tuple size is fixed at creation *)
    let num_elements = List.length elements in
    let size_in_bytes = num_elements * 4 in  (* 4 bytes per element *)

    (* Allocate heap memory and save pointer to temp local *)
    let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx size_in_bytes in
    let (ctx_with_temp, temp_idx) = alloc_local ctx_with_heap "__tup_ptr" in

    (* Save allocated address to temp *)
    let save_code = [LocalSet temp_idx] in

    (* Generate code to store each element *)
    let* (ctx_final, store_code) = List.fold_left (fun acc (idx, elem_expr) ->
      let* (ctx_acc, code_acc) = acc in
      (* Generate code for element value *)
      let* (ctx', elem_code) = gen_expr ctx_acc elem_expr in

      (* Store at offset (idx * 4) *)
      let offset = idx * 4 in
      let store_instrs = [
        LocalGet temp_idx;  (* Get base address *)
      ] @ elem_code @ [
        I32Store (2, offset);  (* Store element at offset *)
      ] in
      Ok (ctx', code_acc @ store_instrs)
    ) (Ok (ctx_with_temp, [])) (List.mapi (fun i e -> (i, e)) elements) in

    (* Complete code: allocate, save to temp, store elements, return pointer *)
    Ok (ctx_final, alloc_code @ save_code @ store_code @ [LocalGet temp_idx])

  | ExprCellTuple cells ->
    (* Float heap wall (issue-draft 05): float-bearing tuple — UNIFORM 8-byte
       cells (no length header), field i at offset i*8. Per-cell op: f64.store
       for a Float field, i32.store (low 4 bytes of the 8-byte slot) otherwise.
       Uniform-8 keeps offsets independent of the field-type mix, so a mixed
       (Int, Float) needs no per-field accumulation. Produced by the elaboration. *)
    let num_elements = List.length cells in
    let size_in_bytes = num_elements * 8 in
    let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx size_in_bytes in
    let (ctx_with_temp, temp_idx) = alloc_local ctx_with_heap "__ctup_ptr" in
    let save_code = [LocalSet temp_idx] in
    let* (ctx_final, store_code) = List.fold_left (fun acc (idx, (elem_expr, is_f64)) ->
      let* (ctx_acc, code_acc) = acc in
      let* (ctx', elem_code) = gen_expr ctx_acc elem_expr in
      let offset = idx * 8 in
      let store = if is_f64 then F64Store (3, offset) else I32Store (2, offset) in
      let store_instrs = [ LocalGet temp_idx ] @ elem_code @ [ store ] in
      Ok (ctx', code_acc @ store_instrs)
    ) (Ok (ctx_with_temp, [])) (List.mapi (fun i c -> (i, c)) cells) in
    Ok (ctx_final, alloc_code @ save_code @ store_code @ [LocalGet temp_idx])

  | ExprArray elements ->
    let* () = guard_no_float_elems ctx elements "array" in
    (* Array layout in memory: [length: I32][elem0: I32][elem1: I32]... *)
    let num_elements = List.length elements in
    let size_in_bytes = 4 + (num_elements * 4) in  (* 4 for length + 4 per element *)

    (* Allocate heap memory and save pointer to temp local *)
    let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx size_in_bytes in
    let (ctx_with_temp, temp_idx) = alloc_local ctx_with_heap "__arr_ptr" in

    (* Save allocated address to temp *)
    let save_code = [LocalSet temp_idx] in

    (* Store length at offset 0 *)
    let length_code = [
      LocalGet temp_idx;
      I32Const (Int32.of_int num_elements);
      I32Store (2, 0);  (* Store length at offset 0 *)
    ] in

    (* Generate code to store each element *)
    let* (ctx_final, store_code) = List.fold_left (fun acc (idx, elem_expr) ->
      let* (ctx_acc, code_acc) = acc in
      (* Generate code for element value *)
      let* (ctx', elem_code) = gen_expr ctx_acc elem_expr in

      (* Store at offset 4 + (idx * 4) *)
      let offset = 4 + (idx * 4) in
      let store_instrs = [
        LocalGet temp_idx;  (* Get base address *)
      ] @ elem_code @ [
        I32Store (2, offset);  (* Store element at offset *)
      ] in
      Ok (ctx', code_acc @ store_instrs)
    ) (Ok (ctx_with_temp, [])) (List.mapi (fun i e -> (i, e)) elements) in

    (* Complete code: allocate, save to temp, store length, store elements, return pointer *)
    Ok (ctx_final, alloc_code @ save_code @ length_code @ store_code @ [LocalGet temp_idx])

  | ExprFloatArray elements ->
    (* Float heap wall (issue-draft 05, durable fix). An array whose elements
       typed as `Float`: 4-byte length header then 8-byte f64 cells with
       `f64.store` (8-byte stride). Mirrors [ExprArray] but for f64 so the value
       is no longer truncated through a 4-byte cell. The length stays at offset
       0 (i32) so `len`/bounds code is layout-compatible with i32 arrays; only
       the element stride and opcode differ. Produced only by
       Typecheck.elaborate_string_concat (never the parser). The f64 ops carry
       alignment hint 3 (the max wasm allows for an 8-byte access); the actual
       4+i*8 address need not be 8-aligned — the hint does not affect validity. *)
    let num_elements = List.length elements in
    let size_in_bytes = 4 + (num_elements * 8) in
    let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx size_in_bytes in
    let (ctx_with_temp, temp_idx) = alloc_local ctx_with_heap "__farr_ptr" in
    let save_code = [LocalSet temp_idx] in
    let length_code = [
      LocalGet temp_idx;
      I32Const (Int32.of_int num_elements);
      I32Store (2, 0);
    ] in
    let* (ctx_final, store_code) = List.fold_left (fun acc (idx, elem_expr) ->
      let* (ctx_acc, code_acc) = acc in
      let* (ctx', elem_code) = gen_expr ctx_acc elem_expr in
      let offset = 4 + (idx * 8) in
      let store_instrs = [ LocalGet temp_idx ] @ elem_code @ [ F64Store (3, offset) ] in
      Ok (ctx', code_acc @ store_instrs)
    ) (Ok (ctx_with_temp, [])) (List.mapi (fun i e -> (i, e)) elements) in
    Ok (ctx_final, alloc_code @ save_code @ length_code @ store_code @ [LocalGet temp_idx])

  | ExprRecord rec_expr -> gen_record ctx None rec_expr.er_fields

  | ExprCellRecord fields ->
    (* Float heap wall (issue-draft 05): closed float-bearing record — uniform
       8-byte cells, fields placed by NAME sorted ascending so this matches the
       offsets baked into [ExprCellField] at elaborate time. Per-cell op: f64 for
       a Float field, i32 (low 4 bytes) otherwise. Produced only by elaboration. *)
    let num_fields = List.length fields in
    let size_in_bytes = num_fields * 8 in
    let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx size_in_bytes in
    let (ctx_with_temp, temp_idx) = alloc_local ctx_with_heap "__crec_ptr" in
    let save_code = [LocalSet temp_idx] in
    let sorted_names =
      List.sort String.compare (List.map (fun ((id : ident), _, _) -> id.name) fields) in
    let pos_of name =
      let rec idx i = function
        | [] -> 0 | x :: _ when x = name -> i | _ :: r -> idx (i + 1) r in
      idx 0 sorted_names in
    let* (ctx_final, store_code) = List.fold_left (fun acc ((id : ident), fexpr, is_f64) ->
      let* (ctx_acc, code_acc) = acc in
      let* (ctx', fcode) = gen_expr ctx_acc fexpr in
      let offset = (pos_of id.name) * 8 in
      let store = if is_f64 then F64Store (3, offset) else I32Store (2, offset) in
      Ok (ctx', code_acc @ [LocalGet temp_idx] @ fcode @ [store])
    ) (Ok (ctx_with_temp, [])) fields in
    Ok (ctx_final, alloc_code @ save_code @ store_code @ [LocalGet temp_idx])

  | ExprField (record_expr, field) ->
    (* Generate code for record expression (gets pointer) *)
    let* (ctx', record_code) = gen_expr ctx record_expr in

    (* Look up field offset from field_layouts *)
    (* For now, only supports field access on variables assigned record literals *)
    let field_offset = match record_expr with
      | ExprVar var_name ->
        (* Look up variable's field layout *)
        begin match List.assoc_opt var_name.name ctx.field_layouts with
          | Some layout ->
            (* Find field offset in layout *)
            begin match List.assoc_opt field.name layout with
              | Some offset -> offset
              | None -> 0  (* Field not found, default to 0 *)
            end
          | None -> 0  (* Variable layout not tracked, default to 0 *)
        end
      | _ -> 0  (* Complex expression, default to 0 *)
    in

    (* Load from memory at field offset *)
    let load_code = [
      I32Load (2, field_offset)  (* Load with alignment 2 (4-byte) and offset *)
    ] in

    Ok (ctx', record_code @ load_code)

  | ExprCellField (record_expr, offset, is_f64) ->
    (* Float heap wall: r.f on a closed float-bearing (uniform-8, sorted-by-name)
       record — load at the baked byte offset, f64 if the field is Float else i32. *)
    let* (ctx', record_code) = gen_expr ctx record_expr in
    let load = if is_f64 then F64Load (3, offset) else I32Load (2, offset) in
    Ok (ctx', record_code @ [load])

  | ExprTupleIndex (tuple_expr, index) ->
    (* Generate code for tuple expression (gets pointer) *)
    let* (ctx', tuple_code) = gen_expr ctx tuple_expr in

    (* Calculate offset: index * 4 (no length field in tuples) *)
    let offset = index * 4 in

    (* Load from memory at offset *)
    let load_code = [
      I32Load (2, offset)  (* Load with alignment 2 (4-byte) and offset *)
    ] in

    Ok (ctx', tuple_code @ load_code)

  | ExprCellTupleIndex (tuple_expr, index, is_f64) ->
    (* Float heap wall: t.i on a uniform-8 float-bearing tuple — load field i at
       offset i*8, f64 if the field is Float else i32 (issue-draft 05). *)
    let* (ctx', tuple_code) = gen_expr ctx tuple_expr in
    let offset = index * 8 in
    let load = if is_f64 then F64Load (3, offset) else I32Load (2, offset) in
    Ok (ctx', tuple_code @ [load])

  | ExprIndex (array_expr, index_expr) ->
    (* Generate code for array (gets pointer) *)
    let* (ctx_after_arr, array_code) = gen_expr ctx array_expr in

    (* Generate code for index *)
    let* (ctx_after_idx, index_code) = gen_expr ctx_after_arr index_expr in

    (* Calculate offset: 4 + (index * 4) *)
    (* Stack after array_code @ index_code: [array_ptr, index] *)
    let offset_calc = [
      I32Const 4l;        (* Constant 4 for element size *)
      I32Mul;             (* index * 4 *)
      I32Const 4l;        (* Add 4 to skip length field *)
      I32Add;             (* offset = 4 + (index * 4) *)
    ] in

    (* Add base pointer to offset and load *)
    let load_code = [
      I32Add;             (* base_ptr + offset *)
      I32Load (2, 0);     (* Load from calculated address *)
    ] in

    (* Complete code: array_ptr, index, calculate offset, add to base, load *)
    Ok (ctx_after_idx, array_code @ index_code @ offset_calc @ load_code)

  | ExprFloatIndex (array_expr, index_expr) ->
    (* Float heap wall: a[i] : Float — dual of [ExprFloatArray]. 8-byte stride,
       offset 4 + i*8, `f64.load` (alignment hint 3). *)
    let* (ctx_after_arr, array_code) = gen_expr ctx array_expr in
    let* (ctx_after_idx, index_code) = gen_expr ctx_after_arr index_expr in
    let offset_calc = [
      I32Const 8l;        (* 8-byte f64 cell *)
      I32Mul;             (* index * 8 *)
      I32Const 4l;        (* skip 4-byte length header *)
      I32Add;             (* offset = 4 + (index * 8) *)
    ] in
    let load_code = [
      I32Add;             (* base_ptr + offset *)
      F64Load (3, 0);     (* load f64 *)
    ] in
    Ok (ctx_after_idx, array_code @ index_code @ offset_calc @ load_code)

  | ExprVariant (_type_name, variant_name) ->
    (* Look up variant tag *)
    (* For now, use variant name directly to find tag *)
    begin match List.assoc_opt variant_name.name ctx.variant_tags with
      | Some tag ->
        (* #607: heap-box the zero-arg variant (uniform pointer rep). *)
        let (ctx_box, box_code) = gen_box_zero_arg_variant ctx tag in
        Ok (ctx_box, box_code)
      | None ->
        (* Tag not found - assign a new sequential tag based on name *)
        (* This is a fallback for when type declarations aren't processed *)
        let tag = List.length ctx.variant_tags in
        let ctx' = { ctx with variant_tags = (variant_name.name, tag) :: ctx.variant_tags } in
        let (ctx_box, box_code) = gen_box_zero_arg_variant ctx' tag in
        Ok (ctx_box, box_code)
    end

  | ExprRowRestrict (base, _field) ->
    (* Row restriction at runtime just evaluates the base record.
       The field removal is a type-level operation — at the WASM level
       the record pointer is unchanged (fields are still in memory). *)
    gen_expr ctx base

  | ExprHandle _eh ->
    (* Effect handler dispatch is not implementable on this backend today.
       The previous behaviour — compile the body only, dropping every
       handler arm and lowering `resume` as a passthrough — was SILENTLY
       WRONG: an effects-free `handle 41 { return(v) => v + 1 }` evaluated
       to 42 in the interpreter and 41 in compiled wasm (issue #555), and
       performs trapped at op stubs instead of dispatching.  codegen_gc.ml
       already fails loudly on this exact shape; this back-ports the fence.
       Note: the ADR-013/ADR-016 CPS line covers Async-effect *calls*, not
       `handle` expressions — failing here does not regress async support.
       To use algebraic effects, run under the interpreter (`--interp`/`-i`). *)
    Error (UnsupportedFeature
      "effect handler (handle { ... }) in the WASM backend — \
       handler arms cannot be dispatched (requires WASM EH proposal or a \
       general-handler CPS transform; Refs #555); use `--interp` / `-i`")

  | ExprResume _arg_opt ->
    (* `resume` is only meaningful inside a handler arm; the enclosing
       `handle` already fails above.  Fail consistently (was: silent
       argument passthrough — issue #555). *)
    Error (UnsupportedFeature
      "`resume` expression in the WASM backend — \
       only valid inside a `handle` block (Refs #555); use `--interp` / `-i`")

  | ExprTry et ->
    (* WASM 1.0 has no exception-handling proposal.
       - catch arms: cannot be lowered — UnsupportedFeature.
       - body + optional finally: compile sequentially; a local temp
         preserves the body result across the finally block, matching
         the language semantics (finally result is always discarded). *)
    begin match et.et_catch with
    | Some _ ->
        Error (UnsupportedFeature
          "try/catch in WASM 1.0 backend — \
           requires the WASM exception-handling proposal; \
           use the Julia backend (-julia) or the interpreter (-i)")
    | None ->
        let* (ctx', body_code) = gen_block ctx et.et_body in
        begin match et.et_finally with
        | None -> Ok (ctx', body_code)
        | Some blk ->
            (* Store body result in a temp local, run finally, restore. *)
            let (ctx'', tmp_idx) = alloc_local ctx' "__try_result" in
            let* (ctx''', fin_code) = gen_block ctx'' blk in
            Ok (ctx''',
              body_code
              @ [LocalSet tmp_idx]   (* stash body result      *)
              @ fin_code
              @ [Drop]               (* discard finally result  *)
              @ [LocalGet tmp_idx])  (* restore body result     *)
        end
    end

  | ExprUnsafe ops ->
    (* Compile unsafe operations — evaluate contained expressions *)
    begin match ops with
      | [] -> Ok (ctx, [I32Const 0l])
      | [UnsafeRead e] -> gen_expr ctx e
      | [UnsafeWrite (_, value)] -> gen_expr ctx value
      | [UnsafeOffset (base, _)] -> gen_expr ctx base
      | [UnsafeTransmute (_, _, e)] -> gen_expr ctx e
      | [UnsafeForget e] ->
        let* (ctx', code) = gen_expr ctx e in
        Ok (ctx', code @ [Drop; I32Const 0l])
      | _ -> Error (UnsupportedFeature "Multiple unsafe operations in codegen")
    end

  | ExprSpan (e, _) ->
    gen_expr ctx e

(** #817: a record literal. With [layout] (the expected type's field
    offsets, same field set), each field is stored at its layout offset;
    field values still run in source order. *)
and gen_record (ctx : context) (layout : (string * int) list option)
    (er_fields : (ident * expr option) list) : (context * instr list) result =
    let* () =
      guard_no_float_elems ctx
        (List.map (fun (id, eopt) -> match eopt with Some e -> e | None -> ExprVar id)
           er_fields) "record" in
    (* Allocate memory for record fields *)
    let num_fields = List.length er_fields in
    let size_in_bytes = num_fields * 4 in  (* Each field is 4 bytes (I32) *)

    (* Allocate heap memory and save pointer to temp local *)
    let (ctx_with_heap, alloc_code) = gen_heap_alloc ctx size_in_bytes in
    let (ctx_with_temp, temp_idx) = alloc_local ctx_with_heap "__rec_ptr" in

    (* Save allocated address to temp *)
    let save_code = [LocalSet temp_idx] in

    (* Generate code to store each field *)
    let* (ctx_final, store_code) = List.fold_left (fun acc (idx, (field, expr_opt)) ->
      let* (ctx_acc, code_acc) = acc in
      (* Get field value expression *)
      let field_expr = match expr_opt with
        | Some e -> e
        | None -> ExprVar field  (* Field punning: {x} means {x: x} *)
      in
      (* Generate code for field value *)
      let* (ctx', field_code) = gen_expr ctx_acc field_expr in

      (* Store at the layout offset, else at source position * 4 *)
      let offset = match layout with
        | Some l -> List.assoc field.name l
        | None -> idx * 4 in
      let store_instrs = [
        LocalGet temp_idx;  (* Get base address *)
      ] @ field_code @ [
        I32Store (2, offset);  (* Store at offset with alignment 2 (4-byte) *)
      ] in
      Ok (ctx', code_acc @ store_instrs)
    ) (Ok (ctx_with_temp, [])) (List.mapi (fun i x -> (i, x)) er_fields) in

    (* Complete code: allocate, save to temp (leaving on stack), store fields, leave address *)
    (* But we already consumed the address from stack when storing, so push it again *)
    Ok (ctx_final, alloc_code @ save_code @ store_code @ [LocalGet temp_idx])

(** #817: generate [e], laying out a record literal in a direct position
    (through spans and a block's tail) by [layout] when its field set
    matches. Anything else is plain [gen_expr]. *)
and gen_expr_laid (ctx : context) (layout : (string * int) list option)
    (e : expr) : (context * instr list) result =
  match layout, e with
  | Some _, ExprSpan (inner, _) -> gen_expr_laid ctx layout inner
  | Some l, ExprRecord r
    when List.sort compare (List.map (fun ((f : ident), _) -> f.name) r.er_fields)
         = List.sort compare (List.map fst l) ->
    gen_record ctx layout r.er_fields
  | Some _, ExprBlock blk -> gen_block ~tail_layout:layout ctx blk
  | _ -> gen_expr ctx e

(** Generate code for a block *)
and gen_block ?(tail_layout = None) (ctx : context) (blk : block)
    : (context * instr list) result =
  let* (ctx', stmt_codes) = List.fold_left (fun acc stmt ->
    let* (c, codes) = acc in
    let* (c', code) = gen_stmt c stmt in
    Ok (c', codes @ code)
  ) (Ok (ctx, [])) blk.blk_stmts in
  match blk.blk_expr with
  | Some e when expr_is_unit ctx' e ->
    (* A Unit tail `{ ..; f(x) }` emits exactly what the statement form
       `{ ..; f(x); }` does, so the two spellings (which faces choose
       differently) compile to identical bytes (#601). The block's value
       is the canonical unit 0 either way, whatever [f] leaves behind. *)
    let* (ctx_final, expr_code) = gen_expr ctx' e in
    Ok (ctx_final, stmt_codes @ expr_code @ [Drop] @ [I32Const 0l])
  | Some e ->
    let* (ctx_final, expr_code) = gen_expr_laid ctx' tail_layout e in
    Ok (ctx_final, stmt_codes @ expr_code)
  | None ->
    Ok (ctx', stmt_codes @ [I32Const 0l])

(** Generate pattern matching test code.
    Returns (context, test_code, bindings).
    test_code should leave a boolean (i32) on the stack indicating if pattern matches.
    bindings is a list of (name, temp_idx) for variables bound by the pattern. *)
and gen_pattern (ctx : context) (scrutinee_local : int) (pat : pattern)
  : (context * instr list * (string * int) list) result =
  match pat with
  | PatWildcard _ ->
    (* Wildcard always matches, no bindings *)
    Ok (ctx, [I32Const 1l], [])

  | (PatVar id | PatBind (_, id)) ->
    (* Variable pattern always matches and binds the scrutinee to the variable *)
    let (ctx', var_idx) = alloc_local ctx id.name in
    let bind_code = [
      LocalGet scrutinee_local;  (* Get scrutinee value *)
      LocalSet var_idx;          (* Bind to pattern variable *)
      I32Const 1l                (* Pattern matches *)
    ] in
    Ok (ctx', bind_code, [(id.name, var_idx)])

  | PatLit lit ->
    (* Literal pattern matches if scrutinee equals the literal *)
    let* (ctx', lit_instr) = gen_literal ctx lit in
    let test_code = [
      LocalGet scrutinee_local;  (* Get scrutinee value *)
      lit_instr;                 (* Get literal value *)
      I32Eq                      (* Compare *)
    ] in
    Ok (ctx', test_code, [])

  | PatCon (con, sub_patterns) ->
    (* Constructor pattern - match against tag *)
    if List.length sub_patterns = 0 then
      (* Zero-argument constructor: compare scrutinee to tag *)
      begin match List.assoc_opt con.name ctx.variant_tags with
        | Some tag ->
          (* #607: zero-arg variants are heap-boxed as [tag]; deref [ptr+0] to
             read the tag, symmetric with construction (and with the args path
             below, which also loads the tag from offset 0). *)
          let test_code = [
            LocalGet scrutinee_local;     (* variant pointer *)
            I32Load (2, 0);               (* load tag from [ptr+0] *)
            I32Const (Int32.of_int tag);  (* Expected tag *)
            I32Eq  (* Compare *)
          ] in
          Ok (ctx, test_code, [])
        | None ->
          (* Tag not found - auto-assign and match *)
          let tag = List.length ctx.variant_tags in
          let ctx' = { ctx with variant_tags = (con.name, tag) :: ctx.variant_tags } in
          let test_code = [
            LocalGet scrutinee_local;
            I32Load (2, 0);
            I32Const (Int32.of_int tag);
            I32Eq
          ] in
          Ok (ctx', test_code, [])
      end
    else
      (* Constructor with arguments: Some(x), Ok(a, b), etc. *)
      (* scrutinee is a pointer to [tag: i32][field1: i32][field2: i32]... *)

      (* Get or assign tag for this variant *)
      let (ctx_with_tag, tag) = match List.assoc_opt con.name ctx.variant_tags with
        | Some t -> (ctx, t)
        | None ->
          let new_tag = List.length ctx.variant_tags in
          ({ ctx with variant_tags = (con.name, new_tag) :: ctx.variant_tags }, new_tag)
      in

      (* Test: load tag from scrutinee and compare. Leaves the boolean
         on the stack. Binding code below is stack-neutral (see net-zero
         analysis in bind_fields), so the boolean survives through to the
         end of full_code. Prior implementation saved the bool via
         LocalTee and re-pushed via LocalGet at the end, which left TWO
         booleans on the stack and broke WASM validation in any match arm
         whose body produced an i32 result — e.g. enum-in-match returning
         distinct zero-arity or arg constructors across arms. *)
      let tag_test = [
        LocalGet scrutinee_local;  (* variant pointer *)
        I32Load (2, 0);            (* load tag from offset 0 *)
        I32Const (Int32.of_int tag);
        I32Eq;                     (* bool on stack — one value *)
      ] in

      (* Extract fields and bind variables. Each bind is net-zero on the
         stack (LocalGet +1, I32Load 0, LocalSet -1), so the tag-test
         boolean above remains on top of the stack as the pattern result. *)
      let rec bind_fields ctx_acc bindings_acc offset patterns =
        match patterns with
        | [] -> Ok (ctx_acc, bindings_acc)
        | pat :: rest ->
          begin match pat with
            | (PatVar id | PatBind (_, id)) ->
              (* Allocate local for this field *)
              let (ctx', field_idx) = alloc_local ctx_acc id.name in
              (* Code to load field: scrutinee[offset] *)
              let load_code = [
                LocalGet scrutinee_local;
                I32Load (2, offset);
                LocalSet field_idx;
              ] in
              bind_fields ctx' (bindings_acc @ load_code) (offset + 4) rest
            | PatWildcard _ ->
              (* Wildcard - skip this field *)
              bind_fields ctx_acc bindings_acc (offset + 4) rest
            | _ ->
              Error (UnsupportedFeature "Only variable and wildcard patterns supported in variant constructor arguments")
          end
      in

      let* (ctx_final, binding_code) = bind_fields ctx_with_tag [] 4 sub_patterns in

      let full_code = tag_test @ binding_code in

      Ok (ctx_final, full_code, [])

  | PatTuple sub_patterns ->
    (* Tuple pattern: (p0, p1, ...). scrutinee is a pointer to
       [elem0: i32][elem1: i32]...  Each element is loaded into a temp local
       and matched RECURSIVELY against its sub-pattern, so nested patterns
       (literals, constructors, tuples) work — not just var/wildcard.

       Stack discipline: every [gen_pattern] result leaves exactly one bool
       (net) and its binds are net-zero (see the PatVar/PatLit/PatCon cases),
       so each element's test bool ANDs cleanly with the accumulator. The
       per-element load is itself net-zero (LocalGet +1, I32Load 0, LocalSet
       -1), so it never disturbs the accumulated bool. Binds register in the
       threaded ctx via [alloc_local] (same mechanism PatCon args use), so the
       returned binding list stays [] and the arm body resolves names via ctx. *)
    let rec match_elements ctx_acc idx patterns ~first =
      match patterns with
      | [] ->
        (* Empty tuple, or no elements left: an empty match is vacuously true
           only when it is the whole pattern (first); otherwise the caller has
           already left the accumulated bool on the stack. *)
        if first then Ok (ctx_acc, [I32Const 1l]) else Ok (ctx_acc, [])
      | pat :: rest ->
        let (ctx1, elem_tmp) =
          alloc_local ctx_acc (Printf.sprintf "__tuple_elem_%d" idx) in
        let load_elem = [
          LocalGet scrutinee_local;
          I32Load (2, idx * 4);
          LocalSet elem_tmp;
        ] in
        let* (ctx2, sub_test, _sub_binds) = gen_pattern ctx1 elem_tmp pat in
        (* For every element after the first, AND its bool with the running
           accumulator already on the stack. *)
        let combine = if first then [] else [I32And] in
        let* (ctx3, rest_code) = match_elements ctx2 (idx + 1) rest ~first:false in
        Ok (ctx3, load_elem @ sub_test @ combine @ rest_code)
    in
    let* (ctx_final, match_code) = match_elements ctx 0 sub_patterns ~first:true in
    Ok (ctx_final, match_code, [])

  | PatRecord (field_pats, _has_wildcard) ->
    (* Record pattern: {x: a, y: b} *)
    (* scrutinee is a pointer to record with sequential field layout *)
    (* Limitation: assumes fields in pattern order match memory layout *)

    let rec bind_fields ctx_acc offset field_patterns =
      match field_patterns with
      | [] -> Ok (ctx_acc, [])
      | (field_name, pat_opt) :: rest ->
        (* Default pattern is PatVar with same name as field *)
        let pat = match pat_opt with
          | Some p -> p
          | None -> PatVar field_name
        in

        begin match pat with
          | (PatVar id | PatBind (_, id)) ->
            (* Allocate local for this field *)
            let (ctx', field_idx) = alloc_local ctx_acc id.name in
            (* Load field from record at sequential offset *)
            let load_code = [
              LocalGet scrutinee_local;
              I32Load (2, offset);
              LocalSet field_idx;
            ] in
            let* (ctx_final, rest_code) = bind_fields ctx' (offset + 4) rest in
            Ok (ctx_final, load_code @ rest_code)
          | PatWildcard _ ->
            (* Skip this field, but advance offset *)
            bind_fields ctx_acc (offset + 4) rest
          | _ ->
            Error (UnsupportedFeature "Only variable and wildcard patterns supported in record field patterns")
        end
    in

    let* (ctx_final, binding_code) = bind_fields ctx 0 field_pats in
    (* Record patterns always match (no tag check) *)
    let match_code = binding_code @ [I32Const 1l] in
    Ok (ctx_final, match_code, [])

  | PatOr (pat1, pat2) ->
    (* Or pattern: p1 | p2 *)
    (* Try pat1, if it fails try pat2 *)
    (* Limitation: both patterns should bind the same variables *)

    let* (ctx_after_p1, test1, _bindings1) = gen_pattern ctx scrutinee_local pat1 in
    let* (ctx_after_p2, test2, _bindings2) = gen_pattern ctx_after_p1 scrutinee_local pat2 in

    (* Generate: test1 or test2 *)
    (* If test1 succeeds (1), return 1 *)
    (* If test1 fails (0), try test2 *)
    let or_code = test1 @ [
      If (BtType I32,
          [I32Const 1l],  (* Then: first pattern matched *)
          test2)          (* Else: try second pattern *)
    ] in

    Ok (ctx_after_p2, or_code, [])

  | PatAs (bind_id, sub_pat) ->
    (* As pattern: x @ sub_pattern *)
    (* Bind scrutinee to variable and match sub-pattern *)

    (* Allocate local for the binding *)
    let (ctx_with_bind, bind_idx) = alloc_local ctx bind_id.name in

    (* Bind the scrutinee *)
    let bind_code = [
      LocalGet scrutinee_local;
      LocalSet bind_idx;
    ] in

    (* Match the sub-pattern *)
    let* (ctx_final, sub_test, _sub_bindings) = gen_pattern ctx_with_bind scrutinee_local sub_pat in

    (* Combine: bind then test sub-pattern *)
    Ok (ctx_final, bind_code @ sub_test, [])

(** Generate code for a statement *)
and gen_stmt (ctx : context) (stmt : stmt) : (context * instr list) result =
  match stmt with
  | StmtLet sl ->
    let annot_layout = Option.bind sl.sl_ty (fun ty ->
      Option.bind (struct_name_of_ty ty) (fun s -> List.assoc_opt s ctx.struct_layouts)) in
    let* (ctx', rhs_code) = gen_expr_laid ctx annot_layout sl.sl_value in
    begin match sl.sl_pat with
      | (PatVar id | PatBind (_, id)) ->
        (* Track the bound variable's field layout so subsequent `.field_N`
           reads pick the right offset. Three sources, in order:
           1. Explicit `let s: State = ...` annotation → look up struct_layouts.
           2. RHS is a record literal → layout from literal's field order.
           3. RHS is `f(...)` where f's declared return type is a struct
              → look up fn_ret_structs then struct_layouts.
           4. RHS is another bound variable `let t = s` where s has a
              tracked layout → copy it.
           Any source misses fall back to no tracking (existing behaviour). *)
        let layout_from_ty_annot () =
          match sl.sl_ty with
          | Some ty ->
            begin match struct_name_of_ty ty with
              | Some sname -> List.assoc_opt sname ctx'.struct_layouts
              | None -> None
            end
          | None -> None
        in
        let layout_from_rhs () =
          match sl.sl_value with
          | ExprRecord rec_expr ->
            Some (List.mapi (fun i (fn, _) -> (fn.name, i * 4)) rec_expr.er_fields)
          | ExprApp (ExprVar fn_id, _) ->
            begin match List.assoc_opt fn_id.name ctx'.fn_ret_structs with
              | Some sname -> List.assoc_opt sname ctx'.struct_layouts
              | None -> None
            end
          | ExprVar src_id -> List.assoc_opt src_id.name ctx'.field_layouts
          | _ -> None
        in
        let layout_opt =
          match layout_from_ty_annot () with
          | Some _ as s -> s
          | None -> layout_from_rhs ()
        in
        (* Infer before allocating: in `let x = x` the new local would
           otherwise shadow the f64 source it reads (#561). *)
        let rhs_vt = expr_val_type ctx' sl.sl_value in
        let (ctx'', idx) = alloc_local ctx' id.name in
        (* Float wall: a float-bound local must be declared f64 (else a LocalSet
           of an f64 into an i32 slot fails wasm validation). *)
        let ctx'' = match rhs_vt with
          | F64 -> { ctx'' with local_types = (idx, F64) :: ctx''.local_types }
          | _ -> ctx''
        in
        let ctx_with_layout = match layout_opt with
          | Some layout ->
            { ctx'' with field_layouts = (id.name, layout) :: ctx''.field_layouts }
          | None -> ctx''
        in
        Ok (ctx_with_layout, rhs_code @ [LocalSet idx])
      | _ ->
        (* Complex patterns — use gen_pattern_bind for tuples, wildcards, etc. *)
        let* (ctx'', pat_code) = gen_pattern_bind ctx' sl.sl_pat in
        Ok (ctx'', rhs_code @ pat_code)
    end

  | StmtExpr e ->
    let* (ctx', code) = gen_expr ctx e in
    Ok (ctx', code @ [Drop])  (* Discard expression result *)

  | StmtAssign (lhs, op, rhs) ->
    begin match lhs with
      | ExprVar id when Result.is_error (lookup_local ctx id.name) ->
        (* #561: a write to a module-level `const mut` binding. Top-level
           consts live in [func_indices] under the negative-sentinel
           convention (global index = -(k+1)); only a global declared
           mutable may be written. Imported consts are copied into the
           importer as immutable globals, so a write to one fails here
           rather than silently updating a private copy. *)
        begin match List.assoc_opt id.name ctx.func_indices with
          | Some k when k < 0
                        && (List.nth ctx.globals (-(k + 1))).g_mutable
                        && not (List.exists (fun (g, _, _, m) ->
                                    g = -(k + 1) && not m) ctx.global_inits) ->
            let gidx = -(k + 1) in
            (* A record global's field offsets are fixed at its declaration
               ([field_layouts]) and every reader, in any function, loads at
               them. Each value the right-hand side can produce (every
               `if`/`match` branch) must have that layout; a different one
               (e.g. a literal listing the fields in another order) or one
               that cannot be determined is rejected by name (#561). *)
            let* () = match op, List.assoc_opt id.name ctx.field_layouts with
              | AssignEq, Some decl_layout ->
                (* Every value the right-hand side can produce: the
                   branches of an `if`/`match` and a block's tail. A leaf
                   under a block's `let`s or a match arm's pattern may name
                   a binding that shadows a module name, so its names are
                   not looked up in the enclosing scope ([scoped]). *)
                let rec leaves scoped e = match e with
                  | ExprIf ei ->
                    leaves scoped ei.ei_then
                    @ (match ei.ei_else with
                       | Some e' -> leaves scoped e' | None -> [])
                  | ExprMatch m ->
                    List.concat_map (fun arm -> leaves true arm.ma_body)
                      m.em_arms
                  | ExprBlock { blk_stmts; blk_expr = Some e' } ->
                    leaves (scoped || blk_stmts <> []) e'
                  | _ -> [(scoped, e)]
                in
                let leaf_layout (scoped, e) = match e with
                  | ExprRecord r ->
                    `Layout (List.mapi (fun i (fn, _) -> (fn.name, i * 4))
                               r.er_fields)
                  | _ when scoped -> `Unknown
                  | ExprVar src when src.name = id.name -> `Ok
                  (* Any other variable or call is unknown: a tracked
                     layout is a compile-time guess that a later
                     reassignment of a local (or a callee building its
                     record in another order) silently invalidates. *)
                  | _ -> `Unknown
                in
                let decl_names = String.concat ", " (List.map fst decl_layout) in
                List.fold_left (fun acc leaf ->
                    let* () = acc in
                    match leaf_layout leaf with
                    | `Ok -> Ok ()
                    | `Layout l when l = decl_layout -> Ok ()
                    | `Layout l ->
                      Error (UnsupportedFeature
                        (Printf.sprintf
                           "assignment to `%s`: the new record's field layout \
                            (%s) differs from the declared one (%s); list the \
                            fields in the declared order on the core-WASM \
                            backend (#561)" id.name
                           (String.concat ", " (List.map fst l)) decl_names))
                    | `Unknown ->
                      Error (UnsupportedFeature
                        (Printf.sprintf
                           "assignment to `%s`: the new record's field layout \
                            cannot be determined, so it may not match the \
                            declared one (%s); assign a record literal in the \
                            declared order on the core-WASM backend (#561)"
                           id.name decl_names)))
                  (Ok ()) (leaves false rhs)
              | _ -> Ok ()
            in
            let* (ctx', rhs_code) = gen_expr ctx rhs in
            begin match op with
              | AssignEq -> Ok (ctx', rhs_code @ [GlobalSet gidx])
              | AssignAdd | AssignSub | AssignMul | AssignDiv ->
                let binop = match op with
                  | AssignAdd -> OpAdd
                  | AssignSub -> OpSub
                  | AssignMul -> OpMul
                  | _ -> OpDiv
                in
                (* The arithmetic follows the global's type: a `Float`
                   global takes the f64 family, not [gen_binop]'s i32. *)
                let op_instr =
                  match (List.nth ctx.globals gidx).g_type, binop with
                  | F64, OpAdd -> F64Add
                  | F64, OpSub -> F64Sub
                  | F64, OpMul -> F64Mul
                  | F64, _ -> F64Div
                  | _ -> gen_binop binop
                in
                Ok (ctx', [GlobalGet gidx] @ rhs_code
                          @ [op_instr; GlobalSet gidx])
            end
          | Some k when k < 0 ->
            Error (UnsupportedFeature
              (Printf.sprintf
                 "assignment to `%s`: it is not a mutable module-level \
                  binding in this module (declare it `const mut`; an \
                  imported binding cannot be written on the core-WASM \
                  backend) (#561)" id.name))
          | _ -> Error (UnboundVariable id.name)
        end
      | ExprVar id ->
        (* Variable assignment: x = expr or x += expr *)
        let* idx = lookup_local ctx id.name in
        let* (ctx', rhs_code) = match op with
          | AssignEq -> gen_expr_laid ctx (List.assoc_opt id.name ctx.field_layouts) rhs
          | _ -> gen_expr ctx rhs in
        begin match op with
          | AssignEq ->
            (* Simple assignment *)
            Ok (ctx', rhs_code @ [LocalSet idx])
          | AssignAdd | AssignSub | AssignMul | AssignDiv ->
            (* Compound assignment: x op= expr  =>  x = x op expr *)
            let binop = match op with
              | AssignAdd -> OpAdd
              | AssignSub -> OpSub
              | AssignMul -> OpMul
              | AssignDiv -> OpDiv
              | _ -> failwith "unreachable"
            in
            let op_instr = gen_binop binop in
            Ok (ctx', [
              LocalGet idx;     (* Load current value *)
            ] @ rhs_code @ [    (* Evaluate RHS *)
              op_instr;         (* Perform operation *)
              LocalSet idx      (* Store result *)
            ])
        end
      | ExprUnary (OpDeref, ptr_expr) ->
        (* Pointer dereference assignment: *ptr = expr *)
        let* (ctx', ptr_code) = gen_expr ctx ptr_expr in
        let* (ctx'', rhs_code) = gen_expr ctx' rhs in
        begin match op with
          | AssignEq ->
            (* Simple dereference assignment *)
            Ok (ctx'', ptr_code @ rhs_code @ [I32Store (2, 0)])
          | AssignAdd | AssignSub | AssignMul | AssignDiv ->
            (* Compound dereference assignment: *ptr op= expr  =>  *ptr = *ptr op expr *)
            let binop = match op with
              | AssignAdd -> OpAdd
              | AssignSub -> OpSub
              | AssignMul -> OpMul
              | AssignDiv -> OpDiv
              | _ -> failwith "unreachable"
            in
            let op_instr = gen_binop binop in
            (* Need temp locals for pointer and result *)
            let (ctx_with_ptr, temp_ptr) = alloc_local ctx'' "__assign_ptr" in
            let (ctx_with_val, temp_val) = alloc_local ctx_with_ptr "__assign_val" in
            Ok (ctx_with_val, ptr_code @ [
              LocalTee temp_ptr;   (* Save pointer *)
              I32Load (2, 0);      (* Load current value *)
            ] @ rhs_code @ [        (* Evaluate RHS *)
              op_instr;            (* Perform operation *)
              LocalSet temp_val;   (* Save result *)
              LocalGet temp_ptr;   (* Load pointer *)
              LocalGet temp_val;   (* Load result *)
              I32Store (2, 0)      (* Store: mem[ptr] = result *)
            ])
        end
      | ExprIndex (arr_expr, idx_expr) ->
        (* Array index assignment: arr[i] = expr *)
        let* (ctx', arr_code) = gen_expr ctx arr_expr in
        let* (ctx'', idx_code) = gen_expr ctx' idx_expr in
        let* (ctx''', rhs_code) = gen_expr ctx'' rhs in
        (* Element i is at arr + 4 + i*4: the store and load use the address
           arr + i*4 with a memarg offset of 4 to skip the length header. *)
        let (ctx_with_temp, temp_ptr) = alloc_local ctx''' "__arr_ptr" in
        begin match op with
          | AssignEq ->
            Ok (ctx_with_temp, arr_code @ idx_code @ [
              I32Const 4l;
              I32Mul;              (* idx * 4 *)
              I32Add;              (* arr + (idx * 4) *)
            ] @ rhs_code @ [
              (* offset 4 skips the length header, as [ExprIndex] reads do *)
              I32Store (2, 4)
            ])
          | AssignAdd | AssignSub | AssignMul | AssignDiv ->
            let binop = match op with
              | AssignAdd -> OpAdd
              | AssignSub -> OpSub
              | AssignMul -> OpMul
              | AssignDiv -> OpDiv
              | _ -> failwith "unreachable"
            in
            let op_instr = gen_binop binop in
            let (ctx_with_val, temp_val) = alloc_local ctx_with_temp "__assign_val" in
            Ok (ctx_with_val, arr_code @ idx_code @ [
              I32Const 4l;
              I32Mul;              (* idx * 4 *)
              I32Add;              (* arr + (idx * 4) *)
              LocalTee temp_ptr;   (* Save computed address *)
              I32Load (2, 4);      (* Load current value (past the header) *)
            ] @ rhs_code @ [
              op_instr;            (* Perform operation *)
              LocalSet temp_val;   (* Save result *)
              LocalGet temp_ptr;   (* Load address *)
              LocalGet temp_val;   (* Load result *)
              I32Store (2, 4)      (* Store result (past the header) *)
            ])
        end
      | ExprFloatIndex (arr_expr, idx_expr) ->
        (* Float heap wall: arr[i] = expr where arr : Array[Float]. 8-byte f64
           cell at offset 4 + i*8, matching [ExprFloatArray] construction and
           [ExprFloatIndex] reads (issue-draft 05). The LHS reached here because
           StmtAssign synths it, so a `Float`-yielding index was recorded and
           elaborated to [ExprFloatIndex] (the i32 [ExprIndex] arm above never
           sees a float array). *)
        let* (ctx', arr_code) = gen_expr ctx arr_expr in
        let* (ctx'', idx_code) = gen_expr ctx' idx_expr in
        begin match op with
          | AssignEq ->
            let* (ctx''', rhs_code) = gen_expr ctx'' rhs in
            Ok (ctx''', arr_code @ idx_code @ [
              I32Const 8l;
              I32Mul;              (* idx * 8 *)
              I32Const 4l;
              I32Add;              (* idx*8 + 4 (skip length header) *)
              I32Add;              (* arr + 4 + idx*8 *)
            ] @ rhs_code @ [
              F64Store (3, 0)      (* store f64 *)
            ])
          | AssignAdd | AssignSub | AssignMul | AssignDiv ->
            (* Honest loud-fail: f64 compound-assign to an array element is not
               yet lowered (the i32 [gen_binop] family would mistype the f64).
               Rare; write `a[i] = a[i] <op> x`. Matches the #555/#556 policy. *)
            Error (UnsupportedFeature
              "compound assignment (+= -= *= /=) to a Float array element is not \
               yet lowered to wasm (issue-draft 05); rewrite as `a[i] = a[i] <op> x`.")
        end
      | _ ->
        Error (UnsupportedFeature "Assignment to this expression type not yet supported")
    end

  | StmtWhile (cond, body) ->
    let* (ctx', cond_code) = gen_expr ctx cond in
    let* (ctx'', body_code) = gen_block ctx' body in
    (* Loop with conditional exit *)
    Ok (ctx'', [Block (BtEmpty, [
      Loop (BtEmpty,
        cond_code @ [I32Eqz; BrIf 1] @  (* If condition false, exit *)
        body_code @ [Br 0]  (* Continue loop *)
      )
    ])])

  | StmtFor (pat, iter_expr, body) ->
    (* For loop: for pat in iter { body }
       Iterates over an array or range.
       For now, handle arrays: iterate from index 0 to length-1 *)
    let* (ctx', iter_code) = gen_expr ctx iter_expr in

    (* Create temp locals for array pointer, length, and index *)
    let (ctx_with_arr, arr_ptr) = alloc_local ctx' "__for_arr" in
    let (ctx_with_len, len_var) = alloc_local ctx_with_arr "__for_len" in
    let (ctx_with_idx, idx_var) = alloc_local ctx_with_len "__for_idx" in

    (* For pattern, currently only support simple variable binding *)
    begin match pat with
      | (PatVar id | PatBind (_, id)) ->
        let (ctx_with_item, item_var) = alloc_local ctx_with_idx id.name in

        (* Generate body code in context with item variable *)
        let* (ctx_final, body_code) = gen_block ctx_with_item body in

        (* For loop structure:
           1. Evaluate iterator (array pointer)
           2. Load length from array[-4] (stored before first element)
           3. Initialize index to 0
           4. Loop:
              - Check if index < length, exit if not
              - Load array[index] into item variable
              - Execute body
              - Increment index
              - Continue loop *)
        Ok (ctx_final, iter_code @ [
          LocalSet arr_ptr;           (* Save array pointer *)
          LocalGet arr_ptr;
          I32Load (2, 0);             (* Load length (canonical layout:
                                         length @ arr+0, elems @ arr+4+i*4 —
                                         matches ExprArray / ExprIndex) *)
          LocalSet len_var;           (* Save length *)
          I32Const 0l;
          LocalSet idx_var;           (* index = 0 *)
          Block (BtEmpty, [
            Loop (BtEmpty, [
              (* Check if index < length *)
              LocalGet idx_var;
              LocalGet len_var;
              I32GeS;                 (* index >= length? *)
              BrIf 1;                 (* Exit loop if true *)

              (* Load array[index] into item variable.
                 elem i @ arr + 4 + i*4 (offset 4 skips the length word). *)
              LocalGet arr_ptr;
              LocalGet idx_var;
              I32Const 4l;
              I32Mul;                 (* index * 4 *)
              I32Add;                 (* arr + index*4 *)
              I32Load (2, 4);         (* Load array[index] (+4 = skip len) *)
              LocalSet item_var;      (* item = array[index] *)
            ] @ body_code @ [
              (* Increment index *)
              LocalGet idx_var;
              I32Const 1l;
              I32Add;
              LocalSet idx_var;       (* index++ *)
              Br 0                    (* Continue loop *)
            ])
          ])
        ])
      | PatWildcard _ ->
        (* Iterate but don't bind *)
        let* (ctx_final, body_code) = gen_block ctx_with_idx body in
        Ok (ctx_final, iter_code @ [
          LocalSet arr_ptr;
          LocalGet arr_ptr;
          I32Load (2, 0); LocalSet len_var;  (* length @ arr+0 (canonical) *)
          I32Const 0l; LocalSet idx_var;
          Block (BtEmpty, [
            Loop (BtEmpty, [
              LocalGet idx_var; LocalGet len_var; I32GeS; BrIf 1;
            ] @ body_code @ [
              LocalGet idx_var; I32Const 1l; I32Add; LocalSet idx_var;
              Br 0
            ])
          ])
        ])
      | PatTuple pats ->
        (* Tuple destructuring in for loop — load element, then extract fields *)
        let (ctx_with_elem, elem_var) = alloc_local ctx_with_idx "__for_elem" in
        (* Bind each tuple field from memory *)
        let* (ctx_with_binds, bind_codes) = List.fold_left (fun acc (i, sub_pat) ->
          let* (c, codes) = acc in
          match sub_pat with
          | (PatVar id | PatBind (_, id)) ->
            let (c', local_idx) = alloc_local c id.name in
            Ok (c', codes @ [
              LocalGet elem_var;
              I32Const (Int32.of_int (i * 4));
              I32Add;
              I32Load (2, 0);
              LocalSet local_idx;
            ])
          | PatWildcard _ -> Ok (c, codes)
          | _ -> Ok (c, codes)  (* Skip complex sub-patterns *)
        ) (Ok (ctx_with_elem, [])) (List.mapi (fun i p -> (i, p)) pats) in
        let* (ctx_final, body_code) = gen_block ctx_with_binds body in
        Ok (ctx_final, iter_code @ [
          LocalSet arr_ptr;
          LocalGet arr_ptr;
          I32Load (2, 0); LocalSet len_var;  (* length @ arr+0 (canonical) *)
          I32Const 0l; LocalSet idx_var;
          Block (BtEmpty, [
            Loop (BtEmpty, [
              LocalGet idx_var; LocalGet len_var; I32GeS; BrIf 1;
              LocalGet arr_ptr; LocalGet idx_var;
              I32Const 4l; I32Mul; I32Add;
              I32Load (2, 4); LocalSet elem_var;  (* +4 skips length word *)
            ] @ bind_codes @ body_code @ [
              LocalGet idx_var; I32Const 1l; I32Add; LocalSet idx_var;
              Br 0
            ])
          ])
        ])
      | _ ->
        (* Fallback: bind whole element as a temp *)
        let (ctx_with_tmp, tmp_var) = alloc_local ctx_with_idx "__for_tmp" in
        let* (ctx_final, body_code) = gen_block ctx_with_tmp body in
        Ok (ctx_final, iter_code @ [
          LocalSet arr_ptr;
          LocalGet arr_ptr;
          I32Load (2, 0); LocalSet len_var;  (* length @ arr+0 (canonical) *)
          I32Const 0l; LocalSet idx_var;
          Block (BtEmpty, [
            Loop (BtEmpty, [
              LocalGet idx_var; LocalGet len_var; I32GeS; BrIf 1;
              LocalGet arr_ptr; LocalGet idx_var;
              I32Const 4l; I32Mul; I32Add;
              I32Load (2, 4); LocalSet tmp_var;  (* +4 skips length word *)
            ] @ body_code @ [
              LocalGet idx_var; I32Const 1l; I32Add; LocalSet idx_var;
              Br 0
            ])
          ])
        ])
    end

(** Generate code for a function *)
(* ── #225 PR2: selective CPS transform for the WasmGC Async backend ──
   ADR-013 (docs/specs/async-on-wasm-cps.adoc). PR2 scope = the base
   case only: an `Async` function whose body is `let r = <async-call>;
   <cont>` with NO live-local capture across the split. Live-local
   capture + Async→Async chaining + the typed Response reader are PR3.
   Detection is deliberately conservative: any shape it does not
   recognise falls back to the pre-existing synchronous lowering, so
   PR2 is strictly additive (no behaviour change for unrecognised
   Async fns — same as today, where codegen ignores fd_eff entirely). *)

(** ADR-013 obligation 2 (effect-row fidelity): the transform triggers
    iff `Async ∈ fd_eff`. Pure recursive walk of the effect row. *)
let rec eff_expr_has_async (e : effect_expr) : bool =
  match e with
  (* A bare effect name (`Async`, `Net`, …) parses as [EffVar] — only the
     parametric form (`Throws[E]`) is [EffCon] (parser.mly effect_term).
     Both spellings must be checked. *)
  | EffVar id -> id.name = "Async"
  | EffCon (id, _) -> id.name = "Async"
  | EffUnion (a, b) -> eff_expr_has_async a || eff_expr_has_async b

let fn_is_async (fd : fn_decl) : bool =
  match fd.fd_eff with
  | None -> false
  | Some e -> eff_expr_has_async e

(** Single binder name of a trivial `let` pattern, if any. The PR2 base
    case only recognises `let <var> = <async-call>; <cont>`. *)
let simple_pat_name (p : pattern) : string option =
  match p with
  | (PatVar id | PatBind (_, id)) -> Some id.name
  | _ -> None

(** Recognised async-primitive calls (ADR-013 #225 PR3a, owner-chosen
    structural-conservative async-boundary identification — see
    affinescript#234 for the effect-threaded generalisation). The async
    boundary is a `let` whose RHS is a call to one of these names. Extend
    this list as wasm-path async stdlib primitives are added. *)
(* ADR-016 / #234 S4: the hardcoded `async_primitives` name set is
   RETIRED. The async boundary is exactly "a call whose effect row ⊇
   Async", decided from the typecheck side-table keyed by the shared
   [Effect_sites] ordinal ([Effect_sites.is_async_call]). The ADR's
   "table-miss fallback" is the oracle being empty / count-mismatched
   (⇒ [is_async_call] is always false ⇒ no transform = exact pre-#234
   behaviour), NOT a name list — so no structural name disjunct
   remains. `http_request_thenable` is still detected because
   stdlib/Http.affine declares it `/ { Net, Async }`. *)
let is_async_prim_call (e : expr) : bool =
  Effect_sites.is_async_call e

(** Does [e] contain (at any depth) a call whose effect row ⊇ Async?
    Enforces the PR3a single-boundary rule (a pre-value must not hide
    an async call; Async→Async chaining is PR3c). Now effect-driven via
    the shared [Effect_sites] traversal — same call-site set the
    numbering uses, so it can never miss a shape the detector counts. *)
let mentions_async_prim (e : expr) : bool =
  Effect_sites.exists_call Effect_sites.is_async_call e

(** ADR-013 / #556. An `Async` fn that the CPS transform did NOT recognise
    is SOUND to lower synchronously in exactly one shape: its async boundary
    is a bare tail call whose `Thenable` result flows straight out as the
    return value (the #205 convergence protocol — the host, not the guest,
    awaits the handle; e.g. `tests/codegen/http_thenable_skeleton.affine`).
    Any other un-transformed `Async` body runs a continuation against an
    unsettled handle, the silent miscompile #556 closes. Recognise the safe
    pass-through: after peeling trivial block / `return` wrappers the tail is
    itself an async-primitive call. *)
let is_async_passthrough (body : expr) : bool =
  let rec tail = function
    | ExprBlock { blk_stmts = []; blk_expr = Some e } -> tail e
    | ExprReturn (Some e) -> tail e
    | e -> e
  in
  is_async_prim_call (tail body)

(** Async-fn body recogniser (ADR-013 #225). Returns
    [Some (pre, binder, async_call, cont)] iff the body is, after
    trivial-block unwrapping, a sequence of zero or more simple
    `let`-bindings ([pre]) followed by `let binder = <async-prim call>`
    then a continuation [cont] (the remaining stmts + tail expr), where:

    - PR2: [pre] = [] (zero live-local capture).
    - PR3a: [pre] may bind live locals; [cont] may reference them — they
      are captured into the continuation env by the proven #199
      ExprLambda path (which already marshals N captures). [pre] is
      restricted to simple `let`s so the captured set is well-defined.
    - PR3c: [cont] may itself be an async boundary. It is NOT rejected
      here; the recursive [async_transform_hook] re-applies this
      recogniser to the continuation lambda's body, so a chain
      `let a = async(); let b = async(); …` lowers to nested
      continuations whose Thenables compose up the call chain.

    [extra] is the set of live-local names available for #199 capture at
    the call site (the enclosing context's locals — including, for a
    recursively-transformed continuation, the *outer* binder and outer
    captured locals). Capture soundness: every free name in [cont] must
    be the binder, a param, a top-level func/const/global, a [pre]-bound
    local, or one of [extra] — anything else ⇒ [None] (fall back to the
    unchanged synchronous lowering, zero regression). A recognised async
    primitive nested inside a [pre] value (i.e. not in `let`-binding
    head position) is an unsupported shape ⇒ [None]. The affine/linear
    single-use obligation (ADR-013 obl. 1) is discharged by composition
    (PR3b): borrow-check runs on this straight-line AST before the
    transform, and the once-resumption trap guarantees each continuation
    executes exactly once — no new static machinery here. *)
let detect_async_base_case ~(globals : string list) ~(params : string list)
    ~(extra : string list) (body : expr)
    : (stmt list * string * expr * expr) option =
  let rec unwrap = function
    | ExprBlock { blk_stmts = []; blk_expr = Some e } -> unwrap e
    | e -> e
  in
  let pre_bound_name = function
    | StmtLet sl -> simple_pat_name sl.sl_pat
    | _ -> None
  in
  let accept pre binder (call : expr) (cont : expr) =
    if not (is_async_prim_call call) then None
    else begin
      (* [pre] must be only simple `let`s (well-defined capture set). *)
      let pre_names = List.map pre_bound_name pre in
      if List.exists (fun n -> n = None) pre_names then None
      else
        let pre_bound = List.filter_map (fun x -> x) pre_names in
        (* A nested async primitive in a pre value is unsupported (the
           boundary must be the `let`-binding head); cont MAY chain. *)
        let pre_vals = List.filter_map
          (function StmtLet sl -> Some sl.sl_value | _ -> None) pre in
        if List.exists mentions_async_prim pre_vals then None
        else
          let allowed =
            binder :: params @ globals @ pre_bound @ extra in
          let escaping =
            List.filter (fun v -> not (List.mem v allowed))
              (dedup (find_free_vars [] cont))
          in
          if escaping = [] then Some (pre, binder, call, cont) else None
    end
  in
  (* Split a stmt list at the first `let b = <async-prim call>`. *)
  let rec split_at_boundary acc = function
    | StmtLet sl :: rest when is_async_prim_call sl.sl_value ->
      begin match simple_pat_name sl.sl_pat with
        | Some binder -> Some (List.rev acc, binder, sl.sl_value, rest)
        | None -> None
      end
    | s :: rest -> split_at_boundary (s :: acc) rest
    | [] -> None
  in
  match unwrap body with
  (* Expression-form let: `let r = <async-prim call>; cont` (no pre). *)
  | ExprLet lb ->
    begin match simple_pat_name lb.el_pat, lb.el_body with
      | Some binder, Some cont -> accept [] binder lb.el_value cont
      | _ -> None
    end
  (* Block form: optional simple `let`s, then the async boundary, then
     the continuation (remaining stmts + tail expr). *)
  | ExprBlock { blk_stmts; blk_expr } ->
    begin match split_at_boundary [] blk_stmts with
      | Some (pre, binder, call, post) ->
        let cont = ExprBlock { blk_stmts = post; blk_expr } in
        accept pre binder call cont
      | None -> None
    end
  | _ -> None

(** ADR-013 #225 transform. Lowers a recognised `Async` fn body
    `<pre simple-lets>; let binder = <async-call>; <cont>` to:
      1. [pre] generated synchronously (its locals become live locals,
         in scope for capture);
      2. the async call (yields a `Thenable` handle), bound to [binder];
      3. [cont] reified as a zero-arg continuation via the EXISTING #199
         ExprLambda path — [binder] and every [pre]-bound local that
         [cont] references are auto-captured into the `[fnId@0,envPtr@4]`
         env (the #199 path already marshals N captures; no new closure
         code); a once-resumption trap is prepended to its body;
      4. `thenableThen(handle, <closure>)`; the fn returns the result.
    Pure/non-recognised fns never reach here (caller gates on
    [fn_is_async] + [detect_async_base_case]); behaviour is unchanged
    for them, exactly as before. *)
let gen_async_base_case (ctx : context) (pre : stmt list) (binder : string)
    (async_call : expr) (cont : expr) (thenable_then_idx : int)
    : (context * instr list) result =
  (* [pre] runs synchronously before the async call; folding [gen_stmt]
     allocates its locals into the context so the continuation's #199
     capture pass (find_free_vars ∩ ctx.locals) picks them up. Simple
     `let`s are stack-neutral, so [pre_code] leaves the stack empty. *)
  let* (ctx_pre, pre_code) =
    List.fold_left (fun acc st ->
      let* (c, code) = acc in
      let* (c', s) = gen_stmt c st in
      Ok (c', code @ s)) (Ok (ctx, [])) pre in
  let* (ctx1, call_code) = gen_expr ctx_pre async_call in
  let (ctx2, binder_idx) = alloc_local ctx1 binder in
  (* Once-resumption guard global (ADR-013 obligation 1): a second
     continuation entry traps. Defence-in-depth over the host's
     single-fire (`thenableThen` settles a Promise exactly once). *)
  let fired_gidx = List.length ctx2.globals in
  let fired_global =
    { g_type = I32; g_mutable = true; g_init = [I32Const 0l] } in
  let ctx3 = { ctx2 with globals = ctx2.globals @ [fired_global] } in
  let cont_lambda =
    ExprLambda { elam_params = []; elam_ret_ty = None; elam_body = cont } in
  let* (ctx4, closure_code) = gen_expr ctx3 cont_lambda in
  let guard =
    [ GlobalGet fired_gidx;
      If (BtEmpty, [Unreachable], []);
      I32Const 1l; GlobalSet fired_gidx ] in
  let ctx5 =
    match List.rev ctx4.lambda_funcs with
    | last :: rest ->
      let patched = { last with f_body = guard @ last.f_body } in
      { ctx4 with lambda_funcs = List.rev (patched :: rest) }
    | [] -> ctx4   (* unreachable: ExprLambda always lifts exactly one *)
  in
  let body =
    pre_code                    (* synchronous prelude; stack-neutral *)
    @ call_code
    @ [ LocalSet binder_idx ]
    @ [ LocalGet binder_idx ]   (* arg 1: the Thenable handle *)
    @ closure_code              (* arg 2: [fnId,envPtr] continuation *)
    @ [ Call thenable_then_idx ]
  in
  Ok (ctx5, body)

(* #225 PR3c: populate the forward reference (declared before [gen_expr])
   so the continuation-body site in the [ExprLambda] lowering re-applies
   the transform — giving Async→Async chaining where Thenables compose
   up the call chain. A continuation has no params (everything it needs
   is captured), hence [~params:[]]; [~extra] is the live-local set the
   #199 path can capture, which for a recursively-transformed inner
   continuation includes the *outer* binder and outer captures. Requires
   `thenableThen` to be importable; otherwise [None] ⇒ the ExprLambda
   site lowers the body normally (no behaviour change). *)
let () =
  async_transform_hook :=
    (fun ctx body ->
       match List.assoc_opt "thenableThen" ctx.func_indices with
       | None -> None
       | Some tt ->
         begin match detect_async_base_case
                       ~globals:(List.map fst ctx.func_indices)
                       ~params:[]
                       ~extra:(List.map fst ctx.locals)
                       body with
         | Some (pre, binder, call, cont) ->
           Some (gen_async_base_case ctx pre binder call cont tt)
         | None -> None
         end)

let gen_function (ctx : context) (fd : fn_decl) : (context * func) result =
  let* () = guard_fn_no_heap_float fd in
  (* Create fresh context for function scope, but preserve lambda_funcs and next_lambda_id *)
  (* Float wall: reset [local_types] too — local indices restart at 0 per
     function, so a previous function's f64-local entries must not leak (else a
     later function's i32 local at the same index is mis-declared f64). Keep
     [fn_ret_types]: it is module-level (cross-function call inference). *)
  let fn_ctx = { ctx with locals = []; next_local = 0; loop_depth = 0;
                          local_types = [];
                          ret_layout = Option.bind fd.fd_ret_ty (fun ty ->
                            Option.bind (struct_name_of_ty ty)
                              (fun s -> List.assoc_opt s ctx.struct_layouts)) } in

  (* Parameters become locals 0..n-1. When a parameter's declared type
     names a known struct, register its field layout under the parameter
     name so body-side `.field_N` reads resolve to the correct offset
     rather than defaulting to 0. *)
  let (ctx_with_params, _) = List.fold_left (fun (c, _) param ->
    let (c', idx) = alloc_local c param.p_name.name in
    (* Float wall: record the param's wasm value type (Float -> F64) so body
       val-type inference and the f_locals emission see f64 params. *)
    let c' = { c' with local_types =
      (idx, (match type_to_wasm param.p_ty with Ok t -> t | Error _ -> I32))
      :: c'.local_types } in
    let c'' =
      match struct_name_of_ty param.p_ty with
      | Some sname ->
        begin match List.assoc_opt sname c'.struct_layouts with
          | Some layout ->
            { c' with field_layouts = (param.p_name.name, layout) :: c'.field_layouts }
          | None -> c'
        end
      | None -> c'
    in
    (c'', idx)
  ) (fn_ctx, 0) fd.fd_params in

  let param_count = List.length fd.fd_params in

  (* Generate function body *)
  let body_expr = match fd.fd_body with
    | FnBlock blk -> ExprBlock blk
    | FnExpr e -> e
  in
  (* ADR-013 PR2: an `Async` fn whose body is the recognised base-case
     shape is lowered via the CPS transform; everything else keeps the
     existing synchronous lowering verbatim (no behaviour change). The
     transform also requires `thenableThen` to be resolvable as an
     import; if it is not in scope we fall back rather than fail. *)
  let async_base =
    if fn_is_async fd then
      match detect_async_base_case
              ~globals:(List.map fst ctx_with_params.func_indices)
              ~params:(List.map (fun p -> p.p_name.name) fd.fd_params)
              ~extra:(List.map fst ctx_with_params.locals)
              body_expr with
      | Some (pre, binder, call, cont) ->
        begin match List.assoc_opt "thenableThen"
                      ctx_with_params.func_indices with
          | Some tt -> Some (pre, binder, call, cont, tt)
          | None -> None
        end
      | None -> None
    else None
  in
  let* (ctx_final, body_code) =
    match async_base with
    | Some (pre, binder, call, cont, tt_idx) ->
      gen_async_base_case ctx_with_params pre binder call cont tt_idx
    | None when fn_is_async fd
                && mentions_async_prim body_expr
                && not (is_async_passthrough body_expr) ->
      (* #556: this `Async` fn performs an async call whose result is
         consumed by a continuation, but the CPS transform did not fire
         (`thenableThen` not importable on this backend, the body is not the
         recognised `let r = <async-call>; <cont>` base case, or the effect
         side-table missed the call site). Lowering it synchronously would
         run the continuation against an UNSETTLED handle — a silent wrong
         result. Fail loudly instead; the bare tail-return-`Thenable`
         pass-through (#205) is still lowered by the `Some`/`gen_expr` arms.
         This back-ports the #555/#566 "fail loud, never silent" fence to the
         async path. *)
      Error (UnsupportedFeature
        (Printf.sprintf
          "async function `%s` performs an async call whose result is used \
           by a continuation, but it could not be lowered to the WASM CPS \
           form (ADR-013): the `thenableThen` host import is not in scope, \
           the body is not the recognised `let r = <async-call>; <cont>` \
           base case, or the effect side-table missed this call site \
           (Refs #556); lowering it synchronously would run the \
           continuation before the async result settles. Use `--interp` / \
           `-i`, or a backend where `thenableThen` is importable."
          fd.fd_name.name))
    | None -> gen_expr_laid ctx_with_params ctx_with_params.ret_layout body_expr
  in

  (* #848: a `mut` parameter is a mutable borrow of the caller's place. The
     body works on the parameter's local; at every exit (each `return` and
     the fall-through end) store its final value in the parameter's
     write-back global, which a direct caller copies back after the call.
     [local.get]/[global.set] are stack-neutral, so the result being
     returned is untouched. *)
  let body_code =
    match List.assoc_opt fd.fd_name.name ctx.mut_outs with
    | None | Some [] -> body_code
    | Some outs ->
      let wb = List.concat_map (fun (pos, gidx) -> [LocalGet pos; GlobalSet gidx]) outs in
      let rec add_wb = function
        | Return -> wb @ [Return]
        | Block (bt, b) -> [Block (bt, List.concat_map add_wb b)]
        | Loop (bt, b) -> [Loop (bt, List.concat_map add_wb b)]
        | If (bt, t, e) -> [If (bt, List.concat_map add_wb t, List.concat_map add_wb e)]
        | i -> [i]
      in
      List.concat_map add_wb body_code @ wb
  in

  (* Compute additional locals (beyond parameters) *)
  let local_count = ctx_final.next_local - param_count in
  (* Float wall: declare each non-param local with its tracked value type
     (default i32), so a float-bound local is f64; RLE into local groups. *)
  let local_vts = List.init (max 0 local_count) (fun i ->
    let idx = param_count + i in
    match List.assoc_opt idx ctx_final.local_types with Some t -> t | None -> I32)
  in
  let locals = rle_locals local_vts in

  (* Create function (type index will be set by gen_decl) *)
  let func = {
    f_type = 0;  (* Will be overridden *)
    f_locals = locals;
    f_body = body_code;
  } in

  (* Return updated context with any lambda functions that were created *)
  Ok (ctx_final, func)

(** Generate code for a top-level declaration *)
(** Find the index of [ft] in [types], or append it. Returns (idx, new_types). *)
let intern_func_type (types : func_type list) (ft : func_type) : int * func_type list =
  let rec find_idx i = function
    | [] -> (List.length types, types @ [ft])
    | t :: _ when t = ft -> (i, types)
    | _ :: rest -> find_idx (i + 1) rest
  in
  find_idx 0 types

(** Build a WASM-side [func_type] for a top-level function declaration. Params
    and result follow the AffineScript type via [type_to_wasm] (Float wall:
    `Float` -> F64, everything else -> i32). Used by [gen_decl TopFn] AND by
    call/import sites so every path agrees on the signature. *)
let func_type_of_fn_decl (fd : fn_decl) : func_type =
  let vt ty = match type_to_wasm ty with Ok t -> t | Error _ -> I32 in
  let params = List.map (fun p -> vt p.p_ty) fd.fd_params in
  let results = match fd.fd_ret_ty with Some ty -> [vt ty] | None -> [I32] in
  { ft_params = params; ft_results = results }

let gen_decl (ctx : context) (decl : top_level) : context result =
  match decl with
  | TopFn fd when fd.fd_body = FnExtern ->
    (* `extern fn name(params) -> Ret;` — host-supplied implementation.
       Emit a Wasm import entry under the conventional "env" namespace
       (matches what the Node-CJS shim's import map populates) and register
       the local alias in func_indices so call sites resolve normally.
       Mirrors gen_imports's lowering for cross-module imports. *)
    let ft = func_type_of_fn_decl fd in
    let (type_idx, types_after) = intern_func_type ctx.types ft in
    let import_func_idx = import_func_count ctx in
    let import = {
      i_module = "env";
      i_name = fd.fd_name.name;
      i_desc = ImportFunc type_idx;
    } in
    Ok { ctx with
         types = types_after;
         imports = ctx.imports @ [import];
         func_indices = (fd.fd_name.name, import_func_idx) :: ctx.func_indices;
       }

  | TopType { td_body = TyExtern _; _ } ->
    (* Opaque host-supplied type — no Wasm artifact. *)
    Ok ctx

  | TopFn fd ->
    (* Create function type *)
    (* Float wall: params/results follow the AS type (Float -> F64) via the
       shared builder, so the definition signature matches call/import sites. *)
    let func_type = func_type_of_fn_decl fd in

    (* Intern the type (dedup) rather than always-append. The old always-append
       path grew [ctx.types] by one PER FUNCTION, so both [List.length] and
       [@ [func_type]] were O(len) per decl → the residual O(n²) (issue-draft 07;
       the extern path above already interned). Interning keeps [types] at the
       number of DISTINCT signatures (2 for the scaling bench, small for real
       programs) and yields a smaller, canonical Wasm type section. It never
       reorders existing entries — equal type → existing index, new type →
       appended at the end (exactly where the old code put it) — so every
       previously-assigned type index is preserved. *)
    let (type_idx, types_after) = intern_func_type ctx.types func_type in
    let ctx_with_type = { ctx with types = types_after } in

    (* Determine function index before generating *)
    let func_idx = import_func_count ctx_with_type + ctx_with_type.num_funcs in

    (* Stage 2: Extract ownership annotations for typed-wasm [typedwasm.ownership] section *)
    let param_kinds = List.map ownership_kind_of_param fd.fd_params in
    let ret_kind = ownership_kind_of_ret fd.fd_ret_ty in

    (* Register function name to index mapping and record ownership annotations.
       Also record the function's return struct name (if any) so call sites
       `let s = f(...)` can register s's field layout. *)
    let fn_ret_structs' = match fd.fd_ret_ty with
      | Some ty ->
        begin match struct_name_of_ty ty with
          | Some sname -> (fd.fd_name.name, sname) :: ctx_with_type.fn_ret_structs
          | None -> ctx_with_type.fn_ret_structs
        end
      | None -> ctx_with_type.fn_ret_structs
    in
    let ctx_with_func_idx = { ctx_with_type with
      (* cons, not @-append: append is O(len) → O(n²) over n functions
         (issue-draft 07). func_indices is a name→idx lookup (order-irrelevant);
         ownership_annots is reversed once at emission (build_ownership_section).
         func_idx is computed from List.length (order-independent), so indices
         are unchanged. *)
      func_indices = (fd.fd_name.name, func_idx) :: ctx_with_type.func_indices;
      ownership_annots = (func_idx, param_kinds, ret_kind) :: ctx_with_type.ownership_annots;
      fn_ret_structs = fn_ret_structs';
      (* Float wall: record this fn's result value type for call-site inference. *)
      fn_ret_types = (fd.fd_name.name,
        (match func_type.ft_results with t :: _ -> t | [] -> I32))
        :: ctx_with_type.fn_ret_types;
    } in

    (* Generate function with correct type index *)
    let* (ctx_after_gen, func) = gen_function ctx_with_func_idx fd in
    let func_with_type = { func with f_type = type_idx } in

    (* Export function if marked `pub` OR if its name matches a reserved
       game-loop hook (preserved for backward compatibility with the
       IDApTIK CharacterSelect bridge and the pre-`pub` compiler behaviour). *)
    let game_hook_names = ["main"; "init_state"; "step_state"; "get_state"; "mission_active"] in
    let is_pub = (fd.fd_vis = Ast.Public) in
    let is_game_hook = List.mem fd.fd_name.name game_hook_names in
    let export = if is_pub || is_game_hook then
      [{ e_name = fd.fd_name.name; e_desc = ExportFunc func_idx }]
    else
      []
    in
    (* Use ctx_after_gen to preserve any lambda_funcs created during generation *)
    Ok { ctx_after_gen with
         (* cons, not @-append (issue-draft 07: O(n²)). funcs is reversed once
            at emission (all_funcs below); func_idx came from List.length so the
            final index = insert order is preserved by the reverse. *)
         funcs = func_with_type :: ctx_after_gen.funcs;
         num_funcs = ctx_after_gen.num_funcs + 1;
         exports = ctx_after_gen.exports @ export;
         (* Record layouts of this body's locals stay in it; the module's
            (const records, #561) are what the next function starts from. *)
         field_layouts = ctx.field_layouts;
       }

  | TopConst tc ->
    (* Constants are compiled as WASM globals.
       The initial value must be a constant expression (I32Const etc).
       For complex initialisers, fall back to a local. *)
    (* The initialiser is generated in a fresh local frame: when it is not
       a constant expression it becomes the body of an init function, whose
       locals start at 0. *)
    (* #561: a record literal is stored in its source field order, but a
       read through a parameter of the named type ([gen_function]) uses the
       type's declared order. Reject a literal whose order differs, so the
       const is never read at the wrong offset. *)
    let* () = match tc.tc_value,
                    Option.bind (struct_name_of_ty tc.tc_ty)
                      (fun s -> Option.map (fun l -> (s, l))
                                  (List.assoc_opt s ctx.struct_layouts)) with
      | ExprRecord r, Some (s, decl_layout) ->
        let lit_layout = List.mapi (fun i (fn, _) -> (fn.name, i * 4)) r.er_fields in
        if lit_layout = decl_layout then Ok ()
        else
          let names l = String.concat ", " (List.map fst l) in
          Error (UnsupportedFeature (Printf.sprintf
            "const `%s`: the record literal's field order (%s) differs from \
             type `%s` (%s); list the fields in the declared order on the \
             core-WASM backend (#561)"
            tc.tc_name.name (names lit_layout) s (names decl_layout)))
      | _ -> Ok ()
    in
    (* #561: a deferred initialiser becomes the body of a void helper that
       ends in `global.set`; a `return` in it would exit before the store
       and leave the const zero. A lambda's own `return` is not scanned. *)
    let* () =
      if Ast.expr_contains_return tc.tc_value then
        Error (UnsupportedFeature (Printf.sprintf
          "const `%s`: `return` is not allowed in a const initialiser"
          tc.tc_name.name))
      else Ok ()
    in
    let ctx_init = { ctx with locals = []; next_local = 0; local_types = [] } in
    let* (ctx', init_code) = gen_expr ctx_init tc.tc_value in
    let init_vts = List.init ctx'.next_local (fun i ->
      match List.assoc_opt i ctx'.local_types with Some t -> t | None -> I32) in
    let ctx' = { ctx' with locals = ctx.locals; next_local = ctx.next_local;
                           local_types = ctx.local_types;
                           (* The initialiser's locals may have shadowed a
                              module record const's layout ([alloc_local]). *)
                           field_layouts = ctx.field_layouts } in
    let global_idx = List.length ctx'.globals in
    (* #561: the global takes the declared type (a `Float` const is an f64
       global; it was always i32, which the engine rejected), and a
       `const mut` binding becomes a mutable global so [StmtAssign] can
       `global.set` it. *)
    let* g_type = type_to_wasm tc.tc_ty in
    let is_const_expr = init_vts = [] && is_const_init init_code in
    let ctx'' =
      if is_const_expr then
        { ctx' with globals = ctx'.globals @ [{ g_type; g_mutable = tc.tc_mut;
                                                g_init = init_code }] }
      else
        (* #561 global init ordering: wasm only accepts a constant
           expression as a global initialiser, and this one (a call, a
           heap-built string, a read of another const) produced a module
           the engine refused. Zero-initialise a mutable global and set it
           from the start function, in declaration order. *)
        let zero = if g_type = F64 then F64Const 0.0 else I32Const 0l in
        { ctx' with
          globals = ctx'.globals @ [{ g_type; g_mutable = true;
                                      g_init = [zero] }];
          global_inits =
            (global_idx, init_code, init_vts, tc.tc_mut) :: ctx'.global_inits }
    in
    (* A record const holds a pointer; register its field layout so
       `c.field` loads at the field's offset, not offset 0. A literal's
       layout is its store order; otherwise the declared struct's. *)
    let layout_opt = match tc.tc_value with
      | ExprRecord r ->
        Some (List.mapi (fun i (fn, _) -> (fn.name, i * 4)) r.er_fields)
      | _ ->
        Option.bind (struct_name_of_ty tc.tc_ty)
          (fun s -> List.assoc_opt s ctx''.struct_layouts)
    in
    let field_layouts = match layout_opt with
      | Some l -> (tc.tc_name.name, l)
                  :: List.filter (fun (n, _) -> n <> tc.tc_name.name)
                       ctx''.field_layouts
      | None -> ctx''.field_layouts
    in
    Ok { ctx'' with
         field_layouts;
         func_indices = (tc.tc_name.name, -(global_idx + 1)) :: ctx''.func_indices }

  | TopType td ->
    begin match td.td_body with
      | TyEnum variants ->
        (* Assign sequential tags to each variant constructor *)
        let ctx_with_tags = List.fold_left (fun c_acc (idx, vd) ->
          (* Register: constructor_name -> tag *)
          { c_acc with variant_tags = (vd.vd_name.name, idx) :: c_acc.variant_tags }
        ) ctx (List.mapi (fun i v -> (i, v)) variants) in
        Ok ctx_with_tags
      | TyStruct fields ->
        (* Build the struct's field layout so function parameters and call
           results of this type can resolve `.field_N` to the correct offset.
           Layout: fields packed sequentially at 4-byte offsets, matching the
           ExprRecord store path which writes fields in declaration order. *)
        let layout = List.mapi (fun i sf -> (sf.sf_name.name, i * 4)) fields in
        Ok { ctx with struct_layouts = (td.td_name.name, layout) :: ctx.struct_layouts }
      | TyAlias (TyRecord (rfs, _)) ->
        (* `type X = { a: T, b: U, ... }` is parsed as an alias to TyRecord.
           Without this branch, the alias falls through to the catch-all
           below and never registers a layout, causing every parameter /
           return of type X to read all fields at offset 0 (silent
           miscompile, not a crash). Mirrors the TyStruct branch above
           but unpacks the alias. *)
        let layout = List.mapi (fun i rf -> (rf.rf_name.name, i * 4)) rfs in
        Ok { ctx with struct_layouts = (td.td_name.name, layout) :: ctx.struct_layouts }
      | TyAlias _ ->
        Ok ctx
    end

  | TopEffect _ | TopTrait _ | TopImpl _ ->
    (* These declarations don't generate code *)
    Ok ctx

  | TopExternType _ ->
    (* Opaque host type — no code generated; type is available to the type-checker *)
    Ok ctx

  | TopExternFn ef ->
    (* Add a WebAssembly import for the extern fn declaration.
       Module name defaults to "env" (conventional host environment namespace). *)
    let param_types = List.map (fun _ -> I32) ef.ef_params in
    let result_types = match ef.ef_ret_ty with
      | None -> []
      | Some _ -> [I32]
    in
    let func_type = { ft_params = param_types; ft_results = result_types } in
    let type_idx = List.length ctx.types in
    let ctx_with_type = { ctx with types = ctx.types @ [func_type] } in
    let func_idx = import_func_count ctx_with_type in
    let import_entry = { i_module = "env"; i_name = ef.ef_name.name;
                         i_desc = ImportFunc type_idx } in
    Ok { ctx_with_type with
         imports = ctx_with_type.imports @ [import_entry];
         func_indices = (ef.ef_name.name, func_idx) :: ctx_with_type.func_indices }

(** Cross-module imports: walk [prog.prog_imports], load each referenced module
    via [loader], and for every imported top-level binding register the
    appropriate WASM artefact + entry in [func_indices].

    - Imported [TopFn]: emit a WASM [(import "<mod>" "<fn>" (func ...))]
      entry and bind the local alias to its positive function index.
    - Imported [TopConst]: compile its initialiser inline against the
      importer's context and append a fresh [global] entry; bind the
      local alias under the negative-sentinel convention from §3 of
      `docs/specs/codegen-environment.adoc`. (WASM module-linking for
      globals isn't standard yet, so each importer keeps its own copy
      of the constant — fine for the v0.1 surface.)

    Silent on missing modules / unresolved items / loader errors: the
    resolver runs before codegen and would have already errored. *)
(** #561: every name a program's bodies mention (function bodies, impl
    methods, const initialisers), less each function's parameters (#815).
    Locals are already excluded by {!free_names}. It is a filter: `use Mod;` imports the
    public items of [Mod] that appear here, not all of them, so the host
    is not asked to supply a `Dom.*` import for each of Dom's 38 functions
    when the program calls one. *)
let program_free_names (prog : program) : (string, unit) Hashtbl.t =
  let h = Hashtbl.create 64 in
  let add = List.iter (fun n -> Hashtbl.replace h n ()) in
  (* #815: a parameter is not an import reference. Resolve refuses a
     qualified `Mod.f` that a local `f` would capture, so every free
     occurrence of a parameter name in the body is the parameter. *)
  let of_fn (fd : fn_decl) =
    let params = List.map (fun (p : param) -> p.p_name.name) fd.fd_params in
    let add ns = add (List.filter (fun n -> not (List.mem n params)) ns) in
    match fd.fd_body with
    | FnBlock b -> add (free_names_block b)
    | FnExpr e -> add (free_names e)
    | FnExtern -> ()
  in
  List.iter (function
    | TopFn fd -> of_fn fd
    | TopConst { tc_value; _ } -> add (free_names tc_value)
    | TopImpl ib ->
      List.iter (function ImplFn fd -> of_fn fd | ImplType _ -> ())
        ib.ib_items
    | _ -> ()
  ) prog.prog_decls;
  h

(* #822: Crypto externs from #746 with a JS lowering only. No core-WASM
   host supplies them, so an import would fail at load with a LinkError. *)
let wasm_unsupported_crypto =
  [ "sha256"; "hmac_sha256"; "base64url_encode"; "base64url_decode";
    "rsa_sign_pkcs1_sha256"; "rsa_verify_pkcs1_sha256" ]

let gen_imports ?(used : (string, unit) Hashtbl.t option)
    ?(local_names : string list = [])
    (loader : Module_loader.t) (imports : import_decl list) (ctx : context)
    : context result =
  let process_one ctx (mod_path, orig_name, alias_opt) =
    match Module_loader.load_module loader mod_path with
    | Error _ -> Ok ctx
    | Ok loaded ->
      let local_name = Option.value alias_opt ~default:orig_name in
      (* Look up the imported binding — function or constant — in declaration
         order. The first match wins; same-name fn+const in the same module
         would be a resolver-level error and never reach codegen.
         Inline-record fields (TopConst) are destructured at the match site
         so the constructor's anonymous record type does not escape. *)
      let item = List.find_map (function
        | TopFn fd when fd.fd_name.name = orig_name -> Some (`Fn fd)
        | TopConst { tc_name; tc_value; tc_ty; _ } when tc_name.name = orig_name ->
          Some (`Const (tc_value, tc_ty))
        | _ -> None
      ) loaded.mod_program.prog_decls in
      match item with
      | None -> Ok ctx
      | Some (`Fn _) when mod_path = ["Crypto"]
                         && List.mem orig_name wasm_unsupported_crypto ->
        (match used with
         | Some u when not (Hashtbl.mem u local_name) -> Ok ctx
         | _ ->
           Error (UnsupportedFeature (Printf.sprintf
             "Crypto.%s is not supported on the core-WASM backend; compile \
              with --bun-esm (#822)" orig_name)))
      | Some (`Fn fd) ->
        let ft = func_type_of_fn_decl fd in
        let (type_idx, types_after) = intern_func_type ctx.types ft in
        let import_func_idx = import_func_count ctx in
        let import = {
          i_module = String.concat "." mod_path;
          i_name = orig_name;
          i_desc = ImportFunc type_idx;
        } in
        Ok { ctx with
             types = types_after;
             imports = ctx.imports @ [import];
             func_indices = (local_name, import_func_idx) :: ctx.func_indices;
             (* #836: an imported function with a body is the program's own;
                an imported `extern fn` stays an intrinsic's declaration. *)
             user_fns = (if fd.fd_body <> FnExtern
                         then local_name :: ctx.user_fns else ctx.user_fns);
             mut_param_imports =
               (if List.exists (fun (p : param) -> p.p_ownership = Some Mut) fd.fd_params
                then local_name :: ctx.mut_param_imports else ctx.mut_param_imports);
             (* The alias carries the result type, so `let r = M.f()` declares
                r f64 when f returns Float. *)
             fn_ret_types = (local_name,
               (match ft.ft_results with t :: _ -> t | [] -> I32))
               :: ctx.fn_ret_types;
           }
      | Some (`Const (tc_value, tc_ty)) ->
        let* (ctx', init_code) = gen_expr ctx tc_value in
        (* #561: the importer's copy takes the const's declared type (a
           `Float` const is f64), and its initialiser must be a wasm
           constant expression: a call would name a function of the other
           module, which this module does not have. *)
        let* g_type = type_to_wasm tc_ty in
        let* () =
          (* The imported initialiser has not been through the Float
             elaboration the defining module gets, so `1.0 + 0.5` would
             reach [gen_expr] as an i32 add over f64 constants (invalid
             wasm that [is_const_init] cannot see). Only a literal copies. *)
          if g_type = F64
             && (match init_code with [F64Const _] -> false | _ -> true) then
            Error (UnsupportedFeature
              (Printf.sprintf
                 "imported Float const `%s` from %s: only a literal \
                  initialiser can be copied into the importer on the \
                  core-WASM backend; export a `fn` returning the value \
                  instead (#561)"
                 orig_name (String.concat "." mod_path)))
          else if is_const_init init_code then Ok ()
          else Error (UnsupportedFeature
            (Printf.sprintf
               "imported const `%s` from %s: its initialiser is not a \
                constant expression, which the core-WASM backend cannot \
                copy into the importer (#561)"
               orig_name (String.concat "." mod_path)))
        in
        let global_idx = List.length ctx'.globals in
        let global = {
          g_type;
          g_mutable = false;
          g_init = init_code;
        } in
        Ok { ctx' with
             globals = ctx'.globals @ [global];
             func_indices = (local_name, -(global_idx + 1)) :: ctx'.func_indices;
             user_fns = local_name :: ctx'.user_fns;
           }
  in
  let expand_import imp : (string list * string * string option) list =
    let path_strs path = List.map (fun (id : ident) -> id.name) path in
    let public_items p =
      match Module_loader.load_module loader p with
      | Error _ -> []
      | Ok lm ->
        List.filter_map (function
          | TopFn fd when fd.fd_vis = Public || fd.fd_vis = PubCrate ->
            Some (p, fd.fd_name.name, None)
          | TopConst { tc_vis; tc_name; _ }
            when tc_vis = Public || tc_vis = PubCrate ->
            Some (p, tc_name.name, None)
          | _ -> None
        ) lm.mod_program.prog_decls
    in
    match imp with
    | ImportSimple (path, _) ->
      (* #561: `use Mod;` flat-imports Mod's public items, and the resolver
         lowers a qualified `Mod.f(x)` to a bare `f(x)` (#178). This arm
         returned [] so every qualified call — `Console.log(..)`,
         `Dom.domDateNow()` — reached codegen unbound. Register the public
         items the program actually names ([used]), each as the same host
         import an item import would produce. *)
      let items = public_items (path_strs path) in
      (match used with
       | None -> items
       | Some u -> List.filter (fun (_, n, _) -> Hashtbl.mem u n) items)
    | ImportList (path, items) ->
      let p = path_strs path in
      List.map (fun item ->
        (p, item.ii_name.name, Option.map (fun (id : ident) -> id.name) item.ii_alias)
      ) items
    | ImportGlob path -> public_items (path_strs path)
  in
  (* #138: register the constructor tags (and struct field layouts) of
     imported PUBLIC types. [gen_imports] is the WASM backend's native
     cross-module import path; it historically wired up only [TopFn]
     (-> wasm import) and [TopConst] (-> global), silently dropping imported
     TYPES. Codegen learns variant tags ONLY from [TopType] decls (see
     [gen_decl]/[variant_tags]), and the WASM compile path feeds the original
     (un-flattened) [prog] to [generate_module], so applying an imported
     constructor such as [Some]/[None] from `use prelude::{Option, Some, None}`
     raised [UnboundVariable] at codegen even though resolve + typecheck
     passed. We reuse the local-type registration in [gen_decl] so imported
     and local types share exactly one code path; the non-WASM backends get
     the same decls inlined via [Module_loader.flatten_imports]. *)
  let register_imported_types ctx =
    (* Dedup imported types by name across all imports (a type may be reachable
       through more than one path). Local [TopType]s — registered afterwards by
       the [prog_decls] fold in [generate_module] — are prepended after these,
       so they win on the first-match [List.assoc] lookup. *)
    let seen = Hashtbl.create 8 in
    let path_strs path = List.map (fun (id : ident) -> id.name) path in
    List.fold_left (fun acc imp ->
      let* ctx = acc in
      let p = match imp with
        | ImportSimple (path, _) | ImportList (path, _) | ImportGlob path ->
          path_strs path
      in
      match Module_loader.load_module loader p with
      | Error _ -> Ok ctx
      | Ok lm ->
        let public_types = List.filter_map (function
          | TopType td when td.td_vis = Public || td.td_vis = PubCrate -> Some td
          | _ -> None
        ) lm.mod_program.prog_decls in
        (* `use M::{..}` selects a type when the list names the type itself or
           any of its constructors (so `use prelude::{Some}` works without also
           naming `Option`); `use M` / `use M::*` bring all public types. *)
        let selected = match imp with
          | ImportGlob _ | ImportSimple _ -> public_types
          | ImportList (_, items) ->
            let wanted = List.map (fun (it : import_item) -> it.ii_name.name) items in
            List.filter (fun td ->
              List.mem td.td_name.name wanted ||
              (match td.td_body with
               | TyEnum variants ->
                 List.exists (fun vd -> List.mem vd.vd_name.name wanted) variants
               | _ -> false)
            ) public_types
        in
        List.fold_left (fun acc td ->
          let* ctx = acc in
          if Hashtbl.mem seen td.td_name.name then Ok ctx
          else begin
            Hashtbl.add seen td.td_name.name ();
            gen_decl ctx (TopType td)
          end
        ) (Ok ctx) selected
    ) (Ok ctx) imports
  in
  let entries = List.concat_map expand_import imports in
  (* #561: the resolver lowers a qualified `Mod.f` to a bare `f`, so the
     module qualifier is gone by codegen. If two `use Mod;` imports, or a
     `use Mod;` import and a top-level declaration of this module, both
     supply a name the program uses, the call would silently bind to
     whichever was registered last. Reject it instead. *)
  let simple_names = Hashtbl.create 8 in
  List.iter (function
    | ImportSimple (path, _) ->
      List.iter (fun (p, n, _) ->
        Hashtbl.replace simple_names n
          (String.concat "." p ::
           Option.value (Hashtbl.find_opt simple_names n) ~default:[]))
        (expand_import (ImportSimple (path, None)))
    | _ -> ()) imports;
  let clash =
    Hashtbl.fold (fun n mods acc ->
      match acc with
      | Some _ -> acc
      | None ->
        let mods = List.sort_uniq compare mods in
        let local = List.mem n local_names in
        if List.length mods > 1 then
          Some (Printf.sprintf "`%s` is exported by both %s" n
                  (String.concat " and " mods))
        else if local then
          Some (Printf.sprintf "`%s` is both declared in this module and \
                                exported by %s" n (List.hd mods))
        else None)
      simple_names None
  in
  let* () = match clash with
    | None -> Ok ()
    | Some what ->
      Error (UnsupportedFeature
        (what ^ ", and a qualified call to it cannot be told apart on the \
                 core-WASM backend; rename one, or import it by name \
                 (`use Mod::{f as g};`) (#561)"))
  in
  let* ctx = register_imported_types ctx in
  List.fold_left (fun acc e ->
    let* ctx = acc in
    process_one ctx e
  ) (Ok ctx) entries

(** Generate WASM module from AffineScript program.

    [?loader] supplies the module loader used to resolve cross-module imports.
    Defaults to a fresh loader with [Module_loader.default_config ()] so that
    existing call sites keep working without modification. *)
let generate_module ?loader (prog : program) : wasm_module result =
  (* ADR-016 / #234 S3: bind the effect-side-table oracle to THIS
     (post-optimizer) program's nodes. Ordinals are stable across the
     constant-folding optimizer (it never adds/removes/reorders calls),
     so the producer's ordinal→has-Async map keys correctly here. A
     count-mismatch makes [bind_consumer] a no-op ⇒ structural
     fallback. Safe if the producer never ran (empty ⇒ no-op). *)
  Effect_sites.bind_consumer prog;
  let loader = match loader with
    | Some l -> l
    | None -> Module_loader.create (Module_loader.default_config ())
  in
  let user_fns = user_fn_names prog in
  let ctx = { (create_context ()) with unit_fns = unit_fn_names prog;
                                       user_fns } in

  (* Add WASI fd_write import at index 0 *)
  let (fd_write_import, fd_write_type) = Wasi_runtime.create_fd_write_import () in
  let fd_write_type_idx = 0 in  (* Will be first type *)
  let fd_write_import_fixed = { fd_write_import with i_desc = ImportFunc fd_write_type_idx } in

  (* ADR-015 S4 (#180): register WASI preview1 imports ON DEMAND so
     non-using units stay byte-identical to pre-S4 (the "import what
     you use" principle — adding unconditionally would force every
     host stub them and break every test harness). Pre-scan with the
     shared Effect_sites traversal: each builtin name maps 1:1 to its
     WASI import; appended after fd_write (idx 0) in a CANONICAL ORDER
     so the index assignment is deterministic across compilations.
     Each builtin's gen_expr case looks up its index by name in
     `ctx.wasi_func_indices` (no hardcoded indices — clean
     multi-import indexing). *)
  let uses (builtin : string) : bool =
    Effect_sites.fold_calls
      (fun acc _ord call ->
        acc ||
        match call with
        | ExprApp (ExprVar id, _) -> id.name = builtin
        | _ -> false)
      false prog
    (* #836: a program that defines [builtin] itself calls its own function,
       so the WASI import would be unused. *)
    && not (List.mem builtin user_fns)
  in
  let optional_wasi =
    (* (guest_builtin_name, wasi_import_name, factory) — canonical order.
       ADR-015 S5 (#180): env_at/arg_at each require TWO WASI imports
       (sizes_get + get), so they appear as two rows. When env_count
       and env_at are both used the sizes_get row is requested by
       both — the dedup pass below collapses duplicates by wasi
       import name (keep first occurrence) so the resulting module
       has at most one import per WASI function. *)
    [ ("clock_now_ms", "clock_time_get",     Wasi_runtime.create_clock_time_get_import);
      ("env_count",    "environ_sizes_get",  Wasi_runtime.create_environ_sizes_get_import);
      ("arg_count",    "args_sizes_get",     Wasi_runtime.create_args_sizes_get_import);
      ("env_at",       "environ_sizes_get",  Wasi_runtime.create_environ_sizes_get_import);
      ("env_at",       "environ_get",        Wasi_runtime.create_environ_get_import);
      ("arg_at",       "args_sizes_get",     Wasi_runtime.create_args_sizes_get_import);
      ("arg_at",       "args_get",           Wasi_runtime.create_args_get_import);
      ("net_shutdown", "sock_shutdown",      Wasi_runtime.create_sock_shutdown_import);
      ("file_open",    "path_open",          Wasi_runtime.create_path_open_import);
      ("file_read",    "fd_read",            Wasi_runtime.create_fd_read_import);
      ("file_close",   "fd_close",           Wasi_runtime.create_fd_close_import);
      ("net_recv",     "sock_recv",          Wasi_runtime.create_sock_recv_import);
      ("net_send",     "sock_send",          Wasi_runtime.create_sock_send_import);
      ("net_accept",   "sock_accept",        Wasi_runtime.create_sock_accept_import);
    ]
    |> List.filter_map
         (fun (b, w, f) -> if uses b then Some (w, f ()) else None)
    (* Dedup by wasi import name, keep first occurrence. Needed because
       env_at + env_count both request environ_sizes_get; without dedup
       the wasm would have two imports under the same name and
       instantiation would fail. *)
    |> List.fold_left (fun (seen, acc) (w, imp_ty) ->
         if List.mem w seen then (seen, acc)
         else (w :: seen, (w, imp_ty) :: acc)
       ) ([], [])
    |> snd
    |> List.rev
    |> List.mapi (fun i (w, (imp, ty)) -> (i + 1, w, imp, ty))
  in
  let opt_types = List.map (fun (_, _, _, ty) -> ty) optional_wasi in
  let opt_imports =
    List.map (fun (idx, _, imp, _) -> { imp with i_desc = ImportFunc idx })
      optional_wasi
  in
  let wasi_indices =
    ("fd_write", fd_write_type_idx) ::
    List.map (fun (idx, name, _, _) -> (name, idx)) optional_wasi
  in
  let ctx_with_wasi =
      {
        ctx with
        types = fd_write_type :: opt_types @ ctx.types;
        imports = fd_write_import_fixed :: opt_imports @ ctx.imports;
        wasi_func_indices = wasi_indices;
      }
  in

  let* ctx_with_imports =
    gen_imports ~used:(program_free_names prog)
      ~local_names:(List.filter_map (function
          | TopFn fd -> Some fd.fd_name.name
          | TopConst tc -> Some tc.tc_name.name
          | _ -> None) prog.prog_decls)
      loader prog.prog_imports ctx_with_wasi in

  (* #561: register this module's record-type layouts up front, so a const
     declared before its type is still checked against the declared field
     order ([TopConst]). The [TopType] fold re-adds the same layouts. *)
  let ctx_with_imports = List.fold_left (fun c decl -> match decl with
    | TopType { td_name; td_body = TyStruct fields; _ } ->
      { c with struct_layouts =
          (td_name.name, List.mapi (fun i sf -> (sf.sf_name.name, i * 4)) fields)
          :: c.struct_layouts }
    | TopType { td_name; td_body = TyAlias (TyRecord (rfs, _)); _ } ->
      { c with struct_layouts =
          (td_name.name, List.mapi (fun i rf -> (rf.rf_name.name, i * 4)) rfs)
          :: c.struct_layouts }
    | TopFn fd ->
      let c = { c with fn_param_structs =
          (fd.fd_name.name, List.map (fun p -> struct_name_of_ty p.p_ty) fd.fd_params)
          :: c.fn_param_structs } in
      (* #848: one write-back global per `mut` parameter of a defined
         function, registered up front so a call that precedes the callee's
         declaration still copies the value back. *)
      if fd.fd_body = FnExtern then c
      else
        let (c, outs) = List.fold_left (fun (c, outs) (pos, (p : param)) ->
          if p.p_ownership <> Some Mut then (c, outs)
          else
            let vt = match type_to_wasm p.p_ty with Ok t -> t | Error _ -> I32 in
            let init = match vt with
              | F64 -> [F64Const 0.0] | F32 -> [F32Const 0.0]
              | I64 -> [I64Const 0L] | _ -> [I32Const 0l] in
            let gidx = List.length c.globals in
            ({ c with globals = c.globals @ [{ g_type = vt; g_mutable = true; g_init = init }] },
             outs @ [(pos, gidx)])
        ) (c, []) (List.mapi (fun i p -> (i, p)) fd.fd_params) in
        if outs = [] then c
        else { c with mut_outs = (fd.fd_name.name, outs) :: c.mut_outs }
    | _ -> c) ctx_with_imports prog.prog_decls in

  (* Host imports must occupy the low function indices before any defined
     function, lambda or deferred const initialiser takes an index: an
     `extern fn` declared after a function would otherwise reuse that
     function's index (imports are numbered from 0, defined functions from
     [import_func_count] at the time they are generated), so calls to the
     earlier function silently hit the host import. Generate the extern
     declarations first; their relative order is kept. *)
  let is_extern_decl = function
    | TopFn fd -> fd.fd_body = FnExtern
    | TopExternFn _ -> true
    | _ -> false
  in
  let (extern_decls, other_decls) = List.partition is_extern_decl prog.prog_decls in
  let* ctx' = List.fold_left (fun acc decl ->
    let* c = acc in
    gen_decl c decl
  ) (Ok ctx_with_imports) (extern_decls @ other_decls) in

  (* Merge regular functions and lambda functions *)
  let num_regular_funcs = List.length ctx'.funcs in
  let import_offset = import_func_count ctx' in
  let all_funcs = List.rev ctx'.funcs @ ctx'.lambda_funcs in  (* funcs is cons-accumulated; restore index order *)

  (* Create function table if there are lambdas *)
  let (tables, elems) = if List.length ctx'.lambda_funcs > 0 then
    (* Table size = number of lambda functions *)
    let table_size = List.length ctx'.lambda_funcs in
    let table = [{ tab_type = { lim_min = table_size; lim_max = Some table_size } }] in

    (* Create element segment to initialize table with lambda function indices *)
    (* Lambda functions start at index num_regular_funcs *)
    let lambda_func_indices = List.mapi (fun i _ -> import_offset + num_regular_funcs + i) ctx'.lambda_funcs in
    let elem_seg = [{
      e_table = 0;
      e_offset = 0;
      e_funcs = lambda_func_indices;
    }] in
    (table, elem_seg)
  else
    ([], [])
  in

  (* Add memory export, and — when the unit lifts any closure — the
     function table under the name the #199 host ABI dispatches through
     (`inst.exports.__indirect_function_table`, see wrapHandler in
     packages/affine-vscode/mod.js). Before #225 PR2 no end-to-end
     closure dispatch was ever exercised in wasm (PR1's skeleton was
     pure pass-through), so this export was missing though the #199
     marshalling code assumed it; the CPS continuation makes it load-
     bearing. Guarded on a non-empty table so closure-free modules are
     byte-for-byte unchanged. *)
  let table_export =
    if tables <> [] then
      [{ e_name = "__indirect_function_table"; e_desc = ExportTable 0 }]
    else []
  in
  let exports_with_mem =
    ({ e_name = "memory"; e_desc = ExportMemory 0 } :: ctx'.exports)
    @ table_export
  in

  (* ADR-015 S6 — WIT export lifting. When the unit exports a parameter-
     less `main`, also emit a `_start : () -> ()` shim that calls it and
     drops the i32 result. With `_start` present, tools/componentize.sh
     --command can wrap the core module with the WASI preview1→preview2
     *command* adapter, producing a real `wasi:cli/run`-exporting
     component that any WASI 0.2 host (`wasmtime run`, jco) can invoke.
     Purely additive: every existing consumer (reactor componentize,
     game-loop hosts that call `main` directly) sees the same exports
     plus an extra `_start`; main-with-params and units that already
     export `_start` are skipped. *)
  let final_types, final_funcs, final_exports =
    let has_user_start =
      List.exists (fun e -> e.e_name = "_start") exports_with_mem
    in
    let main_export =
      List.find_opt (fun e -> e.e_name = "main") exports_with_mem
    in
    match main_export, has_user_start with
    | Some { e_desc = ExportFunc main_idx; _ }, false ->
      let main_local_idx = main_idx - import_offset in
      if main_local_idx < 0 || main_local_idx >= List.length all_funcs then
        (ctx'.types, all_funcs, exports_with_mem)
      else
        let main_func = List.nth all_funcs main_local_idx in
        let main_type = List.nth ctx'.types main_func.f_type in
        if main_type.ft_params <> [] then
          (ctx'.types, all_funcs, exports_with_mem)
        else
          let void_ft = { ft_params = []; ft_results = [] } in
          let (void_type_idx, types_after) =
            intern_func_type ctx'.types void_ft
          in
          let drop_instrs =
            List.map (fun _ -> Drop) main_type.ft_results
          in
          let start_func = {
            f_type = void_type_idx;
            f_locals = [];
            f_body = Call main_idx :: drop_instrs;
          } in
          let funcs_after = all_funcs @ [start_func] in
          let start_idx = import_offset + List.length all_funcs in
          let exports_after =
            exports_with_mem
            @ [{ e_name = "_start"; e_desc = ExportFunc start_idx }]
          in
          (types_after, funcs_after, exports_after)
    | _ -> (ctx'.types, all_funcs, exports_with_mem)
  in

  (* #561 global init ordering: one `() -> ()` function per deferred
     initialiser (each has its own locals), called in declaration order by
     a runner. They are appended after every other function, so no
     existing index moves.

     The runner is not the wasm start function: that runs inside
     instantiation, before a host has bound the exported memory, so an
     initialiser that prints (fd_write reads memory) would fail the whole
     load. Each export is instead a thunk that calls the runner, then the
     function itself. Calls inside the module go to the function, not the
     thunk, so an initialiser that calls a `pub fn` does not re-enter the
     runner.

     The guard global is 0 before, 1 while, and 2 after the initialisers
     run. Finding it at 1 on entry means a previous run trapped part-way
     (or a host callback re-entered during initialisation): the runner
     traps rather than let the export run with globals still zeroed, and
     it never replays an initialiser that completed. A failed module
     initialisation stays failed, as an ES module whose evaluation threw
     does. *)
  let (final_types, final_funcs, final_globals, final_exports, thunk_annots) =
    match List.rev ctx'.global_inits with
    | [] -> (final_types, final_funcs, ctx'.globals, final_exports, [])
    | inits ->
      let void_ft = { ft_params = []; ft_results = [] } in
      let (void_idx, types) = intern_func_type final_types void_ft in
      let base = import_offset + List.length final_funcs in
      let guard = List.length ctx'.globals in
      let init_funcs = List.map (fun (gidx, code, vts, _) ->
          { f_type = void_idx; f_locals = rle_locals vts;
            f_body = code @ [GlobalSet gidx] }) inits in
      let runner_idx = base + List.length inits in
      let runner = {
        f_type = void_idx; f_locals = [];
        f_body = [GlobalGet guard; I32Const 2l; I32Eq; BrIf 0;
                  GlobalGet guard; If (BtEmpty, [Unreachable], []);
                  I32Const 1l; GlobalSet guard]
                 @ List.mapi (fun i _ -> Call (base + i)) inits
                 @ [I32Const 2l; GlobalSet guard];
      } in
      let n_funcs = List.length final_funcs in
      let exported = List.sort_uniq compare (List.filter_map (fun e ->
          match e.e_desc with
          | ExportFunc i when i >= import_offset && i < import_offset + n_funcs ->
            Some i
          | _ -> None) final_exports) in
      let thunk_base = runner_idx + 1 in
      let thunk_of = List.mapi (fun j i -> (i, thunk_base + j)) exported in
      let thunks = List.map (fun i ->
          let f = List.nth final_funcs (i - import_offset) in
          let ft = List.nth types f.f_type in
          { f_type = f.f_type; f_locals = [];
            f_body = Call runner_idx
                     :: List.mapi (fun p _ -> LocalGet p) ft.ft_params
                     @ [Call i] }) exported in
      let exports = List.map (fun e ->
          match e.e_desc with
          | ExportFunc i ->
            (match List.assoc_opt i thunk_of with
             | Some t -> { e with e_desc = ExportFunc t }
             | None -> e)
          | _ -> e) final_exports in
      (* A thunk carries its function's ownership annotation, so the
         export interface the verifier reads is unchanged. *)
      let annots = List.filter_map (fun (fidx, pk, rk) ->
          Option.map (fun t -> (t, pk, rk)) (List.assoc_opt fidx thunk_of))
          ctx'.ownership_annots in
      (types, final_funcs @ init_funcs @ [runner] @ thunks,
       ctx'.globals @ [{ g_type = I32; g_mutable = true;
                         g_init = [I32Const 0l] }],
       exports, annots)
  in

  (* #643: a module that calls float_to_string gets the shortest-digits
     printer appended after every other function (so no existing index
     moves), and its call sites are patched to the printer's index. *)
  let final_types, final_funcs =
    let uses_dtoa =
      List.exists (fun f -> Wasm_dtoa.body_calls_sentinel f.f_body) final_funcs
    in
    match uses_dtoa, ctx'.heap_ptr with
    | true, Some heap ->
      let base = import_offset + List.length final_funcs in
      let types = ref final_types in
      let intern ft =
        let (idx, ts) = intern_func_type !types ft in
        types := ts; idx
      in
      let helpers = Wasm_dtoa.funcs ~base ~heap ~intern in
      let patched =
        List.map (fun f -> { f with f_body = Wasm_dtoa.patch_calls base f.f_body })
          final_funcs
      in
      (!types, patched @ helpers)
    | _ -> (final_types, final_funcs)
  in

  (* Stage 2: Build [typedwasm.ownership] custom section from collected annotations *)
  let ownership_payload = build_ownership_section (List.rev ctx'.ownership_annots @ thunk_annots) in  (* cons-accumulated; restore entry order *)
  let custom_sections = if Bytes.length ownership_payload > 0 then
    [("typedwasm.ownership", ownership_payload)]
  else
    []
  in

  (* Linear-memory layout: place the heap after the last static data
     segment and size the initial memory to cover it. Done here, after
     every literal has been laid out, so the heap base is computed from
     the segments actually emitted rather than assumed. *)
  let* layout = memory_layout_of_datas ctx'.datas in
  let final_globals =
    match ctx'.heap_ptr with
    | None -> final_globals
    | Some hidx ->
      List.mapi (fun i g ->
          if i = hidx then
            { g with g_init = [I32Const (Int32.of_int layout.ml_heap_base)] }
          else g) final_globals
  in
  let m = {
    types = final_types;
    funcs = final_funcs;
    tables = tables;
    mems = [{ mem_type = { lim_min = layout.ml_min_pages; lim_max = None } }];
    globals = final_globals;
    exports = final_exports;
    imports = ctx'.imports;
    elems = elems;
    datas = List.rev ctx'.datas;  (* Reverse to get original order *)
    start = None;
    custom_sections;
  } in
  let* () = check_memory_layout ?heap_global:ctx'.heap_ptr m in
  Ok m
