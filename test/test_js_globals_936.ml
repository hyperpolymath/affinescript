(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** #936: a name the program binds never replaces a JS global that the
    emitted code uses.

    `enum Kind { Number }` was emitted as `const Number = { tag: "Number" }`,
    which hid the global for the whole module: the JSON runtime crashed, and
    with a constructor called `JSON`, `parse_json` returned `None` for valid
    input. `fn console(..)` broke `println` the same way. Such a binding is
    now emitted with a `$` ([Js_codegen.runtime_globals]).

    The Bun runs SKIP loudly where `bun` is not installed. *)

open Affinescript

let frontend = Test_interp_eval.frontend

let contains needle hay =
  try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true
  with Not_found -> false

let on_bun f () =
  if Test_interp_eval.bun_available () then f ()
  else print_endline "SKIP #936 Bun run: bun not installed"

let runs name src expected =
  Alcotest.test_case name `Quick (on_bun (fun () ->
    Alcotest.(check (list string)) name expected
      (Test_interp_eval.bun_lines name (frontend name src))))

(* ---- the list is complete ---- *)

(* The standard globals of an ES2020 module, and those of the hosts the
   runtimes know. Wider than [runtime_globals]: a helper that starts to use
   another of these must add it there. *)
let known_globals = [
  "AggregateError"; "Array"; "ArrayBuffer"; "Atomics"; "BigInt";
  "BigInt64Array"; "BigUint64Array"; "Boolean"; "DataView"; "Date"; "Error";
  "EvalError"; "FinalizationRegistry"; "Float32Array"; "Float64Array";
  "Function"; "Infinity"; "Int16Array"; "Int32Array"; "Int8Array"; "Intl";
  "JSON"; "Map"; "Math"; "NaN"; "Number"; "Object"; "Promise"; "Proxy";
  "RangeError"; "ReferenceError"; "Reflect"; "RegExp"; "Set";
  "SharedArrayBuffer"; "String"; "Symbol"; "SyntaxError"; "TypeError";
  "URIError"; "Uint16Array"; "Uint32Array"; "Uint8Array";
  "Uint8ClampedArray"; "WeakMap"; "WeakRef"; "WeakSet"; "decodeURI";
  "decodeURIComponent"; "encodeURI"; "encodeURIComponent"; "globalThis";
  "isFinite"; "isNaN"; "parseFloat"; "parseInt"; "undefined";
  "AbortController"; "AbortSignal"; "Blob"; "CustomEvent"; "DOMParser";
  "Event"; "EventTarget"; "FormData"; "Headers"; "MessageChannel";
  "MutationObserver"; "Node"; "PIXI"; "Request"; "Response"; "TextDecoder";
  "TextEncoder"; "URL"; "URLSearchParams"; "WebAssembly"; "WebSocket";
  "Worker"; "addEventListener"; "alert"; "atob"; "btoa";
  "cancelAnimationFrame"; "clearInterval"; "clearTimeout"; "console";
  "crypto"; "document"; "fetch"; "history"; "localStorage"; "location";
  "navigator"; "performance"; "queueMicrotask"; "removeEventListener";
  "requestAnimationFrame"; "sessionStorage"; "setInterval"; "setTimeout";
  "structuredClone"; "window";
  "Buffer"; "Bun"; "Deno"; "process"; "require";
  "unsafeWindow";
  "GM_getValue"; "GM_setValue"; "GM_deleteValue"; "GM_registerMenuCommand";
  "GM_unregisterMenuCommand"; "GM_addStyle"; "GM_xmlhttpRequest"; "GM";
]

(* Drop comment lines and quoted strings. A template literal stays, because
   it can hold code. *)
let code_only (js : string) : string =
  String.split_on_char '\n' js
  |> List.filter (fun l ->
         let t = String.trim l in
         not (String.length t >= 2 && String.sub t 0 2 = "//"))
  |> List.map (Str.global_replace (Str.regexp "\"[^\"]*\"") "\"\"")
  |> String.concat "\n"

(* Does [js] use [name] as a bare identifier: not `x.name`, not `name:`? *)
let uses_bare (js : string) (name : string) : bool =
  let n = String.length js and m = String.length name in
  let is_id c = Codegen_deno.is_ident_char c in
  let rec go i =
    if i + m > n then false
    else if String.sub js i m = name
         && (i = 0 || not (is_id js.[i - 1] || js.[i - 1] = '.'))
         && (i + m = n || not (is_id js.[i + m] || js.[i + m] = ':'))
    then true
    else go (i + 1)
  in
  go 0

let lowerings table =
  Hashtbl.fold (fun _ lower acc ->
      (try lower [ "a0"; "a1"; "a2"; "a3"; "a4"; "a5"; "a6"; "a7" ]
       with Failure _ -> "") :: acc) table []

let test_complete () =
  let texts =
    [ "Bun prelude", [ Codegen_deno.bun_host_prelude ];
      "common prelude", [ Codegen_deno.common_prelude ];
      "Bun lowerings", lowerings Codegen_deno.bun_builtins;
      "JS-text prelude", [ Js_codegen.prelude ];
      "userscript preludes",
      Codegen_userscript.core_prelude
      :: List.map snd Codegen_userscript.prelude_sections;
      "userscript lowerings", lowerings Codegen_userscript.extern_table ]
  in
  let missing =
    List.concat_map (fun (what, parts) ->
        let js = code_only (String.concat "\n" parts) in
        List.filter_map (fun g ->
            if uses_bare js g && not (List.mem g Js_codegen.runtime_globals)
            then Some (what ^ ": " ^ g) else None) known_globals) texts
  in
  Alcotest.(check (list string)) "globals missing from runtime_globals" [] missing

(* The scan itself must see a bare use, or the test above proves nothing. *)
let test_scan () =
  let sees s = uses_bare (code_only s) "Number" in
  Alcotest.(check (list bool)) "scan"
    [ true; true; false; false; false; false ]
    [ sees "const f = (x) => Number(x);"; sees "`${Number(x)}`";
      sees "globalThis.Number(x)"; sees "// Number(x)";
      sees "say(\"Number\")"; sees "NumberFormat({ Number: 1 })" ]

(* ---- every one of them, bound by a program that uses the runtime ---- *)

let upper n = n.[0] >= 'A' && n.[0] <= 'Z'

(* `String` is a keyword, so no program can bind it. *)
let bindable = List.filter (fun n -> n <> "String") Js_codegen.runtime_globals

let work =
  "  println(\"hi\");\n\
  \  println(show(7 / 2));\n\
  \  println(show(floor(2.5)));\n\
  \  match parse_json(\"{\\\"a\\\":[1,2.5,true,\\\"x\\\"]}\") {\n\
  \    Some(Ok(j)) => println(stringify(j)),\n\
  \    _ => println(\"BAD\")\n\
  \  }\n"

let worked = [ "hi"; "3"; "2"; {|{"a":[1,2.5,true,"x"]}|} ]

let header = "use prelude::*;\nuse json::{parse_json, stringify};\n"

let every_global =
  let ctors, vars = List.partition upper bindable in
  header
  ^ "enum G { " ^ String.concat ", " ctors ^ " }\n"
  ^ String.concat ""
      (List.map (fun n -> Printf.sprintf "fn %s(n: Int) -> Int { n + 1 }\n" n) vars)
  ^ "pub fn main() -> Int {\n" ^ work
  ^ "  println(show(" ^ String.concat " + " (List.map (fun n -> n ^ "(0)") vars) ^ "));\n"
  ^ "  0\n}\n"

let vars_count = List.length (List.filter (fun n -> not (upper n)) bindable)

(* ---- what the program itself sees ---- *)

let own_use =
  header
  ^ "enum Kind { Number, JSON(Int), Math(Int, Int) }\n\
     struct R { console: Int }\n\
     fn k(x: Kind) -> Int {\n\
    \  match x { Number => 1, JSON(performance) => performance, Math(a, b) => a + b }\n\
     }\n\
     fn f(crypto: Int, r: R) -> Int {\n\
    \  let document = crypto;\n\
    \  match r { { console: console } => document + console }\n\
     }\n\
     pub fn main() -> Int {\n\
    \  println(show(k(Number) + k(Kind::JSON(10)) + k(Math(100, 1000))));\n\
    \  let g = fn(process: Int) => process * 2;\n\
    \  println(show(f(1, R #{ console: 41 }) + g(4)));\n"
  ^ work ^ "  0\n}\n"

(* ---- what a JS importer sees ---- *)

let bun_js what src =
  let prog, symbols, loader = frontend what src in
  let flat =
    Module_loader.flatten_imports loader (Typecheck.elaborate_division prog) in
  match Codegen_deno.codegen_bun flat symbols with
  | Ok js -> js
  | Error e -> Alcotest.failf "%s: %s" what e

let expect_text what js wanted =
  List.iter (fun w ->
      if not (contains w js) then Alcotest.failf "%s: no `%s` in:\n%s" what w js)
    wanted

let test_exports () =
  let js = bun_js "exports"
      "pub enum Kind { Number, Other }\n\
       pub fn console(x: Int) -> Int { x }\n\
       pub const process: Int = 5;\n\
       pub fn plain() -> Int { console(process) }\n" in
  expect_text "exports" js
    [ {|const Number$ = { tag: "Number" };|}; "export { Number$ as Number };";
      {|export const Other = { tag: "Other" };|};
      "function console$(x)"; "export { console$ as console };";
      "const process$ = 5;"; "export { process$ as process };";
      "export function plain()"; "console$(process$)" ]

(* A declared extern is the host's: it keeps its name. *)
let test_extern () =
  let js = bun_js "extern"
      "extern fn structuredClone(x: Int) -> Int;\n\
       pub fn main() -> Int { structuredClone(1) }\n" in
  expect_text "extern" js [ "structuredClone(1)" ]

(* ---- the other two JS backends ---- *)

let small =
  "enum Kind { Number, Math(Int), Error, Array }\n\
   fn console(x: Int) -> Int { x / 2 }\n\
   fn k(x: Kind) -> Int { match x { Number => 1, Math(n) => n, _ => 0 } }\n\
   pub fn main() -> Int {\n\
  \  println(if k(Number) + k(Math(10)) + console(9) == 15 { \"15\" } else { \"wrong\" });\n\
  \  0\n}\n"

let run_text name codegen src expected =
  Alcotest.test_case name `Quick (on_bun (fun () ->
    let prog, symbols, loader = frontend name src in
    let flat =
      Module_loader.flatten_imports loader (Typecheck.elaborate_division prog) in
    match codegen flat symbols with
    | Error e -> Alcotest.failf "%s: %s" name e
    | Ok js ->
      let lines, st = Test_intrinsic_shadow.run_bun js in
      Alcotest.(check (list string)) name expected lines;
      Alcotest.(check bool) (name ^ ": exit 0") true (st = Unix.WEXITED 0)))

let tests = [
  Alcotest.test_case "every global the runtimes use is in the list" `Quick test_complete;
  Alcotest.test_case "the scan behind that sees bare uses only" `Quick test_scan;
  runs "a program that binds every one of them still runs" every_global
    (worked @ [ string_of_int vars_count ]);
  runs "constructors, parameters, let and match binders" own_use
    ([ "1111"; "50" ] @ worked);
  Alcotest.test_case "exports, tags and other names are unchanged" `Quick test_exports;
  Alcotest.test_case "a declared extern keeps the host's name" `Quick test_extern;
  run_text "userscript" (fun p s -> Codegen_userscript.codegen_userscript p s)
    small [ "15" ];
  run_text "JS text" Js_codegen.codegen_js small [ "15" ];
]
