(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 hyperpolymath *)

(** Cross-backend semantics of the Unicode / UTF-8 octet primitives
    (docs/UNICODE-STRINGS.adoc): [utf8_byte_length], [code_points],
    [string_from_code_points] and the stdlib/utf8.affine functions on top;
    and, since #831 (ADR-0029, owner ruling relayed 2026-12-07), the String
    index builtins, which count Unicode scalar values on every backend.

    Every backend is checked against the *specification* (RFC 3629 octet
    widths, Unicode scalar values), not against another backend, so two
    backends that agreed on a wrong answer would still fail. Each AffineScript
    program prints "<label>" / "FAIL <label>" lines (no [int_to_string]:
    the plain-JS backend has none), compiled and run through the real CLI:

      interp   affinescript eval
      bun-esm  affinescript compile --bun-esm, then `bun`
      js       affinescript compile x.js,     then `node`
      wasm     affinescript compile x.wasm,   then `bun run` (Bun's WASI)

    The interpreter always runs. A backend whose host runtime is not on PATH
    is skipped with a loud SKIP line (the coverage CI job has no Bun); the
    `build` CI job provisions both Bun and Node, so there it is enforced.
    No hand-written JS: the hosts run the compiler's own output. *)

let compiler =
  let candidates =
    (match Sys.getenv_opt "AFFINESCRIPT_COMPILER" with Some c -> [ c ] | None -> [])
    @ [ "../bin/main.exe"; "_build/default/bin/main.exe" ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p
  | None -> failwith "test_unicode_octets: cannot locate the affinescript binary"

let stdlib_dir =
  let candidates = [ "../stdlib"; "stdlib"; "../../stdlib" ] in
  match
    List.find_opt
      (fun d -> Sys.file_exists (Filename.concat d "utf8.affine"))
      candidates
  with
  | Some d -> if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d else d
  | None -> failwith "test_unicode_octets: cannot locate stdlib/utf8.affine"

let have cmd = Sys.command (cmd ^ " --version > /dev/null 2>&1") = 0

let workdir =
  let d = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "as-unicode-octets-%d" (Unix.getpid ())) in
  if not (Sys.file_exists d) then Unix.mkdir d 0o755;
  d

let write path s =
  let oc = open_out_bin path in
  output_string oc s; close_out oc

let read path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic; s

(* Run [cmd] (already quoted), returning (exit code, stdout, stderr). *)
let run cmd =
  let out = Filename.concat workdir "out.txt"
  and err = Filename.concat workdir "err.txt" in
  let code =
    Sys.command
      (Printf.sprintf "AFFINESCRIPT_STDLIB=%s %s > %s 2> %s"
         (Filename.quote stdlib_dir) cmd (Filename.quote out) (Filename.quote err))
  in
  (code, read out, read err)

type backend = Interp | Bun_esm | Js | Wasm

let backend_name = function
  | Interp -> "interp" | Bun_esm -> "bun-esm" | Js -> "js" | Wasm -> "wasm"

let host_available = function
  | Interp -> true
  | Bun_esm | Wasm -> have "bun"
  | Js -> have "node"

(* Compile and run [src] on [b]: Error for a compile failure, else the run's
   (exit code, stdout, stderr). *)
let exec b ~name src =
  let file = Filename.concat workdir (name ^ ".affine") in
  write file src;
  let q = Filename.quote in
  let compile out extra =
    let (c, _, e) = run (Printf.sprintf "%s compile %s -o %s%s" (q compiler) (q file) (q out) extra) in
    if c <> 0 then Error e else Ok ()
  in
  match b with
  | Interp -> Ok (run (Printf.sprintf "%s eval %s" (q compiler) (q file)))
  | Bun_esm ->
    let out = Filename.concat workdir (name ^ ".bun.js") in
    Result.map (fun () -> run ("bun " ^ q out)) (compile out " --bun-esm")
  | Js ->
    let out = Filename.concat workdir (name ^ ".js") in
    Result.map (fun () -> run ("node " ^ q out)) (compile out "")
  | Wasm ->
    let out = Filename.concat workdir (name ^ ".wasm") in
    Result.map (fun () -> run ("bun run " ^ q out)) (compile out "")

(* The printed lines. Every backend, the interpreter included (since #833),
   prints a String as its characters, so no line is unquoted here. *)
let lines s =
  String.split_on_char '\n' s
  |> List.map String.trim
  |> List.filter (fun l -> l <> "")

let skip b what =
  Printf.printf "SKIP [%s] %s: host runtime not on PATH\n%!" (backend_name b) what

(* ---- fixture programs ------------------------------------------------- *)

(* On success [check] prints the bare label and allocates nothing: core wasm
   starts its heap at a fixed 1024 below string literals laid out from 2048,
   so a program that allocates more than ~1 KiB overwrites its own literals
   (a pre-existing wasm bug, independent of these primitives; see
   docs/UNICODE-STRINGS.adoc, "Findings"). Keeping the success path
   allocation-free keeps this suite testing the primitives, not that bug. *)
let check_fn = {|fn check(label: String, ok: Bool) -> () {
  if ok { println(label); } else { println("FAIL " ++ label); }
}
|}

(* 332 x U+6F22 (3 octets) + U+00E9 (2 octets) = 998 octets: a maximal DEED
   line (deed.abnf v1.3.0). Built here so the fixture holds the literal. *)
let line_998 =
  let b = Buffer.create 1000 in
  for _ = 1 to 332 do Buffer.add_string b "漢" done;
  Buffer.add_string b "é";
  Buffer.contents b

(* Uses only the three primitives, indexing, ==, ++ and println, so it runs
   on all four backends. Expected values are from RFC 3629 / Unicode. *)
let core_program = check_fn ^ Printf.sprintf {|
pub fn main() -> () {
  check("octets_empty", utf8_byte_length("") == 0);
  check("octets_ascii", utf8_byte_length("a") == 1);
  check("octets_2byte", utf8_byte_length("é") == 2);
  check("octets_3byte", utf8_byte_length("漢") == 3);
  check("octets_4byte", utf8_byte_length("🦜") == 4);
  check("octets_mixed", utf8_byte_length("aé漢🦜") == 10);
  check("octets_998", utf8_byte_length("%s") == 998);
  let cps = code_points("aé漢🦜");
  check("cp_ascii", cps[0] == 97);
  check("cp_2byte", cps[1] == 233);
  check("cp_3byte", cps[2] == 28450);
  check("cp_4byte", cps[3] == 129436);
  check("roundtrip", string_from_code_points(cps) == "aé漢🦜");
  check("roundtrip_empty", string_from_code_points(code_points("")) == "");
  check("encode_astral", string_from_code_points([129436]) == "🦜");
  let edges = string_from_code_points([0, 127, 128, 2047, 2048, 65535, 65536, 1114111]);
  check("encode_edges_octets", utf8_byte_length(edges) == 20);
  let back = code_points(edges);
  check("decode_edges_0", back[0] == 0);
  check("decode_edges_127", back[1] == 127);
  check("decode_edges_128", back[2] == 128);
  check("decode_edges_2047", back[3] == 2047);
  check("decode_edges_2048", back[4] == 2048);
  check("decode_edges_65535", back[5] == 65535);
  check("decode_edges_65536", back[6] == 65536);
  check("decode_edges_max", back[7] == 1114111);
}
|} line_998

let core_labels =
  [ "octets_empty"; "octets_ascii"; "octets_2byte"; "octets_3byte";
    "octets_4byte"; "octets_mixed"; "octets_998"; "cp_ascii"; "cp_2byte";
    "cp_3byte"; "cp_4byte"; "roundtrip"; "roundtrip_empty"; "encode_astral";
    "encode_edges_octets"; "decode_edges_0"; "decode_edges_127";
    "decode_edges_128"; "decode_edges_2047"; "decode_edges_2048";
    "decode_edges_65535"; "decode_edges_65536"; "decode_edges_max" ]

(* #831 / ADR-0029 (owner ruling relayed 2026-12-07): a String index counts
   Unicode scalar values on every backend. Expected values are Unicode's: the
   scalars of "aé漢🦜" are U+0061, U+00E9, U+6F22, U+1F99C (1, 2, 3 and 4
   UTF-8 octets; 1, 1, 1 and 2 UTF-16 units). Before #831 these printed
   octets on interp/wasm and UTF-16 units on Bun-ESM, and plain JS refused
   them. Only builtins: runs on all four backends. *)
let index_program = check_fn ^ Printf.sprintf {|
pub fn main() -> () {
  let s = "aé漢🦜";
  check("len_empty", len("") == 0);
  check("len_ascii", len("a") == 1);
  check("len_2byte", len("é") == 1);
  check("len_3byte", len("漢") == 1);
  check("len_4byte", len("🦜") == 1);
  check("len_mixed", len(s) == 4);
  check("len_998_octets", len("%s") == 333);
  check("len_array_unchanged", len([1, 2, 3]) == 3);
  check("string_length_mixed", string_length(s) == 4);
  check("string_length_4byte", string_length("🦜") == 1);
  check("get_ascii", string_get(s, 0) == 'a');
  check("get_2byte", char_to_int(string_get(s, 1)) == 233);
  check("get_3byte", char_to_int(string_get(s, 2)) == 28450);
  check("get_4byte", char_to_int(string_get(s, 3)) == 129436);
  check("get_char_to_string", char_to_string(string_get(s, 3)) == "🦜");
  check("cca_0", string_char_code_at(s, 0) == 97);
  check("cca_1", string_char_code_at(s, 1) == 233);
  check("cca_2", string_char_code_at(s, 2) == 28450);
  check("cca_3", string_char_code_at(s, 3) == 129436);
  check("cca_past_end", string_char_code_at(s, 4) == -1);
  check("cca_negative", string_char_code_at(s, -1) == -1);
  check("sub_mid", string_sub(s, 1, 2) == "é漢");
  check("sub_astral", string_sub(s, 3, 1) == "🦜");
  check("sub_octets", utf8_byte_length(string_sub(s, 2, 2)) == 7);
  check("sub_clamped", string_sub(s, -3, 99) == "aé漢🦜");
  check("sub_negative_start", string_sub(s, -1, 2) == "aé");
  check("sub_start_past_end", string_sub(s, 9, 2) == "");
  check("sub_negative_length", string_sub(s, 1, -1) == "");
  check("slice_negative", slice(s, -2, 4) == "漢🦜");
  check("slice_empty", slice(s, 3, 1) == "");
  check("find_ascii", string_find("x🦜y", "y") == 2);
  check("find_astral", string_find(s, "🦜") == 3);
  check("find_absent", string_find(s, "z") == -1);
  check("find_empty", string_find(s, "") == 0);
  check("from_char_code_astral", string_from_char_code(129436) == "🦜");
  check("from_char_code_256", string_char_code_at(string_from_char_code(256), 0) == 256);
  check("int_to_char_2byte", char_to_string(int_to_char(233)) == "é");
  check("law_len_is_code_points", len(s) == len(code_points(s)));
  check("law_octets_separate", utf8_byte_length(s) == 10);
}
|} line_998

let index_labels =
  [ "len_empty"; "len_ascii"; "len_2byte"; "len_3byte"; "len_4byte";
    "len_mixed"; "len_998_octets"; "len_array_unchanged";
    "string_length_mixed"; "string_length_4byte"; "get_ascii"; "get_2byte";
    "get_3byte"; "get_4byte"; "get_char_to_string"; "cca_0"; "cca_1";
    "cca_2"; "cca_3"; "cca_past_end"; "cca_negative"; "sub_mid";
    "sub_astral"; "sub_octets"; "sub_clamped"; "sub_negative_start";
    "sub_start_past_end";
    "sub_negative_length"; "slice_negative"; "slice_empty"; "find_ascii";
    "find_astral"; "find_absent"; "find_empty"; "from_char_code_astral";
    "from_char_code_256"; "int_to_char_2byte"; "law_len_is_code_points";
    "law_octets_separate" ]

(* #831: a program's own `len` / `string_get` / `string_sub` (top level)
   still wins over the intrinsic on every backend. *)
let index_shadow_program = {|fn len(s: String) -> Int { 7 }
fn string_get(s: String, i: Int) -> Int { 8 }
fn string_sub(s: String, a: Int, b: Int) -> Int { 9 }
|} ^ check_fn ^ {|
pub fn main() -> () {
  check("shadow_len", len("🦜") == 7);
  check("shadow_string_get", string_get("🦜", 0) == 8);
  check("shadow_string_sub", string_sub("🦜", 0, 1) == 9);
}
|}

let index_shadow_labels =
  [ "shadow_len"; "shadow_string_get"; "shadow_string_sub" ]

(* The explicit byte API (#831) and the byte-oriented stdlib moved onto it:
   expected values are RFC 3629 octets and RFC 4648 base64 over UTF-8. *)
let bytes_program = {|use utf8::{utf8_encode, utf8_decode};
use encoding::{to_base64, from_base64, to_base64_bytes, from_base64_bytes};
use SafeHex::{encode_string};
|} ^ check_fn ^ {|
pub fn main() -> () {
  let b = utf8_encode("aé漢🦜");
  check("encode_count", len(b) == 10);
  check("encode_2byte", b[1] == 195 && b[2] == 169);
  check("encode_3byte", b[3] == 230 && b[4] == 188 && b[5] == 162);
  check("encode_4byte", b[6] == 240 && b[7] == 159 && b[8] == 166 && b[9] == 156);
  check("decode_roundtrip", utf8_decode(b) == "aé漢🦜");
  check("base64_ascii", to_base64("foobar") == "Zm9vYmFy");
  check("base64_2byte", to_base64("é") == "w6k=");
  check("base64_4byte", to_base64("🦜") == "8J+mnA==");
  check("base64_roundtrip", from_base64(to_base64("aé漢🦜")) == "aé漢🦜");
  check("base64_bytes", to_base64_bytes([0, 255, 128]) == "AP+A");
  let raw = from_base64_bytes("+/+/");
  check("base64_raw", raw[0] == 251 && raw[1] == 255 && raw[2] == 191);
  check("hex_text", encode_string("é🦜") == "c3a9f09fa69c");
}
|}

let bytes_labels =
  [ "encode_count"; "encode_2byte"; "encode_3byte"; "encode_4byte";
    "decode_roundtrip"; "base64_ascii"; "base64_2byte"; "base64_4byte";
    "base64_roundtrip"; "base64_bytes"; "base64_raw"; "hex_text" ]

(* utf8_decode is strict: an encoded surrogate, an overlong form and a
   truncated sequence fail loudly, as the primitives do. *)
let bytes_failing_programs =
  let dec bs = Printf.sprintf
      "use utf8::{utf8_decode};\npub fn main() -> () { println(utf8_decode(%s)); }" bs in
  [ ("utf8_decode_surrogate", [ Interp; Bun_esm ], dec "[237, 160, 128]");
    ("utf8_decode_overlong", [ Interp; Bun_esm ], dec "[192, 175]");
    ("utf8_decode_truncated", [ Interp; Bun_esm ], dec "[240, 159]");
    ("utf8_decode_stray", [ Interp; Bun_esm ], dec "[128]");
    ("utf8_decode_not_octet", [ Interp; Bun_esm ], dec "[256]");
    ("from_base64_not_utf8", [ Interp; Bun_esm ],
     "use encoding::{from_base64};\npub fn main() -> () { println(from_base64(\"/w==\")); }") ]

(* Inputs outside the contract: each must fail loudly (non-zero exit), never
   print a guessed answer.

   Ill-formed Strings. Since #831 `string_sub` counts code points and cannot
   cut a character, so the only way source text can hold ill-formed UTF-8 is
   a `\xHH` escape above 0x7F in a string literal, which the lexer stores as
   that raw octet. The octet backends (interp, wasm) keep those octets, so
   every String operation must reject them. The JS backends re-encode such a
   literal as scalars at compile time (docs/UNICODE-STRINGS.adoc, Findings),
   and no operation can now produce a lone surrogate (string_from_char_code,
   int_to_char and string_from_code_points all reject one), so the JS
   backends have no ill-formed String to test. *)
let octet_backends = [ Interp; Wasm ]
let all_backends = [ Interp; Bun_esm; Js; Wasm ]

(* [(label, ill-formed literal)]: a truncated 4-octet lead, a stray
   continuation, an overlong form, an encoded surrogate. *)
let ill_formed_literals =
  [ ("truncated", {|"\xF0"|}); ("stray_cont", {|"a\x80"|});
    ("overlong", {|"\xC0\xAF"|}); ("surrogate", {|"\xED\xA0\x80"|}) ]

(* Every operation that reads a String index or its octets, applied to [s]:
   an Int-valued expression (`string_get` through char_to_int). *)
let ill_formed_ops =
  [ ("len", "len(%s)"); ("string_length", "string_length(%s)");
    ("string_get", "char_to_int(string_get(%s, 0))");
    ("string_char_code_at", "string_char_code_at(%s, 0)");
    ("string_char_code_at_oob", "string_char_code_at(%s, 99)");
    ("string_sub", "len(code_points(string_sub(%s, 0, 1)))");
    ("slice", "utf8_byte_length(slice(%s, 0, 1))");
    ("string_find_hay", {|string_find(%s, "a")|});
    ("string_find_needle", {|string_find("abc", %s)|});
    ("utf8_byte_length", "utf8_byte_length(%s)");
    ("code_points", "len(code_points(%s))") ]

let failing_programs =
  let prog e = Printf.sprintf
      {|pub fn main() -> () { if %s > -1000 { println("computed"); } }|} e in
  (* #829's primitives and #831's scalar builders on non-scalars. *)
  [ ("encode_surrogate", all_backends,
     {|pub fn main() -> () { println(string_from_code_points([55296])); }|});
    ("encode_above_max", all_backends,
     {|pub fn main() -> () { println(string_from_code_points([1114112])); }|});
    ("encode_negative", all_backends,
     {|pub fn main() -> () { println(string_from_code_points([-1])); }|});
    ("from_char_code_surrogate", all_backends,
     {|pub fn main() -> () { println(string_from_char_code(55296)); }|});
    ("from_char_code_above_max", all_backends,
     {|pub fn main() -> () { println(string_from_char_code(1114112)); }|});
    ("from_char_code_negative", all_backends,
     {|pub fn main() -> () { println(string_from_char_code(-1)); }|});
    ("int_to_char_surrogate", all_backends,
     prog "char_to_int(int_to_char(57343))");
    (* string_get out of range: no Char to return. *)
    ("string_get_past_end", all_backends,
     prog {|char_to_int(string_get("aé漢🦜", 4))|});
    ("string_get_negative", all_backends,
     prog {|char_to_int(string_get("aé漢🦜", -1))|});
    ("string_get_empty", all_backends,
     prog {|char_to_int(string_get("", 0))|}) ]
  @ List.concat_map (fun (lit_label, lit) ->
      List.map (fun (op_label, op) ->
          (Printf.sprintf "ill_formed_%s_%s" lit_label op_label, octet_backends,
           prog (Printf.sprintf (Scanf.format_from_string op "%s") lit)))
        (if lit_label = "truncated" then ill_formed_ops
         else List.filter (fun (l, _) -> l = "len" || l = "string_sub") ill_formed_ops))
    ill_formed_literals

(* stdlib/utf8.affine, derived in AffineScript. Runs where a backend links a
   stdlib module and has array len/slice: interp and Bun-ESM. *)
let stdlib_program = {|use utf8::{utf8_width, code_point_count, code_point_slice};
|} ^ check_fn ^ {|
pub fn main() -> () {
  check("width_1", utf8_width(127) == 1);
  check("width_2", utf8_width(128) == 2);
  check("width_2_top", utf8_width(2047) == 2);
  check("width_3", utf8_width(2048) == 3);
  check("width_3_top", utf8_width(65535) == 3);
  check("width_4", utf8_width(65536) == 4);
  check("count", code_point_count("aé漢🦜") == 4);
  check("slice_mid", code_point_slice("aé漢🦜", 1, 3) == "é漢");
  check("slice_astral", code_point_slice("aé漢🦜", 3, 4) == "🦜");
  check("slice_clamped", code_point_slice("aé漢🦜", -5, 99) == "aé漢🦜");
  check("slice_empty", code_point_slice("aé漢🦜", 3, 1) == "");
}
|}

let stdlib_labels =
  [ "width_1"; "width_2"; "width_2_top"; "width_3"; "width_3_top"; "width_4";
    "count"; "slice_mid"; "slice_astral"; "slice_clamped"; "slice_empty" ]

(* code_points_within_octets recurses. The tree-walking interpreter could not
   run a self-recursive top-level fn until #833, so this used to run on
   Bun-ESM only; it now runs on the interpreter as well. *)
let fit_program = {|use utf8::{code_points_within_octets, code_point_slice};
|} ^ check_fn ^ Printf.sprintf {|
pub fn main() -> () {
  check("fit_exact", code_points_within_octets("aé漢🦜", 10) == 4);
  check("fit_before_astral", code_points_within_octets("aé漢🦜", 9) == 3);
  check("fit_never_splits", code_points_within_octets("aé漢🦜", 2) == 1);
  check("fit_zero", code_points_within_octets("aé漢🦜", 0) == 0);
  check("fit_998", code_points_within_octets("%s🦜", 998) == 333);
  check("fit_998_prefix", utf8_byte_length(code_point_slice("%s🦜", 0, 333)) == 998);
}
|} line_998 line_998

let fit_labels =
  [ "fit_exact"; "fit_before_astral"; "fit_never_splits"; "fit_zero";
    "fit_998"; "fit_998_prefix" ]

(* A program that defines its own function with an intrinsic's name must call
   its own function on every backend, as the interpreter and Bun-ESM always
   did: core wasm used to emit the intrinsic regardless (printing a heap
   pointer), and the plain-JS backend used to refuse the declaration. *)
let shadow_program = {|fn code_points(s: String) -> Int { 7 }
fn utf8_byte_length(s: String) -> Int { 8 }
fn string_from_code_points(cps: [Int]) -> String { "mine" }
|} ^ check_fn ^ {|
pub fn main() -> () {
  check("shadow_code_points", code_points("x") == 7);
  check("shadow_utf8_byte_length", utf8_byte_length("x") == 8);
  check("shadow_string_from_code_points", string_from_code_points([1]) == "mine");
}
|}

let shadow_labels =
  [ "shadow_code_points"; "shadow_utf8_byte_length";
    "shadow_string_from_code_points" ]


(* Array `++` and the stdlib byte path where plain JS can link it. Plain JS
   lowered `++` to JS `+`, which stringifies arrays; that was unreachable
   until #831 let `utf8_encode` / `to_base64` compile there, and then printed
   `AQkFAAEGCQ==` for `to_base64("é")`. *)
let concat_program = {|use utf8::{utf8_encode};
use encoding::{to_base64};
|} ^ check_fn ^ {|
pub fn main() -> () {
  let xs = [1, 2] ++ [3];
  check("array_concat_len", len(xs) == 3);
  check("array_concat_elem", xs[2] == 3);
  check("string_concat", "é" ++ "🦜" == "é🦜");
  check("utf8_encode_4byte", len(utf8_encode("🦜")) == 4);
  check("base64_2byte", to_base64("é") == "w6k=");
  check("base64_4byte", to_base64("🦜") == "8J+mnA==");
}
|}

let concat_labels =
  [ "array_concat_len"; "array_concat_elem"; "string_concat";
    "utf8_encode_4byte"; "base64_2byte"; "base64_4byte" ]

(* #831: `len` through a type parameter. The interpreter and Bun-ESM count
   scalars at run time (1 for U+1F99C); core wasm cannot tell a String from
   an array there, so it refuses at compile time by name instead of reading
   the octet length word (it printed 4 before this guard). *)
let generic_len_program = check_fn ^ {|
fn n<T>(x: T) -> Int { len(x) }
pub fn main() -> () { check("generic_len", n("🦜") == 1); }
|}

let generic_len_refused_on_wasm () =
  match exec Wasm ~name:"generic_len_wasm" generic_len_program with
  | Ok _ -> Alcotest.fail "[wasm] generic len compiled; expected a #831 refusal"
  | Error e ->
    Alcotest.(check bool) ("[wasm] refusal names #831: " ^ e) true
      (Test_int_div_js.contains ~needle:"#831" e)

(* The userscript target (`--target userscript`, a classic script run here
   under `node`) lowers only `len` of this family; since #831 it counts
   scalars too (it emitted `.length`, UTF-16 units). *)
let userscript_len () =
  if not (host_available Js) then skip Js "userscript len"
  else begin
    let src = Filename.concat workdir "us_len.affine"
    and out = Filename.concat workdir "us_len.user.js" in
    write src (check_fn ^ {|
pub fn main() -> () {
  check("us_len_mixed", len("aé漢🦜") == 4);
  check("us_len_4byte", len("🦜") == 1);
  check("us_len_array", len([1, 2, 3]) == 3);
}
|});
    let q = Filename.quote in
    let (c, _, e) = run (Printf.sprintf "%s compile %s -o %s --target userscript"
                           (q compiler) (q src) (q out)) in
    if c <> 0 then Alcotest.failf "userscript compile failed:\n%s" e;
    let (code, o, err) = run ("node " ^ q out) in
    Alcotest.(check (list string)) ("[userscript] len (stderr: " ^ String.trim err ^ ")")
      [ "us_len_mixed"; "us_len_4byte"; "us_len_array" ] (lines o);
    Alcotest.(check int) "[userscript] exit code" 0 code
  end

(* ---- assertions -------------------------------------------------------- *)

let expect_all_ok b ~name src labels () =
  if not (host_available b) then skip b name
  else
    match exec b ~name:(name ^ "_" ^ backend_name b) src with
    | Error e ->
      Alcotest.failf "[%s] %s failed to compile:\n%s" (backend_name b) name e
    | Ok (code, out, err) ->
      let expected = labels in
      Alcotest.(check (list string))
        (Printf.sprintf "[%s] %s (exit %d, stderr: %s)" (backend_name b) name code
           (String.trim err))
        expected (lines out);
      Alcotest.(check int) (Printf.sprintf "[%s] %s exit code" (backend_name b) name) 0 code

let expect_loud_failure b ~name src () =
  if not (host_available b) then skip b name
  else
    match exec b ~name:(name ^ "_" ^ backend_name b) src with
    | Error e ->
      Alcotest.failf "[%s] %s should compile and then fail at run time, but did not compile:\n%s"
        (backend_name b) name e
    | Ok (code, out, _err) ->
      if code = 0 then
        Alcotest.failf "[%s] %s: ill-formed input was accepted (exit 0, stdout %S)"
          (backend_name b) name out;
      Alcotest.(check (list string))
        (Printf.sprintf "[%s] %s printed nothing" (backend_name b) name) [] (lines out)

let tests =
  let per b name src labels =
    Alcotest.test_case (Printf.sprintf "%s on %s" name (backend_name b)) `Quick
      (expect_all_ok b ~name src labels)
  in
  List.map (fun b -> per b "core primitives" core_program core_labels)
    [ Interp; Bun_esm; Js; Wasm ]
  @ List.concat_map (fun (name, bs, src) ->
      List.map (fun b ->
        Alcotest.test_case (Printf.sprintf "%s fails loudly on %s" name (backend_name b))
          `Quick (expect_loud_failure b ~name src)) bs)
    failing_programs
  @ List.map (fun b -> per b "code-point indices (#831)" index_program index_labels)
      all_backends
  @ List.map (fun b -> per b "user index fns shadow the intrinsics (#831)"
                  index_shadow_program index_shadow_labels) all_backends
  @ List.map (fun b -> per b "array ++ and stdlib base64 (#831)"
                  concat_program concat_labels) [ Interp; Bun_esm; Js ]
  @ List.map (fun b -> per b "generic len counts scalars (#831)"
                  generic_len_program [ "generic_len" ]) [ Interp; Bun_esm ]
  @ [ Alcotest.test_case "generic len is refused on wasm (#831)" `Quick
        generic_len_refused_on_wasm ]
  @ [ Alcotest.test_case "userscript len counts scalars (#831)" `Quick userscript_len ]
  @ List.map (fun b -> per b "explicit byte API and byte stdlib (#831)"
                  bytes_program bytes_labels) [ Interp; Bun_esm ]
  @ List.concat_map (fun (name, bs, src) ->
      List.map (fun b ->
        Alcotest.test_case (Printf.sprintf "%s fails loudly on %s" name (backend_name b))
          `Quick (expect_loud_failure b ~name src)) bs)
    bytes_failing_programs
  @ List.map (fun b -> per b "stdlib utf8" stdlib_program stdlib_labels) [ Interp; Bun_esm; Js ]
  @ List.map (fun b -> per b "stdlib utf8 fit" fit_program fit_labels) [ Interp; Bun_esm; Js ]
  @ List.map (fun b -> per b "user definitions shadow the intrinsics" shadow_program shadow_labels)
      [ Interp; Bun_esm; Js; Wasm ]
