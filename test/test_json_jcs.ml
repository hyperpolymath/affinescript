(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath) *)

(** stdlib json on the interpreter, against {!Jcs}.

    [stdlib/json.affine] builds only I-JSON values and writes them as JCS
    (RFC 8785). Here seeded random documents are written twice: once by
    {!Jcs.to_string} (the compiler's own canonicaliser, pinned by
    [test/test_jcs.ml] to node's output) and once by an AffineScript
    program that builds the same value with the json encoders and runs on
    the interpreter. The two share no code, so equal bytes are a
    differential check of the AffineScript writer: key order by UTF-16 code
    units, string escaping and ECMAScript number spelling. The Bun backend
    is checked the same way by [tests/codegen-bun/json_jcs.harness.mjs].

    The rejecting encoders are checked too: no value is built for NaN, an
    infinity, an Int outside +/-(2^53 - 1) or a duplicate key. *)

open Affinescript

(* ---------- AffineScript source for a value ---------- *)

(** An AffineScript string literal holding [s] (UTF-8). Non-ASCII bytes
    are written as they are; the lexer reads UTF-8 source. *)
let lit (s : string) : string =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
        Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(** A float literal: the lexer wants a `.` before any exponent. *)
let float_lit (f : float) : string =
  let s = Printf.sprintf "%.17g" f in
  let s = if s = "-0" then "-0.0" else s in
  if String.contains s '.' then s
  else
    match String.index_opt s 'e' with
    | Some i -> String.sub s 0 i ^ ".0" ^ String.sub s i (String.length s - i)
    | None -> s ^ ".0"

let rec expr_of (v : Yojson.Basic.t) : string =
  match v with
  | `Null -> "encode_null()"
  | `Bool b -> Printf.sprintf "encode_bool(%b)" b
  | `Int n -> Printf.sprintf "i(%d)" n
  | `Float f -> Printf.sprintf "f(%s)" (float_lit f)
  | `String s -> Printf.sprintf "s(%s)" (lit s)
  | `List xs -> "encode_array([" ^ String.concat ", " (List.map expr_of xs) ^ "])"
  | `Assoc ms ->
    "o(["
    ^ String.concat ", "
        (List.map (fun (k, x) -> Printf.sprintf "(%s, %s)" (lit k) (expr_of x)) ms)
    ^ "])"

(* Each helper turns an error into a string value no generated document
   holds (generated strings have no `!`), so a wrongly rejected value
   shows up as a byte difference, never as a silent pass. *)
let prelude =
  "use prelude::{ Option, Some, None, Result, Ok, Err };\n\
   use json::{ Json, JsonError, stringify, error_message, encode_null, encode_bool,\n\
  \            encode_int, encode_float, encode_string, encode_array, encode_object, decode_object };\n\
   fn un(r: Result<Json, JsonError>) -> Json {\n\
  \  match r { Ok(j) => j, Err(e) => match encode_string(\"!\" ++ error_message(e)) { Ok(j) => j, Err(_e) => encode_null() } }\n\
   }\n\
   fn i(n: Int) -> Json { un(encode_int(n)) }\n\
   fn f(x: Float) -> Json { un(encode_float(x)) }\n\
   fn s(t: String) -> Json { un(encode_string(t)) }\n\
   fn o(ms: [(String, Json)]) -> Json { un(encode_object(ms)) }\n\
   fn err(r: Result<Json, JsonError>) -> String {\n\
  \  match r { Ok(j) => stringify(j), Err(e) => \"!\" ++ error_message(e) }\n\
   }\n"

(* ---------- random documents ---------- *)

let palette =
  [| "a"; "Z"; "0"; " "; "\""; "\\"; "/"; "\n"; "\t"; "\r"; "\001"; "\031";
     "\127"; "\194\128"; "\195\169"; "\226\128\168"; "\237\159\191";
     "\238\128\128"; "\239\191\189"; "\240\159\152\128"; "\240\144\128\128";
     "\244\143\191\189"; "\226\130\172"; "\239\172\179" |]

let rand_string () =
  String.concat "" (List.init (Random.int 6) (fun _ -> palette.(Random.int (Array.length palette))))

let rand_float () =
  match Random.int 4 with
  | 0 -> float_of_int (Random.int 2000 - 1000) +. 0.5
  | 1 -> (Random.float 1.0 -. 0.5) *. (10. ** float_of_int (Random.int 40 - 20))
  | 2 -> [| 0.; -0.; 1e21; 1e20; 1e-7; 1e-6; 5e-324; max_float; 0.1; -2.5 |].(Random.int 10)
  | _ -> Random.float 1e30

let rec rand_value depth : Yojson.Basic.t =
  match Random.int (if depth > 3 then 4 else 6) with
  | 0 -> [| `Null; `Bool true; `Bool false |].(Random.int 3)
  | 1 ->
    if Random.bool () then `Int (Random.int 2_000_000 - 1_000_000)
    else `Float (rand_float ())
  | 2 | 3 -> `String (rand_string ())
  | 4 -> `List (List.init (Random.int 4) (fun _ -> rand_value (depth + 1)))
  | _ ->
    (* distinct keys: duplicates are a rejection, checked separately *)
    let keys = List.sort_uniq compare (List.init (Random.int 5) (fun _ -> rand_string ())) in
    `Assoc (List.map (fun k -> (k, rand_value (depth + 1))) keys)

(* ---------- running the program ---------- *)

let run_strings (src : string) (names : string list) : (string * string) list =
  let prog = Parse_driver.parse_string ~file:"<test_json_jcs>" src in
  let loader = Module_loader.create (Module_loader.default_config ()) in
  let rc, tc =
    match Resolve.resolve_program_with_loader prog loader with
    | Ok x -> x
    | Error (e, _) -> Alcotest.failf "resolve: %s" (Resolve.show_resolve_error e)
  in
  (match Typecheck.check_program ~import_types:tc.Typecheck.name_types rc.symbols prog with
   | Ok _ -> ()
   | Error e -> Alcotest.failf "typecheck: %s" (Typecheck.format_type_error e));
  match Interp.eval_program (Module_loader.flatten_imports loader prog) with
  | Error e -> Alcotest.failf "eval: %s" (Value.show_eval_error e)
  | Ok env ->
    List.map
      (fun n ->
        match Value.lookup_env n env with
        | Error _ -> Alcotest.failf "%s not found" n
        | Ok fn -> (
          match Interp.apply_function fn [] with
          | Ok (Value.VString s) -> (n, s)
          | Ok _ -> Alcotest.failf "%s did not return a String" n
          | Error e -> Alcotest.failf "%s: %s" n (Value.show_eval_error e)))
      names

let test_random () =
  Random.init 929;
  let values = List.init 300 (fun _ -> rand_value 0) in
  let fns =
    List.mapi
      (fun k v -> Printf.sprintf "pub fn c%d() -> String { stringify(%s) }\n" k (expr_of v))
      values
  in
  let got = run_strings (prelude ^ String.concat "" fns) (List.mapi (fun k _ -> Printf.sprintf "c%d" k) values) in
  List.iteri
    (fun k v ->
      let want = Jcs.to_string_exn v in
      Alcotest.(check string) (Printf.sprintf "random #%d" k) want (List.assoc (Printf.sprintf "c%d" k) got))
    values

let test_rejections () =
  let cases =
    [ ("nan", "err(encode_float(0.0 / 0.0))", "!NaN and Infinity have no JSON form");
      ("inf", "err(encode_float(1.0 / 0.0))", "!NaN and Infinity have no JSON form");
      ("big", "err(encode_int(9007199254740992))",
       "!integer 9007199254740992 is outside +/-(2^53 - 1)");
      ("small", "err(encode_int(-9007199254740992))",
       "!integer -9007199254740992 is outside +/-(2^53 - 1)");
      ("max", "err(encode_int(9007199254740991))", "9007199254740991");
      ("dup", "err(encode_object([(\"k\", encode_null()), (\"j\", encode_null()), (\"k\", encode_null())]))",
       "!duplicate object key \"k\"");
      ("sorted", "err(encode_object([(\"b\", encode_null()), (\"a\", encode_null())]))",
       "{\"a\":null,\"b\":null}");
      ("nonchar_ffff", "err(encode_string(\"a\\xEF\\xBF\\xBF\"))",
       "!text holds the Unicode noncharacter at code point 65535");
      ("nonchar_fdd0", "err(encode_string(\"\\xEF\\xB7\\x90\"))",
       "!text holds the Unicode noncharacter at code point 64976");
      ("nonchar_10ffff_key", "err(encode_object([(\"\\xF4\\x8F\\xBF\\xBF\", encode_null())]))",
       "!text holds the Unicode noncharacter at code point 1114111");
      ("neighbour_fffd", "err(encode_string(\"\\xEF\\xBF\\xBD\"))", "\"\239\191\189\"");
      ("mutate_input",
       "{ let mut ms = [(\"a\", encode_null())]; match encode_object(ms) { Ok(j) => { ms[0] = (\"a\", encode_array([])); stringify(j) }, Err(e) => \"!\" } }",
       "{\"a\":null}");
      ("mutate_decoded",
       "match encode_object([(\"a\", encode_null()), (\"b\", encode_null())]) { Ok(j) => match decode_object(j) { Some(fs) => { let mut ms = fs; ms[1] = ms[0]; stringify(j) }, None => \"?\" }, Err(e) => \"!\" }",
       "{\"a\":null,\"b\":null}") ]
  in
  let fns = List.map (fun (n, e, _) -> Printf.sprintf "pub fn %s() -> String { %s }\n" n e) cases in
  let got = run_strings (prelude ^ String.concat "" fns) (List.map (fun (n, _, _) -> n) cases) in
  List.iter (fun (n, _, want) -> Alcotest.(check string) n want (List.assoc n got)) cases

(* The constructors are sealed: a client cannot build a Json that skipped
   the checks (an unsorted object, NaN), so it cannot name them. *)
let test_sealed () =
  let src =
    "use prelude::{ Option, Some, None };\n\
     use json::{ Json, JFloat, stringify };\n\
     pub fn main() -> String { stringify(JFloat(0.0 / 0.0)) }\n"
  in
  let prog = Parse_driver.parse_string ~file:"<test_json_jcs>" src in
  let loader = Module_loader.create (Module_loader.default_config ()) in
  match Resolve.resolve_program_with_loader prog loader with
  | Error _ -> ()
  | Ok (rc, tc) -> (
    match Typecheck.check_program ~import_types:tc.Typecheck.name_types rc.symbols prog with
    | Error _ -> ()
    | Ok _ -> Alcotest.fail "a client built a Json with a sealed constructor")

let tests =
  [ Alcotest.test_case "300 random documents match Jcs byte for byte" `Quick test_random;
    Alcotest.test_case "the encoders reject what I-JSON forbids" `Quick test_rejections;
    Alcotest.test_case "the Json constructors are sealed" `Quick test_sealed ]
