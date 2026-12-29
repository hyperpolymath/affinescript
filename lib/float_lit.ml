(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 hyperpolymath *)

(** Float literals in emitted source text.

    OCaml's [string_of_float] keeps 12 significant digits, so a literal
    with more ([9007199254740991.0], [0.1234567890123]) came out as a
    different number on every text backend that used it. [to_source]
    prints the shortest decimal that reads back as the same double, and
    keeps a [.] or an exponent so it still reads as a float. *)

let to_source (f : float) : string =
  let rec shortest p =
    let s = Printf.sprintf "%.*g" p f in
    if p >= 17 || float_of_string s = f then s else shortest (p + 1)
  in
  let s = shortest 1 in
  if String.exists (fun c -> c = '.' || c = 'e' || c = 'n' || c = 'i') s
  then s
  else s ^ ".0"
