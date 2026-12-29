(* SPDX-License-Identifier: MPL-2.0 *)
(* SPDX-FileCopyrightText: 2026 hyperpolymath *)

(* Float literals in emitted source read back as the same double
   (lib/float_lit.ml). string_of_float kept 12 digits, so 2^53 - 1 was
   emitted as 9.00719925474e+15. *)

open Affinescript

let reads_back f =
  let s = Float_lit.to_source f in
  if float_of_string s <> f then Alcotest.failf "%h printed as %s" f s;
  if not (String.exists (fun c -> c = '.' || c = 'e') s) then
    Alcotest.failf "%s does not read as a float" s

let test_vectors () =
  List.iter reads_back
    [ 0.0; -0.0; 1.0; 0.1; 0.5; 2.5; 1e21; 1e-7; 5e-324; 2.2250738585072014e-308;
      max_float; -.max_float; 9007199254740991.0; 9007199254740993.0;
      0.1234567890123; 123456.7890123456; 333333333.33333329 ];
  Alcotest.(check string) "2^53 - 1" "9007199254740991.0"
    (Float_lit.to_source 9007199254740991.0);
  Alcotest.(check string) "shortest" "0.1" (Float_lit.to_source 0.1)

(* Every finite double, sampled from random bit patterns. *)
let test_random () =
  Random.init 931;
  for _ = 1 to 20000 do
    let bits = Int64.logor (Int64.shift_left (Int64.of_int (Random.bits ())) 34)
        (Int64.logor (Int64.shift_left (Int64.of_int (Random.bits ())) 4)
           (Int64.of_int (Random.int 16))) in
    let f = Int64.float_of_bits bits in
    if Float.is_finite f then reads_back f
  done

let tests =
  [ Alcotest.test_case "the vectors read back exactly" `Quick test_vectors;
    Alcotest.test_case "20000 random doubles read back exactly" `Quick test_random ]
