(* No SPDX header: licence and SPDX lines are owner-only (no automated
   licence edits). The owner adds the standard header when signing. *)

(** The extern [ref]-parameter contract: ASSUMED, not checked.

    Owner ruling (2026-12-07): an extern's [ref] parameter is read-only by
    contract. An extern that writes takes [own] (or [mut], after v1). An
    extern has no body, so the compiler cannot check that the host keeps the
    contract; it is listed in the trusted base of [docs/SOUNDNESS.adoc].

    Source: the CNO experiment (draft #884, probe p03,
    [formal/agda/CNO-SHARED-READ-EXPERIMENT.adoc]): AffineScript accepts
    [extern fn region_write(ref r: Region, v: Int)] called from a [ref]
    callee, and nothing stops the host writing [r].

    What this suite pins, so the assumption cannot widen silently:
    - [test_extern_ref_contract_assumed]: p03 passes the whole frontend
      (parse, resolve, typecheck, borrow, quantity). The contract is relied on,
      not checked. The day a check lands, this test fails and the ledger row
      moves from [assumed].
    - [test_extern_ref_inventory]: every [extern fn] in [stdlib/] and
      [examples/] that declares a [ref] or [mut] parameter is on a reviewed
      list (empty today). A new one fails until someone adds it to the list,
      having checked its host implementation does not write through [ref].
    - Controls: [own] and by-value extern parameters are unaffected, and the
      inventory scan reads a real corpus. *)

open Affinescript

(* Run parse -> resolve -> typecheck -> borrow -> quantity, as [check] does. *)
let frontend ~file src : (unit, string) result =
  match Parse_driver.parse_string ~file src with
  | exception Parse_driver.Parse_error (m, _) -> Error ("parse: " ^ m)
  | prog ->
    let loader = Module_loader.create (Module_loader.default_config ()) in
    match Resolve.resolve_program_with_loader prog loader with
    | Error (e, _) -> Error ("resolve: " ^ Resolve.show_resolve_error e)
    | Ok (ctx, _) ->
      match Typecheck.check_program ctx.symbols prog with
      | Error e -> Error ("typecheck: " ^ Typecheck.format_type_error e)
      | Ok _ ->
        match Borrow.check_program ctx.symbols prog with
        | Error e -> Error ("borrow: " ^ Borrow.format_borrow_error e)
        | Ok () ->
          match Quantity.check_program_quantities prog with
          | Error _ -> Error "quantity"
          | Ok () -> Ok ()

(* p03, from the CNO experiment: a host writer behind a `ref` parameter. *)
let p03 = {|module P03;
extern type Region;
extern fn region_new(v: Int) -> Region;
extern fn region_write(ref r: Region, v: Int) -> ();
extern fn region_read(ref r: Region) -> Int;
fn touch(ref r: Region) -> Int { region_write(r, 99); region_read(r) }
pub fn main() -> Int { let r = region_new(1); let a = touch(r); a + region_read(r) }
|}

let test_extern_ref_contract_assumed () =
  match frontend ~file:"p03.affine" p03 with
  | Ok () -> ()
  | Error m ->
    Alcotest.failf
      "p03 is no longer accepted (%s). If a check for the extern `ref` \
       contract has landed, move the docs/SOUNDNESS.adoc row off `assumed` \
       and update this pin; do not just delete it." m

let test_extern_own_param_accepted () =
  match frontend ~file:"own.affine"
          {|module O;
extern type Region;
extern fn region_new(v: Int) -> Region;
extern fn region_free(own r: Region) -> ();
pub fn main() -> () { let r = region_new(1); region_free(r) }
|} with
  | Ok () -> ()
  | Error m -> Alcotest.failf "an `own` extern parameter is refused: %s" m

(* ---- inventory ------------------------------------------------------- *)

(* Externs reviewed against the contract: "path:extern:param". A host that
   writes through one of these is a soundness bug in that host, not in the
   checker. Empty on 2026-12-07: no extern in stdlib/ or examples/ declares
   a `ref` or `mut` parameter. *)
let reviewed : string list = []

let find_dir names =
  List.find_opt (fun d -> Sys.file_exists d && Sys.is_directory d) names

let rec affine_files dir =
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.concat_map (fun f ->
      let p = Filename.concat dir f in
      if Sys.is_directory p then affine_files p
      else if Filename.check_suffix f ".affine" then [ p ]
      else [])

let moded (p : Ast.param) =
  match p.p_ownership, p.p_ty with
  | Some (Ast.Ref | Ast.Mut), _ -> true
  | _, (Ast.TyRef _ | Ast.TyMut _) -> true
  | _ -> false

let externs_with_ref_params (prog : Ast.program) : (string * string) list =
  let of_params name ps =
    List.filter_map (fun p -> if moded p then Some (name, p.Ast.p_name.name) else None) ps in
  List.concat_map (function
      | Ast.TopExternFn { ef_name; ef_params; _ } -> of_params ef_name.name ef_params
      | Ast.TopFn ({ fd_body = Ast.FnExtern; _ } as fd) ->
        of_params fd.fd_name.name fd.fd_params
      | _ -> []) prog.prog_decls

let inventory () =
  let roots =
    List.filter_map find_dir
      [ [ "../stdlib"; "stdlib" ]; [ "../examples"; "examples" ] ] in
  if List.length roots <> 2 then failwith "cannot locate stdlib/ and examples/";
  let parsed = ref 0 in
  let found =
    List.concat_map (fun root ->
        List.concat_map (fun f ->
            match Parse_driver.parse_file f with
            | exception _ -> []   (* face files and must-fail fixtures *)
            | prog ->
              incr parsed;
              List.map (fun (e, p) -> Printf.sprintf "%s:%s:%s" f e p)
                (externs_with_ref_params prog)) (affine_files root)) roots
  in
  (!parsed, found)

(* Strip the "../" a dune sandbox adds, so the list reads as repo paths. *)
let normalise s =
  if String.length s > 3 && String.sub s 0 3 = "../" then String.sub s 3 (String.length s - 3)
  else s

let test_extern_ref_inventory () =
  let (parsed, found) = inventory () in
  if parsed < 50 then
    Alcotest.failf "the inventory scanned only %d files; the scan is not reading the corpus" parsed;
  let unreviewed = List.filter (fun x -> not (List.mem (normalise x) reviewed)) found in
  if unreviewed <> [] then
    Alcotest.failf
      "extern `ref`/`mut` parameter(s) not reviewed against the read-only \
       contract (docs/SOUNDNESS.adoc, trusted base): %s. Check that the host \
       never writes through the parameter (or change it to `own`), then add \
       it to [reviewed] in test/test_extern_ref_contract.ml."
      (String.concat ", " (List.map normalise unreviewed))

(* The detector sees both spellings, so the inventory cannot be dodged by
   writing `r: ref T` instead of `ref r: T`. *)
let test_extern_ref_detector () =
  let prog = Parse_driver.parse_string ~file:"d.affine"
      {|extern type R;
extern fn a(ref r: R) -> ();
extern fn b(r: ref R) -> ();
extern fn c(r: mut R) -> ();
extern fn d(own r: R) -> ();
extern fn e(r: R) -> ();
|} in
  let got = List.map (fun (e, p) -> e ^ "." ^ p) (externs_with_ref_params prog) in
  Alcotest.(check (list string)) "ref/mut extern params" [ "a.r"; "b.r"; "c.r" ] got

let tests = [
  Alcotest.test_case "p03: extern writer behind ref is accepted (contract ASSUMED)" `Quick
    test_extern_ref_contract_assumed;
  Alcotest.test_case "own extern parameter accepted" `Quick test_extern_own_param_accepted;
  Alcotest.test_case "detector sees ref/mut in both spellings" `Quick test_extern_ref_detector;
  Alcotest.test_case "every extern ref/mut parameter is reviewed" `Quick test_extern_ref_inventory;
]
