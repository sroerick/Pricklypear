(** The four smokes of habitat-book/document-subtypes, as unit tests.

    Notes and Borge are typed document subtypes of ONE read model with
    distinct authorities: both render the shared title/prose/children view
    without dropping Borge status or provenance, and no write path can cross
    the subtype boundary. Every refusal is asserted to have written NOTHING
    (no claim version, no projection version, no Git write, no card pin),
    which is the whole point of the contract. *)

open Pricklypear_image_lib.Document_subtype

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n" name
  end

let expect_ok name = function
  | Ok v -> v
  | Error (e, _) ->
      incr failures;
      Printf.eprintf "FAIL %s: unexpected refusal %s\n" name (error_text e);
      assert false

(* A refusal must name an error and account for zero writes. *)
let expect_refusal name (result : (t * effects, write_error * effects) result) =
  match result with
  | Ok _ ->
      incr failures;
      Printf.eprintf "FAIL %s: write accepted, expected a refusal\n" name
  | Error (_, eff) ->
      check (name ^ " writes nothing") (effects_are_zero eff)

let provenance = { path = "borge/habitat-book.borg"; commit = "975a25" }

let borge_meta ?(spec_version = 7) () =
  {
    claim = "c-3680603";
    spec_version;
    project = "pricklypear";
    status = "implemented";
    provenance;
  }

let note ?(revision = 3) () =
  {
    id = "note-1";
    revision;
    title = "Garden welcome";
    prose = "A note the gardener owns.";
    children =
      [ {
          id = "note-1.1";
          revision = 1;
          title = "Child";
          prose = "nested prose";
          children = [];
          source = "personal/welcome";
          kind = Note;
          borge = None;
        } ];
    source = "system/main/notes/welcome";
    kind = Note;
    borge = None;
  }

let borge ?(spec_version = 7) () : t =
  {
    id = "card-3680603";
    revision = 2;
    title = "document-subtypes";
    prose = "notes and Borge as typed subtypes of one document family";
    children = [];
    source = "borge/habitat-book.borg";
    kind = Borge;
    borge = Some (borge_meta ~spec_version ());
  }

(* A parse that accepts: the document reparsed by borge, unchanged. *)
let parse_ok (t : t) = Ok t

(* A parse that fails: raw text borge could not read. *)
let parse_bad _ = Error "unexpected ')' at line 12"

let () =
  (* (1) both render the shared view without dropping status or provenance. *)
  let bv = view (borge ()) in
  check "borge view title" (bv.title = "document-subtypes");
  check "borge view prose"
    (bv.prose = "notes and Borge as typed subtypes of one document family");
  check "borge view status kept" (bv.status = Some "implemented");
  check "borge view provenance kept" (bv.provenance = Some provenance);

  let nv = view (note ()) in
  check "note view title" (nv.title = "Garden welcome");
  check "note view prose" (nv.prose = "A note the gardener owns.");
  check "note view children" (List.length nv.children = 1);
  check "note view has no borge status" (nv.status = None);
  check "note view has no borge provenance" (nv.provenance = None);
  (* the shared reader: same shape, distinct authorities. *)
  check "shared children shape" (List.length nv.children = List.length bv.children + 1);

  (* (2) the generic notes save path refuses BorgeDocument, and the refusal
     creates no claim and no projection version. *)
  expect_refusal "notes save refuses BorgeDocument" (save_note ~expected_revision:2 (borge ()));
  (match save_note ~expected_revision:2 (borge ()) with
  | Error (Wrong_subtype Borge, eff) -> check "refusal accounts zero" (effects_are_zero eff)
  | Error (e, _) -> check ("wrong refusal " ^ error_text e) false
  | Ok _ -> ());
  (* the same path still saves a NoteDocument. *)
  let saved = expect_ok "notes save accepts NoteDocument" (save_note ~expected_revision:3 (note ())) in
  check "note save bumps revision" ((fst saved).revision = 4);

  (* (3) a Borge edit that fails parse writes no claim version and moves no
     card pin. *)
  expect_refusal "borge edit refuses a parse failure"
    (edit_borge ~expected_spec_version:7 ~parse:parse_bad (borge ()));
  (match edit_borge ~expected_spec_version:6 ~parse:parse_bad (borge ()) with
  | Error (Stale_version _, _) -> check "version is checked before parse" true
  | _ -> check "version is checked before parse" false);

  (* (4) a stale expected spec_version is refused cleanly: no Git, claim, or
     projection divergence. *)
  expect_refusal "stale spec_version refused"
    (edit_borge ~expected_spec_version:6 ~parse:parse_ok (borge ()));
  (match edit_borge ~expected_spec_version:6 ~parse:parse_ok (borge ~spec_version:8 ()) with
  | Error (Stale_version { expected = 6; actual = 8 }, eff) ->
      check "stale refusal names both versions" (effects_are_zero eff)
  | Error (e, _) -> check ("wrong refusal " ^ error_text e) false
  | Ok _ -> check "stale edit accepted" false);

  (* the accepted edit is the only one that writes, and it moves no pin. *)
  let (_, eff) =
    expect_ok "accepted borge edit" (edit_borge ~expected_spec_version:7 ~parse:parse_ok (borge ()))
  in
  check "accepted edit writes one claim" (eff.claims = 1);
  check "accepted edit writes one projection version" (eff.projection_versions = 1);
  check "accepted edit moves no card pin" (eff.card_pins = 0);

  if !failures > 0 then exit 1
