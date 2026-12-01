(** Regression pins for bumpers#chapter-boundaries (borge/bumpers.borg).

    The chapter names its explicit NON-homes so drift has a file to point at,
    and its declared verification is "borge drift after any bumpers make:
    lisp-interpreter define semantics sections untouched".  An OCaml test
    cannot run borge drift, so it holds the two things that CAN rot silently:

      (a) the non-home sentences still exist — the notices WIRE FIELD stays
          prim-seam's shared-codec section, eval semantics stay
          lisp-interpreter's, route legality stays image.borg's, the ui
          catalog / defpage scaffolding stays with the habitat note
          (ai-authoring / product-experience), and tree-time stays the record
          layer beneath staleness notices;
      (b) the contract the boundary protects still reads the same — notices
          travel OUT OF BAND and define's RETURN VALUE NEVER CHANGES, while
          lisp-interpreter still freezes define's meaning in its core-freeze
          surface.  A bumpers make that edits define's return contract must
          redden this test rather than drift silently.

    The files are dune deps of this test, so a sandbox run reads the dep
    copies; a plain tree run reads the same paths from the corpus root. *)

let has_dir dir rel = Sys.file_exists (Filename.concat dir rel)

(* Run from a build/test dir (deps copied as ../borge/... relative to the dune
   root), from pp/ (deps as ../borge/...) or from an ancestor of the tree.  The
   root is returned, not a prefix, so the read never depends on the cwd. *)
let rec find_root dir =
  if has_dir dir "borge/bumpers.borg" then dir
  else if has_dir dir "pp/borge/bumpers.borg" then Filename.concat dir "pp"
  else
    let up = Filename.dirname dir in
    if up = dir then failwith "pp_bumpers_pins: no borge corpus root"
    else find_root up

let root = find_root (Sys.getcwd ())

let read rel =
  let path = Filename.concat root rel in
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let contains ~needle hay =
  let n = String.length needle in
  let h = String.length hay in
  let rec go i = i + n <= h && (String.equal (String.sub hay i n) needle || go (i + 1)) in
  n = 0 || go 0

let failures = ref 0

let check name hay needle =
  if not (contains ~needle hay) then begin
    incr failures;
    Printf.eprintf "FAIL %s: missing %S\n" name needle
  end

let () =
  let bumpers = read "borge/bumpers.borg" in
  (* the section exists, is the boundary stanza, and declares itself held. *)
  check "bumpers.borg" bumpers "(section chapter-boundaries";
  (* (a) the non-homes: a dropped line is a dropped boundary, not a tidy-up. *)
  check "bumpers.borg" bumpers
    "the notices WIRE FIELD is owned by prim-seam's shared-codec section";
  check "bumpers.borg" bumpers
    "Eval semantics are in lisp-interpreter and this chapter must not change them";
  check "bumpers.borg" bumpers
    "edits define's return contract is a chapter-boundary bug";
  check "bumpers.borg" bumpers
    "Route legality stays in image.borg; this chapter owns only what the advisory NOTICE says";
  check "bumpers.borg" bumpers
    "stays where the habitat note says (ai-authoring / product-experience)";
  check "bumpers.borg" bumpers
    "Tree-time (borge/tree-time.borg) is the record layer beneath staleness notices";
  (* the declared verification text itself may not be quietly weakened. *)
  check "bumpers.borg" bumpers
    {|(test "borge drift after any bumpers make: lisp-interpreter define semantics sections untouched")|};
  (* (b) the mechanism the boundary protects: notices are out of band, so
     define's return value never changes. *)
  check "bumpers.borg" bumpers "Notices travel OUT OF BAND on the eval envelope";
  check "bumpers.borg" bumpers "define's RETURN VALUE NEVER CHANGES";

  (* lisp-interpreter's freeze is where define's meaning is written down; the
     bumpers make must leave it standing. *)
  let interp = read "borge/lisp-interpreter.borg" in
  check "lisp-interpreter.borg" interp "(subsection core-freeze";
  check "lisp-interpreter.borg" interp "define (incl. function sugar + doc),";
  check "lisp-interpreter.borg" interp
    "New special forms may be added; existing meanings do not";
  check "lisp-interpreter.borg" interp "SLOW-CHANGE RULE. A core change is one of";
  check "lisp-interpreter.borg" interp "conformance guards semantics";
  if !failures > 0 then exit 1
