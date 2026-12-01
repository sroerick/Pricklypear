(** Regression pins for habitat-book/out-of-scope-v1.

    The v1 negative boundary is the implemented one: each exclusion below is
    held by a mechanism that must stay green, so the five "v1 does NOT do
    this" lines cannot quietly turn into half-built surfaces:

      (1) no habitat write-path into borg chapters (book/work READ-ONLY;
          document-subtypes stays the v2 protocol);
      (2) no live OCaml eval — the example table is the restricted nopales
          one, OCaml blocks are captured at render time;
      (3) no marginia/annotation sync between paper and habitat;
      (4) no migration of spec/<pkg> docs into the borg corpus;
      (5) /book stays private — only /book.pdf is hard-public.

    The files are dune deps of this test, so a sandbox run reads the dep
    copies; a plain tree run reads the same paths from the tree root. *)

let has_dir dir rel = Sys.file_exists (Filename.concat dir rel)

(* Run from the tree root (deps present as ../borge/...) or from an ancestor
   of it (a dune sandbox copy under _build/default). *)
let rec find_root dir =
  if has_dir dir "borge/habitat-book.borg" then dir
  else
    let up = Filename.dirname dir in
    if up = dir then failwith "pp_book_out_of_scope: no borge corpus root"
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

let check_absent name hay needle =
  if contains ~needle hay then begin
    incr failures;
    Printf.eprintf "FAIL %s: unexpected %S\n" name needle
  end

let () =
  let borg = read "borge/habitat-book.borg" in
  (* the stanza is implemented, and the five exclusions are still written
     down (a dropped line is a dropped boundary, not a tidy-up). *)
  check "habitat-book.borg" borg "(subsection out-of-scope-v1";
  check "habitat-book.borg" borg "(doc \"what this chapter does NOT attempt in v1\")";
  check "habitat-book.borg" borg "Editing borg chapters from the habitat";
  check "habitat-book.borg" borg "Live OCaml execution in the habitat";
  check "habitat-book.borg" borg "Marginia/annotations synced between paper and habitat";
  check "habitat-book.borg" borg "Migrating spec/<pkg> package docs INTO the borg corpus";
  check "habitat-book.borg" borg "Public access: /book stays private";

  let core = read "image/lib/http_core.ml" in
  (* (5) the public face of the book is the PDF; /book itself is an ordinary
     (private) user route, never hard-public. *)
  check "image/lib/http_core.ml" core "path = \"/book.pdf\"";
  check_absent "image/lib/http_core.ml" core "path = \"/book\"";
  check_absent "image/lib/http_core.ml" core "has_prefix path \"/book\"";

  (* (1) the shared reader does not become an editing surface: borge stays a
     separate document subtype, and the generic notes save path refuses it. *)
  check "habitat-book.borg" borg "stay READ-ONLY";
  check "habitat-book.borg" borg "Do not expose Borge documents through ordinary";
  if !failures > 0 then exit 1
