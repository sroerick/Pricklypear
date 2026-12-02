(** Regression pins for pp/pricklypear.borg#music (borge/music.borg).

    The section's declared verification is the project gate (dune build @all +
    verify_plugins.sh), which proves the tree BUILDS but not that the chapter's
    four flows still have code behind them.  libs/music/lib.pp is a Nopales
    package (data, not OCaml), so the regression surface an OCaml test can hold
    is the package file plus the chapter itself: delete the multipart guard or
    the media-put-raw call and the chapter's upload flow becomes prose.

    Pinned here:

      (a) the chapter is in the book exactly once — an out-of-book chapter is
          functionally not spec (verify_book_inline.sh's lesson, i-1788670834-f);
      (b) the four flows of borge/music.borg#music still name their prims in
          libs/music/lib.pp: request-multipart + media-put-raw for upload, the
          /media/<id> player src for play (Range/206 from the kernel serve
          path), music-playlist track_ids order for playlists, and row+blob
          delete for delete;
      (c) the multipart form encoding fix (enctype AND hx-encoding) stays in the
          upload form — a plain form urlencodes only the filename, the bug that
          shipped with the first version.

    The files are dune deps of this test, so a sandbox run reads the dep
    copies; a plain tree run reads the same paths from the corpus root. *)

let has_dir dir rel = Sys.file_exists (Filename.concat dir rel)

(* Run from a build/test dir (deps copied as ../borge/... relative to the dune
   root), from pp/ (deps as ../borge/...) or from an ancestor of the tree.  The
   root is returned, not a prefix, so the read never depends on the cwd. *)
let rec find_root dir =
  if has_dir dir "borge/music.borg" then dir
  else if has_dir dir "pp/borge/music.borg" then Filename.concat dir "pp"
  else
    let up = Filename.dirname dir in
    if up = dir then failwith "pp_music_pins: no borge corpus root"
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

let count ~needle hay =
  let n = String.length needle in
  let h = String.length hay in
  let rec go i acc =
    if i + n > h then acc
    else if String.equal (String.sub hay i n) needle then go (i + n) (acc + 1)
    else go (i + 1) acc
  in
  if n = 0 then 0 else go 0 0

let failures = ref 0

let check name hay needle =
  if not (contains ~needle hay) then begin
    incr failures;
    Printf.eprintf "FAIL %s: missing %S\n" name needle
  end

let () =
  let chapter = read "borge/music.borg" in
  let lib = read "libs/music/lib.pp" in
  let book = read "pricklypear.borg" in

  (* (a) the section exists, inlines the chapter, and says so exactly once. *)
  check "book" book "(section music";
  check "book" book "(inline borge/music.borg)";
  if count ~needle:"(inline borge/music.borg)" book <> 1 then begin
    incr failures;
    Printf.eprintf "FAIL book: borge/music.borg inlined %d times (expected once)\n"
      (count ~needle:"(inline borge/music.borg)" book)
  end;

  (* (b) the chapter's claims still name the mechanisms lib.pp implements. *)
  check "chapter/model" chapter "music-track";
  check "chapter/model" chapter "music-playlist";
  check "chapter/upload" chapter "media-put-raw";
  check "chapter/upload" chapter "request-multipart";
  check "chapter/play" chapter "Range";
  check "chapter/suno" chapter "libs/suno/lib.pp";

  (* (b') lib.pp still carries each of the four flows. *)
  check "lib/model" lib "(define music/create";
  check "lib/model" lib "music-track";
  check "lib/model" lib "music-playlist";
  check "lib/upload" lib "(define music/upload-multipart";
  check "lib/upload" lib "media-put-raw";
  check "lib/upload" lib "request-multipart";
  check "lib/upload" lib "multipart/form-data";
  (* a urlencoded body (form without enctype) answers a status line, not a 500 *)
  check "lib/upload" lib "form did not send multipart data";
  check "lib/play" lib "(define music/audio-tag";
  check "lib/play" lib "(define music/media-url";
  check "lib/playlister" lib "(define music/pl-add";
  check "lib/playlister" lib "(define music/pl-tracks";
  check "lib/playlister" lib "track_ids";
  check "lib/delete" lib "media-delete";
  check "lib/delete" lib "(delete (quote music-track) track-id)";

  (* (c) the multipart form must declare BOTH encodings: htmx otherwise posts
     urlencoded and only the filename arrives (the 2026-09-01 fix). *)
  check "lib/form" lib "(html/attr \"enctype\" \"multipart/form-data\")";
  check "lib/form" lib "(html/attr \"hx-encoding\" \"multipart/form-data\")";

  if !failures > 0 then begin
    Printf.eprintf "pp_music_pins: %d failure(s)\n" !failures;
    exit 1
  end
