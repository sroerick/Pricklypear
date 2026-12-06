(** Regression pins for the ukulele chapter (borge/ukulele.borg).

    The chapter is a pure Nopales package (libs/uke/lib.pp): geometry, shape
    search, reverse naming, the move grammar, proximity arrangement, solo
    search, and generated drills all take values and return values. An OCaml
    test cannot evaluate Nopales, so it holds the two things that CAN rot
    silently and that the chapter promises in prose:

      (a) the mechanism's surface still exists — the named entry points the
          sections call (geometry, naming, moves, proximity, solo, drills),
          and the M6 neighborhood graph that turns "string proximity" into a
          finite inspectable edge set rather than a vibe;
      (b) the chapter itself stops claiming a section is unimplemented once
          its definitions exist, and the drift law ("no edge is a hidden
          retune") stays stated.

    The files are dune deps of this test, so they are copies in the build
    dir and these reads never touch the source tree. *)

let read path =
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
  let uke = read "../libs/uke/lib.pp" in
  (* geometry: tuning is data and the bass is a property of the shape. *)
  check "libs/uke/lib.pp" uke "define uke/gcea";
  check "libs/uke/lib.pp" uke "define uke/tunings";
  check "libs/uke/lib.pp" uke "define uke/lowest";
  (* naming: a fret vector is ALL of its interpretations. *)
  check "libs/uke/lib.pp" uke "define uke/names";
  check "libs/uke/lib.pp" uke "define uke/classify";
  (* moves: the finite named grammar and the dedupe by sounding set. *)
  check "libs/uke/lib.pp" uke "define uke/next";
  check "libs/uke/lib.pp" uke "define uke/cadence-move";
  check "libs/uke/lib.pp" uke "define uke/dedupe-records";
  (* proximity: cover voicings and the Viterbi arrangement. *)
  check "libs/uke/lib.pp" uke "define uke/omitted";
  check "libs/uke/lib.pp" uke "define uke/arrange";
  (* solo: melody as the top voice, then tab. *)
  check "libs/uke/lib.pp" uke "define uke/solo-path";
  check "libs/uke/lib.pp" uke "define uke/tab";
  (* drills: generated, deterministic, never stored. *)
  check "libs/uke/lib.pp" uke "define uke/drill-legato";
  check "libs/uke/lib.pp" uke "define uke/drill-formby";
  check "libs/uke/lib.pp" uke "define uke/drill-fingerstyle";
  (* (a) the M6 neighborhood graph: one-finger, slide, and pedal edges over
     the same shape values, each carrying its name set. *)
  check "libs/uke/lib.pp" uke "define uke/neighbors";
  check "libs/uke/lib.pp" uke "uke/single-edges";
  check "libs/uke/lib.pp" uke "uke/slide-edges";
  check "libs/uke/lib.pp" uke "uke/pedal-edges";
  (* the symmetric sets repeat under exactly these slides, which is what makes
     a dim7 shape a self-loop instead of folklore. *)
  check "libs/uke/lib.pp" uke "define uke/slide-deltas";
  check "libs/uke/lib.pp" uke "(list -4 -3 -2 -1 1 2 3 4)";
  check "libs/uke/lib.pp" uke "uke/slide-deltas (list)";
  check "libs/uke/lib.pp" uke "define uke/self-loop?";
  (* the graph is pure: no DB, request, session, or clock inside a shape walk. *)
  check "libs/uke/lib.pp" uke "define uke/neighbors-text";
  (* M6: styles, corpus, faces, and sole permitted deftype ukepractice *)
  check "libs/uke/lib.pp" uke "define uke/move-names";
  check "libs/uke/lib.pp" uke "define uke/validate-profile";
  check "libs/uke/lib.pp" uke "define uke/compose-profiles";
  check "libs/uke/lib.pp" uke "define uke/next-styled";
  check "libs/uke/lib.pp" uke "define uke/reharmonize";
  check "libs/uke/lib.pp" uke "define uke/corpus-stats";
  check "libs/uke/lib.pp" uke "define uke/next-with-corpus";
  check "libs/uke/lib.pp" uke "define uke/render-explorer";
  check "libs/uke/lib.pp" uke "define uke/page";
  check "libs/uke/lib.pp" uke {|(route "/uke" "uke/page")|};
  check "libs/uke/lib.pp" uke {|(deftype (quote ukepractice)|};
  (* (b) the chapter's own sections must claim what the package defines. *)
  let borg = read "../borge/ukulele.borg" in
  check "borge/ukulele.borg" borg "the slide edge from a dim7 shape at frets f to f+3 is a self-loop in pc-set space and a different name in spelling space";
  List.iter
    (fun sec -> check "borge/ukulele.borg" borg ("(section " ^ sec))
    [ "thesis"; "geometry"; "shape-space"; "naming"; "neighborhood"; "moves"
    ; "styles"; "proximity"; "solo-arrangement"; "drills"; "local-first"
    ; "corpus"; "faces"; "non-goals"; "sequencing" ];
  check "borge/ukulele.borg" borg "(status implemented)";
  check "borge/ukulele.borg" borg
    "every neighborhood edge reports the finger delta and the resulting name set in one value; no edge is a hidden retune";
  let req = read "../pricklypear.borg" in
  check "pricklypear.borg" req "(inline borge/ukulele.borg)";
  if !failures > 0 then exit 1
