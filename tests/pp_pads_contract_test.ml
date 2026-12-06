(** Regression pins for the PADS chapter (pp/pricklypear.borg#pads and
    pp/borge/pads.borg#pads-contract subsections).

    Holds the book/chapter wiring and the declared pads contract surface so
    none of the 7 subsections or their implementation files can drift or drop
    silently:
      (a) pp/pricklypear.borg#pads inlines borge/pads.borg and is implemented;
      (b) pp/borge/pads.borg project and all 7 subsections are implemented
          with their (implements ...) declarations intact;
      (c) libs/pads/lib.pp defines the full contract surface across all 7
          subsections (tiers, text-runs, 3-layer constructors + structed
          handshake, 4 edit ops + backend lowerings, layers/modality/ephemeral
          state, HTML/ANSI/Scene renderers, drift-proofing verify/twin-pane);
      (d) scripts/smoke_pads_hello.py and image/test/pads_contract_test.ml
          stay present. *)

let find_pp_root () =
  let rec up n dir =
    if n > 10 then failwith "pp_pads_contract_test: pricklypear.borg not found"
    else
      let direct = dir in
      let nested = Filename.concat dir "pp" in
      if Sys.file_exists (Filename.concat direct "pricklypear.borg") then direct
      else if Sys.file_exists (Filename.concat nested "pricklypear.borg") then nested
      else up (n + 1) (Filename.dirname dir)
  in
  up 0 (Sys.getcwd ())

let read rel =
  let path = Filename.concat (find_pp_root ()) rel in
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let contains ~needle hay =
  let n = String.length needle in
  let h = String.length hay in
  let rec go i =
    i + n <= h && (String.equal (String.sub hay i n) needle || go (i + 1))
  in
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
  let req = read "pricklypear.borg" in
  let borg = read "borge/pads.borg" in
  let pads_lib = read "libs/pads/lib.pp" in
  let smoke = read "scripts/smoke_pads_hello.py" in

  (* (a) root book inlines borge/pads.borg and marks #pads implemented *)
  check "pricklypear.borg" req "(section pads";
  check "pricklypear.borg" req "(inline borge/pads.borg)";
  check "pricklypear.borg" req
    {|(section pads
  (doc "Book chapter — PADS, the platform-agnostic UI tree: immutable pad
        values, four edit verbs as data, three-tier vocabulary, renderer
        dialects (html / ansi / scene) with drift-as-rendering proof.
        Full text inlined from borge/pads.borg.")
  (status implemented)|};

  (* (b) pads.borg project + all 7 subsections implemented *)
  check "pads.borg" borg "(project pricklypear-pads";
  check_absent "pads.borg" borg "(status planned)";
  check_absent "pads.borg" borg "(status in-progress)";
  List.iter
    (fun sub -> check "pads.borg" borg ("(subsection " ^ sub))
    [ "vocabulary-tiers"
    ; "text-runs"
    ; "value-and-constructors"
    ; "ops-contract"
    ; "layers-modality"
    ; "renderer-dialects"
    ; "drift-proofing"
    ];
  check "pads.borg" borg "libs/pads/lib.pp";
  check "pads.borg" borg "image/test/pads_contract_test.ml";
  check "pads.borg" borg "scripts/smoke_pads_hello.py";

  (* (c) libs/pads/lib.pp holds the complete contract surface *)
  List.iter
    (fun sym -> check "libs/pads/lib.pp" pads_lib sym)
    [ "(define pads/tier-1-tags"
    ; "(define pads/tier-2-tags"
    ; "(define pads/tier-of"
    ; "(define pads/attr-namespace"
    ; "(define pads/quarantine-check"
    ; "(define pads/text-run"
    ; "(define pads/text-run-valid?"
    ; "(define pads/text-run-measure"
    ; "(define pads/text-run-wrap"
    ; "(define pads/make"
    ; "(define pad"
    ; "(defmacro pads/el"
    ; "(define pads/set-kids"
    ; "(define pads/to-structed"
    ; "(define pads/from-structed"
    ; "(define pads/op-replace"
    ; "(define pads/op-insert-at"
    ; "(define pads/op-remove"
    ; "(define pads/op-move"
    ; "(define pads/apply-op"
    ; "(define pads/diff-trees"
    ; "(define pads/op->html-swap"
    ; "(define pads/op->scene-json"
    ; "(define pads/op->ansi-patch"
    ; "(define pads/z-bands"
    ; "(define pads/float"
    ; "(define pads/modal"
    ; "(define pads/route-event"
    ; "(define pads/menu"
    ; "(define pads/ephemeral-set"
    ; "(define pads/ephemeral-prune"
    ; "(define pads/render-html"
    ; "(define pads/render-ansi"
    ; "(define pads/render-scene"
    ; "(define pads/layout-card-pad"
    ; "(define pads/verify"
    ; "(define pads/verify-all"
    ; "(define pads/port-gate?"
    ; "(define pads/render-twin-pane"
    ];

  (* (d) smoke script still tests byte-identity + scene dialect v0 *)
  check "smoke_pads_hello.py" smoke "pads/render-html";
  check "smoke_pads_hello.py" smoke "hello/scene";

  if !failures > 0 then exit 1
