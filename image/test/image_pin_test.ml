(* Pinned-requirement guard for spec.pp.pricklypear#image.

    The pinned requirement's declared verification is the shipped project gate.
    What a checkout can hold WITHOUT booting an image is that the book section,
    its inlined chapter, and the surfaces the chapter marks implemented all stay
    in place:

      I1. pricklypear.borg keeps the section: its doc, status, scope m1, kind
          code, the project gate as its single declared verification, and the
          chapter inline.
      I2. borge/image.borg is a project form carrying the section, the
          subsections it marks implemented/verified, and the ones it still
          records as open.
      I3. The modules the implemented/verified subsections cite exist and are
          non-trivial — a `(status implemented)` line must not name a file that
          has been deleted or emptied.

    Needles are built by concatenation where they would otherwise match this
    file's own text. *)

(* The pp/ root (the directory holding pricklypear.borg). Dune runs the test
   from _build/default/image/test, but a plain `dune build @all` from the
   worktree root starts higher up, so accept both the pp/ root and its
   enclosing worktree root rather than assuming one cwd. *)
let rec repo_root n dir =
  if n > 20 then failwith "image_pin_test: repo root not found from cwd"
  else if Sys.file_exists (Filename.concat dir "pricklypear.borg") then dir
  else
    let nested = Filename.concat dir "pp" in
    if Sys.file_exists (Filename.concat nested "pricklypear.borg") then nested
    else if Filename.dirname dir = dir then
      failwith "image_pin_test: repo root not found from cwd"
    else repo_root (n + 1) (Filename.dirname dir)

let root = lazy (repo_root 0 (Sys.getcwd ()))

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let exists path = Sys.file_exists path

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let section = "image"
let chapter = "borge/" ^ "image.borg"
let book = "pricklypear.borg"

(* The gate the requirement declares, split so this file never declares it. *)
let gate = "dune build --root=pp " ^ "@all && sh pp/scripts/verify_" ^ "plugins.sh"

let path_of rel = Filename.concat (Lazy.force root) rel

(* I1: the book section keeps its pinned shape and its declared gate. *)
let test_book_section () =
  let body = read_file (path_of book) in
  Alcotest.(check bool) "the book declares the section" true
    (contains body ("(section " ^ section));
  Alcotest.(check bool) "the section is implemented" true
    (contains body
       {|(doc "Book chapter — full text inlined from borge/image.borg")
  (status implemented)|});
  Alcotest.(check bool) "the section declares scope m1" true
    (contains body ("(scope " ^ "m1)"));
  Alcotest.(check bool) "the section declares kind code" true
    (contains body ("(kind " ^ "code)"));
  Alcotest.(check bool) "the pinned verify names the section" true
    (contains body
       ("Spec section pp/pricklypear.borg#" ^ section
        ^ " is implemented and verified"));
  Alcotest.(check bool) "the section declares the shipped project gate" true
    (contains body gate);
  Alcotest.(check bool) "the section inlines the chapter" true
    (contains body ("(inline borge/" ^ section ^ ".borg)"))

(* I2: the chapter keeps its shape, its implemented surfaces and the open ones. *)
let test_chapter_shape () =
  let body = read_file (path_of chapter) in
  Alcotest.(check bool) (chapter ^ " is a project form") true
    (String.starts_with ~prefix:"(project " body);
  Alcotest.(check bool) (chapter ^ " carries the section") true
    (contains body ("(section " ^ section));
  List.iter
    (fun name ->
      Alcotest.(check bool) (chapter ^ " keeps subsection " ^ name) true
        (contains body ("(subsection " ^ name)))
    [ "boot"; "boot-seed-batch"; "boot-request-cost"; "lazy-env-load";
      "per-identity-sessions"; "session-split"; "repl-endpoint";
      "repl-experience"; "htmx-interface"; "http-robustness";
      "primitives-layer"; "outbound-http"; "system-browser";
      "tree-browser"; "data-browser"; "page-timing"; "budget-ledger";
      "db-panel"; "packages"; "browser-repl"; "function-editor";
      "inspector"; "dnu-stubs" ];
  (* Inline historical note subsection remains recorded in the chapter. *)
  List.iter
    (fun name ->
      Alcotest.(check bool) (chapter ^ " still records " ^ name) true
        (contains body ("(subsection " ^ name)))
    [ "per-request-context" ]

(* I3: every module the chapter cites for its implemented core exists. *)
let modules =
  [
    "image/lib/boot.ml";
    "image/lib/loader.ml";
    "image/lib/session.ml";
    "image/lib/http.ml";
    "image/lib/http_core.ml";
    "image/lib/http_pages.ml";
    "image/lib/primitives.ml";
    "image/lib/prims_request.ml";
    "image/lib/packages.ml";
    "libs/tree/lib.pp";
    "libs/theme/lib.pp";
    "scripts/measure-boot.sh";
  ]

let test_implements_files_exist () =
  let body = read_file (path_of chapter) in
  List.iter
    (fun rel ->
      Alcotest.(check bool) (chapter ^ " cites " ^ rel) true
        (contains body rel);
      let p = path_of rel in
      Alcotest.(check bool) (rel ^ " exists") true (exists p);
      Alcotest.(check bool) (rel ^ " is non-trivial") true
        (String.length (read_file p) > 200))
    modules

let () =
  Alcotest.run "image-pin"
    [
      ( "pin",
        [
          Alcotest.test_case "I1 book section" `Quick test_book_section;
          Alcotest.test_case "I2 chapter shape" `Quick test_chapter_shape;
          Alcotest.test_case "I3 cited modules exist" `Quick
            test_implements_files_exist;
        ] );
    ]
