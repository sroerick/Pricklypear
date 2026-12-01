(* Pinned-requirement guard for borge/formal-verification.borg#formal-verification.

    The chapter is status in-progress and its [implements] line names the
    verification island: image/lib/branch_algebra.ml (the pure, executable
    branch semantics) property-tested by image/test/branch_algebra_test.ml
    with QCheck. These static checks (no DB, no decoders) keep the pin from
    rotting: the chapter must keep naming the island, the named files must
    exist, the algebra must still carry the verified functions, and the
    property suite must keep its generative properties registered.

    Needles are built by concatenation where they would otherwise match
    this file's own text. *)

(* The pp/ root (the directory holding pricklypear.borg). Dune runs the
   test from _build/default/image/test, but a plain `dune build @all` from
   the worktree root starts higher up, so accept both the pp/ root and its
   enclosing worktree root rather than assuming one cwd. *)
let rec repo_root n dir =
  if n > 20 then failwith "formal_verification_pin_test: repo root not found from cwd"
  else if Sys.file_exists (Filename.concat dir "pricklypear.borg") then dir
  else
    let nested = Filename.concat dir "pp" in
    if Sys.file_exists (Filename.concat nested "pricklypear.borg") then nested
    else if Filename.dirname dir = dir then
      failwith "formal_verification_pin_test: repo root not found from cwd"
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

let count hay needle =
  let nh = String.length hay and nn = String.length needle in
  if nn = 0 then 0
  else
    let rec go i acc =
      if i + nn > nh then acc
      else if String.sub hay i nn = needle then go (i + nn) (acc + 1)
      else go (i + 1) acc
    in
    go 0 0

let chapter = "borge/" ^ "formal-verification.borg"
let algebra = "image/lib/" ^ "branch_algebra.ml"
let suite = "image/test/" ^ "branch_algebra_test.ml"

let path_of rel = Filename.concat (Lazy.force root) rel

(* F1: the chapter still pins the island and its declared gate. *)
let test_chapter_pins_island () =
  let body = read_file (path_of chapter) in
  Alcotest.(check bool) (chapter ^ " is a project form") true
    (String.starts_with ~prefix:"(project " body);
  Alcotest.(check bool) (chapter ^ " keeps the section") true
    (contains body ("(section formal-" ^ "verification"));
  Alcotest.(check bool) (chapter ^ " is in-progress") true
    (contains body ("(status in-" ^ "progress)"));
  Alcotest.(check bool) (chapter ^ " declares the kind test") true
    (contains body ("(kind " ^ "test)"));
  Alcotest.(check bool) (chapter ^ " declares the project gate") true
    (contains body ("dune build --root=pp " ^ "@all"));
  Alcotest.(check bool) (chapter ^ " runs verify_plugins") true
    (contains body ("verify_" ^ "plugins.sh"));
  List.iter
    (fun rel ->
      Alcotest.(check bool) (chapter ^ " implements " ^ rel) true
        (contains body rel))
    [ algebra; suite ]

(* F1b: the BOOK ROOT carries the pinned requirement itself. The card pins
   spec.pp.pricklypear#formal-verification, so the section in
   pricklypear.borg — status in-progress, kind test, the declared project
   gate, and the chapter inline — must not drift away from the chapter.
   Needles are built by concatenation so this file never matches itself. *)
let test_book_root_pins_requirement () =
  let book = read_file (path_of "pricklypear.borg") in
  Alcotest.(check bool) "pricklypear.borg carries the section" true
    (contains book ("(section formal-" ^ "verification"));
  Alcotest.(check bool) "the pinned verify names the section" true
    (contains book
       ("Spec section pp/pricklypear.borg#formal-" ^ "verification"));
  Alcotest.(check bool) "the pinned verify names the project gate" true
    (contains book
       ("bash -c dune build --root=pp " ^ "@all && sh pp/scripts/"
        ^ "verify_plugins.sh"));
  Alcotest.(check bool) "the book root inlines the chapter" true
    (contains book ("(inline " ^ chapter ^ ")"))

(* F2: the named files exist and are non-trivial. *)
let test_implements_files_exist () =
  List.iter
    (fun rel ->
      let p = path_of rel in
      Alcotest.(check bool) (rel ^ " exists") true (exists p);
      Alcotest.(check bool) (rel ^ " is non-trivial") true
        (String.length (read_file p) > 1000))
    [ algebra; suite ]

(* F3: the algebra still carries the verified fragment's functions. *)
let test_algebra_functions_present () =
  let body = read_file (path_of algebra) in
  List.iter
    (fun name ->
      Alcotest.(check bool) (algebra ^ " defines " ^ name) true
        (contains body ("let " ^ name ^ " ")))
    [ "chain"; "resolve"; "pin_needed"; "classify"; "merge_applies";
      "classify_names"; "pull_rows"; "pull_set" ]

(* F4: the property suite keeps its generative properties, and dune still
   links it against QCheck. *)
let test_properties_registered () =
  let body = read_file (path_of suite) in
  let props = count body ("QCheck.Test." ^ "make") in
  Alcotest.(check bool)
    (Printf.sprintf "%s declares >= 8 QCheck properties (found %d)" suite props)
    true (props >= 8);
  let dune = read_file (path_of "image/test/dune") in
  Alcotest.(check bool) "dune registers the property suite" true
    (contains dune ("(name branch_" ^ "algebra_test)"));
  Alcotest.(check bool) "dune links qcheck-core runner" true
    (contains dune ("qcheck-" ^ "core.runner"))

let () =
  Alcotest.run "formal-verification-pin"
    [
      ( "pin",
        [
          Alcotest.test_case "F1 chapter pins the island" `Quick
            test_chapter_pins_island;
          Alcotest.test_case "F1b book root pins the requirement" `Quick
            test_book_root_pins_requirement;
          Alcotest.test_case "F2 implements files exist" `Quick
            test_implements_files_exist;
          Alcotest.test_case "F3 verified functions present" `Quick
            test_algebra_functions_present;
          Alcotest.test_case "F4 properties registered" `Quick
            test_properties_registered;
        ] );
    ]
