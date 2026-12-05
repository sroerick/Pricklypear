(* Pinned-requirement guard for borge/formal-verification.borg#formal-verification
   and pricklypear.borg#formal-verification.

   The chapter and book-root section are status implemented, and the chapter's
   [implements] line names both shipped verification islands:
     - Branch algebra: image/lib/branch_algebra.ml + image/test/branch_algebra_test.ml
     - Island A v1 foothold (pure Nopales kernel):
         * lisp/test/properties_effect.ml (Pass A: effect lattice + policy)
         * lisp/test/properties_reader.ml (Pass B: AST/JSON/wire codec round-trips)
         * lisp/test/properties_budget.ml (Pass D: budget termination & exhaustion)

   These static checks (no DB, no decoders) keep the pin from rotting: the
   chapter and book root must stay status implemented, all named files must
   exist, the algebra must keep its verified functions, and every QCheck
   property suite must keep its generative properties registered in dune.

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

let find_index hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i =
    if i + nn > nh then None
    else if String.sub hay i nn = needle then Some i
    else go (i + 1)
  in
  if nn = 0 then Some 0 else go 0

let contains hay needle = find_index hay needle <> None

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

(* Extract a top-level section slice starting at [(section <name>] up to the
   next [(section ] form (or EOF) so status assertions bind to THAT section. *)
let extract_section body header =
  match find_index body header with
  | None -> None
  | Some start ->
      let rest_start = start + String.length header in
      let rest =
        String.sub body rest_start (String.length body - rest_start)
      in
      let len =
        match find_index rest "\n (section " with
        | Some rel -> String.length header + rel
        | None -> String.length body - start
      in
      Some (String.sub body start len)

let chapter = "borge/" ^ "formal-verification.borg"
let algebra = "image/lib/" ^ "branch_algebra.ml"
let branch_suite = "image/test/" ^ "branch_algebra_test.ml"
let effect_suite = "lisp/test/" ^ "properties_effect.ml"
let reader_suite = "lisp/test/" ^ "properties_reader.ml"
let budget_suite = "lisp/test/" ^ "properties_budget.ml"

let all_implements =
  [ algebra; branch_suite; effect_suite; reader_suite; budget_suite ]

let path_of rel = Filename.concat (Lazy.force root) rel

(* F1: the chapter is status implemented and pins both islands + declared gate. *)
let test_chapter_pins_island () =
  let body = read_file (path_of chapter) in
  Alcotest.(check bool) (chapter ^ " is a project form") true
    (String.starts_with ~prefix:"(project " body);
  Alcotest.(check bool) (chapter ^ " keeps the section") true
    (contains body ("(section formal-" ^ "verification"));
  Alcotest.(check bool) (chapter ^ " is implemented") true
    (contains body ("(status imple" ^ "mented)"));
  Alcotest.(check bool) (chapter ^ " no longer in-progress") false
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
    all_implements

(* F1b: the BOOK ROOT carries the pinned requirement itself. The card pins
   spec.pp.pricklypear#formal-verification, so the section in
   pricklypear.borg — status implemented, kind test, the declared project
   gate, and the chapter inline — must not drift away from the chapter.
   Needles are built by concatenation so this file never matches itself. *)
let test_book_root_pins_requirement () =
  let book = read_file (path_of "pricklypear.borg") in
  let header = "(section formal-" ^ "verification" in
  let sec =
    match extract_section book header with
    | Some s -> s
    | None -> Alcotest.fail "pricklypear.borg missing formal-verification section"
  in
  Alcotest.(check bool) "pricklypear.borg#formal-verification is implemented" true
    (contains sec ("(status imple" ^ "mented)"));
  Alcotest.(check bool) "pricklypear.borg#formal-verification not in-progress" false
    (contains sec ("(status in-" ^ "progress)"));
  Alcotest.(check bool) "the pinned verify names the section" true
    (contains sec
       ("Spec section pp/pricklypear.borg#formal-" ^ "verification"));
  Alcotest.(check bool) "the pinned verify names the project gate" true
    (contains sec
       ("bash -c dune build --root=pp " ^ "@all && sh pp/scripts/"
        ^ "verify_plugins.sh"));
  Alcotest.(check bool) "the book root inlines the chapter" true
    (contains sec ("(inline " ^ chapter ^ ")"))

(* F2: all named implements files exist and are non-trivial. *)
let test_implements_files_exist () =
  List.iter
    (fun rel ->
      let p = path_of rel in
      Alcotest.(check bool) (rel ^ " exists") true (exists p);
      Alcotest.(check bool) (rel ^ " is non-trivial") true
        (String.length (read_file p) > 1000))
    all_implements

(* F3: the branch algebra still carries the verified fragment's functions. *)
let test_algebra_functions_present () =
  let body = read_file (path_of algebra) in
  List.iter
    (fun name ->
      Alcotest.(check bool) (algebra ^ " defines " ^ name) true
        (contains body ("let " ^ name ^ " ")))
    [ "chain"; "resolve"; "pin_needed"; "classify"; "merge_applies";
      "classify_names"; "pull_rows"; "pull_set" ]

(* F4: the branch algebra property suite keeps its generative properties,
   and image/test/dune still links it against QCheck. *)
let test_branch_properties_registered () =
  let body = read_file (path_of branch_suite) in
  let props = count body ("QCheck.Test." ^ "make") in
  Alcotest.(check bool)
    (Printf.sprintf "%s declares >= 8 QCheck properties (found %d)"
       branch_suite props)
    true (props >= 8);
  let dune = read_file (path_of "image/test/dune") in
  Alcotest.(check bool) "image/test/dune registers branch_algebra_test" true
    (contains dune ("(name branch_" ^ "algebra_test)"));
  Alcotest.(check bool) "image/test/dune links qcheck-core runner" true
    (contains dune ("qcheck-" ^ "core.runner"))

(* F5: Island A v1 foothold QCheck suites (Pass A effect lattice, Pass B
   AST/JSON codec round-trips, Pass D budget termination/exhaustion) keep
   their generative properties and are wired into lisp/test/dune. *)
let test_lisp_qcheck_suites_registered () =
  let suites =
    [
      (effect_suite, "properties_" ^ "effect", 8);
      (reader_suite, "properties_" ^ "reader", 5);
      (budget_suite, "properties_" ^ "budget", 5);
    ]
  in
  let dune = read_file (path_of "lisp/test/dune") in
  List.iter
    (fun (rel, stanza_name, min_props) ->
      let body = read_file (path_of rel) in
      let props = count body ("QCheck.Test." ^ "make") in
      Alcotest.(check bool)
        (Printf.sprintf "%s declares >= %d QCheck properties (found %d)"
           rel min_props props)
        true (props >= min_props);
      Alcotest.(check bool)
        (Printf.sprintf "lisp/test/dune registers %s" stanza_name)
        true
        (contains dune ("(name " ^ stanza_name ^ ")")))
    suites;
  Alcotest.(check bool) "lisp/test/dune links qcheck-core runner" true
    (contains dune ("qcheck-" ^ "core.runner"))

let () =
  Alcotest.run "formal-verification-pin"
    [
      ( "pin",
        [
          Alcotest.test_case "F1 chapter pins the islands (implemented)" `Quick
            test_chapter_pins_island;
          Alcotest.test_case "F1b book root pins the requirement (implemented)"
            `Quick test_book_root_pins_requirement;
          Alcotest.test_case "F2 implements files exist" `Quick
            test_implements_files_exist;
          Alcotest.test_case "F3 verified functions present" `Quick
            test_algebra_functions_present;
          Alcotest.test_case "F4 branch QCheck properties registered" `Quick
            test_branch_properties_registered;
          Alcotest.test_case "F5 lisp Island A QCheck suites registered" `Quick
            test_lisp_qcheck_suites_registered;
        ] );
    ]
