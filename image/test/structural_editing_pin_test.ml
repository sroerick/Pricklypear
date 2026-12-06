(* Pinned-requirement guard for spec.pp.pricklypear#structural-editing
    (card brg_411e9c64).

    The pinned requirement's declared verification is the shipped project gate.
    What a checkout can hold WITHOUT a browser is that the section, its inlined
    chapter, and the mechanisms the chapter calls implemented all stay in
    place — and, just as important, that the chapter does not quietly claim the
    pieces it still marks planned:

      E1. The book section keeps its status, scope/kind, its inline, and the
          project gate as its single declared verification.
      E2. The chapter is a project form that keeps its subsection map, names
          the two shipped surfaces, and keeps the v1 chord table.
      E3. The pure op algebra (libs/structed/lib.pp) still defines the named
          tree ops — the substrate both surfaces share.
      E4. The outline wire (libs/notes/lib.pp) still defines notes/node-op and
          serves it at the op-protocol route.
      E5. ast-structure-view is implemented: the chapter's /edit Text|Structure
          toggle and AST structure view shipped and are pinned implemented.

    Needles are built by concatenation where they would otherwise match this
    file's own text. *)

(* The pp/ root (the directory holding pricklypear.borg). Dune runs the test
   from _build/default/image/test, but a plain `dune build @all` from the
   worktree root starts higher up, so accept both the pp/ root and its
   enclosing worktree root rather than assuming one cwd. *)
let rec repo_root n dir =
  if n > 20 then failwith "structural_editing_pin_test: repo root not found from cwd"
  else if Sys.file_exists (Filename.concat dir "pricklypear.borg") then dir
  else
    let nested = Filename.concat dir "pp" in
    if Sys.file_exists (Filename.concat nested "pricklypear.borg") then nested
    else if Filename.dirname dir = dir then
      failwith "structural_editing_pin_test: repo root not found from cwd"
    else repo_root (n + 1) (Filename.dirname dir)

let root = lazy (repo_root 0 (Sys.getcwd ()))

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let section = "structural-" ^ "editing"
let chapter = "borge/" ^ section ^ ".borg"
let book = "pricklypear.borg"
let algebra = "libs/" ^ "structed/lib.pp"
let outline = "libs/" ^ "notes/lib.pp"
let route = "/partials/" ^ "notes-node-op"

(* The gate the requirement declares, split so this file never declares it. *)
let gate = "dune build --root=pp " ^ "@all && sh pp/scripts/verify_" ^ "plugins.sh"

let path_of rel = Filename.concat (Lazy.force root) rel

(* E1: the book section keeps its pinned shape and its declared gate. *)
let test_book_section () =
  let body = read_file (path_of book) in
  Alcotest.(check bool) "the book declares the section" true
    (contains body ("(section " ^ section));
  Alcotest.(check bool) "the section is implemented alongside ast-view"
    true
    (contains body ("(status " ^ "implemented)"));
  Alcotest.(check bool) "the section declares scope m1" true
    (contains body ("(scope " ^ "m1)"));
  Alcotest.(check bool) "the section declares kind code" true
    (contains body ("(kind " ^ "code)"));
  Alcotest.(check bool) "the section declares the shipped project gate" true
    (contains body gate);
  Alcotest.(check bool) "the section inlines the chapter" true
    (contains body ("(inline borge/" ^ section ^ ".borg)"))

(* E2: the chapter keeps its shape, its surfaces and the v1 chord table. *)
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
    [ "structed-algebra"; "op-protocol"; "keymap"; "ast-structure-view";
      "client-eval"; "non-goals" ];
  List.iter
    (fun rel ->
      Alcotest.(check bool) (chapter ^ " implements " ^ rel) true
        (contains body ("(implements " ^ rel ^ ")")))
    [ "libs/structed/lib.pp"; "libs/notes/lib.pp" ];
  List.iter
    (fun chord ->
      Alcotest.(check bool) (chapter ^ " keeps chord " ^ chord) true
        (contains body chord))
    [ "Alt+ArrowUp"; "Alt+ArrowRight"; "Alt+Enter" ]

(* E3: the shared pure op algebra still defines the named ops. *)
let test_algebra_ops () =
  let body = read_file (path_of algebra) in
  List.iter
    (fun op ->
      Alcotest.(check bool) (algebra ^ " defines " ^ op) true
        (contains body ("(define structed/" ^ op)))
    [ "slurp-forward"; "barf-forward"; "wrap"; "splice"; "raise"; "split";
      "join"; "transpose" ]

(* E4: the outline surface still carries the op-protocol wire. *)
let test_outline_wire () =
  let body = read_file (path_of outline) in
  Alcotest.(check bool) (outline ^ " defines notes/node-op") true
    (contains body ("(define notes/" ^ "node-op"));
  Alcotest.(check bool) (outline ^ " serves the op-protocol route") true
    (contains body route)

(* E5: ast-structure-view is implemented and pinned as implemented. *)
let test_ast_view_implemented () =
  let body = read_file (path_of chapter) in
  Alcotest.(check bool) (chapter ^ " includes ast-structure-view") true
    (contains body ("(subsection ast-structure-view"));
  Alcotest.(check bool) (chapter ^ " marks it implemented, not planned") true
    (contains body ("(status " ^ "implemented)"));
  Alcotest.(check bool) (chapter ^ " has no planned subsection left") false
    (contains body ("(status " ^ "planned)"))

let () =
  Alcotest.run "structural-editing-pin"
    [
      ( "pin",
        [
          Alcotest.test_case "E1 book section" `Quick test_book_section;
          Alcotest.test_case "E2 chapter shape" `Quick test_chapter_shape;
          Alcotest.test_case "E3 algebra ops" `Quick test_algebra_ops;
          Alcotest.test_case "E4 outline wire" `Quick test_outline_wire;
          Alcotest.test_case "E5 ast view implemented" `Quick
            test_ast_view_implemented;
        ] );
    ]
