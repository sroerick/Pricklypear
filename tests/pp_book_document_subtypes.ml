(** Non-tautological tests for habitat-book/document-subtypes.

    Exercises:
      1. Tagged-union model (`Note of note_doc | Borge of borge_doc`) and
         recursive shared read projection (`Document_subtype.view`,
         `Http.project_document_view`, and Nopales `book/doc-view` -> `doc/view`),
         including multi-level nested Borge children with distinct status and
         Git provenance.
      2. Real runtime notes-save refusal evaluating the shipped
         `libs/notes/lib.pp` (`notes/do-save`, `notes/upsert`,
         `notes/doc/upsert`, `notes/doc/upsert-in`) against a stateful backing
         store, proving Borge/book/spec/spec_work targets raise `wrong-subtype`
         and write ZERO note rows, ZERO claims, and ZERO projection versions,
         while a legitimate NoteDocument succeeds.
      3. Real OCaml runtime write guards (`Crud.tree_upsert_outcome`,
         `Crud.create_outcome`, `Crud.update_outcome`, `Document_subtype.save_note`)
         refusing Borge targets before DB access, plus stale `expected_revision`
         refusal on `save_note`.
      4. `edit_borge` against the REAL `borge` CLI (`borge_cli_parse`):
         malformed `.borg` text writes zero claim/projection/git entries and
         moves zero card pins; stale `expected_spec_version` and wrong
         `expected_claim` refuse BEFORE calling `parse`; `edit_borge` on a
         `NoteDocument` refuses; valid `.borg` text bumps `spec_version` (+1),
         stores the real Borge AST summary, and moves zero card pins. *)

open Pricklypear_image_lib.Document_subtype
module DS = Pricklypear_image_lib.Document_subtype
module Ast = Pricklypear_lisp.Ast
module Env = Pricklypear_lisp.Env
module Eval = Pricklypear_lisp.Eval
module Reader = Pricklypear_lisp.Reader
module Primitives = Pricklypear_image_lib.Primitives
module Control_rim = Pricklypear_image_lib.Control_rim
module Loader = Pricklypear_image_lib.Loader
module Crud = Pricklypear_image_lib.Crud
module Store = Pricklypear_image_lib.Store
module Http = Pricklypear_image_lib.Http

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let expect_ok name = function
  | Ok v -> v
  | Error (e, _) ->
      incr failures;
      Printf.eprintf "FAIL %s: unexpected refusal %s\n%!" name (error_text e);
      assert false

let expect_refusal name (result : (t * effects, write_error * effects) result) =
  match result with
  | Ok _ ->
      incr failures;
      Printf.eprintf "FAIL %s: write accepted, expected refusal\n%!" name
  | Error (_, eff) ->
      check (name ^ " accounts zero effects") (effects_are_zero eff)

(* ---- locate shipped lib.pp files (works from dune sandbox or tree root) ---- *)

let rec find_up n rel dir =
  if n > 10 then failwith ("pp_book_document_subtypes: not found: " ^ rel)
  else
    let p = Filename.concat dir rel in
    if Sys.file_exists p then p
    else find_up (n + 1) rel (Filename.dirname dir)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let find_define src name =
  let forms = Reader.read_all (Loader.strip_line_comments src) in
  match
    List.find_opt
      (function
        | Ast.App (Ast.Var "define", Ast.Var n :: _) -> n = name
        | _ -> false)
      forms
  with
  | Some d -> d
  | None -> failwith ("pp_book_document_subtypes: missing (define " ^ name ^ " ...)")

(* ---- fixtures ---- *)

let root_prov = { path = "borge/habitat-book.borg"; commit = "975a25" }
let sec_prov = { path = "borge/habitat-book.borg#document-subtypes"; commit = "a52780" }
let sub_prov = { path = "borge/habitat-book.borg#v2-write-protocol"; commit = "b14c09" }

let mk_borge ?(spec_version = 7) ?(claim = "c-3680603") () : t =
  let leaf : borge_doc =
    {
      common =
        {
          id = "card-3680603.1.1";
          revision = 1;
          title = "v2-write-protocol";
          prose = "explicit reconciled writes only";
          source = "borge/habitat-book.borg";
          capabilities = default_borge_capabilities;
        };
      claim = "c-3680603.1.1";
      spec_version = 1;
      project = "pricklypear-habitat-book";
      status = "planned";
      provenance = sub_prov;
      section_ids = [ "v2-write-protocol" ];
      implements = [];
      verify = [ "stale version refuses cleanly" ];
      convention = Some "ocaml-dune";
      borge_ast = None;
      raw_borge = None;
      children = [];
    }
  in
  let mid : borge_doc =
    {
      common =
        {
          id = "card-3680603.1";
          revision = 2;
          title = "authority-projections";
          prose = "projections are regenerated, never write authorities";
          source = "borge/habitat-book.borg";
          capabilities = default_borge_capabilities;
        };
      claim = "c-3680603.1";
      spec_version = 3;
      project = "pricklypear-habitat-book";
      status = "partial";
      provenance = sec_prov;
      section_ids = [ "authority-projections"; "v2-write-protocol" ];
      implements = [ "image/lib/document_subtype.ml" ];
      verify = [ "generic notes save refuses BorgeDocument" ];
      convention = Some "ocaml-dune";
      borge_ast = None;
      raw_borge = None;
      children = [ leaf ];
    }
  in
  Borge
    {
      common =
        {
          id = "card-3680603";
          revision = 2;
          title = "document-subtypes";
          prose = "notes and Borge as typed subtypes of one document family";
          source = "borge/habitat-book.borg";
          capabilities = default_borge_capabilities;
        };
      claim;
      spec_version;
      project = "pricklypear-habitat-book";
      status = "implemented";
      provenance = root_prov;
      section_ids = [ "document-subtypes"; "authority-projections"; "v2-write-protocol" ];
      implements = [ "image/lib/document_subtype.ml"; "libs/notes/lib.pp" ];
      verify = [ "shared view preserves status and provenance" ];
      convention = Some "ocaml-dune";
      borge_ast = None;
      raw_borge = None;
      children = [ mid ];
    }

let mk_note ?(revision = 3) () : t =
  let child : note_doc =
    {
      common =
        {
          id = "note-1.1";
          revision = 1;
          title = "Child";
          prose = "nested prose";
          source = "data.note.u.alice.welcome.child";
          capabilities = default_note_capabilities;
        };
      slug = "welcome/child";
      garden = "alice";
      outline =
        [ { node_id = "n1"; heading = "Sub"; body = "nested prose"; todo = ""; kids = [] } ];
      children = [];
    }
  in
  Note
    {
      common =
        {
          id = "note-1";
          revision;
          title = "Garden welcome";
          prose = "A note the gardener owns.";
          source = "data.note.u.alice.welcome";
          capabilities = default_note_capabilities;
        };
      slug = "welcome";
      garden = "alice";
      outline =
        [
          {
            node_id = "root";
            heading = "Garden welcome";
            body = "A note the gardener owns.";
            todo = "";
            kids = [];
          };
        ];
      children = [ child ];
    }

(* ---- (1) Shared read projection (OCaml + nested children + book/doc-view) ---- *)

let test_shared_view () =
  let bv = view (mk_borge ()) in
  check "borge view subtype" (bv.subtype = Borge_subtype);
  check "borge view title" (bv.title = "document-subtypes");
  check "borge view prose"
    (bv.prose = "notes and Borge as typed subtypes of one document family");
  check "borge view capabilities kept" (bv.capabilities = default_borge_capabilities);
  check "borge view status kept" (bv.status = Some "implemented");
  check "borge view provenance kept" (bv.provenance = Some root_prov);
  check "borge view has 1 nested section child" (List.length bv.children = 1);
  let mid_v = List.hd bv.children in
  check "nested borge child title" (mid_v.title = "authority-projections");
  check "nested borge child status preserved" (mid_v.status = Some "partial");
  check "nested borge child provenance preserved" (mid_v.provenance = Some sec_prov);
  check "nested borge child capabilities preserved"
    (mid_v.capabilities = default_borge_capabilities);
  check "nested borge child has grandchild" (List.length mid_v.children = 1);
  let leaf_v = List.hd mid_v.children in
  check "grandchild borge title" (leaf_v.title = "v2-write-protocol");
  check "grandchild borge status preserved" (leaf_v.status = Some "planned");
  check "grandchild borge provenance preserved" (leaf_v.provenance = Some sub_prov);

  let nv = view (mk_note ()) in
  check "note view subtype" (nv.subtype = Note_subtype);
  check "note view title" (nv.title = "Garden welcome");
  check "note view prose" (nv.prose = "A note the gardener owns.");
  check "note view capabilities include write-note"
    (List.mem "write-note" nv.capabilities);
  check "note view has no borge status" (nv.status = None);
  check "note view has no borge provenance" (nv.provenance = None);
  check "note view child preserved" (List.length nv.children = 1);
  let n_child = List.hd nv.children in
  check "note child has no borge status" (n_child.status = None);
  check "note child has no borge provenance" (n_child.provenance = None);

  (* Test Http.project_document_view + real libs/book/lib.pp (book/doc-view) *)
  let borge_row_json =
    {|{
      "path": "data.book.ch.habitat-book",
      "kind": "folder",
      "body": {
        "id": "ch-habitat-book",
        "revision": 4,
        "title": "habitat-book",
        "prose": "One spec, two projections.",
        "source": "borge/habitat-book.borg",
        "claim": "c-3680603",
        "spec_version": 7,
        "project": "pricklypear-habitat-book",
        "status": "implemented",
        "provenance": {"path": "borge/habitat-book.borg", "commit": "975a25"},
        "children": [
          {
            "id": "sec-doc-subtypes",
            "revision": 2,
            "title": "document-subtypes",
            "prose": "typed subtypes of one document family",
            "source": "borge/habitat-book.borg#document-subtypes",
            "claim": "c-3680603.sub",
            "spec_version": 2,
            "project": "pricklypear-habitat-book",
            "status": "partial",
            "provenance": {"path": "borge/habitat-book.borg#document-subtypes", "commit": "a52780"}
          }
        ]
      }
    }|}
  in
  let note_row_json =
    {|{
      "path": "data.note.u.alice.welcome",
      "kind": "note",
      "body": {
        "uuid": "u-note-1",
        "revision": 3,
        "slug": "welcome",
        "garden": "alice",
        "title": "Garden welcome",
        "prose": "A note the gardener owns.",
        "children": [
          {"uuid": "u-note-2", "slug": "welcome/sub", "title": "Sub", "prose": "child"}
        ]
      }
    }|}
  in
  (match Http.project_document_view borge_row_json with
  | Error msg -> check ("http project borge failed: " ^ msg) false
  | Ok hv ->
      check "http project borge subtype" (hv.subtype = Borge_subtype);
      check "http project borge status" (hv.status = Some "implemented");
      check "http project borge provenance"
        (hv.provenance = Some { path = "borge/habitat-book.borg"; commit = "975a25" });
      check "http project borge child count" (List.length hv.children = 1);
      let c = List.hd hv.children in
      check "http project borge child status" (c.status = Some "partial");
      check "http project borge child provenance"
        (c.provenance = Some { path = "borge/habitat-book.borg#document-subtypes"; commit = "a52780" }));
  (match Http.project_document_view note_row_json with
  | Error msg -> check ("http project note failed: " ^ msg) false
  | Ok hv ->
      check "http project note subtype" (hv.subtype = Note_subtype);
      check "http project note title" (hv.title = "Garden welcome");
      check "http project note status none" (hv.status = None);
      check "http project note provenance none" (hv.provenance = None);
      check "http project note child count" (List.length hv.children = 1));

  (* Evaluate real libs/book/lib.pp (book/doc-view) through OCaml (doc/view) prim *)
  let prims = Primitives.make_with_defaults () in
  let env = Env.create () in
  Hashtbl.iter (fun name _ -> Env.define env name (Ast.VPrim name)) prims;
  let eval_form e =
    Control_rim.run ~prims (fun () ->
        Eval.eval ~budget:(Eval.make_budget ()) ~prims:Eval.empty_prims env e)
  in
  let book_src = read_file (find_up 0 "libs/book/lib.pp" (Sys.getcwd ())) in
  ignore (eval_form (find_define book_src "book/doc-view"));
  let b_view_val =
    eval_form
      (Ast.App (Ast.Var "book/doc-view", [ Ast.Lit (Ast.VStr borge_row_json) ]))
  in
  let n_view_val =
    eval_form
      (Ast.App (Ast.Var "book/doc-view", [ Ast.Lit (Ast.VStr note_row_json) ]))
  in
  let b_json =
    Control_rim.run ~prims (fun () ->
        Eval.eval ~budget:(Eval.make_budget ()) ~prims:Eval.empty_prims env
          (Ast.App (Ast.Var "json-emit", [ Ast.Lit b_view_val ])))
  in
  let n_json =
    Control_rim.run ~prims (fun () ->
        Eval.eval ~budget:(Eval.make_budget ()) ~prims:Eval.empty_prims env
          (Ast.App (Ast.Var "json-emit", [ Ast.Lit n_view_val ])))
  in
  (match b_json with
  | Ast.VStr s -> (
      match Yojson.Safe.from_string s with
      | `Assoc kvs ->
          check "book/doc-view borge subtype"
            (List.assoc_opt "subtype" kvs = Some (`String "BorgeDocument"));
          check "book/doc-view borge status"
            (List.assoc_opt "status" kvs = Some (`String "implemented"));
          (match List.assoc_opt "children" kvs with
          | Some (`List [ `Assoc child_kvs ]) ->
              check "book/doc-view borge child status"
                (List.assoc_opt "status" child_kvs = Some (`String "partial"));
              check "book/doc-view borge child provenance"
                (List.assoc_opt "provenance" child_kvs
                 = Some
                     (`Assoc
                       [
                         ("path", `String "borge/habitat-book.borg#document-subtypes");
                         ("commit", `String "a52780");
                       ]))
          | _ -> check "book/doc-view borge nested child" false)
      | _ -> check "book/doc-view borge json object" false)
  | _ -> check "book/doc-view borge string" false);
  match n_json with
  | Ast.VStr s -> (
      match Yojson.Safe.from_string s with
      | `Assoc kvs ->
          check "book/doc-view note subtype"
            (List.assoc_opt "subtype" kvs = Some (`String "NoteDocument"));
          check "book/doc-view note status null"
            (List.assoc_opt "status" kvs = Some `Null);
          check "book/doc-view note provenance null"
            (List.assoc_opt "provenance" kvs = Some `Null)
      | _ -> check "book/doc-view note json object" false)
  | _ -> check "book/doc-view note string" false

(* ---- (2) Real libs/notes/lib.pp + OCaml Crud runtime refusal ---- *)

let test_real_notes_runtime_refusal () =
  let prims = Primitives.make_with_defaults () in
  let store_note_rows = ref 0 in
  let store_claims = ref 0 in
  let store_projection_versions = ref 0 in
  let written_paths = ref [] in

  (* Stateful mock backing store behind the real libs/notes/lib.pp code *)
  Primitives.register prims "whoami" (fun _ -> Ast.VStr "alice");
  Primitives.register prims "tree/garden-root" (fun _ -> Ast.VStr "data.note.u.alice");
  Primitives.register prims "tree/path-label" (fun args ->
      match args with
      | [ Ast.VStr s ] ->
          let b = Bytes.of_string (String.lowercase_ascii s) in
          for i = 0 to Bytes.length b - 1 do
            let c = Bytes.get b i in
            if not ((c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_') then
              Bytes.set b i '_'
          done;
          Ast.VStr (Bytes.unsafe_to_string b)
      | _ -> Ast.VStr "x");
  Primitives.register prims "tree/upsert" (fun args ->
      let path, kind, type_name, body_json =
        match args with
        | [ Ast.VStr p; Ast.VStr k; Ast.VStr t; Ast.VStr b ] -> (p, k, t, b)
        | [ Ast.VStr p; Ast.VStr k; Ast.VStr t; _ ] -> (p, k, t, "{}")
        | _ -> ("", "", "", "{}")
      in
      match DS.refuse_note_write_on_body ~path ~kind ~type_name ~body_json with
      | Error msg ->
          raise
            (Ast.Interp_error
               (Ast.Prim_error ("tree/upsert", msg, "wrong-subtype")))
      | Ok () ->
          if kind = "note" then incr store_note_rows;
          if DS.classify_path path = Some Borge_subtype then begin
            incr store_claims;
            incr store_projection_versions
          end;
          written_paths := path :: !written_paths;
          Ast.VStr path);
  Primitives.register prims "tree/put" (fun args ->
      incr store_claims;
      incr store_projection_versions;
      match args with Ast.VStr p :: _ -> Ast.VStr p | _ -> Ast.VStr "");
  Primitives.register prims "create" (fun args ->
      incr store_note_rows;
      match args with _ -> Ast.VStr "created-id");
  Primitives.register prims "update" (fun _ ->
      incr store_note_rows;
      Ast.VStr "updated-id");
  (* with-transaction special form calls __with_transaction__ prim *)
  Primitives.register prims "__with_transaction__" (fun args ->
      match args with
      | [ Ast.VLambda _ as fn ] ->
          Eval.apply ~budget:(Eval.make_budget ()) ~prims:Eval.empty_prims fn []
      | _ -> Ast.VNil);
  Primitives.register prims "redirect" (fun args ->
      match args with [ Ast.VStr u ] -> Ast.VStr ("redirect:" ^ u) | _ -> Ast.VNil);

  let env = Env.create () in
  Hashtbl.iter (fun name _ -> Env.define env name (Ast.VPrim name)) prims;
  let eval_form e =
    Control_rim.run ~prims (fun () ->
        Eval.eval ~budget:(Eval.make_budget ()) ~prims:Eval.empty_prims env e)
  in
  let eval_str s =
    List.fold_left (fun _ f -> eval_form f) Ast.VNil (Reader.read_all s)
  in

  (* Load real std, outline, and notes save functions *)
  let std_src = read_file (find_up 0 "libs/std/lib.pp" (Sys.getcwd ())) in
  let outline_src = read_file (find_up 0 "libs/outline/lib.pp" (Sys.getcwd ())) in
  let notes_src = read_file (find_up 0 "libs/notes/lib.pp" (Sys.getcwd ())) in
  List.iter
    (fun name -> ignore (eval_form (find_define std_src name)))
    [ "dict-set*" ];
  List.iter
    (fun name -> ignore (eval_form (find_define outline_src name)))
    [ "outline/valid?"; "outline/decode" ];
  (* Minimal stubs for DB-read / transaction / reindex helpers *)
  ignore
    (eval_str
       {|
       (define notes/tree/enabled? (lambda () #t))
       (define notes/doc/row (lambda (slug) ()))
       (define notes/get (lambda (slug) ()))
       (define notes/get-title (lambda (r) ""))
       (define notes/get-tags (lambda (r) ""))
       (define notes/get-kind (lambda (r) "note"))
       (define notes/get-day (lambda (r) ""))
       (define notes/tree/ensure-folder (lambda (r u) r))
       (define notes/tree/ensure-chain (lambda (r segs) r))
       (define notes/tree/split-folder (lambda (f) ()))
       (define notes/tree/save-outline (lambda (p o) p))
       (define notes/doc/set-folder (lambda (s f) 0))
       (define roam/reindex (lambda (s o) 0))
       |});
  List.iter
    (fun name -> ignore (eval_form (find_define notes_src name)))
    [
      "notes/doc/assert-note-target";
      "notes/doc/coerce-outline";
      "notes/doc/vis-valid?";
      "notes/doc/row-vis";
      "notes/doc/next-vis";
      "notes/doc/row-folder";
      "notes/doc/row-path";
      "notes/tree/root";
      "notes/tree/note-path";
      "notes/doc/upsert-in";
      "notes/doc/upsert";
      "notes/upsert";
      "notes/do-save";
    ];

  let valid_outline =
    Ast.VList
      [
        Ast.VStr "root";
        Ast.VStr "Title";
        Ast.VStr "Body";
        Ast.VStr "";
        Ast.VList [];
      ]
  in

  let assert_notes_refuses label expr =
    let before_notes = !store_note_rows in
    let before_claims = !store_claims in
    let before_proj = !store_projection_versions in
    let refused_wrong_subtype =
      try
        ignore (eval_form expr);
        false
      with
      | Ast.Interp_error (Ast.User_error (_, "wrong-subtype"))
      | Ast.Interp_error (Ast.Prim_error (_, _, "wrong-subtype")) ->
          true
      | Ast.Interp_error err ->
          Printf.eprintf "FAIL %s: unexpected interp_error: %s\n%!" label
            (Ast.pp_interp_error err);
          false
    in
    check (label ^ " refused with wrong-subtype") refused_wrong_subtype;
    check (label ^ " wrote 0 note rows") (!store_note_rows = before_notes);
    check (label ^ " wrote 0 claims") (!store_claims = before_claims);
    check (label ^ " wrote 0 projection versions")
      (!store_projection_versions = before_proj)
  in

  let call fn args = Ast.App (Ast.Var fn, List.map (fun a -> Ast.Lit a) args) in
  assert_notes_refuses "notes/doc/upsert refuses data.book.* slug"
    (call "notes/doc/upsert"
       [ Ast.VStr "data.book.ch.habitat-book"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "note"; Ast.VStr "" ]);
  assert_notes_refuses "notes/doc/upsert refuses spec.* slug"
    (call "notes/doc/upsert"
       [ Ast.VStr "spec.pp.habitat-book"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "note"; Ast.VStr "" ]);
  assert_notes_refuses "notes/doc/upsert refuses spec_work.* slug"
    (call "notes/doc/upsert"
       [ Ast.VStr "spec_work.card.3680603"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "note"; Ast.VStr "" ]);
  assert_notes_refuses "notes/doc/upsert refuses .borg slug"
    (call "notes/doc/upsert"
       [ Ast.VStr "borge/habitat-book.borg"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "note"; Ast.VStr "" ]);
  assert_notes_refuses "notes/doc/upsert refuses kind=borge"
    (call "notes/doc/upsert"
       [ Ast.VStr "ordinary-slug"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "borge"; Ast.VStr "" ]);
  assert_notes_refuses "notes/doc/upsert refuses kind=BorgeDocument"
    (call "notes/doc/upsert"
       [ Ast.VStr "ordinary-slug"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "BorgeDocument"; Ast.VStr "" ]);
  assert_notes_refuses "notes/upsert refuses book-chapter kind"
    (call "notes/upsert"
       [ Ast.VStr "chapter-slug"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "book-chapter"; Ast.VStr "" ]);
  assert_notes_refuses "notes/do-save refuses data.book.* target"
    (call "notes/do-save"
       [ Ast.VStr "data.book.ch.habitat-book"; Ast.VStr "[\"root\",\"T\",\"B\",\"\",[]]" ]);
  assert_notes_refuses "notes/doc/upsert-in refuses data.book.* folder"
    (call "notes/doc/upsert-in"
       [ Ast.VStr "ch"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "note"; Ast.VStr ""; Ast.VStr "data.book.ch" ]);
  assert_notes_refuses "notes/doc/upsert refuses data.book.ch.foo slug"
    (call "notes/doc/upsert"
       [ Ast.VStr "data.book.ch.foo"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "note"; Ast.VStr "" ]);
  assert_notes_refuses "notes/doc/upsert refuses foo.borg slug"
    (call "notes/doc/upsert"
       [ Ast.VStr "foo.borg"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "note"; Ast.VStr "" ]);
  assert_notes_refuses "notes/doc/upsert-in refuses spec.foo folder"
    (call "notes/doc/upsert-in"
       [ Ast.VStr "ch"; Ast.VStr "T"; valid_outline;
         Ast.VStr ""; Ast.VStr "note"; Ast.VStr ""; Ast.VStr "spec.foo" ]);
  assert_notes_refuses "notes/doc/assert-note-target refuses path=spec.foo"
    (call "notes/doc/assert-note-target"
       [ Ast.VStr "spec.foo"; Ast.VStr "ok"; Ast.VStr "note" ]);
  assert_notes_refuses "notes/doc/assert-note-target refuses bare path=spec"
    (call "notes/doc/assert-note-target"
       [ Ast.VStr "spec"; Ast.VStr "ok"; Ast.VStr "note" ]);
  assert_notes_refuses "notes/doc/assert-note-target refuses bare path=borge"
    (call "notes/doc/assert-note-target"
       [ Ast.VStr "borge"; Ast.VStr "ok"; Ast.VStr "note" ]);

  (* Legitimate NoteDocument save through the EXACT SAME real notes/doc/upsert succeeds *)
  let ok_res =
    eval_form
      (call "notes/doc/upsert"
         [ Ast.VStr "welcome"; Ast.VStr "Garden welcome"; valid_outline;
           Ast.VStr ""; Ast.VStr "note"; Ast.VStr "2026-12-05" ])
  in
  check "notes/doc/upsert accepts NoteDocument" (ok_res = Ast.VStr "welcome");
  check "notes/doc/upsert wrote 1 note row" (!store_note_rows = 1);
  check "notes/doc/upsert wrote 0 claims" (!store_claims = 0);
  check "notes/doc/upsert wrote 0 projection versions" (!store_projection_versions = 0);

  (* Finding 2 regression: plain personal slug "borge" and garden folder "spec" succeed *)
  let ok_borge_in_spec =
    eval_form
      (call "notes/doc/upsert-in"
         [ Ast.VStr "borge"; Ast.VStr "My Borge notes"; valid_outline;
           Ast.VStr ""; Ast.VStr "note"; Ast.VStr ""; Ast.VStr "spec" ])
  in
  check "notes/doc/upsert-in accepts slug=borge in folder=spec"
    (ok_borge_in_spec = Ast.VStr "borge");
  let ok_borge_upsert =
    eval_form
      (call "notes/doc/upsert"
         [ Ast.VStr "borge"; Ast.VStr "My Borge notes"; valid_outline;
           Ast.VStr ""; Ast.VStr "note"; Ast.VStr "" ])
  in
  check "notes/doc/upsert accepts slug=borge" (ok_borge_upsert = Ast.VStr "borge");
  let ok_borge_dosave =
    eval_form
      (call "notes/do-save"
         [ Ast.VStr "borge"; Ast.VStr "[\"root\",\"My Borge notes\",\"B\",\"\",[]]" ])
  in
  check "notes/do-save accepts slug=borge" (ok_borge_dosave = Ast.VStr "redirect:/notes?slug=borge");
  let ok_spec_in_borge =
    eval_form
      (call "notes/doc/upsert-in"
         [ Ast.VStr "spec"; Ast.VStr "My Spec notes"; valid_outline;
           Ast.VStr ""; Ast.VStr "note"; Ast.VStr ""; Ast.VStr "borge" ])
  in
  check "notes/doc/upsert-in accepts slug=spec in folder=borge"
    (ok_spec_in_borge = Ast.VStr "spec");
  check "legitimate borge/spec notes wrote 0 claims" (!store_claims = 0);
  check "legitimate borge/spec notes wrote 0 projection versions"
    (!store_projection_versions = 0);

  (* Direct OCaml Document_subtype.refuse_non_note_path & refuse_note_write_on_body checks *)
  check "refuse_non_note_path allows slug=borge folder=spec on data.note.*"
    (Result.is_ok
       (DS.refuse_non_note_path ~slug:"borge" ~folder:"spec" ~kind:"note"
          "data.note.u.alice.spec.borge"));
  check "refuse_non_note_path refuses slug=data.book.ch.foo"
    (Result.is_error (DS.refuse_non_note_path ~slug:"data.book.ch.foo" ""));
  check "refuse_non_note_path refuses slug=foo.borg"
    (Result.is_error (DS.refuse_non_note_path ~slug:"foo.borg" ""));
  check "refuse_non_note_path refuses path=spec.foo"
    (Result.is_error (DS.refuse_non_note_path "spec.foo"));
  check "refuse_non_note_path refuses bare path=spec"
    (Result.is_error (DS.refuse_non_note_path "spec"));
  check "refuse_non_note_path refuses bare path=borge"
    (Result.is_error (DS.refuse_non_note_path "borge"));

  (* Finding 1 regression: book-chapter / book-loader-canary writes with kind="note" are ALLOWED,
     while generic note writes (type_name="note" or type_name="") on data.book.* are REFUSED *)
  check "refuse_note_write_on_body allows kind=note type_name=book-chapter on data.book.ch.foo"
    (Result.is_ok
       (DS.refuse_note_write_on_body ~path:"data.book.ch.foo" ~kind:"note"
          ~type_name:"book-chapter"
          ~body_json:{|{"node":"chapter","chapter":"foo","title":"Foo"}|}));
  check "refuse_note_write_on_body allows kind=note type_name=book-loader-canary"
    (Result.is_ok
       (DS.refuse_note_write_on_body
          ~path:"data.note.u.alice.book_loader_canary" ~kind:"note"
          ~type_name:"book-loader-canary"
          ~body_json:{|{"node":"book-loader-canary","title":"canary"}|}));
  check "refuse_note_write_on_body refuses kind=note type_name=note on data.book.ch.foo"
    (Result.is_error
       (DS.refuse_note_write_on_body ~path:"data.book.ch.foo" ~kind:"note"
          ~type_name:"note" ~body_json:{|{"slug":"foo","title":"t"}|}));
  check "refuse_note_write_on_body refuses kind=note type_name='' on data.book.ch.foo"
    (Result.is_error
       (DS.refuse_note_write_on_body ~path:"data.book.ch.foo" ~kind:"note"
          ~type_name:"" ~body_json:{|{"slug":"foo","title":"t"}|}));
  check "refuse_note_write_on_body refuses kind=note type_name='' with claim+spec_version"
    (Result.is_error
       (DS.refuse_note_write_on_body ~path:"data.note.u.alice.foo" ~kind:"note"
          ~type_name:"" ~body_json:{|{"slug":"foo","claim":"c-1","spec_version":2}|}));

  (* Direct OCaml Crud write guards refuse BEFORE DB connection (no_db store) *)
  let no_db_store =
    Store.make ~cfg:(Store.config_from_env ())
      ~branch_id:"00000000-0000-0000-0000-000000000001" ()
  in
  let reaches_no_db f =
    try
      ignore (f ());
      false
    with
    | Ast.Interp_error (Ast.Prim_error ("tree/upsert", msg, "failed")) ->
        msg = "failed: no DB"
    | _ -> false
  in
  check "Crud.tree_upsert_outcome allows kind=note type_name=book-chapter on data.book.ch.foo past guard to DB step"
    (reaches_no_db (fun () ->
         Crud.tree_upsert_outcome no_db_store ~path:"data.book.ch.foo"
           ~kind:"note" ~type_name:"book-chapter"
           ~body_json:{|{"node":"chapter","chapter":"foo"}|} ~author:"alice"));
  (match
     Crud.tree_upsert_outcome no_db_store ~path:"data.book.ch.foo"
       ~kind:"note" ~type_name:""
       ~body_json:{|{"slug":"foo","title":"t"}|} ~author:"alice"
   with
  | Error msg ->
      check "Crud.tree_upsert_outcome refuses kind=note type_name='' on data.book.ch.foo before DB"
        (String.length msg > 0 && msg <> "no_db")
  | Ok _ -> check "Crud.tree_upsert_outcome refused kind=note type_name='' on data.book.ch.foo" false);
  (match
     Crud.tree_upsert_outcome no_db_store ~path:"data.book.ch.habitat-book"
       ~kind:"note" ~type_name:"note"
       ~body_json:{|{"slug":"habitat-book","title":"t"}|} ~author:"alice"
   with
  | Error msg ->
      check "Crud.tree_upsert_outcome refuses data.book.* before DB"
        (String.length msg > 0 && msg <> "no_db")
  | Ok _ -> check "Crud.tree_upsert_outcome refused data.book.*" false);
  (match
     Crud.create_outcome no_db_store ~type_name:"note"
       ~fields_json:{|{"slug":"spec.pp.habitat","kind":"borge"}|} ~author:"alice"
   with
  | Crud.W_rejected msg ->
      check "Crud.create_outcome refuses Borge note payload before DB"
        (String.length msg > 0)
  | _ -> check "Crud.create_outcome refused Borge note payload" false);
  (match
     Crud.update_outcome no_db_store ~type_name:"note" ~id:"id-1"
       ~fields_json:{|{"slug":"ok","claim":"c-1","spec_version":3}|} ~caller:"alice"
   with
  | Crud.W_rejected msg ->
      check "Crud.update_outcome refuses claim/spec_version note payload before DB"
        (String.length msg > 0)
  | _ -> check "Crud.update_outcome refused claim/spec_version payload" false);

  (* Model-level save_note checks: refuses Borge, refuses stale revision, bumps on ok *)
  expect_refusal "save_note refuses BorgeDocument"
    (save_note ~expected_revision:2 (mk_borge ()));
  (match save_note ~expected_revision:2 (mk_borge ()) with
  | Error (Wrong_subtype Borge_subtype, eff) ->
      check "save_note Borge refusal zero effects" (effects_are_zero eff)
  | _ -> check "save_note Borge refusal error tag" false);
  expect_refusal "save_note refuses stale expected_revision"
    (save_note ~expected_revision:2 (mk_note ~revision:3 ()));
  (match save_note ~expected_revision:2 (mk_note ~revision:3 ()) with
  | Error (Stale_revision { expected = 2; actual = 3 }, eff) ->
      check "save_note stale revision error tag" (effects_are_zero eff)
  | _ -> check "save_note stale revision error tag" false);
  let saved_doc, saved_eff =
    expect_ok "save_note accepts matching NoteDocument"
      (save_note ~expected_revision:3 (mk_note ~revision:3 ()))
  in
  check "save_note bumps revision" ((common_of saved_doc).revision = 4);
  check "save_note accounts 1 note row and 0 claims"
    (saved_eff.note_rows = 1 && saved_eff.claims = 0 && saved_eff.projection_versions = 0)

(* ---- (3) edit_borge against the REAL `borge` CLI parser ---- *)

let test_edit_borge_with_real_borge_cli () =
  let current = ref (mk_borge ~spec_version:7 ~claim:"c-3680603" ()) in
  let claim_versions = ref [] in
  let projection_versions = ref 0 in
  let git_writes = ref [] in
  let card_pins : (string, int) Hashtbl.t = Hashtbl.create 4 in
  Hashtbl.replace card_pins "card-alpha" 7;
  Hashtbl.replace card_pins "card-beta" 7;

  let pins_untouched () =
    Hashtbl.find_opt card_pins "card-alpha" = Some 7
    && Hashtbl.find_opt card_pins "card-beta" = Some 7
  in

  let apply_edit ~expected_claim ~expected_spec_version ~revised_text ~parse =
    match
      edit_borge ~expected_claim ~expected_spec_version ~revised_text ~parse !current
    with
    | Error _ as err -> err
    | Ok (updated, eff) as ok ->
        current := updated;
        (match updated with
        | Borge b -> claim_versions := b.spec_version :: !claim_versions
        | Note _ -> ());
        projection_versions := !projection_versions + eff.projection_versions;
        git_writes := revised_text :: !git_writes;
        ok
  in

  let valid_borg_text =
    {|(project pricklypear-habitat-book
 (doc "Updated chapter doc")
 (status implemented)
 (section habitat-book
  (doc "One spec, two projections.")
  (status implemented)
  (subsection document-subtypes
   (doc "notes and Borge as typed subtypes of one document family")
   (status implemented))))
|}
  in

  (* 3a. Malformed .borg (unterminated string) -> real `borge` fails, zero writes, zero pin moves *)
  let bad_unterminated = "(project broken (section s (doc \"unclosed\n" in
  (match
     apply_edit ~expected_claim:"c-3680603" ~expected_spec_version:7
       ~revised_text:bad_unterminated ~parse:borge_cli_parse
   with
  | Error (Parse_failed msg, eff) ->
      check "real borge rejects unterminated string"
        (String.length msg > 0 && effects_are_zero eff);
      check "unterminated writes no claim" (!claim_versions = []);
      check "unterminated writes no projection" (!projection_versions = 0);
      check "unterminated writes no git" (!git_writes = []);
      check "unterminated moves no card pins" (pins_untouched ())
  | _ -> check "real borge rejects unterminated string" false);

  (* 3b. Malformed .borg (extra closing paren) -> real `borge` fails, zero writes, zero pin moves *)
  let bad_parens = "(project broken (section s (doc \"ok\"))))\n" in
  (match
     apply_edit ~expected_claim:"c-3680603" ~expected_spec_version:7
       ~revised_text:bad_parens ~parse:borge_cli_parse
   with
  | Error (Parse_failed _, eff) ->
      check "real borge rejects unbalanced parens" (effects_are_zero eff);
      check "unbalanced parens moves no card pins" (pins_untouched ())
  | _ -> check "real borge rejects unbalanced parens" false);

  (* 3c. Plain non-borg prose -> rejected, zero writes, zero pin moves *)
  (match
     apply_edit ~expected_claim:"c-3680603" ~expected_spec_version:7
       ~revised_text:"plain text with no borg structure" ~parse:borge_cli_parse
   with
  | Error (Parse_failed _, eff) ->
      check "real borge rejects non-borg text" (effects_are_zero eff);
      check "non-borg text moves no card pins" (pins_untouched ())
  | _ -> check "real borge rejects non-borg text" false);

  (* 3d. Stale expected_spec_version refused BEFORE parse is called *)
  let parse_called = ref false in
  let spy_parse txt =
    parse_called := true;
    borge_cli_parse txt
  in
  (match
     apply_edit ~expected_claim:"c-3680603" ~expected_spec_version:6
       ~revised_text:valid_borg_text ~parse:spy_parse
   with
  | Error (Stale_version { expected = 6; actual = 7 }, eff) ->
      check "stale spec_version refused before parse"
        ((not !parse_called) && effects_are_zero eff);
      check "stale spec_version writes nothing"
        (!claim_versions = [] && !projection_versions = 0 && !git_writes = []
        && pins_untouched ())
  | _ -> check "stale spec_version refused before parse" false);

  (* 3e. Wrong expected_claim refused BEFORE parse is called *)
  parse_called := false;
  (match
     apply_edit ~expected_claim:"c-other" ~expected_spec_version:7
       ~revised_text:valid_borg_text ~parse:spy_parse
   with
  | Error (Claim_mismatch { expected = "c-other"; actual = "c-3680603" }, eff) ->
      check "wrong claim refused before parse"
        ((not !parse_called) && effects_are_zero eff);
      check "wrong claim writes nothing"
        (!claim_versions = [] && !projection_versions = 0 && !git_writes = []
        && pins_untouched ())
  | _ -> check "wrong claim refused before parse" false);

  (* 3f. edit_borge on NoteDocument refused BEFORE parse *)
  parse_called := false;
  (match
     edit_borge ~expected_claim:"c-3680603" ~expected_spec_version:7
       ~revised_text:valid_borg_text ~parse:spy_parse (mk_note ())
   with
  | Error (Wrong_subtype Note_subtype, eff) ->
      check "edit_borge refuses NoteDocument before parse"
        ((not !parse_called) && effects_are_zero eff)
  | _ -> check "edit_borge refuses NoteDocument before parse" false);

  (* 3g. Valid .borg text passes real `borge parse --json`, bumps spec_version, moves 0 pins *)
  let updated, eff =
    expect_ok "valid borge edit via real borge CLI"
      (apply_edit ~expected_claim:"c-3680603" ~expected_spec_version:7
         ~revised_text:valid_borg_text ~parse:borge_cli_parse)
  in
  (match updated with
  | Borge b ->
      check "accepted edit bumps spec_version 7 -> 8" (b.spec_version = 8);
      check "accepted edit records revised raw_borge"
        (b.raw_borge = Some valid_borg_text);
      (match b.borge_ast with
      | Some (`Assoc kvs) ->
          check "accepted edit stores real borge AST valid=true"
            (List.assoc_opt "valid" kvs = Some (`Bool true));
          check "accepted edit stores real borge project name"
            (List.assoc_opt "project" kvs = Some (`String "pricklypear-habitat-book"))
      | _ -> check "accepted edit stores real borge AST" false)
  | Note _ -> check "accepted edit stays Borge" false);
  check "accepted edit writes 1 claim, 1 projection, 1 git, 0 pins"
    (eff.claims = 1 && eff.projection_versions = 1 && eff.git_writes = 1
   && eff.card_pins = 0 && eff.note_rows = 0);
  check "accepted edit leaves existing card pins untouched" (pins_untouched ());
  check "stateful log recorded version 8" (!claim_versions = [ 8 ]);

  (* 3h. Replaying the old expected_spec_version=7 after version bumped to 8 is refused *)
  match
    apply_edit ~expected_claim:"c-3680603" ~expected_spec_version:7
      ~revised_text:valid_borg_text ~parse:borge_cli_parse
  with
  | Error (Stale_version { expected = 7; actual = 8 }, eff) ->
      check "post-edit stale spec_version refused"
        (effects_are_zero eff && !claim_versions = [ 8 ] && pins_untouched ())
  | _ -> check "post-edit stale spec_version refused" false

let () =
  Mirage_crypto_rng_unix.use_default ();
  (try
     test_shared_view ();
     test_real_notes_runtime_refusal ();
     test_edit_borge_with_real_borge_cli ()
   with Ast.Interp_error err ->
     incr failures;
     Printf.eprintf "UNCAUGHT Interp_error: %s\n%!" (Ast.pp_interp_error err));
  if !failures > 0 then exit 1
