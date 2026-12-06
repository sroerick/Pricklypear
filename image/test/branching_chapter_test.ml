(* Chapter-level tests for borge/branching.borg.

   The four subsections that were still planned/in-progress now hold real
   code, and this file is the chapter's proof that each one holds:

     S schema-authority  — Types in main, branches read against main's
                           schema; a schema change lands only through the
                           ADDITIVE migration planner (main is authority),
                           payload validation rejects unmerged proposals,
                           and merge_branch copies function_defs only.
     A ast-nodes         — addressable AST nodes: select_path /
                           replace_path over the ast_diff child-path
                           vocabulary, the path-keyed edit script
                           (Sexp_diff.diff/apply), subtree-granular
                           three-way merge (Sexp_merge.merge), and the
                           runtime merge3_hook at the eval boundary.
     O branch-ops        — the ops table's remaining faces: tree face
                           (Store.forest_tree_of_rows + branch/tree prim
                           + /branches/tree), checked delete/rename
                           (Branch_algebra + Store + branch/delete &
                           branch/rename prims + /branches UI), and
                           admin-gated branch/land, plus pull_set staying
                           ONE classifier.
     F file-bridge       — files as PROJECTIONS: parse/materialize byte
                           round-trip, the manifest header, the client
                           ops batch, and Branch_pick.ingest / branch/ingest
                           / branch/defs wiring.

   Every test here runs pure / no-DB (using Control_rim + Eval for runtime prim
   gates):
     dune exec --root=. image/test/branching_chapter_test.exe

   The last test in each group is a BOOK PIN: the subsection the tests above
   prove must be (status implemented) in the chapter and name the module
   that carries the behaviour, so flipping a status back — or dropping the
   code from the book — fails here. *)

open Pricklypear_lisp.Ast

module S = Pricklypear_image_lib.Session
module M_common = Pricklypear_common.Manifest
module B_common = Pricklypear_common.Branch

let i n = Lit (VInt (Int64.of_int n))
let pp e = Pricklypear_lisp.Reader.pp_expr e
let ppf e = Pricklypear_lisp.Reader.pp_expr_flat e

(* --- repo/disk helpers (dune runs from _build/default/image/test; dune
       exec runs from pp/) ------------------------------------------- *)

let rec repo_root n dir =
  if n > 20 then failwith "branching_chapter_test: repo root not found"
  else if Sys.file_exists (Filename.concat dir "pricklypear.borg") then dir
  else
    let nested = Filename.concat dir "pp" in
    if Sys.file_exists (Filename.concat nested "pricklypear.borg") then nested
    else if Filename.dirname dir = dir then
      failwith "branching_chapter_test: repo root not found"
    else repo_root (n + 1) (Filename.dirname dir)

let root = lazy (repo_root 0 (Sys.getcwd ()))

let read_rel rel =
  let path = Filename.concat (Lazy.force root) rel in
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let index_from hay start needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i =
    if i + nn > nh then None
    else if String.sub hay i nn = needle then Some i
    else go (i + 1)
  in
  if nn = 0 then Some start else go start

(* [slice_from ~stop hay needle] = [hay] from the first occurrence of [needle]
   to the next occurrence of [stop], or the end of [hay]. *)
let slice_from ?(stop = "(subsection ") hay needle =
  let nh = String.length hay and nn = String.length needle in
  match index_from hay 0 needle with
  | None -> failwith ("branching_chapter_test: missing " ^ needle)
  | Some start -> (
      match index_from hay (start + nn) stop with
      | None -> String.sub hay start (nh - start)
      | Some end_ -> String.sub hay start (end_ - start))

(* The subsection block for [name] in borge/branching.borg. *)
let subsection name =
  slice_from ~stop:"(subsection " (read_rel "borge/branching.borg")
    ("(subsection " ^ name)

let check_implemented ~name ~files =
  let body = subsection name in
  Alcotest.(check bool)
    (Printf.sprintf "branching/%s is (status implemented)" name)
    true (contains body "(status implemented)");
  List.iter
    (fun f ->
       Alcotest.(check bool)
         (Printf.sprintf "branching/%s implements %s" name f)
         true (contains body f))
    files

(* --- runtime session / prim eval helpers (no DB) --------------------- *)

let main_id = "00000000-0000-0000-0000-000000000001"

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let make_session ~username ?(branch_name = "main") ?(admin = false)
    ?(delegated = false) ?(locked = false) () =
  let saved = Sys.getenv_opt "PP_PROFILE" in
  Unix.putenv "PP_PROFILE" "";
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "PP_PROFILE" (Option.value saved ~default:""))
    (fun () ->
      let manifest =
        M_common.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
          ~branch_name ~boot_mode:M_common.Boot_on_connect
          ~image_version:"test" ()
      in
      let store =
        Pricklypear_image_lib.Store.make
          ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
          ~branch_id:main_id ()
      in
      let t = S.make ~manifest ~store () in
      t.is_admin <- admin;
      t.delegated <- delegated;
      t.agent_branch_lock <- locked;
      t)

let call t name (args : value list) =
  let prims = t.S.eval_state.prims in
  let env = t.S.eval_state.env in
  Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
      Pricklypear_lisp.Eval.eval
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        ~prims:Pricklypear_lisp.Eval.empty_prims env
        (App (Var name, List.map (fun v -> Lit v) args)))

let assert_prim_error ~substr label t name args =
  try
    let v = call t name args in
    Alcotest.failf "%s: expected Prim_error containing %S, got %s" label substr
      (Pricklypear_lisp.Reader.pp_value v)
  with Interp_error _ as exn ->
    let msg = Pricklypear_image_lib.Session.pp_interp_exn exn in
    Alcotest.(check bool)
      (Printf.sprintf "%s error mentions %S (got: %s)" label substr msg)
      true (contains (String.lowercase_ascii msg) (String.lowercase_ascii substr))

(* --- S: schema-authority ------------------------------------------- *)

module TS = Pricklypear_image_lib.Tree_store

let main_schema ?(migrated = true) fields vers =
  { TS.fields; schema_vers = vers; migrated }

let test_plan_additive_appends () =
  match
    TS.plan_type_migration
      ~main:(Some (main_schema [ "a"; "b" ] 3))
      ~proposal:[ "a"; "b"; "c" ]
  with
  | Ok p ->
      Alcotest.(check (list string)) "only the new field is added"
        [ "c" ] p.TS.added_fields;
      Alcotest.(check (list string)) "main's field order survives"
        [ "a"; "b"; "c" ] p.TS.next_fields;
      Alcotest.(check int) "schema_vers bumps once" 4 p.TS.next_schema_vers
  | Error msg -> Alcotest.fail ("additive append refused: " ^ msg)

let test_plan_refuses_removal () =
  match
    TS.plan_type_migration
      ~main:(Some (main_schema [ "a"; "b" ] 3))
      ~proposal:[ "a" ]
  with
  | Ok _ -> Alcotest.fail "a branch proposal must never drop a main field"
  | Error msg ->
      Alcotest.(check bool) "the refusal names the additive law" true
        (contains msg "non-additive");
      Alcotest.(check bool) "and the dropped field" true (contains msg "b")

let test_plan_noop_and_first_declaration () =
  (match
     TS.plan_type_migration
       ~main:(Some (main_schema [ "a"; "b" ] 3))
       ~proposal:[ "a"; "a"; "b" ]
   with
  | Ok p ->
      Alcotest.(check (list string)) "nothing new" [] p.TS.added_fields;
      Alcotest.(check int) "no bump" 3 p.TS.next_schema_vers
  | Error msg -> Alcotest.fail ("identical proposal refused: " ^ msg));
  match TS.plan_type_migration ~main:None ~proposal:[ "x"; "y" ] with
  | Ok p ->
      Alcotest.(check (list string)) "a brand-new type lands whole"
        [ "x"; "y" ] p.TS.next_fields;
      Alcotest.(check int) "first schema_vers" 1 p.TS.next_schema_vers
  | Error msg -> Alcotest.fail ("first declaration refused: " ^ msg)

let test_validate_tolerates_a_behind_branch () =
  let branch = main_schema [ "a" ] 1 in
  let main = Some (main_schema [ "a"; "b" ] 2) in
  (match TS.validate_field_against_schemas ~type_name:"t" ~branch ~main ~field:"b" with
   | Ok () -> ()
   | Error msg ->
       Alcotest.fail ("a field main already carries must work: " ^ msg));
  match TS.validate_field_against_schemas ~type_name:"t" ~branch ~main ~field:"zzz" with
  | Ok () -> Alcotest.fail "an unknown field must be refused"
  | Error msg ->
      Alcotest.(check bool) "the message names the field" true
        (contains msg "zzz");
      Alcotest.(check bool) "and both schema_vers" true
        (contains msg "schema_vers=1" && contains msg "schema_vers=2")

let test_validate_fields_payload () =
  (* A branch behind main (missing main's additive field "b") writes its own
     subset without error; an unmigrated branch proposal field "extra" is
     rejected against main's schema. *)
  let behind_branch = main_schema ~migrated:true [ "a" ] 1 in
  let main = Some (main_schema ~migrated:true [ "a"; "b" ] 2) in
  (match
     TS.validate_fields_against_schemas ~type_name:"t" ~branch:behind_branch
       ~main {|{"a":"ok"}|}
   with
  | Ok () -> ()
  | Error msg ->
      Alcotest.fail ("behind branch subset write must succeed: " ^ msg));
  let unmigrated_branch = main_schema ~migrated:false [ "a"; "extra" ] 3 in
  match
    TS.validate_fields_against_schemas ~type_name:"t" ~branch:unmigrated_branch
      ~main {|{"a":"ok","extra":"bad"}|}
  with
  | Ok () ->
      Alcotest.fail "unmigrated proposal field must be rejected against main"
  | Error msg ->
      Alcotest.(check bool) "rejection names unmerged field" true
        (contains msg "extra");
      Alcotest.(check bool) "and schema_vers" true
        (contains msg "schema_vers=3" && contains msg "schema_vers=2")

(* merge's scope: function_defs only — type_defs travel through the additive
   migrator above, never through a merge copy. Pinned structurally so a
   merge cannot quietly start copying schemas. *)
let test_merge_never_copies_type_defs () =
  let store = read_rel "image/lib/store_branch.ml" in
  let body = slice_from ~stop:"let diff_branches" store "let merge_branch" in
  Alcotest.(check bool) "merge_branch reads fn_rel only" true
    (contains body "Store_common.fn_rel ()"
     && contains body "Tree_store.upsert_fn");
  Alcotest.(check bool) "merge_branch never reads ty_rel" false
    (contains body "ty_rel");
  Alcotest.(check bool) "merge_branch never upserts a type" false
    (contains body "upsert_type");
  Alcotest.(check bool) "merge_branch never writes type_defs" false
    (contains body "INSERT INTO type_defs")

let test_schema_authority_book_pin () =
  check_implemented ~name:"schema-authority"
    ~files:
      [ "image/lib/tree_store.ml"; "image/lib/store_branch.ml";
        "image/test/branching_chapter_test.ml" ]

(* --- A: ast-nodes --------------------------------------------------- *)

module P = Pricklypear_lisp.Ast_path
module D = Pricklypear_lisp.Sexp_diff
module M = Pricklypear_lisp.Sexp_merge

let lambda_body = Lambda ([ "x" ], App (Var "f", [ Var "x"; i 2 ]))
let path = [ P.LambdaBody; P.AppArg 1 ]

let test_select_path () =
  Alcotest.(check string) "path vocabulary matches ast_diff's labels"
    "lambda.body.app.arg[1]" (P.path_to_string path);
  match P.select_path lambda_body path with
  | Some e -> Alcotest.(check string) "addresses the literal" "2" (ppf e)
  | None -> Alcotest.fail "lambda.body.app.arg[1] did not resolve"

let test_replace_path () =
  let e = P.replace_path path (i 7) lambda_body in
  Alcotest.(check string) "the replacement lands at the path"
    "(lambda (x) (f x 7))" (ppf e);
  (* a non-applying path is a total no-op, never a crash *)
  let same = P.replace_path [ P.IfTest ] (i 7) lambda_body in
  Alcotest.(check string) "a stale path leaves the tree unchanged"
    (pp lambda_body) (pp same)

let diff_pairs =
  [ (Var "x", Var "y");
    (i 1, i 2);
    (App (Var "f", [ i 1; i 2 ]), App (Var "f", [ i 3; i 1; i 2 ]));
    (Let ("x", i 1, Var "x"), Let ("y", i 1, Var "y"));
    ( Letrec ([ ("f", i 1); ("g", i 2) ], Var "f"),
      Letrec ([ ("f", i 9); ("h", i 2) ], Var "h") );
    (If (Var "t", i 1, i 2), If (Var "t", i 2, i 1));
    (Lambda ([ "a"; "b" ], Var "a"), Lambda ([ "b"; "a" ], Var "b"));
    (Prim ("+", [ i 1 ]), Prim ("+", [ i 1; i 2 ]));
    (Seq (i 1, i 2), Seq (i 2, i 3));
    (Quote (Var "x"), Quote (Var "y"));
    (Define ("x", i 1), Define ("y", i 2)) ]

let test_edit_script_round_trips () =
  List.iter
    (fun (a, b) ->
       let got = pp (D.apply (D.diff a b) a) in
       Alcotest.(check string)
         (Printf.sprintf "apply(diff(a,b),a) = b for %s" (ppf a))
         (pp b) got)
    diff_pairs

let test_mid_sequence_insert_keeps_siblings () =
  let a = App (Var "f", [ i 1; i 2 ]) and b = App (Var "f", [ i 1; i 3; i 2 ]) in
  Alcotest.(check string) "a mid-list insert does not shift following siblings"
    (pp b) (pp (D.apply (D.diff a b) a))

let test_merge3_disjoint_and_conflict () =
  let base = If (Var "t", i 1, i 2) in
  let ours = If (Var "t", i 9, i 2) and theirs = If (Var "t", i 1, i 8) in
  let r = M.merge base ours theirs in
  Alcotest.(check int) "disjoint subtrees compose with no conflict" 0
    (List.length r.M.conflicts);
  Alcotest.(check string) "both sides' edits are in the merged body"
    "(if t 9 8)" (ppf (M.merged_body r));
  (* both sides changed the SAME subtree differently -> conflict, base kept *)
  let ours2 = If (Var "t", i 9, i 2) and theirs2 = If (Var "t", i 8, i 2) in
  let r2 = M.merge base ours2 theirs2 in
  (match r2.M.conflicts with
   | [ c ] ->
       Alcotest.(check bool) "the conflict names the exact subtree path" true
         (contains (M.conflict_to_string c) "if.then")
   | cs ->
       Alcotest.fail
         (Printf.sprintf "expected exactly one conflict, got %d"
            (List.length cs)));
  Alcotest.(check string) "a conflicted subtree keeps BASE, never a side"
    "(if t 1 2)" (ppf (M.merged_body r2))

let test_merge3_hook_runtime () =
  let base = expr_to_body_json (If (Var "t", i 1, i 2)) in
  let ours = expr_to_body_json (If (Var "t", i 9, i 2)) in
  let theirs = expr_to_body_json (If (Var "t", i 1, i 8)) in
  (match
     Pricklypear_image_lib.Session_control_prims.merge3_hook ~base ~ours ~theirs
   with
  | Ok json -> (
      match expr_of_body_json json with
      | Some e ->
          Alcotest.(check string) "runtime merge3_hook produces merged AST"
            "(if t 9 8)" (ppf e)
      | None -> Alcotest.fail "merged json did not decode")
  | Error lines ->
      Alcotest.fail
        ("disjoint merge3_hook failed: " ^ String.concat "; " lines));
  let theirs_conflict = expr_to_body_json (If (Var "t", i 8, i 2)) in
  match
    Pricklypear_image_lib.Session_control_prims.merge3_hook ~base ~ours
      ~theirs:theirs_conflict
  with
  | Ok _ -> Alcotest.fail "conflicting merge3_hook must return Error"
  | Error lines ->
      Alcotest.(check bool) "conflict reports exact path" true
        (List.exists (fun l -> contains l "if.then") lines)

let test_ast_nodes_book_pin () =
  check_implemented ~name:"ast-nodes"
    ~files:
      [ "lisp/lib/ast_path.ml"; "lisp/lib/sexp_diff.ml";
        "lisp/lib/sexp_merge.ml"; "image/test/branching_chapter_test.ml" ]

(* --- O: branch-ops (the tree face, delete, rename, land) ------------ *)

module A = Pricklypear_image_lib.Branch_algebra
module SB = Pricklypear_image_lib.Store_branch

let forest =
  [ ("system/main", None); ("alice/personal", Some "system/main");
    ("alice/dev", Some "system/main") ]

let defs =
  [ ("system/main", [ ("a", "1"); ("b", "2") ]);
    ("alice/personal", [ ("a", "1") ]);
    ("alice/dev", [ ("a", "9"); ("c", "3") ]) ]

let edge_of child =
  match A.edge_counts forest defs child with
  | Some e -> e
  | None -> Alcotest.fail (child ^ " has no parent edge")

let test_tree_face_counts () =
  let root_edge = A.edge_counts forest defs "system/main" in
  Alcotest.(check bool) "a root has no edge" true (Option.is_none root_edge);
  Alcotest.(check int) "one row per non-root branch" 2
    (List.length (A.forest_face forest defs));
  let dev = edge_of "alice/dev" in
  Alcotest.(check int) "a changed inherited body is ahead" 1 dev.A.ed_ahead;
  Alcotest.(check int) "a name main never had is ahead-new" 1 dev.A.ed_ahead_new;
  Alcotest.(check int) "nothing identical-pinned" 0 dev.A.ed_synced;
  Alcotest.(check int) "unpinned inherited names are clean" 1 dev.A.ed_clean;
  let personal = edge_of "alice/personal" in
  Alcotest.(check int) "an identical pin is synced noise" 1
    personal.A.ed_synced;
  Alcotest.(check int) "an empty fork reads as zero dirty work" 0
    personal.A.ed_ahead;
  Alcotest.(check string) "the edge names both ends" "alice/personal/system/main"
    (personal.A.ed_child ^ "/" ^ personal.A.ed_parent);
  (* Also verify Store_branch.forest_tree_of_rows projects Branch.t rows *)
  let branches =
    [ B_common.make ~id:"id-main" ~parent_id:None ~owner:"system" ~name:"main"
        ~created_at:"2026-01-01" ();
      B_common.make ~id:"id-dev" ~parent_id:(Some "id-main") ~owner:"alice"
        ~name:"dev" ~created_at:"2026-01-01" () ]
  in
  let own_defs =
    [ ("system/main", [ ("a", "1"); ("b", "2") ]);
      ("alice/dev", [ ("a", "9"); ("c", "3") ]) ]
  in
  match SB.forest_tree_of_rows ~branches ~own_defs with
  | [ e ] ->
      Alcotest.(check string) "projected child" "alice/dev" e.A.ed_child;
      Alcotest.(check string) "projected parent" "system/main" e.A.ed_parent;
      Alcotest.(check int) "projected ahead" 1 e.A.ed_ahead;
      Alcotest.(check int) "projected ahead_new" 1 e.A.ed_ahead_new;
      Alcotest.(check int) "projected clean" 1 e.A.ed_clean
  | xs ->
      Alcotest.failf "expected 1 projected edge, got %d" (List.length xs)

let test_delete_is_checked () =
  (match A.deletable ~own_code:0 ~children:0 with
   | Ok () -> ()
   | Error msg -> Alcotest.fail ("an empty leaf must be deletable: " ^ msg));
  (match A.deletable ~own_code:0 ~children:2 with
   | Ok () -> Alcotest.fail "a parent branch must not be deleted"
   | Error msg ->
       Alcotest.(check bool) "the refusal names the children" true
         (contains msg "child"));
  match A.deletable ~own_code:3 ~children:0 with
  | Ok () -> Alcotest.fail "a branch owning code must not be deleted"
  | Error msg ->
      Alcotest.(check bool) "the refusal points at unbind" true
        (contains msg "unbind")

let test_rename_is_checked () =
  let ok = A.rename_ok ~new_name:"dev" ~is_root:false ~siblings:[ "personal" ] in
  Alcotest.(check bool) "a free short name is accepted" true (Result.is_ok ok);
  (match A.rename_ok ~new_name:"dev" ~is_root:true ~siblings:[] with
   | Ok () -> Alcotest.fail "the inheritance root must never be renamed"
   | Error msg ->
       Alcotest.(check bool) "the refusal names the root" true
         (contains msg "inheritance root"));
  (match A.rename_ok ~new_name:"alice/dev" ~is_root:false ~siblings:[] with
   | Ok () -> Alcotest.fail "a name with an owner prefix must be refused"
   | Error msg ->
       Alcotest.(check bool) "the refusal explains the namespace" true
         (contains msg "short"));
  match A.rename_ok ~new_name:"personal" ~is_root:false ~siblings:[ "personal" ] with
  | Ok () -> Alcotest.fail "a colliding sibling must be refused"
  | Error msg ->
      Alcotest.(check bool) "the refusal names the collision" true
        (contains msg "already exists")

let test_pull_set_is_one_classifier () =
  let row name ~own ~b ~p ~a =
    { A.r_kind = "fn"; r_name = name; r_own = own; r_b = b; r_p = p; r_a = a }
  in
  let rows =
    [ row "stale" ~own:true ~b:(Some "base") ~p:(Some "moved") ~a:(Some "base");
      row "inherited" ~own:false ~b:(Some "moved") ~p:(Some "moved")
        ~a:(Some "base");
      row "conflict" ~own:true ~b:(Some "mine") ~p:(Some "theirs")
        ~a:(Some "base");
      row "ahead" ~own:true ~b:(Some "mine") ~p:(Some "base") ~a:(Some "base") ]
  in
  Alcotest.(check (list string)) "pull = exactly the behind OWN pins"
    [ "stale" ] (A.pull_set rows)

let test_runtime_branch_ops_prims () =
  with_eio (fun () ->
      let anon = make_session ~username:"anonymous" () in
      let alice = make_session ~username:"alice" () in
      let locked = make_session ~username:"alice" ~locked:true () in
      let factory = make_session ~username:"pp-build" () in
      let del_admin =
        make_session ~username:"admin" ~admin:true ~delegated:true ()
      in
      let stale_admin = make_session ~username:"bob" ~admin:true () in
      let real_admin = make_session ~username:"admin" ~admin:true () in
      (* branch/tree: allowed for self-human (returns JSON edges), denied for anon *)
      assert_prim_error ~substr:"anonymous" "branch/tree anon" anon
        "branch/tree" [];
      (match call alice "branch/tree" [] with
       | VStr s ->
           let j = Yojson.Safe.from_string s in
           let edges = Yojson.Safe.Util.(j |> member "edges" |> to_list) in
           Alcotest.(check int) "no-DB tree returns empty edges array" 0
             (List.length edges)
       | v -> Alcotest.fail ("branch/tree expected VStr JSON, got: " ^ Pricklypear_lisp.Reader.pp_value v));
      (* branch/delete: authz + lock + owner gates *)
      assert_prim_error ~substr:"anonymous" "branch/delete anon" anon
        "branch/delete" [ VStr "alice/dev" ];
      assert_prim_error ~substr:"factory" "branch/delete factory" factory
        "branch/delete" [ VStr "alice/dev" ];
      assert_prim_error ~substr:"locked" "branch/delete locked" locked
        "branch/delete" [ VStr "alice/dev" ];
      assert_prim_error ~substr:"owned by bob" "branch/delete cross-owner"
        alice "branch/delete" [ VStr "bob/dev" ];
      (* branch/rename: authz + lock + owner gates *)
      assert_prim_error ~substr:"anonymous" "branch/rename anon" anon
        "branch/rename" [ VStr "alice/dev"; VStr "dev2" ];
      assert_prim_error ~substr:"factory" "branch/rename factory" factory
        "branch/rename" [ VStr "alice/dev"; VStr "dev2" ];
      assert_prim_error ~substr:"locked" "branch/rename locked" locked
        "branch/rename" [ VStr "alice/dev"; VStr "dev2" ];
      assert_prim_error ~substr:"owned by bob" "branch/rename cross-owner"
        alice "branch/rename" [ VStr "bob/dev"; VStr "dev2" ];
      (* branch/land: strict admin-only gate (Reseed_main) + loader path *)
      assert_prim_error ~substr:"requires admin" "branch/land anon" anon
        "branch/land" [ VStr "std" ];
      assert_prim_error ~substr:"requires admin" "branch/land self-human" alice
        "branch/land" [ VStr "std" ];
      assert_prim_error ~substr:"delegated" "branch/land delegated+admin"
        del_admin "branch/land" [ VStr "std" ];
      assert_prim_error ~substr:"requires admin" "branch/land stale admin"
        stale_admin "branch/land" [ VStr "std" ];
      assert_prim_error ~substr:"nonexistent" "branch/land real admin passes gate"
        real_admin "branch/land" [ VStr "nonexistent_pkg_xyz" ];
      (* Session.delete_branch_ref / rename_branch_ref enforce Branch_move +
         agent_branch_lock + owner namespace (HTTP UI funnel). *)
      let check_session_denied ~substr label = function
        | Ok _ -> Alcotest.failf "%s: expected Error containing %S" label substr
        | Error msg ->
            Alcotest.(check bool)
              (Printf.sprintf "%s error mentions %S (got: %s)" label substr msg)
              true
              (contains (String.lowercase_ascii msg)
                 (String.lowercase_ascii substr))
      in
      check_session_denied ~substr:"factory" "Session.delete_branch_ref factory"
        (S.delete_branch_ref factory "pp-build/dev");
      check_session_denied ~substr:"locked" "Session.delete_branch_ref locked"
        (S.delete_branch_ref locked "alice/dev");
      check_session_denied ~substr:"anonymous" "Session.delete_branch_ref anon"
        (S.delete_branch_ref anon "alice/dev");
      check_session_denied ~substr:"owned by bob"
        "Session.delete_branch_ref cross-owner"
        (S.delete_branch_ref alice "bob/dev");
      check_session_denied ~substr:"factory" "Session.rename_branch_ref factory"
        (S.rename_branch_ref factory ~branch_ref:"pp-build/dev" ~new_name:"x");
      check_session_denied ~substr:"locked" "Session.rename_branch_ref locked"
        (S.rename_branch_ref locked ~branch_ref:"alice/dev" ~new_name:"x");
      check_session_denied ~substr:"anonymous" "Session.rename_branch_ref anon"
        (S.rename_branch_ref anon ~branch_ref:"alice/dev" ~new_name:"x");
      check_session_denied ~substr:"owned by bob"
        "Session.rename_branch_ref cross-owner"
        (S.rename_branch_ref alice ~branch_ref:"bob/dev" ~new_name:"x");
      (* HTTP routes wired in http.ml *)
      let http_src = read_rel "image/lib/http.ml" in
      List.iter
        (fun rt ->
           Alcotest.(check bool) ("http.ml wires " ^ rt) true
             (contains http_src rt))
        [ "/branches/tree"; "/branches/delete"; "/branches/rename" ])

let test_branch_ops_book_pin () =
  check_implemented ~name:"branch-ops"
    ~files:
      [ "image/lib/branch_algebra.ml"; "image/lib/branch_push.ml";
        "image/lib/store_branch.ml"; "image/lib/session_control_prims.ml";
        "image/lib/http_branches.ml"; "image/test/branching_chapter_test.ml" ]

(* --- F: file-bridge ------------------------------------------------- *)

module FP = Pricklypear_lisp.File_projection

let file_text =
  ";;; branch: admin/dev   base-gen: 412   projection: v1\n\
   \n\
   ; leading comment, owned by the file\n\
   (define a/one 1)\n\
   ;; between defs\n\
   (define (a/two x) (+ x 1))\n\
   ;; trailing comment\n"

let test_projection_round_trip () =
  match FP.parse file_text with
  | Error why -> Alcotest.fail ("projection parse failed: " ^ why)
  | Ok p ->
      Alcotest.(check string) "materialize(parse f) = f, byte-identical"
        file_text (FP.materialize p);
      Alcotest.(check (list string)) "defs in manifest order"
        [ "a/one"; "a/two" ] (FP.def_names p)

let test_projection_manifest () =
  match FP.parse file_text with
  | Error why -> Alcotest.fail ("projection parse failed: " ^ why)
  | Ok p ->
      let branch, base_gen, version = FP.header p in
      Alcotest.(check string) "branch ref" "admin/dev" branch;
      Alcotest.(check int64) "base-gen is the sync coordinate" 412L base_gen;
      Alcotest.(check string) "format version" "v1" version;
      Alcotest.(check bool) "the leading comment survives as a raw span" true
        (contains (FP.materialize p) "leading comment, owned by the file")

let test_projection_ops () =
  let file_with_c =
    ";;; branch: admin/dev   base-gen: 412   projection: v1\n\
     \n\
     (define a 1)\n\
     (define b 22)\n\
     (define c 3)\n"
  in
  match FP.parse file_with_c with
  | Error why -> Alcotest.fail ("projection parse failed: " ^ why)
  | Ok p ->
      (* base: a unchanged, b at its old body; a file that ADDS c. *)
      let base = [ ("a", "(define a 1)"); ("b", "(define b 2)") ] in
      let ops = FP.ops ~base p in
      Alcotest.(check (list string)) "one op per changed/added def, none for a"
        [ "define b"; "define c" ]
        (List.map FP.file_op_to_string ops);
      (* a file that drops b emits the explicit unbind op *)
      let dropped =
        ";;; branch: admin/dev   base-gen: 412   projection: v1\n\n\
         (define a 1)\n"
      in
      (match FP.parse dropped with
       | Error why -> Alcotest.fail ("projection parse failed: " ^ why)
       | Ok pd ->
           Alcotest.(check (list string)) "a dropped def is an unbind"
             [ "unbind b" ]
             (List.map FP.file_op_to_string (FP.ops ~base pd)));
      (* an unchanged file is zero ops: the zero-write case *)
      let same =
        ";;; branch: admin/dev   base-gen: 412   projection: v1\n\n(define a 1)\n"
      in
      match FP.parse same with
      | Error why -> Alcotest.fail ("projection parse failed: " ^ why)
      | Ok ps ->
          Alcotest.(check (list string)) "unchanged against its base = no ops"
            []
            (List.map FP.file_op_to_string
               (FP.ops ~base:[ ("a", "(define a 1)") ] ps))

(* The client transport (cli/bin/pp_file.ml + File_projection.ops) and the
   server prims (branch/defs + branch/ingest -> Branch_pick.ingest) speak the
   same define|unbind vocabulary. *)
let test_ingest_consumes_the_batch () =
  let pick = read_rel "image/lib/branch_pick.ml" in
  Alcotest.(check bool) "Branch_pick.ingest ships" true
    (contains pick "let ingest");
  List.iter
    (fun op ->
       Alcotest.(check bool) ("ingest accepts the " ^ op ^ " op") true
         (contains pick ("\"" ^ op ^ "\"")))
    [ "define"; "unbind" ];
  let pp_file = read_rel "cli/bin/pp_file.ml" in
  Alcotest.(check bool) "pp-file calls branch/defs" true
    (contains pp_file "(branch/defs");
  Alcotest.(check bool) "pp-file calls branch/ingest" true
    (contains pp_file "(branch/ingest");
  let alice = make_session ~username:"alice" () in
  let catalog = List.map fst (S.kernel_catalog alice) in
  Alcotest.(check bool) "branch/defs registered in session catalog" true
    (List.mem "branch/defs" catalog);
  Alcotest.(check bool) "branch/ingest registered in session catalog" true
    (List.mem "branch/ingest" catalog)

let test_file_bridge_book_pin () =
  check_implemented ~name:"file-bridge"
    ~files:
      [ "lisp/lib/file_projection.ml"; "image/lib/branch_pick.ml";
        "cli/bin/pp_file.ml"; "image/test/file_bridge_test.ml";
        "image/test/branching_chapter_test.ml" ]

let () =
  Alcotest.run "branching-chapter"
    [ ( "schema-authority",
        [ Alcotest.test_case "additive append" `Quick test_plan_additive_appends;
          Alcotest.test_case "removal refused" `Quick test_plan_refuses_removal;
          Alcotest.test_case "noop + first declaration" `Quick
            test_plan_noop_and_first_declaration;
          Alcotest.test_case "a behind branch tolerates main's new field"
            `Quick test_validate_tolerates_a_behind_branch;
          Alcotest.test_case "payload validation rejects unmerged proposal"
            `Quick test_validate_fields_payload;
          Alcotest.test_case "merge never copies type_defs" `Quick
            test_merge_never_copies_type_defs;
          Alcotest.test_case "book pin" `Quick test_schema_authority_book_pin ] );
      ( "ast-nodes",
        [ Alcotest.test_case "select_path" `Quick test_select_path;
          Alcotest.test_case "replace_path" `Quick test_replace_path;
          Alcotest.test_case "edit script round-trips" `Quick
            test_edit_script_round_trips;
          Alcotest.test_case "mid-sequence insert" `Quick
            test_mid_sequence_insert_keeps_siblings;
          Alcotest.test_case "merge3 disjoint + conflict" `Quick
            test_merge3_disjoint_and_conflict;
          Alcotest.test_case "runtime merge3_hook" `Quick
            test_merge3_hook_runtime;
          Alcotest.test_case "book pin" `Quick test_ast_nodes_book_pin ] );
      ( "branch-ops",
        [ Alcotest.test_case "tree face counts" `Quick test_tree_face_counts;
          Alcotest.test_case "delete is checked" `Quick test_delete_is_checked;
          Alcotest.test_case "rename is checked" `Quick test_rename_is_checked;
          Alcotest.test_case "pull set = one classifier" `Quick
            test_pull_set_is_one_classifier;
          Alcotest.test_case "runtime branch-ops prims + routes" `Quick
            test_runtime_branch_ops_prims;
          Alcotest.test_case "book pin" `Quick test_branch_ops_book_pin ] );
      ( "file-bridge",
        [ Alcotest.test_case "projection round-trip" `Quick
            test_projection_round_trip;
          Alcotest.test_case "manifest header" `Quick test_projection_manifest;
          Alcotest.test_case "ops batch" `Quick test_projection_ops;
          Alcotest.test_case "ingest consumes the batch" `Quick
            test_ingest_consumes_the_batch;
          Alcotest.test_case "book pin" `Quick test_file_bridge_book_pin ] );
    ]
