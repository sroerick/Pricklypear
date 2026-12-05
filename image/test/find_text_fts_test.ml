(** Unit tests for the [find-text-fts] kernel primitive
    (borge/dabar.borg#dabar/search-fts).

    Pure / no-DB tests covering:
      1. Session registration & boot-time Effect classification pass.
      2. Effect capability set (ReadDb only, matching find-text).
      3. Complexity, Db_cost tier/hint, Primitives summary, Agent_tools scope.
      4. Pure SQL builder [Crud.find_text_fts_sql] (tsvector, plainto_tsquery,
         ts_rank DESC ordering, LIMIT, and visible_read_sql confinement).
      5. Live Nopales eval against the registered prim (no-DB store: 3-arg,
         4-arg, blank query, non-positive limit, and bad-args rejection). *)

module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module C = Pricklypear_image_lib.Crud
module P = Pricklypear_image_lib.Primitives
module Db_cost = Pricklypear_image_lib.Db_cost
module Agent_tools = Pricklypear_image_lib.Agent_tools
module E = Pricklypear_lisp.Effect
module Cx = Pricklypear_lisp.Complexity
module Ast = Pricklypear_lisp.Ast
module Reader = Pricklypear_lisp.Reader

let main_id = "00000000-0000-0000-0000-000000000001"

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let make_no_db_session () =
  let manifest =
    M.make ~user_id:"test-user" ~username:"test" ~branch_id:main_id
      ~branch_name:"main"
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

let eval_in_session (t : S.t) (code : string) : Ast.value =
  S.eval_string_rim t code

let test_registration_and_metadata () =
  let t = make_no_db_session () in
  Alcotest.(check bool) "find-text-fts registered in session prims" true
    (Hashtbl.mem t.eval_state.prims "find-text-fts");
  let summary = P.prim_summary "find-text-fts" in
  Alcotest.(check bool) "prim_summary mentions full-text / tsvector" true
    (contains ~needle:"full-text" summary && contains ~needle:"tsvector" summary);
  Alcotest.(check bool) "complexity recognizes find-text-fts as db scan" true
    (Cx.is_db_scan_prim "find-text-fts");
  Alcotest.(check string) "db_cost badge matches filtered scan (Linear)"
    (Db_cost.badge Db_cost.Linear)
    (Db_cost.badge (Db_cost.static_cost "find-text-fts"));
  Alcotest.(check bool) "db_cost sql_hint present" true
    (match Db_cost.sql_hint "find-text-fts" with Some _ -> true | None -> false);
  Alcotest.(check (option string)) "agent_tools read_scope is garden"
    (Some "garden") (Agent_tools.read_scope t "find-text-fts")

let test_effect_classification () =
  let fx = E.strict_prim_effects "find-text-fts" in
  let fx_ilike = E.strict_prim_effects "find-text" in
  Alcotest.(check bool) "find-text-fts carries ReadDb" true
    (E.EffSet.mem E.ReadDb fx);
  Alcotest.(check bool) "find-text-fts does NOT carry WriteDb" false
    (E.EffSet.mem E.WriteDb fx);
  Alcotest.(check bool) "find-text-fts does NOT carry Net" false
    (E.EffSet.mem E.Net fx);
  Alcotest.(check string) "effect set matches find-text"
    (E.EffSet.pp fx_ilike) (E.EffSet.pp fx)

let test_sql_builder () =
  let sql = C.find_text_fts_sql () in
  Alcotest.(check bool) "queries tree_data_rows view" true
    (contains ~needle:"FROM tree_data_rows" sql);
  Alcotest.(check bool) "filters by type_name = $1" true
    (contains ~needle:"WHERE type_name = $1" sql);
  Alcotest.(check bool) "uses english to_tsvector on fields->>$2" true
    (contains ~needle:"to_tsvector('english', COALESCE(fields->>$2, ''))" sql);
  Alcotest.(check bool) "matches plainto_tsquery('english', $3)" true
    (contains ~needle:"@@ plainto_tsquery('english', $3)" sql);
  Alcotest.(check bool) "orders by ts_rank DESC, created_at ASC LIMIT $4" true
    (contains
       ~needle:"ORDER BY ts_rank(to_tsvector('english', COALESCE(fields->>$2, '')), plainto_tsquery('english', $3)) DESC, created_at ASC LIMIT $4"
       sql);
  Alcotest.(check bool) "enforces visible_read_sql confinement on $5" true
    (contains ~needle:"author = $5" sql
     && contains ~needle:"tree_is_seed_type(type_name)" sql
     && contains ~needle:"tree_path_granted(path, $5)" sql)

let test_eval_no_db_and_args () =
  let t = make_no_db_session () in
  Alcotest.(check string) "3-arg call (symbol type) returns () without DB" "()"
    (Reader.pp_value
       (eval_in_session t {|(find-text-fts 'bible-verse "text" "love")|}));
  Alcotest.(check string) "4-arg call with limit returns () without DB" "()"
    (Reader.pp_value
       (eval_in_session t {|(find-text-fts 'bible-verse "text" "love" 25)|}));
  Alcotest.(check string) "blank query short-circuits to ()" "()"
    (Reader.pp_value
       (eval_in_session t {|(find-text-fts 'bible-verse "text" "   " 25)|}));
  Alcotest.(check string) "zero limit short-circuits to ()" "()"
    (Reader.pp_value
       (eval_in_session t {|(find-text-fts 'bible-verse "text" "love" 0)|}));
  match eval_in_session t {|(find-text-fts 'bible-verse)|} with
  | v ->
      Alcotest.failf "expected Prim_error bad-args, got %s" (Reader.pp_value v)
  | exception Ast.Interp_error (Ast.Prim_error ("find-text-fts", _, "bad-args")) ->
      ()
  | exception e ->
      Alcotest.failf "unexpected exception: %s" (Printexc.to_string e)

let () =
  Alcotest.run "find_text_fts"
    [
      ( "prim",
        [ Alcotest.test_case "registration and metadata" `Quick
            test_registration_and_metadata;
          Alcotest.test_case "effect classification" `Quick
            test_effect_classification ] );
      ( "sql",
        [ Alcotest.test_case "PostgreSQL tsvector/ts_rank query builder" `Quick
            test_sql_builder ] );
      ( "eval",
        [ Alcotest.test_case "no-DB eval and argument validation" `Quick
            test_eval_no_db_and_args ] );
    ]
