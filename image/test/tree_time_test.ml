(** Tests for borge/tree-time.borg Phase-2 projections & 012 equivalence:
      1. Pure/offline: PP_TREE_TIME_PROJECTIONS switch in Store_common / Crud,
         migration 057 SQL contract, and Tree_time 012-equivalence helpers.
      2. Postgres integration (runs when PP_TEST_DB_URL, PGPORT, or PP_DB_PORT
         is set): verifies tree_data_rows === tree_data_rows_v across creates,
         updates, deletes, recreates, data.l lens exclusions, and pp.user +
         data_grants visibility; toggles PP_TREE_TIME_PROJECTIONS through Crud;
         and runs Tree_time.verify_code_history_equivalence on fn/type/route
         histories (0 mismatches on valid state, detects injected mismatch). *)

module S = Pricklypear_image_lib.Store
module SC = Pricklypear_image_lib.Store_common
module SD = Pricklypear_image_lib.Store_db
module RC = Pricklypear_image_lib.Request_context
module M = Pricklypear_common.Manifest
module C = Pricklypear_image_lib.Crud
module T = Pricklypear_image_lib.Tree_store
module TT = Pricklypear_image_lib.Tree_time
open Pricklypear_lisp.Ast

let main_id = "00000000-0000-0000-0000-000000000001"

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let with_env name value_opt f =
  let prev = Sys.getenv_opt name in
  let set = function
    | Some v -> Unix.putenv name v
    | None -> Unix.putenv name ""
  in
  (* Note: Unix.putenv cannot unset; empty string is treated as disabled by
     tree_time_projections_of_env, and we restore prev when present. *)
  set value_opt;
  Fun.protect
    ~finally:(fun () ->
      match prev with Some v -> Unix.putenv name v | None -> Unix.putenv name "")
    f

(* ---- 1. Pure / offline tests ---- *)

let test_projection_flag_switch () =
  Alcotest.(check bool) "None -> false" false
    (SC.tree_time_projections_of_env None);
  Alcotest.(check bool) "empty -> false" false
    (SC.tree_time_projections_of_env (Some ""));
  Alcotest.(check bool) "0 -> false" false
    (SC.tree_time_projections_of_env (Some "0"));
  Alcotest.(check bool) "false -> false" false
    (SC.tree_time_projections_of_env (Some "false"));
  Alcotest.(check bool) "off -> false" false
    (SC.tree_time_projections_of_env (Some "off"));
  Alcotest.(check bool) "1 -> true" true
    (SC.tree_time_projections_of_env (Some "1"));
  Alcotest.(check bool) "true -> true" true
    (SC.tree_time_projections_of_env (Some "true"));
  Alcotest.(check bool) "TRUE padded -> true" true
    (SC.tree_time_projections_of_env (Some "  TRUE "));
  Alcotest.(check string) "flag false -> tree_data_rows" "tree_data_rows"
    (SC.data_rel_of_flag false);
  Alcotest.(check string) "flag true -> tree_data_rows_v" "tree_data_rows_v"
    (SC.data_rel_of_flag true);
  with_env "PP_TREE_TIME_PROJECTIONS" (Some "0") (fun () ->
      Alcotest.(check string) "Crud.data_rel when off" "tree_data_rows"
        (C.data_rel ());
      Alcotest.(check bool) "find_text_fts_sql uses tree_data_rows" true
        (contains ~needle:"FROM tree_data_rows " (C.find_text_fts_sql ())));
  with_env "PP_TREE_TIME_PROJECTIONS" (Some "1") (fun () ->
      Alcotest.(check string) "Crud.data_rel when 1" "tree_data_rows_v"
        (C.data_rel ());
      Alcotest.(check string) "Crud.data_lock_rel stays tree_data_rows"
        "tree_data_rows" (C.data_lock_rel ());
      Alcotest.(check bool) "find_text_fts_sql uses tree_data_rows_v" true
        (contains ~needle:"FROM tree_data_rows_v " (C.find_text_fts_sql ())));
  with_env "PP_TREE_TIME_PROJECTIONS" (Some "true") (fun () ->
      Alcotest.(check string) "Crud.data_rel when true" "tree_data_rows_v"
        (C.data_rel ()))

let find_repo_file rel =
  let candidates =
    [
      rel;
      Filename.concat "pp" rel;
      Filename.concat ".." rel;
      Filename.concat "../.." rel;
      Filename.concat "../../.." rel;
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> Alcotest.fail ("could not locate " ^ rel)

let read_file path =
  let ic = open_in path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let test_migration_057_contract () =
  let sql = read_file (find_repo_file "migrations/057_tree_time_projections.sql") in
  let required =
    [
      "CREATE INDEX IF NOT EXISTS tree_versions_datum_head_idx";
      "CREATE OR REPLACE VIEW tree_data_rows_v AS";
      "SELECT DISTINCT ON (v.path)";
      "ORDER BY v.path, v.gen DESC";
      "tree_datum_id(h.path) AS id";
      "h.type_name";
      "h.body->'body' AS fields";
      "h.body->>'author' AS author";
      "h.created_at AS created_at";
      "h.created_at AS updated_at";
      "h.path";
      "NOT (v.path <@ 'data.l'::ltree)";
      "COALESCE(h.body->>'_tombstone', '') <> 'true'";
      "tree_path_in_member_space(h.path, current_setting('pp.user', true))";
      "tree_user_is_admin(current_setting('pp.user', true))";
      "tree_path_granted(h.path, current_setting('pp.user', true))";
      "WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 57)";
    ]
  in
  List.iter
    (fun needle ->
      Alcotest.(check bool) ("057 contains: " ^ needle) true
        (contains ~needle sql))
    required

let test_tree_time_helpers () =
  Alcotest.(check (option string)) "fn -> function_defs"
    (Some "function_defs") (TT.rel_of_kind "fn");
  Alcotest.(check (option string)) "type -> type_defs"
    (Some "type_defs") (TT.rel_of_kind "type");
  Alcotest.(check (option string)) "route -> view_bindings"
    (Some "view_bindings") (TT.rel_of_kind "route");
  Alcotest.(check (option string)) "datum -> None" None (TT.rel_of_kind "datum");
  let fn_p = T.fn_path ~branch_id:main_id ~name:"notes/doc/get" in
  Alcotest.(check (option (triple string string string))) "decode fn path"
    (Some (main_id, "function_defs", "notes/doc/get"))
    (TT.code_key_of_path ~branch_id:main_id ~kind:"fn" ~path:fn_p);
  let rt_p = T.route_path ~branch_id:main_id ~route:"/notes/:id" in
  Alcotest.(check (option (triple string string string))) "decode route path"
    (Some (main_id, "view_bindings", "/notes/:id"))
    (TT.code_key_of_path ~branch_id:main_id ~kind:"route" ~path:rt_p);
  (* route body normalization strips route and keeps {handler, visibility} *)
  let env_route handler vis =
    `Assoc
      [
        ("v", `Int 1);
        ("kind", `String "route");
        ( "body",
          `Assoc
            [
              ("route", `String "/x");
              ("handler", `String handler);
              ("visibility", `String vis);
            ] );
      ]
  in
  let env_fn body =
    `Assoc [ ("v", `Int 1); ("kind", `String "fn"); ("body", body) ]
  in
  (* Insert-only -> 0 derived 012 entries *)
  let d0 = TT.derive_012_entries_from_versions ~rel:"function_defs"
      [ (false, env_fn (`Assoc [ ("b", `Int 2); ("a", `Int 1) ])) ]
  in
  Alcotest.(check int) "insert-only has 0 entries" 0 (List.length d0);
  (* Live -> Live -> Tombstone -> Live -> Live => [UPDATE 1; DELETE 2; UPDATE 3] *)
  let d_seq =
    TT.derive_012_entries_from_versions ~rel:"function_defs"
      [
        (false, env_fn (`Assoc [ ("v", `Int 1) ]));
        (false, env_fn (`Assoc [ ("v", `Int 2) ]));
        (true, `Assoc [ ("_tombstone", `Bool true); ("body", `Null) ]);
        (false, env_fn (`Assoc [ ("v", `Int 3) ]));
        (false, env_fn (`Assoc [ ("v", `Int 4) ]));
      ]
  in
  Alcotest.(check (list (pair string string)))
    "derived ops & bodies"
    [
      ("UPDATE", "{\"v\":1}");
      ("DELETE", "{\"v\":2}");
      ("UPDATE", "{\"v\":3}");
    ]
    (List.map
       (fun e -> (e.TT.ce_op, Yojson.Safe.to_string e.TT.ce_body))
       d_seq);
  (* Route body normalization *)
  let d_rt =
    TT.derive_012_entries_from_versions ~rel:"view_bindings"
      [
        (false, env_route "h1" "private");
        (false, env_route "h2" "public");
      ]
  in
  Alcotest.(check (list (pair string string)))
    "route normalization"
    [ ("UPDATE", "{\"handler\":\"h1\",\"visibility\":\"private\"}") ]
    (List.map
       (fun e -> (e.TT.ce_op, Yojson.Safe.to_string e.TT.ce_body))
       d_rt);
  (* Mismatch detection *)
  let mm_ok =
    TT.compare_key_histories ~branch_id:main_id ~rel:"function_defs" ~name:"f"
      ~code_history:d_seq ~tree_versions:d_seq
  in
  Alcotest.(check bool) "identical histories -> None" true (mm_ok = None);
  let bad_seq =
    [
      { TT.ce_op = "UPDATE"; ce_body = `Assoc [ ("v", `Int 1) ] };
      { TT.ce_op = "DELETE"; ce_body = `Assoc [ ("v", `Int 999) ] };
      { TT.ce_op = "UPDATE"; ce_body = `Assoc [ ("v", `Int 3) ] };
    ]
  in
  match
    TT.compare_key_histories ~branch_id:main_id ~rel:"function_defs" ~name:"f"
      ~code_history:bad_seq ~tree_versions:d_seq
  with
  | Some m ->
      Alcotest.(check string) "mismatch names branch_id" main_id m.mm_branch_id;
      Alcotest.(check string) "mismatch names rel" "function_defs" m.mm_rel;
      Alcotest.(check string) "mismatch names fn" "f" m.mm_name;
      Alcotest.(check string) "mismatch reason" "body_mismatch" m.mm_reason
  | None -> Alcotest.fail "expected body_mismatch"

(* ---- 2. Postgres integration tests ---- *)

let has_db_env () =
  let non_empty k =
    match Sys.getenv_opt k with Some s -> String.trim s <> "" | None -> false
  in
  non_empty "PP_TEST_DB_URL" || non_empty "PGPORT" || non_empty "PP_DB_PORT"

let config_from_db_url (url : string) : SD.config =
  let base = SD.config_from_env () in
  let uri = Uri.of_string url in
  {
    SD.database =
      (let p = Uri.path uri in
       if String.length p > 1 then String.sub p 1 (String.length p - 1)
       else base.database);
    host = Option.value (Uri.host uri) ~default:base.host;
    port = Option.value (Uri.port uri) ~default:base.port;
    user = Option.value (Uri.user uri) ~default:base.user;
    password = Option.value (Uri.password uri) ~default:base.password;
  }

let active_db_config () : SD.config =
  match Sys.getenv_opt "PP_TEST_DB_URL" with
  | Some u when String.trim u <> "" -> config_from_db_url (String.trim u)
  | _ -> SD.config_from_env ()

let with_request_user ~(username : string) f =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name:"main" ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let ctx =
    RC.make ~source_ip:None ~is_admin:false ~manifest
      ~env:(Pricklypear_lisp.Env.create ()) ~routes:(Hashtbl.create 1)
  in
  RC.with_current ctx f

let with_store ?(user = "alice") f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx = Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env in
  Pricklypear_image_lib.Io_eio.with_ctx ctx (fun () ->
      let cfg = active_db_config () in
      let store = S.make ~cfg ~branch_id:main_id () in
      S.connect store;
      match S.conn_of store with
      | None ->
          Alcotest.fail
            (Printf.sprintf
               "Postgres unreachable at %s:%d/%s as %s"
               cfg.host cfg.port cfg.database cfg.user)
      | Some _ ->
          with_request_user ~username:user (fun () ->
              S.with_branch store ~branch_id:main_id (fun () -> f store)))

let uniq p =
  Printf.sprintf "tt_%s_%d_%d" p (Unix.getpid ()) (Random.int 1_000_000)

let path_id (path : string) : string =
  match List.rev (String.split_on_char '.' path) with
  | l :: _ -> l
  | [] -> path

let assert_views_parity store ~pp_user ~label =
  S.with_transaction_low store (function
    | None -> Alcotest.fail "expected tx conn"
    | Some conn ->
        ignore
          (SD.exec conn ~params:[ Pgx.Value.of_string pp_user ]
             "SELECT set_config('pp.user', $1, true)");
        let rows =
          SD.exec conn
            {|
            WITH
            v_live AS (
              SELECT id::text, type_name, fields::text, author, path::text
              FROM tree_data_rows
            ),
            v_proj AS (
              SELECT id::text, type_name, fields::text, author, path::text
              FROM tree_data_rows_v
            ),
            diffs AS (
              (SELECT * FROM v_live EXCEPT ALL SELECT * FROM v_proj)
              UNION ALL
              (SELECT * FROM v_proj EXCEPT ALL SELECT * FROM v_live)
            )
            SELECT (SELECT count(*) FROM v_live),
                   (SELECT count(*) FROM v_proj),
                   (SELECT count(*) FROM diffs)
            |}
        in
        match rows with
        | [ [ c_live; c_proj; c_diff ] ] ->
            let live_n = Pgx.Value.to_int c_live |> Option.value ~default:(-1) in
            let proj_n = Pgx.Value.to_int c_proj |> Option.value ~default:(-1) in
            let diff_n = Pgx.Value.to_int c_diff |> Option.value ~default:(-1) in
            Alcotest.(check int) (label ^ " count parity") live_n proj_n;
            Alcotest.(check int) (label ^ " zero EXCEPT ALL diffs") 0 diff_n
        | _ -> Alcotest.fail (label ^ ": unexpected parity query result"))

let test_pg_projections_and_equivalence () =
  if not (has_db_env ()) then
    Printf.eprintf
      "[tree_time_test] SKIPPED live PG test (set PP_TEST_DB_URL / PGPORT / PP_DB_PORT)\n%!"
  else
    with_store ~user:"alice" (fun store ->
        let conn =
          match S.conn_of store with
          | Some c -> c
          | None -> Alcotest.fail "expected conn"
        in
        (* 1. Verify migration 057 applied *)
        (match
           SD.exec conn
             "SELECT to_regclass('tree_data_rows_v')::text, \
              EXISTS(SELECT 1 FROM schema_migrations WHERE version = 57)"
         with
        | [ [ view_c; mig_c ] ] ->
            Alcotest.(check (option string)) "tree_data_rows_v exists"
              (Some "tree_data_rows_v") (Pgx.Value.to_string view_c);
            Alcotest.(check (option bool)) "migration 57 recorded" (Some true)
              (Pgx.Value.to_bool mig_c)
        | _ -> Alcotest.fail "migration 57 check failed");

        (* 2. Data lifecycle: create, update, delete, recreate, data.l lens, public/shared, data_grants *)
        let ty = uniq "doc" in
        let pub_ty = uniq "pub" in
        S.persist_type store ~name:ty ~fields:[ "title"; "n" ] ~author:"alice";
        S.persist_type store ~name:pub_ty ~fields:[ "title" ] ~author:"alice";
        ignore
          (SD.exec conn ~params:[ Pgx.Value.of_string pub_ty ]
             "INSERT INTO data_public_types (type_name, declared_by) VALUES ($1, 'alice') ON CONFLICT DO NOTHING");

        let alice_live_p =
          match
            T.upsert_datum conn ~path:"data.u.alice.new" ~type_name:ty
              ~body_json:"{\"title\":\"v1\",\"n\":1}" ~author:"alice" ~rank:None
          with
          | Ok p -> p
          | Error e -> Alcotest.fail e
        in
        let alice_live_id = path_id alice_live_p in
        (* Update alice_live_p -> v2 *)
        ignore
          (T.upsert_datum conn ~path:alice_live_p ~type_name:ty
             ~body_json:"{\"title\":\"v2\",\"n\":2}" ~author:"alice" ~rank:None);

        (* Create & delete -> must stay absent in tree_data_rows_v *)
        let alice_del_p =
          match
            T.upsert_datum conn ~path:"data.u.alice.new" ~type_name:ty
              ~body_json:"{\"title\":\"gone\",\"n\":0}" ~author:"alice" ~rank:None
          with
          | Ok p -> p
          | Error e -> Alcotest.fail e
        in
        ignore (T.delete_datum conn ~type_name:ty ~id:(path_id alice_del_p));

        (* Create, delete, then recreate at same path -> must appear with new body *)
        let alice_rec_p =
          match
            T.upsert_datum conn ~path:"data.u.alice.new" ~type_name:ty
              ~body_json:"{\"title\":\"before-del\",\"n\":10}" ~author:"alice" ~rank:None
          with
          | Ok p -> p
          | Error e -> Alcotest.fail e
        in
        ignore (T.delete_datum conn ~type_name:ty ~id:(path_id alice_rec_p));
        ignore
          (T.upsert_datum conn ~path:alice_rec_p ~type_name:ty
             ~body_json:"{\"title\":\"recreated\",\"n\":11}" ~author:"alice" ~rank:None);

        (* Bob's private row *)
        let bob_p =
          match
            T.upsert_datum conn ~path:"data.u.bob.new" ~type_name:ty
              ~body_json:"{\"title\":\"bob-secret\",\"n\":7}" ~author:"bob" ~rank:None
          with
          | Ok p -> p
          | Error e -> Alcotest.fail e
        in

        (* Shared/public row via data_public_types -> data.shared.* *)
        let pub_p =
          match
            T.upsert_datum conn ~path:"data.shared.new" ~type_name:pub_ty
              ~body_json:"{\"title\":\"everyone\"}" ~author:"alice" ~rank:None
          with
          | Ok p -> p
          | Error e -> Alcotest.fail e
        in

        (* Data lens node (data.l.<lens>.alice) -> MUST be excluded by both views *)
        let lens_p =
          T.datum_path ~user:"alice" ~lens:(Some "exp") ~type_name:ty
            ~id:alice_live_id ()
        in
        ignore
          (T.upsert_datum conn ~path:lens_p ~type_name:ty
             ~body_json:"{\"title\":\"lens-shadow\",\"n\":99}" ~author:"alice"
             ~rank:None);

        (* Read grant: share alice_rec_p with bob via data_grants *)
        ignore
          (SD.exec conn ~params:[ Pgx.Value.of_string alice_rec_p ]
             "INSERT INTO data_grants (prefix, grantee, rights, granted_by) \
              VALUES ($1::ltree, 'bob', ARRAY['read'], 'alice')");

        (* Parity under unconfined, alice, bob, anonymous *)
        assert_views_parity store ~pp_user:"" ~label:"unconfined";
        assert_views_parity store ~pp_user:"alice" ~label:"pp.user=alice";
        assert_views_parity store ~pp_user:"bob" ~label:"pp.user=bob (with grant)";
        assert_views_parity store ~pp_user:"anonymous" ~label:"pp.user=anonymous";

        (* Verify data_grants visibility specifically for bob on tree_data_rows_v *)
        let bob_granted_cnt, bob_ungranted_cnt =
          SD.with_pp_user "bob" (fun () ->
              S.with_transaction_low store (function
                | None -> (-1, -1)
                | Some tx ->
                    let q id_s =
                      match
                        SD.exec tx ~params:[ Pgx.Value.of_string id_s ]
                          "SELECT count(*)::int FROM tree_data_rows_v WHERE id = $1::uuid"
                      with
                      | [ [ c ] ] -> Pgx.Value.to_int c |> Option.value ~default:(-1)
                      | _ -> -1
                    in
                    (q (path_id alice_rec_p), q alice_live_id)))
        in
        Alcotest.(check int) "bob sees granted alice_rec_p in tree_data_rows_v" 1
          bob_granted_cnt;
        Alcotest.(check int) "bob does NOT see ungranted alice_live_p" 0
          bob_ungranted_cnt;

        (* Exercise Crud.get / Crud.list / Crud.update_field_guarded under both flags *)
        let crud_get_off =
          with_env "PP_TREE_TIME_PROJECTIONS" (Some "0") (fun () ->
              C.get store ~type_name:ty ~id:alice_live_id)
        in
        let crud_get_on =
          with_env "PP_TREE_TIME_PROJECTIONS" (Some "1") (fun () ->
              C.get store ~type_name:ty ~id:alice_live_id)
        in
        Alcotest.(check bool) "Crud.get parity under flag" true
          (crud_get_off = crud_get_on && crud_get_on <> VNil);
        with_request_user ~username:"bob" (fun () ->
            let bob_granted_on =
              with_env "PP_TREE_TIME_PROJECTIONS" (Some "1") (fun () ->
                  C.get store ~type_name:ty ~id:(path_id alice_rec_p))
            in
            let bob_ungranted_on =
              with_env "PP_TREE_TIME_PROJECTIONS" (Some "1") (fun () ->
                  C.get store ~type_name:ty ~id:alice_live_id)
            in
            Alcotest.(check bool) "Crud.get sees granted row as bob under flag"
              true (bob_granted_on <> VNil);
            Alcotest.(check bool) "Crud.get hides ungranted row from bob under flag"
              true (bob_ungranted_on = VNil));
        let list_off =
          with_env "PP_TREE_TIME_PROJECTIONS" (Some "0") (fun () ->
              C.list store ~type_name:ty ())
        in
        let list_on =
          with_env "PP_TREE_TIME_PROJECTIONS" (Some "1") (fun () ->
              C.list store ~type_name:ty ())
        in
        Alcotest.(check bool) "Crud.list parity under flag" true
          (list_off = list_on);
        (* update_field_guarded uses FOR UPDATE via data_lock_rel () even when flag is ON *)
        with_env "PP_TREE_TIME_PROJECTIONS" (Some "1") (fun () ->
            let strip_dashes s =
              String.concat "" (String.split_on_char '-' s)
            in
            let res =
              C.update_field_guarded store ~type_name:ty ~id:alice_live_id
                ~field:"title" ~value:"v3" ~caller:"alice"
            in
            (match res with
             | VStr s ->
                 Alcotest.(check string) "update_field returns matching id"
                   alice_live_id (strip_dashes s)
             | _ -> Alcotest.fail "update_field did not return VStr id");
            match C.get store ~type_name:ty ~id:alice_live_id with
            | VStr s ->
                Alcotest.(check bool) "Crud.get sees v3 from tree_data_rows_v"
                  true (contains ~needle:"v3" s)
            | _ -> Alcotest.fail "expected VStr after update_field");

        (* 3. Code history 012 equivalence across fn, type, and route *)
        let fn_name = uniq "fn" in
        let ty_name = uniq "ty" in
        let rt_name = "/" ^ uniq "rt" in
        ignore
          (T.upsert_fn conn ~branch_id:main_id ~name:fn_name
             ~body_json:"{\"params\":[\"x\"],\"body\":1}" ~author:"alice"
             ~doc:(Some "d1"));
        ignore
          (T.upsert_fn conn ~branch_id:main_id ~name:fn_name
             ~body_json:"{\"params\":[\"x\"],\"body\":2}" ~author:"alice"
             ~doc:(Some "d2"));
        ignore (T.delete_fn conn ~branch_id:main_id ~name:fn_name);
        ignore
          (T.upsert_fn conn ~branch_id:main_id ~name:fn_name
             ~body_json:"{\"params\":[\"x\"],\"body\":3}" ~author:"alice"
             ~doc:None);

        ignore
          (T.upsert_type conn ~branch_id:main_id ~name:ty_name
             ~fields_json:"[\"a\"]" ~author:"alice");
        ignore
          (T.upsert_type conn ~branch_id:main_id ~name:ty_name
             ~fields_json:"[\"a\",\"b\"]" ~author:"alice");
        ignore
          (SD.exec conn
             ~params:[ Pgx.Value.of_string main_id; Pgx.Value.of_string ty_name ]
             "DELETE FROM type_defs WHERE branch_id = $1::uuid AND name = $2");

        ignore
          (T.upsert_route conn ~branch_id:main_id ~route:rt_name
             ~handler:"h1" ~visibility:"private");
        ignore
          (T.upsert_route conn ~branch_id:main_id ~route:rt_name
             ~handler:"h2" ~visibility:"public");
        ignore
          (SD.exec conn
             ~params:[ Pgx.Value.of_string main_id; Pgx.Value.of_string rt_name ]
             "DELETE FROM view_bindings WHERE branch_id = $1::uuid AND route = $2");

        (match TT.verify_code_history_equivalence conn with
        | Error e -> Alcotest.fail ("equivalence query failed: " ^ e)
        | Ok rep ->
            if rep.mismatches <> [] then
              Alcotest.fail ("unexpected mismatches:\n" ^ TT.format_report rep);
            Alcotest.(check int) "0 mismatches on valid state" 0
              (List.length rep.mismatches);
            Alcotest.(check bool) "checked_keys >= 3" true
              (rep.checked_keys >= 3);
            Alcotest.(check bool) "code_history_rows >= 6" true
              (rep.code_history_rows >= 6));

        (* Inject a mismatch in code_history and confirm verifier catches it by (branch_id, rel, name) *)
        let bogus_name = uniq "bogus" in
        ignore
          (SD.exec conn
             ~params:[ Pgx.Value.of_string main_id; Pgx.Value.of_string bogus_name ]
             "INSERT INTO code_history (rel, branch_id, name, body, author, op) \
              VALUES ('function_defs', $1::uuid, $2, '{\"body\":999}'::jsonb, 'mallory', 'UPDATE')");
        (match TT.verify_code_history_equivalence conn with
        | Error e -> Alcotest.fail ("equivalence query failed after inject: " ^ e)
        | Ok rep ->
            let found =
              List.exists
                (fun m ->
                  m.TT.mm_branch_id = main_id
                  && m.TT.mm_rel = "function_defs"
                  && m.TT.mm_name = bogus_name)
                rep.mismatches
            in
            Alcotest.(check bool) "injected mismatch detected with exact key"
              true found);

        (* Cleanup test artifacts *)
        ignore
          (SD.exec conn ~params:[ Pgx.Value.of_string bogus_name ]
             "DELETE FROM code_history WHERE name = $1");
        ignore (T.delete_fn conn ~branch_id:main_id ~name:fn_name);
        ignore (T.delete_datum conn ~type_name:ty ~id:alice_live_id);
        ignore (T.delete_datum conn ~type_name:ty ~id:(path_id alice_rec_p));
        ignore (T.delete_datum conn ~type_name:ty ~id:(path_id bob_p));
        ignore (T.delete_datum conn ~type_name:pub_ty ~id:(path_id pub_p));
        ignore
          (SD.exec conn ~params:[ Pgx.Value.of_string lens_p ]
             "DELETE FROM tree_nodes WHERE path = $1::ltree");
        ignore
          (SD.exec conn ~params:[ Pgx.Value.of_string alice_rec_p ]
             "DELETE FROM data_grants WHERE prefix = $1::ltree");
        ignore
          (SD.exec conn ~params:[ Pgx.Value.of_string pub_ty ]
             "DELETE FROM data_public_types WHERE type_name = $1");
        ignore
          (SD.exec conn ~params:[ Pgx.Value.of_string ty; Pgx.Value.of_string pub_ty ]
             "DELETE FROM type_defs WHERE name IN ($1, $2)"))

let () =
  Random.self_init ();
  Alcotest.run "tree_time"
    [
      ( "offline",
        [
          Alcotest.test_case "PP_TREE_TIME_PROJECTIONS switch" `Quick
            test_projection_flag_switch;
          Alcotest.test_case "057_tree_time_projections.sql contract" `Quick
            test_migration_057_contract;
          Alcotest.test_case "Tree_time 012-equivalence helpers" `Quick
            test_tree_time_helpers;
        ] );
      ( "postgres",
        [
          Alcotest.test_case
            "tree_data_rows === tree_data_rows_v + 012 equivalence verifier"
            `Quick test_pg_projections_and_equivalence;
        ] );
    ]
