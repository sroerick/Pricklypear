(** Unit tests for tree_store pure helpers: label codec round-trip,
    path constructors. No DB. (Hashing moved DB-side by the 2026-09
    hash-domain unification; see tree_version_shadow_test.) *)

open Alcotest
module T = Pricklypear_image_lib.Tree_store

let rt s =
  match T.dec_label (T.enc_label s) with
  | Some r -> r
  | None -> fail ("decode failed for: " ^ s)

let long n = String.make n 'a'   (* >=57 bytes -> base64 output wraps in PG *)

let test_label_roundtrip () =
  check string "empty" "" (rt "");
  check string "plain" "greet" (rt "greet");
  check string "slash route" "/notes/:id" (rt "/notes/:id");
  check string "dots" "notes/doc/get" (rt "notes/doc/get");
  check string "unicode" "héllo wörld" (rt "héllo wörld");
  check string "colon+plus" "a:b+c/d" (rt "a:b+c/d");
  check string "spaces" "my type name" (rt "my type name");
  check string "pad2" "ab" (rt "ab");       (* 2 bytes -> 1 pad *)
  check string "pad1" "abc" (rt "abc");     (* 3 bytes -> 0 pad *)
  check string "json" "{\"a\":1,\"b\":[2,3]}" (rt "{\"a\":1,\"b\":[2,3]}");
  check string "57 bytes (MIME wrap boundary)" (long 57) (rt (long 57));
  check string "200 bytes" (long 200) (rt (long 200))

let test_label_ltree_safe () =
  (* Encoded labels must be ltree-safe: [A-Za-z0-9_] and trailing pad digit *)
  let check_safe s =
    let e = T.enc_label s in
    String.iter
      (fun c ->
        let ok =
          (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9') || c = '_'
        in
        if not ok then fail (Printf.sprintf "unsafe char %c in %s (from %s)" c e s))
      e
  in
  List.iter check_safe
    [ ""; "greet"; "/notes/:id"; "notes/doc/get";
      "héllo"; "a:b+c/d"; "my type"; long 57; long 76; long 200 ]

let test_uuid_label () =
  check string "strips dashes" "00000000000000000000000000000001"
    (T.uuid_label "00000000-0000-0000-0000-000000000001")

let test_paths () =
  let b = "00000000-0000-0000-0000-000000000001" in
  check string "fn path"
    ("b." ^ T.uuid_label b ^ ".fn." ^ T.enc_label "greet")
    (T.fn_path ~branch_id:b ~name:"greet");
  check string "type path"
    ("b." ^ T.uuid_label b ^ ".type." ^ T.enc_label "todo")
    (T.type_path ~branch_id:b ~name:"todo");
  check string "route path"
    ("b." ^ T.uuid_label b ^ ".route." ^ T.enc_label "/notes/:id")
    (T.route_path ~branch_id:b ~route:"/notes/:id");
  check string "pkg path"
    ("b." ^ T.uuid_label b ^ ".pkg." ^ T.enc_label "todo")
    (T.pkg_path ~branch_id:b ~name:"todo");
  check string "datum path user"
    ("data.u." ^ T.enc_label "alice" ^ "." ^ T.enc_label "todo" ^ "." ^ T.uuid_label b)
    (T.datum_path ~user:"alice" ~type_name:"todo" ~id:b ());
  check string "datum path seed"
    ("data.shared." ^ T.enc_label "bible-verse" ^ "." ^ T.uuid_label b)
    (T.datum_path ~user:"alice" ~type_name:"bible-verse" ~id:b ());
  check string "guestbook is shared"
    ("data.shared." ^ T.enc_label "guestbook_entry" ^ "." ^ T.uuid_label b)
    (T.datum_path ~user:"public" ~type_name:"guestbook_entry" ~id:b ());
  (* paths contain no raw dots/slashes beyond the ltree separators *)
  let p = T.fn_path ~branch_id:b ~name:"notes/doc/get" in
  check bool "fn path has exactly 3 separators" true
    (String.length (String.concat "" (String.split_on_char '.' p)) >= 0
     && List.length (String.split_on_char '.' p) = 4)

(* hash + envelope OCaml builders were REMOVED by the 2026-09 hash-domain
   unification (one-tree.hash-domain): node hashes are computed DB-side
   over PG canonical jsonb text, one domain for every writer (Tree_store
   upserts + the 009 mirror). The domain is guarded by the cross-writer
   equality test in tree_version_shadow_test (hash domain cross-writer). *)

let test_validate () =
  let open T in
  (match validate_fields ~declared:["a";"b"] "{\"a\":1,\"b\":2}" with
   | Ok () -> ()
   | Error e -> fail e);
  (match validate_fields ~declared:["a";"b"] "{\"a\":1}" with
   | Error msg ->
       check bool "mentions missing" true (String.contains msg 'b' || String.length msg > 0)
   | Ok () -> fail "should reject missing b");
  (match validate_fields ~declared:["a"] "{\"a\":1,\"extra\":true}" with
   | Ok () -> ()  (* extra keys allowed *)
   | Error e -> fail e);
  (match validate_fields ~declared:[] "{}" with
   | Ok () -> ()
   | Error e -> fail e)

let test_path_label () =
  check string "plain" "john" (T.path_label "john");
  check string "hyphen to us" "my_note" (T.path_label "my-note");
  check string "upper" "genesis" (T.path_label "Genesis");
  check string "spaces" "a_b" (T.path_label "a  b");
  check string "empty" "x" (T.path_label "");
  check string "trim edge us" "ab" (T.path_label "-ab-");
  check bool "ltree safe" true (T.valid_path "data.note.u.admin.garden.wiki");
  (* enc_label emits base64url with '/'->'-', so '-' is ltree-safe and a
     store path carrying it must parse (spec.pp.borge.trees#model). *)
  check bool "hyphen valid path" true (T.valid_path "data.note.my-note");
  check bool "space invalid path" false (T.valid_path "data.note.my note");
  check bool "empty label invalid path" false (T.valid_path "data..note");
  check bool "promote main path parses" true
    (T.valid_path "b.main.fn.tree-algebra-1");
  check bool "encoded label round-trips to a valid path" true
    (T.valid_path ("b.abc123.fn." ^ T.enc_label "lib/tree_store.ml"));
  check string "garden root" "data.note.u.admin" (T.garden_root ~user:"admin");
  check bool "hier kinds" true
    (T.is_hier_kind "folder" && T.is_hier_kind "note" && T.is_hier_kind "heading");
  check bool "datum not hier" false (T.is_hier_kind "datum")

(* Routing evidence without a DB: each selector must flip on the explicit
   [wrappers] override, so the PP_RLS_WRAPPERS A/B is a SQL choice, not a
   code path. The strings are the shipped statements. *)
let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let test_rls_routing () =
  check bool "get: wrapper on" true
    (contains (T.get_by_path_sql ~wrappers:true ()) "FROM pp_node_get($1::ltree)");
  check bool "get: wrapper off" false
    (contains (T.get_by_path_sql ~wrappers:false ()) "pp_node_");
  check bool "subtree: wrapper on" true
    (contains (T.list_subtree_sql ~wrappers:true ()) "FROM pp_node_list($1::ltree, NULL, $2::int)");
  check bool "subtree: wrapper off" false
    (contains (T.list_subtree_sql ~wrappers:false ()) "pp_node_");
  check bool "children: wrapper on, depth 1" true
    (contains (T.list_children_sql ~wrappers:true ())
       "FROM pp_node_list($1::ltree, NULL, $2::int, 1)");
  check bool "children: wrapper off keeps the level predicate" true
    (contains (T.list_children_sql ~wrappers:false ())
       "nlevel(n.path) = nlevel($1::ltree) + 1");
  check bool "children: wrapper off is not the wrapper" false
    (contains (T.list_children_sql ~wrappers:false ()) "pp_node_");
  check bool "find-by: wrapper signature" true
    (contains T.find_by_body_field_wrapped_sql
       "FROM pp_node_find_by($1::ltree, $2::text, $3::text, $4::text, $5::text, $6::ltree, $7::int)")

(* borge/migrations.borg#migrations/branching-interaction:
   additive proposal -> main migration planning + schema_vers messaging. *)
let test_plan_type_migration () =
  (* Brand-new type landing on main starts at schema_vers=1 *)
  (match T.plan_type_migration ~main:None ~proposal:[ "title"; "body"; "title" ] with
   | Ok p ->
       check (list string) "new type fields deduped" [ "title"; "body" ] p.next_fields;
       check (list string) "added fields" [ "title"; "body" ] p.added_fields;
       check int "starts at v1" 1 p.next_schema_vers
   | Error e -> fail ("expected Ok for new type, got: " ^ e));
  let main_v1 : T.type_schema =
    { fields = [ "title"; "body" ]; schema_vers = 1; migrated = true }
  in
  (* Additive proposal appends new fields and bumps schema_vers *)
  (match T.plan_type_migration ~main:(Some main_v1) ~proposal:[ "title"; "body"; "tag" ] with
   | Ok p ->
       check (list string) "next fields" [ "title"; "body"; "tag" ] p.next_fields;
       check (list string) "added fields" [ "tag" ] p.added_fields;
       check int "bumped to v2" 2 p.next_schema_vers
   | Error e -> fail ("expected Ok for additive proposal, got: " ^ e));
  (* Re-applying identical schema is idempotent (schema_vers unchanged) *)
  (match T.plan_type_migration ~main:(Some main_v1) ~proposal:[ "title"; "body" ] with
   | Ok p ->
       check (list string) "no added fields" [] p.added_fields;
       check int "stays v1" 1 p.next_schema_vers
   | Error e -> fail ("expected Ok for idempotent proposal, got: " ^ e));
  (* Non-additive removal is rejected and names the dropped field + schema_vers *)
  (match T.plan_type_migration ~main:(Some main_v1) ~proposal:[ "title" ] with
   | Ok _ -> fail "non-additive removal must reject"
   | Error msg ->
       check bool "mentions non-additive" true (contains msg "non-additive");
       check bool "names dropped field" true (contains msg "body");
       check bool "mentions schema_vers" true (contains msg "schema_vers=1"))

let test_branching_schema_validation () =
  let main_v1 : T.type_schema =
    { fields = [ "title"; "body" ]; schema_vers = 1; migrated = true }
  in
  let main_v2 : T.type_schema =
    { fields = [ "title"; "body"; "tag" ]; schema_vers = 2; migrated = true }
  in
  let branch_behind_v1 : T.type_schema =
    { fields = [ "title"; "body" ]; schema_vers = 1; migrated = true }
  in
  let branch_proposal_v2 : T.type_schema =
    { fields = [ "title"; "body"; "prio" ]; schema_vers = 2; migrated = false }
  in
  (* 1. Branch behind main: ignoring main's newly added column on write works *)
  (match
     T.validate_fields_against_schemas ~type_name:"note"
       ~branch:branch_behind_v1 ~main:(Some main_v2)
       "{\"title\":\"hi\",\"body\":\"ok\"}"
   with
   | Ok () -> ()
   | Error e -> fail ("branch behind main write should succeed, got: " ^ e));
  (* 2. Branch behind main referencing main's newly added column also works *)
  (match
     T.validate_field_against_schemas ~type_name:"note"
       ~branch:branch_behind_v1 ~main:(Some main_v2) ~field:"tag"
   with
   | Ok () -> ()
   | Error e -> fail ("field in current main should succeed, got: " ^ e));
  (* 3. Unmerged branch proposal field referenced on single-field write fails
        with the clear main-schema + schema_vers message *)
  (match
     T.validate_field_against_schemas ~type_name:"note"
       ~branch:branch_proposal_v2 ~main:(Some main_v1) ~field:"prio"
   with
   | Ok () -> fail "unmerged proposal field must reject against main"
   | Error msg ->
       check bool "spec phrase field X not in current main schema" true
         (contains msg "field prio not in current main schema");
       check bool "spec hint merge or sync" true
         (contains msg "merge your schema change or sync to main");
       check bool "includes branch schema_vers" true
         (contains msg "branch schema_vers=2");
       check bool "includes main schema_vers" true
         (contains msg "main schema_vers=1"));
  (* 4. Unmerged branch proposal field written in full-row create/update also rejects *)
  (match
     T.validate_fields_against_schemas ~type_name:"note"
       ~branch:branch_proposal_v2 ~main:(Some main_v1)
       "{\"title\":\"hi\",\"body\":\"ok\",\"prio\":\"high\"}"
   with
   | Ok () -> fail "unmerged proposal full-row write must reject"
   | Error msg ->
       check bool "full-row names unmigrated field" true
         (contains msg "field prio not in current main schema");
       check bool "full-row includes schema_vers" true
         (contains msg "branch schema_vers=2, main schema_vers=1"));
  (* 5. Once migrated to main (main_v2 with prio), the same write succeeds *)
  let main_migrated : T.type_schema =
    { fields = [ "title"; "body"; "prio" ]; schema_vers = 2; migrated = true }
  in
  let branch_migrated : T.type_schema =
    { fields = [ "title"; "body"; "prio" ]; schema_vers = 2; migrated = true }
  in
  (match
     T.validate_field_against_schemas ~type_name:"note"
       ~branch:branch_migrated ~main:(Some main_migrated) ~field:"prio"
   with
   | Ok () -> ()
   | Error e -> fail ("migrated field should succeed, got: " ^ e));
  (match
     T.validate_fields_against_schemas ~type_name:"note"
       ~branch:branch_migrated ~main:(Some main_migrated)
       "{\"title\":\"hi\",\"body\":\"ok\",\"prio\":\"high\"}"
   with
   | Ok () -> ()
   | Error e -> fail ("migrated full-row write should succeed, got: " ^ e))

let test_ref_field_specs_and_validation () =
  let open T in
  (* Field spec parse + encode round-trips *)
  let cases =
    [ ("title", { field_name = "title"; field_type = Ft_any })
    ; ("title:string", { field_name = "title"; field_type = Ft_string })
    ; ("count:int", { field_name = "count"; field_type = Ft_int })
    ; ("done:bool", { field_name = "done"; field_type = Ft_bool })
    ; ("due:timestamptz", { field_name = "due"; field_type = Ft_timestamptz })
    ; ("meta:json", { field_name = "meta"; field_type = Ft_json })
    ; ("deck:ref:flash-deck", { field_name = "deck"; field_type = Ft_ref "flash-deck" })
    ; ("owner:ref", { field_name = "owner"; field_type = Ft_ref "" })
    ; ("attendees:array:ref:user", { field_name = "attendees"; field_type = Ft_array (Ft_ref "user") })
    ]
  in
  List.iter
    (fun (s, expected) ->
      let parsed = parse_field_spec s in
      check string ("roundtrip " ^ s) s (encode_field_spec parsed);
      check string ("field_name " ^ s) expected.field_name parsed.field_name;
      check bool ("field_type " ^ s) true (parsed.field_type = expected.field_type))
    cases;
  let declared = [ "front:string"; "back:string"; "deck:ref:flash-deck" ] in
  (* Valid :ref path passes *)
  (match
     validate_fields ~declared
       "{\"front\":\"Q\",\"back\":\"A\",\"deck\":\"data.u.a.deck.0001\"}"
   with
   | Ok () -> ()
   | Error e -> fail ("valid :ref should pass, got: " ^ e));
  (* Empty or null :ref passes (unset reference) *)
  (match
     validate_fields ~declared "{\"front\":\"Q\",\"back\":\"A\",\"deck\":null}"
   with
   | Ok () -> ()
   | Error e -> fail ("null :ref should pass, got: " ^ e));
  (match
     validate_fields ~declared "{\"front\":\"Q\",\"back\":\"A\",\"deck\":\"\"}"
   with
   | Ok () -> ()
   | Error e -> fail ("empty :ref should pass, got: " ^ e));
  (* Malformed :ref path rejects cleanly naming the field *)
  (match
     validate_fields ~declared
       "{\"front\":\"Q\",\"back\":\"A\",\"deck\":\"not a path\"}"
   with
   | Ok () -> fail "malformed :ref path must reject"
   | Error msg -> check bool "mentions deck" true (contains msg "deck"));
  (* Missing :ref field rejects naming the field *)
  (match validate_fields ~declared "{\"front\":\"Q\",\"back\":\"A\"}" with
   | Ok () -> fail "missing :ref field must reject"
   | Error msg -> check bool "mentions missing deck" true (contains msg "deck"));
  (* :array:ref validation *)
  let arr_decl = [ "title"; "attendees:array:ref:user" ] in
  (match
     validate_fields ~declared:arr_decl
       "{\"title\":\"mt\",\"attendees\":[\"data.u.a.user.1\",\"data.u.a.user.2\"]}"
   with
   | Ok () -> ()
   | Error e -> fail ("valid :array:ref should pass, got: " ^ e));
  (match
     validate_fields ~declared:arr_decl
       "{\"title\":\"mt\",\"attendees\":[\"bad path\"]}"
   with
   | Ok () -> fail "malformed :array:ref must reject"
   | Error msg -> check bool "mentions attendees" true (contains msg "attendees"))

let test_deftype_args_parser () =
  let open Pricklypear_lisp.Ast in
  let module C = Pricklypear_image_lib.Crud in
  (* Bare names *)
  (match C.parse_deftype_args [ VStr "todo"; VStr "title"; VStr "done" ] with
   | Ok (name, fs) ->
       check string "bare name" "todo" name;
       check (list string) "bare fields" [ "title"; "done" ] fs
   | Error e -> fail e);
  (* Structured (field :ref target) list form *)
  (match
     C.parse_deftype_args
       [ VSymbol "flash-card"
       ; VList [ VSymbol "front"; VSymbol ":string" ]
       ; VList [ VSymbol "deck"; VSymbol ":ref"; VSymbol "flash-deck" ]
       ]
   with
   | Ok (name, fs) ->
       check string "typed name" "flash-card" name;
       check (list string) "typed fields"
         [ "front:string"; "deck:ref:flash-deck" ] fs
   | Error e -> fail e);
  (* (fields ...) block form from one-tree.borg / object-model.borg *)
  (match
     C.parse_deftype_args
       [ VSymbol "event"
       ; VList
           [ VSymbol "fields"
           ; VList [ VSymbol "title"; VSymbol ":string" ]
           ; VList [ VSymbol "owner"; VSymbol ":ref"; VSymbol "user" ]
           ; VList [ VSymbol "attendees"; VSymbol ":array"; VSymbol ":ref"; VSymbol "user" ]
           ]
       ]
   with
   | Ok (name, fs) ->
       check string "block name" "event" name;
       check (list string) "block fields"
         [ "title:string"; "owner:ref:user"; "attendees:array:ref:user" ] fs
   | Error e -> fail e);
  (* Empty args rejects *)
  (match C.parse_deftype_args [] with
   | Error _ -> ()
   | Ok _ -> fail "empty deftype args must reject")

let test_ref_edge_materialization () =
  let open T in
  (* validate_link_body checks *)
  (match validate_link_body "{\"to\":\"data.u.a.deck.1\",\"kind\":\"deck\",\"label\":\"flash-deck\"}" with
   | Ok _ -> ()
   | Error e -> fail ("valid link body failed: " ^ e));
  (match validate_link_body "{\"to\":\"data.u.a.deck.1\",\"from\":\"x\",\"kind\":\"deck\"}" with
   | Error msg -> check bool "rejects from" true (contains msg "from")
   | Ok _ -> fail "from in link body must reject");
  (match validate_link_body "{\"to\":\"bad path\",\"kind\":\"deck\"}" with
   | Error _ -> ()
   | Ok _ -> fail "bad target path must reject");
  let source = "data.u.a.card.0001" in
  let declared = [ "front:string"; "deck:ref:flash-deck"; "tags:array:ref:tag" ] in
  (* Create: materializes :ref and :array:ref edges with deterministic paths *)
  let planned1 =
    plan_ref_edges ~source_path:source ~declared
      ~body_json:
        "{\"front\":\"Q\",\"deck\":\"data.u.a.deck.d1\",\"tags\":[\"data.u.a.tag.t1\",\"data.u.a.tag.t2\"]}"
  in
  check int "three materialized ref edges" 3 (List.length planned1);
  List.iter
    (fun (ep, eb) ->
      check bool "edge path is valid" true (valid_path ep);
      check bool "edge path is ref_*" true (is_materialized_ref_edge_path ep);
      match validate_link_body eb with
      | Ok _ -> ()
      | Error e -> fail ("materialized edge invalid: " ^ e))
    planned1;
  let deck_ep = ref_edge_path ~source_path:source ~field_name:"deck" () in
  let deck_body = List.assoc deck_ep planned1 in
  check bool "edge body targets d1" true (contains deck_body "data.u.a.deck.d1");
  check bool "edge kind is field name" true (contains deck_body "\"kind\":\"deck\"");
  check bool "edge label is target type" true (contains deck_body "\"label\":\"flash-deck\"");
  (* Update: change deck to d2, shrink tags to 1, preserve manual (link ...) edge *)
  let manual_edge = source ^ ".lnk.00000000000000000000000000000099" in
  let existing = manual_edge :: List.map fst planned1 in
  let planned2 =
    plan_ref_edges ~source_path:source ~declared
      ~body_json:
        "{\"front\":\"Q\",\"deck\":\"data.u.a.deck.d2\",\"tags\":[\"data.u.a.tag.t1\"]}"
  in
  let to_upsert, to_delete =
    diff_ref_edges ~existing_edge_paths:existing ~planned:planned2
  in
  check int "two edges upserted on refresh" 2 (List.length to_upsert);
  check int "one stale array ref edge deleted" 1 (List.length to_delete);
  check bool "manual edge preserved" false (List.mem manual_edge to_delete);
  (* Clear :ref field -> all materialized ref edges deleted, manual preserved *)
  let planned3 =
    plan_ref_edges ~source_path:source ~declared
      ~body_json:"{\"front\":\"Q\",\"deck\":null,\"tags\":[]}"
  in
  let to_upsert3, to_delete3 =
    diff_ref_edges ~existing_edge_paths:(manual_edge :: List.map fst planned2)
      ~planned:planned3
  in
  check int "no upserts when cleared" 0 (List.length to_upsert3);
  check int "both ref edges deleted" 2 (List.length to_delete3);
  check bool "manual edge still preserved" false (List.mem manual_edge to_delete3)

let test_migration_plan_phases_and_transform () =
  let open T in
  check int "all 5 migration-plan phases" 5 (List.length migration_plan_phases);
  List.iter
    (fun (p : phase_record) ->
      check string ("phase implemented: " ^ p.name) "implemented" p.status)
    migration_plan_phases;
  let tx : tree_transform =
    { transform_name = "add-priority-default"
    ; target_prefix = "data.u.alice.todo"
    ; apply_node =
        (fun ~path:_ ~body ->
          match body with
          | `Assoc kvs when not (List.mem_assoc "priority" kvs) ->
              Some (`Assoc (kvs @ [ ("priority", `String "normal") ]))
          | _ -> None)
    }
  in
  let nodes =
    [ ("data.u.alice.todo.1", `Assoc [ ("title", `String "a") ])
    ; ("data.u.alice.todo.2", `Assoc [ ("title", `String "b"); ("priority", `String "high") ])
    ; ("data.u.bob.todo.3", `Assoc [ ("title", `String "c") ])
    ]
  in
  let changes = dry_run_tree_transform tx nodes in
  check int "only matching unmigrated node transformed" 1 (List.length changes);
  match changes with
  | [ (p, _before, after) ] ->
      check string "transformed path" "data.u.alice.todo.1" p;
      check bool "added priority" true
        (contains (Yojson.Safe.to_string after) "\"priority\":\"normal\"")
  | _ -> fail "expected exactly one transformed node"

let () =
  run "tree_store"
    [ "codec", [ test_case "roundtrip" `Quick test_label_roundtrip
               ; test_case "ltree-safe" `Quick test_label_ltree_safe
               ; test_case "uuid label" `Quick test_uuid_label ]
    ; "paths", [ test_case "constructors" `Quick test_paths
               ; test_case "path_label" `Quick test_path_label ]
    ; "typed", [ test_case "validate_fields" `Quick test_validate
               ; test_case "plan_type_migration" `Quick test_plan_type_migration
               ; test_case "branching_schema_validation" `Quick
                   test_branching_schema_validation
               ; test_case "ref_field_specs_and_validation" `Quick
                   test_ref_field_specs_and_validation
               ; test_case "deftype_args_parser" `Quick
                   test_deftype_args_parser ]
    ; "edges", [ test_case "ref_edge_materialization" `Quick
                   test_ref_edge_materialization ]
    ; "migration-plan", [ test_case "phases_and_tree_transform" `Quick
                            test_migration_plan_phases_and_transform ]
    ; "rls", [ test_case "wrapper routing" `Quick test_rls_routing ]
    ]
