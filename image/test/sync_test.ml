(** local-first sync authority tests (local-first.sync, campaign 8.3).

    The heart of sync is PURE (no Postgres): manifest classification
    (the exchange's conflict DETECTION at node granularity) and the
    three-way merge planner (base = last-synced, ours = server,
    theirs = client — the campaign-3 diff philosophy). These tests
    exercise the pure core exhaustively, plus the JSON report rendering
    the sync/plan prim returns. The DB-backed harness
    (Sync.server_manifest / Sync.apply_client_node / Sync.commit) is
    exercised against the live dev image / shared PG when reachable, and
    skipped cleanly otherwise.

    Each test uses synthetic hashes (h1..hn) — content identity is
    opaque to the planner; only equality/membership matters.
*)

module S = Pricklypear_image_lib.Sync
open Alcotest

let h (n : int) : string = Printf.sprintf "h%d" n

(* ---- classify (two-way negotiation) ---- *)

let classify_same () =
  let server = [ ("data.u.x.a", h 1); ("data.u.x.b", h 2) ] in
  let client = [ ("data.u.x.a", h 1); ("data.u.x.b", h 2) ] in
  let r = S.classify server client in
  check (int) "same_len" 2 r.same_len;
  check (int) "client_only" 0 (List.length r.client_only);
  check (int) "server_only" 0 (List.length r.server_only);
  check (int) "diverge" 0 (List.length r.diverge)

let classify_client_new () =
  let server = [ ("data.u.x.a", h 1) ] in
  let client = [ ("data.u.x.a", h 1); ("data.u.x.b", h 2) ] in
  let r = S.classify server client in
  check (int) "same_len" 1 r.same_len;
  check (int) "client_only" 1 (List.length r.client_only);
  check (int) "server_only" 0 (List.length r.server_only);
  check (bool) "b on client" true (List.mem_assoc "data.u.x.b" r.client_only)

let classify_server_new () =
  let server = [ ("data.u.x.a", h 1); ("data.u.x.c", h 3) ] in
  let client = [ ("data.u.x.a", h 1) ] in
  let r = S.classify server client in
  check (int) "same_len" 1 r.same_len;
  check (int) "client_only" 0 (List.length r.client_only);
  check (int) "server_only" 1 (List.length r.server_only);
  check (bool) "c on server" true (List.mem_assoc "data.u.x.c" r.server_only)

let classify_diverge () =
  let server = [ ("data.u.x.a", h 1) ] in
  let client = [ ("data.u.x.a", h 9) ] in
  let r = S.classify server client in
  check (int) "same_len" 0 r.same_len;
  check (int) "diverge" 1 (List.length r.diverge);
  check (string) "div path" "data.u.x.a" (fst (List.hd r.diverge))

(* ---- three-way plan (base = last-synced, ours = server, theirs =
   client) ---- *)

let plan_one (plans : S.plan list) (path : string) : S.outcome =
  match List.find_opt (fun { S.path = p; _ } -> p = path) plans with
  | Some { S.outcome; _ } -> outcome
  | None -> failwith ("no plan for " ^ path)

let plan_unchanged () =
  let p = S.plan_of [ ("a", h 1) ] [ ("a", h 1) ] [ ("a", h 1) ] in
  (match plan_one p "a" with
   | S.Unchanged -> ()
   | _ -> failwith "expected Unchanged")

let plan_theirs_add () =
  (* client added a node neither base nor server have -> server applies it *)
  let p = S.plan_of [] [ ("a", h 1) ] [ ("a", h 1); ("b", h 2) ] in
  (match plan_one p "b" with
   | S.Theirs_add -> ()
   | _ -> failwith "expected Theirs_add")

let plan_ours_add () =
  (* server added a node; client never had it -> keep, no transfer *)
  let p = S.plan_of [] [ ("a", h 1); ("c", h 3) ] [ ("a", h 1) ] in
  (match plan_one p "c" with
   | S.Ours_keep -> ()
   | _ -> failwith "expected Ours_keep")

let plan_theirs_mod () =
  (* client edited a node the server never moved from base -> apply client
     body (a clean client edit). *)
  let p = S.plan_of [ ("a", h 1) ] [ ("a", h 1) ] [ ("a", h 9) ] in
  (match plan_one p "a" with
   | S.Theirs_mod -> ()
   | _ -> failwith "expected Theirs_mod")

let plan_ours_mod () =
  (* server edited a node the client never moved from base -> keep server *)
  let p = S.plan_of [ ("a", h 1) ] [ ("a", h 9) ] [ ("a", h 1) ] in
  (match plan_one p "a" with
   | S.Ours_keep -> ()
   | _ -> failwith "expected Ours_keep")

let plan_identical () =
  (* both moved to the SAME new hash -> one change, keep either *)
  let p = S.plan_of [ ("a", h 1) ] [ ("a", h 9) ] [ ("a", h 9) ] in
  (match plan_one p "a" with
   | S.Identical -> ()
   | _ -> failwith "expected Identical")

let plan_conflict () =
  (* base present, both changed to different hashes -> report conflict *)
  let p = S.plan_of [ ("a", h 1) ] [ ("a", h 8) ] [ ("a", h 9) ] in
  (match plan_one p "a" with
   | S.Conflict (path, b, o, t) ->
       check (string) "path" "a" path;
       check (string) "base" (h 1) b;
       check (string) "ours" (h 8) o;
       check (string) "theirs" (h 9) t
   | _ -> failwith "expected Conflict")

let plan_theirs_del () =
  (* client deleted a node the server still holds -> delete server node *)
  let p = S.plan_of [ ("a", h 1) ] [ ("a", h 1) ] [] in
  (match plan_one p "a" with
   | S.Theirs_del -> ()
   | _ -> failwith "expected Theirs_del")

let plan_ours_del () =
  (* server deleted a node the client still holds -> client pulls *)
  let p = S.plan_of [ ("a", h 1) ] [] [ ("a", h 1) ] in
  (match plan_one p "a" with
   | S.Ours_del -> ()
   | _ -> failwith "expected Ours_del")

let actionable_only_transfers () =
  (* only transfer-or-conflict rows are actionable *)
  let p =
    S.plan_of
      [ ("a", h 1); ("b", h 1); ("c", h 1); ("d", h 1); ("e", h 1) ]
      [ ("a", h 1); ("b", h 1); ("c", h 8); ("d", h 1); ("e", h 1) ]
      [ ("a", h 1); ("b", h 9); ("c", h 1); ("d", h 9); ("e", h 1) ]
  in
  let act = S.actionable p in
  let paths = List.map (fun { S.path; _ } -> path) act in
  check (bool) "unchanged a filtered" true (not (List.mem "a" paths));
  check (bool) "theirs_mod b actionable" true (List.mem "b" paths);
  check (bool) "ours_keep c filtered" true (not (List.mem "c" paths));
  check (bool) "conflict d actionable" true (List.mem "d" paths);
  check (bool) "unchanged e filtered" true (not (List.mem "e" paths))

(* ---- JSON rendering (the sync/plan prim surface) ---- *)

let json_report_roundtrip () =
  let r = S.classify [ ("a", h 1) ] [ ("a", h 9); ("b", h 2) ] in
  let j = Yojson.Safe.from_string (S.json_of_report r) in
  (match j with
   | `Assoc kv ->
       check (int) "same" 0 (match List.assoc_opt "same" kv with Some (`Int n) -> n | _ -> -1);
       check (int) "client_only" 1 (match List.assoc_opt "client_only" kv with Some (`Int n) -> n | _ -> -1);
       check (int) "diverge" 1 (match List.assoc_opt "diverge" kv with Some (`Int n) -> n | _ -> -1)
   | _ -> failwith "expected Assoc")

let json_plan_roundtrip () =
  let p = S.plan_of [ ("a", h 1) ] [ ("a", h 8) ] [ ("a", h 9) ] in
  let j = Yojson.Safe.from_string (S.json_of_plan p) in
  (match j with
   | `Assoc kv ->
       (match List.assoc_opt "rows" kv with
        | Some (`List [ `Assoc row ]) ->
            (match List.assoc_opt "outcome" row with
             | Some (`String "conflict") -> ()
             | _ -> failwith "expected conflict outcome in JSON")
        | _ -> failwith "expected one row")
   | _ -> failwith "expected Assoc")

(* ---- delta exchange (merge_delta: the client's manifest implied by
   its delta against the stored base — the chunked protocol's server
   half, 2026-09-11) ---- *)

let merge_delta_empty () =
  let base = [ ("a", h 1); ("b", h 2) ] in
  Alcotest.(check (list (pair string string)))
    "empty delta = the base" (S.normalize base)
    (S.merge_delta ~base ~changes:[] ~deleted:[])

let merge_delta_change () =
  let base = [ ("a", h 1); ("b", h 2) ] in
  let got = S.merge_delta ~base ~changes:[ ("a", h 9) ] ~deleted:[] in
  Alcotest.(check (list (pair string string)))
    "changed path carries the new hash"
    (S.normalize [ ("a", h 9); ("b", h 2) ]) got

let merge_delta_add () =
  let base = [ ("a", h 1) ] in
  let got = S.merge_delta ~base ~changes:[ ("new", h 7) ] ~deleted:[] in
  Alcotest.(check (list (pair string string)))
    "delta addition lands in the reconstructed manifest"
    (S.normalize [ ("a", h 1); ("new", h 7) ]) got

let merge_delta_delete () =
  let base = [ ("a", h 1); ("b", h 2) ] in
  let got = S.merge_delta ~base ~changes:[] ~deleted:[ "a" ] in
  Alcotest.(check (list (pair string string)))
    "deleted path drops from the reconstructed manifest"
    (S.normalize [ ("b", h 2) ]) got

let merge_delta_roundtrip_plan () =
  (* the point of merge_delta: reconstructed theirs + stored base feeds
     the SAME plan_of as v1. Server adds x, client edits a, client adds
     n, client deletes b → plan must show ours_add/theirs_mod/theirs_add/
     theirs_del and NOTHING else *)
  let base = [ ("a", h 1); ("b", h 2) ] in
  let server = [ ("a", h 1); ("b", h 2); ("x", h 5) ] in
  let theirs =
    S.merge_delta ~base ~changes:[ ("a", h 9); ("n", h 4) ] ~deleted:[ "b" ]
  in
  let plans = S.plan_of base server theirs in
  let outcomes =
    List.filter_map
      (fun { S.path; outcome } ->
        match outcome with
        | S.Unchanged -> None
        | o -> Some (path, o))
      plans
  in
  Alcotest.(check int) "four actionable rows" 4 (List.length outcomes);
  List.iter
    (fun (path, o) ->
      match path, o with
      | "x", S.Ours_keep -> ()
      | "a", S.Theirs_mod -> ()
      | "n", S.Theirs_add -> ()
      | "b", S.Theirs_del -> ()
      | p, _ -> failwith ("unexpected plan row " ^ p))
    outcomes

(* ---- sync-conflicts: resolution policies, offline identity, skew, txns ---- *)

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let conflict_lww_resolution () =
  let base = `Assoc [ ("title", `String "v0") ] in
  let ours = `Assoc [ ("title", `String "server") ] in
  let theirs = `Assoc [ ("title", `String "client") ] in
  (* Client strictly newer wins, obituary surfaced *)
  let r1 =
    S.resolve_conflict ~policy:S.default_lww_policy ~path:"data.u.a.todo.1"
      ~base_body:base ~ours_body:ours ~theirs_body:theirs
      ~ours_updated:100.0 ~theirs_updated:(Some 105.0) ()
  in
  check bool "client wins when newer" true (r1.winner = `Client);
  check string "merged body is client" (Yojson.Safe.to_string theirs)
    (Yojson.Safe.to_string r1.merged_body);
  check bool "obituary non-empty" true (contains ~needle:"CONFLICT" r1.obituary);
  (* Tie keeps server deterministically *)
  let r2 =
    S.resolve_conflict ~policy:S.default_lww_policy ~path:"data.u.a.todo.1"
      ~base_body:base ~ours_body:ours ~theirs_body:theirs
      ~ours_updated:100.0 ~theirs_updated:(Some 100.0) ()
  in
  check bool "tie keeps server" true (r2.winner = `Server);
  check string "merged body is server" (Yojson.Safe.to_string ours)
    (Yojson.Safe.to_string r2.merged_body);
  check bool "obituary names loss" true (contains ~needle:"lost" r2.obituary)

let conflict_semantic_and_crdt_merge () =
  let policy =
    S.parse_merge_policy
      (`Assoc
         [ ("strategy", `String "semantic")
         ; ( "fields"
           , `Assoc
               [ ("body", `String "three-way-text")
               ; ("views", `String "counter-sum")
               ; ("tags", `String "set-union")
               ; ("status", `String "lww")
               ] )
         ])
  in
  let base =
    `Assoc
      [ ("body", `String "line1\nline2\nline3")
      ; ("views", `Int 10)
      ; ("tags", `List [ `String "a"; `String "b" ])
      ; ("status", `String "open")
      ]
  in
  let ours =
    `Assoc
      [ ("body", `String "line1-server\nline2\nline3")
      ; ("views", `Int 13) (* +3 *)
      ; ("tags", `List [ `String "a"; `String "c" ]) (* removed b, added c *)
      ; ("status", `String "in-progress")
      ]
  in
  let theirs =
    `Assoc
      [ ("body", `String "line1\nline2\nline3-client")
      ; ("views", `Int 15) (* +5 *)
      ; ("tags", `List [ `String "a"; `String "b"; `String "d" ]) (* added d *)
      ; ("status", `String "done")
      ]
  in
  let r =
    S.resolve_conflict ~policy ~path:"data.u.a.note.1" ~base_body:base
      ~ours_body:ours ~theirs_body:theirs ~ours_updated:200.0
      ~theirs_updated:(Some 210.0) ()
  in
  check bool "winner is Merged" true (r.winner = `Merged);
  (match r.merged_body with
   | `Assoc kvs ->
       check string "disjoint 3-way text merge"
         "line1-server\nline2\nline3-client"
         (match List.assoc_opt "body" kvs with Some (`String s) -> s | _ -> "");
       check int "PN-counter sum 10 + 3 + 5 = 18" 18
         (match List.assoc_opt "views" kvs with Some (`Int n) -> n | _ -> -1);
       check (list string) "add-wins set union"
         [ "a"; "c"; "d" ]
         (match List.assoc_opt "tags" kvs with
          | Some (`List xs) ->
              List.filter_map (function `String s -> Some s | _ -> None) xs
          | _ -> []);
       check string "LWW status picks newer client" "done"
         (match List.assoc_opt "status" kvs with Some (`String s) -> s | _ -> "")
   | _ -> failwith "expected Assoc merged body");
  (* Overlapping same-line edit emits explicit conflict markers *)
  match
    S.three_way_text_merge ~base:"same" ~ours:"server-edit" ~theirs:"client-edit"
  with
  | `Conflict marked ->
      check bool "has server marker" true (contains ~needle:"<<<<<<< server" marked);
      check bool "has client marker" true (contains ~needle:">>>>>>> client" marked)
  | `Clean _ -> failwith "overlapping edit must emit conflict markers"

let conflict_file_policies () =
  (* Keep-both pull collision *)
  let policy = S.parse_merge_policy (`Assoc [ ("strategy", `String "keep-both") ]) in
  let r =
    S.resolve_conflict ~policy ~path:"data.u.a.file.doc" ~stamp:"20261205"
      ~base_body:(`Assoc []) ~ours_body:(`Assoc [ ("v", `Int 1) ])
      ~theirs_body:(`Assoc [ ("v", `Int 2) ]) ~ours_updated:10.0
      ~theirs_updated:(Some 20.0) ()
  in
  let expected_copy = "data.u.a.file.doc.ppconflict-20261205" in
  check bool "keep-both winner carries copy path" true
    (r.winner = `Keep_both expected_copy);
  check bool "conflict_copy present" true (Option.is_some r.conflict_copy);
  (* Per-path file push LWW by (mtime, sha256) *)
  check bool "higher mtime wins" true
    (S.resolve_file_push_lww ~ours_mtime:100.0 ~ours_sha256:"aaa"
       ~theirs_mtime:101.0 ~theirs_sha256:"000" = `Client);
  check bool "mtime tie breaks by sha256" true
    (S.resolve_file_push_lww ~ours_mtime:100.0 ~ours_sha256:"aaa"
       ~theirs_mtime:100.0 ~theirs_sha256:"bbb" = `Client);
  check bool "mtime tie keeps server when server sha256 higher" true
    (S.resolve_file_push_lww ~ours_mtime:100.0 ~ours_sha256:"fff"
       ~theirs_mtime:100.0 ~theirs_sha256:"bbb" = `Server)

let offline_identity_asserts_server_author () =
  let secret = "device-key-secret-001" in
  let path = "data.u.alice.todo.1" in
  let updated_at = "1733360000.0" in
  let body_json = "{\"title\":\"offline\"}" in
  let sig_hex =
    S.sign_sync_envelope ~secret ~device_id:"laptop-1" ~user:"alice"
      ~path ~updated_at ~body_json
  in
  let cred : S.device_credential =
    { device_id = "laptop-1"; user = "alice"; key_id = "k1"; sig_hex }
  in
  (* Valid credential returns server-asserted session_user even if envelope claimed bob *)
  (match
     S.verify_and_assert_author ~session_user:"alice" ~secret ~cred
       ~path ~updated_at ~body_json ~claimed_author:"bob"
   with
   | Ok author -> check string "server asserts alice" "alice" author
   | Error e -> failwith ("expected Ok, got: " ^ e));
  (* Cross-user credential rejected *)
  (match
     S.verify_and_assert_author ~session_user:"bob" ~secret ~cred
       ~path ~updated_at ~body_json ~claimed_author:"alice"
   with
   | Error msg -> check bool "rejects cross-user" true (contains ~needle:"does not match" msg)
   | Ok _ -> failwith "cross-user credential must fail");
  (* Forged signature rejected *)
  let bad_cred = { cred with sig_hex = String.make 64 '0' } in
  (match
     S.verify_and_assert_author ~session_user:"alice" ~secret ~cred:bad_cred
       ~path ~updated_at ~body_json ~claimed_author:"alice"
   with
   | Error msg -> check bool "rejects bad sig" true (contains ~needle:"signature" msg)
   | Ok _ -> failwith "forged signature must fail");
  (* Anonymous rejected *)
  (match
     S.verify_and_assert_author ~session_user:"anonymous" ~secret ~cred
       ~path ~updated_at ~body_json ~claimed_author:"anonymous"
   with
   | Error _ -> ()
   | Ok _ -> failwith "anonymous must fail")

let semantics_version_skew_gate () =
  check bool "matching versions pass" true
    (S.check_semantics_skew ~server_ver:1 ~client_ver:1 ~has_code_edits:true
     = S.Skew_match);
  (match S.check_semantics_skew ~server_ver:2 ~client_ver:1 ~has_code_edits:true with
   | S.Skew_code_gate { action = `Reeval_source; notice; _ } ->
       check bool "mentions re-eval" true (contains ~needle:"re-eval" notice)
   | _ -> failwith "expected Reeval_source gate");
  (match S.check_semantics_skew ~server_ver:1 ~client_ver:2 ~has_code_edits:true with
   | S.Skew_code_gate { action = `Rebase_required; notice; _ } ->
       check bool "mentions rebase" true (contains ~needle:"rebase" notice)
   | _ -> failwith "expected Rebase_required gate");
  (match S.check_semantics_skew ~server_ver:2 ~client_ver:1 ~has_code_edits:false with
   | S.Skew_data_warn { notice; _ } ->
       check bool "surfaces data skew" true (contains ~needle:"data-only" notice)
   | _ -> failwith "expected Skew_data_warn")

let transactions_under_sync_atomicity () =
  (* 3-node atomic tx group where only node "b" conflicts; "d" is outside the tx *)
  let plans =
    S.plan_of
      [ ("a", h 1); ("b", h 1); ("c", h 1); ("d", h 1) ]
      [ ("a", h 1); ("b", h 8); ("c", h 1); ("d", h 1) ]
      [ ("a", h 2); ("b", h 9); ("c", h 3); ("d", h 4) ]
  in
  let tx_groups : S.tx_group list =
    [ { tx_id = "tx-42"; paths = [ "a"; "b"; "c" ] } ]
  in
  let escalated, broken = S.enforce_tx_atomicity ~tx_groups plans in
  check (list string) "broken tx id surfaced" [ "tx-42" ] broken;
  (* a, b, c must ALL be Conflict; d must remain Theirs_mod *)
  List.iter
    (fun p ->
      match plan_one escalated p with
      | S.Conflict _ -> ()
      | _ -> failwith ("expected tx member " ^ p ^ " escalated to Conflict"))
    [ "a"; "b"; "c" ];
  (match plan_one escalated "d" with
   | S.Theirs_mod -> ()
   | _ -> failwith "unrelated path d must remain Theirs_mod");
  (* Clean tx group (no conflicts) stays untouched *)
  let clean_plans =
    S.plan_of [ ("a", h 1); ("b", h 1) ] [ ("a", h 1); ("b", h 1) ]
      [ ("a", h 2); ("b", h 3) ]
  in
  let escalated2, broken2 =
    S.enforce_tx_atomicity ~tx_groups:[ { tx_id = "tx-clean"; paths = [ "a"; "b" ] } ]
      clean_plans
  in
  check (list string) "clean tx has no broken ids" [] broken2;
  check bool "a stays Theirs_mod" true (plan_one escalated2 "a" = S.Theirs_mod)

(* ---- client-packages: evaluate libs/sync/lib.pp & libs/replication/lib.pp offline ---- *)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let client_packages_eval_offline () =
  let open Pricklypear_lisp in
  let prims = Eval.make_prim_table () in
  Prims_pure.install prims;
  let last_call = ref "" in
  let mock name =
    Hashtbl.replace prims name (fun _args ->
      last_call := name;
      Ast.VStr ("mock:" ^ name))
  in
  List.iter mock
    [ "sync/plan"; "sync/push"; "sync/plan2"; "sync/push2"; "sync/commit2"
    ; "replication/unit"; "lens/fork" ];
  let env = Env.create () in
  Hashtbl.iter (fun name _ -> Env.define env name (Ast.VPrim name)) prims;
  let eval src =
    Control.run_with_rim ~prims (fun () -> Eval.read_eval_all_direct ~prims env src)
  in
  ignore (eval (read_file "../../libs/sync/lib.pp"));
  ignore (eval (read_file "../../libs/replication/lib.pp"));
  (* libs/sync pure surface *)
  check string "lww client newer" "\"client\""
    (Reader.pp_value (eval "(sync/lww-winner 200 100)"));
  check string "lww tie keeps server" "\"server\""
    (Reader.pp_value (eval "(sync/lww-winner 100 100)"));
  check string "conflict obituary"
    "\"CONFLICT data.u.a.t.1 winner=server server=h1 client=h2\""
    (Reader.pp_value (eval "(sync/conflict-obituary \"data.u.a.t.1\" \"server\" \"h1\" \"h2\")"));
  check string "quiet report is #t" "#t"
    (Reader.pp_value (eval "(sync/quiet? \"{\\\"applied\\\":0,\\\"server_only\\\":0,\\\"diverge\\\":0,\\\"generation\\\":\\\"7\\\"}\")"));
  check string "busy report is #f" "#f"
    (Reader.pp_value (eval "(sync/quiet? \"{\\\"applied\\\":2,\\\"server_only\\\":0,\\\"diverge\\\":0,\\\"generation\\\":\\\"7\\\"}\")"));
  check string "summarize quiet" "\"sync quiet (gen=7)\""
    (Reader.pp_value (eval "(sync/summarize-report \"{\\\"applied\\\":0,\\\"server_only\\\":0,\\\"diverge\\\":0,\\\"generation\\\":\\\"7\\\"}\")"));
  (* libs/sync prim wrapper *)
  check string "sync/plan-three-way calls sync/plan" "\"mock:sync/plan\""
    (Reader.pp_value (eval "(sync/plan-three-way (list) (list))"));
  check string "recorded prim call" "sync/plan" !last_call;
  (* libs/replication pure surface *)
  check string "lens name without date" "\"admin/lens-laptop\""
    (Reader.pp_value (eval "(replication/lens-name \"admin\" \"laptop\" \"\")"));
  check string "lens name with date" "\"admin/lens-laptop-2026-12-05\""
    (Reader.pp_value (eval "(replication/lens-name \"admin\" \"laptop\" \"2026-12-05\")"));
  check string "user path pushable" "#t"
    (Reader.pp_value (eval "(replication/pushable-path? \"data.u.admin.todo.1\")"));
  check string "space path not pushable" "#f"
    (Reader.pp_value (eval "(replication/pushable-path? \"data.s.board.card.1\")"));
  check string "shared path not pushable" "#f"
    (Reader.pp_value (eval "(replication/pushable-path? \"data.shared.bible.1\")"));
  check string "filter-pushable drops spaces and shared"
    "((\"data.u.a.t.1\" \"h1\"))"
    (Reader.pp_value
       (eval
          "(replication/filter-pushable (list (list \"data.u.a.t.1\" \"h1\") (list \"data.s.board.c.2\" \"h2\") (list \"data.shared.b.3\" \"h3\")))"));
  check string "replication/fork-lens calls lens/fork" "\"mock:lens/fork\""
    (Reader.pp_value (eval "(replication/fork-lens \"laptop\")"));
  check string "recorded lens/fork" "lens/fork" !last_call

let () =
  Alcotest.run "sync" [
    ("classify", [
        test_case "same" `Quick classify_same;
        test_case "client-new" `Quick classify_client_new;
        test_case "server-new" `Quick classify_server_new;
        test_case "diverge" `Quick classify_diverge;
      ]);
    ("three-way", [
        test_case "unchanged" `Quick plan_unchanged;
        test_case "theirs-add" `Quick plan_theirs_add;
        test_case "ours-add" `Quick plan_ours_add;
        test_case "theirs-mod" `Quick plan_theirs_mod;
        test_case "ours-mod" `Quick plan_ours_mod;
        test_case "identical" `Quick plan_identical;
        test_case "conflict" `Quick plan_conflict;
        test_case "theirs-del" `Quick plan_theirs_del;
        test_case "ours-del" `Quick plan_ours_del;
        test_case "actionable-subset" `Quick actionable_only_transfers;
      ]);
    ("json", [
        test_case "report" `Quick json_report_roundtrip;
        test_case "plan" `Quick json_plan_roundtrip;
      ]);
    ("delta", [
        test_case "empty-delta-is-base" `Quick merge_delta_empty;
        test_case "change" `Quick merge_delta_change;
        test_case "add" `Quick merge_delta_add;
        test_case "delete" `Quick merge_delta_delete;
        test_case "roundtrip-plan" `Quick merge_delta_roundtrip_plan;
      ]);
    ("sync-conflicts", [
        test_case "lww-resolution" `Quick conflict_lww_resolution;
        test_case "semantic-and-crdt-merge" `Quick conflict_semantic_and_crdt_merge;
        test_case "file-conflict-policies" `Quick conflict_file_policies;
        test_case "offline-identity-server-asserted" `Quick offline_identity_asserts_server_author;
        test_case "semantics-version-skew" `Quick semantics_version_skew_gate;
        test_case "transactions-under-sync" `Quick transactions_under_sync_atomicity;
      ]);
    ("client-packages", [
        test_case "libs-sync-and-replication-eval-offline" `Quick client_packages_eval_offline;
      ]);
  ]
