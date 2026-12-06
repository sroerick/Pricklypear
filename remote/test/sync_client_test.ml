(* sync_client_test.ml — push_paths: bodies only for nodes that changed
   against the recorded base (borge/local-first.borg sync; the quiet
   round POSTs the manifest, not every envelope — nginx 413 at ~1MB). *)

open Sync_client

let test_no_base_sends_everything () =
  let m = [ ("data.u.a.x.1", "h1"); ("data.u.a.x.2", "h2") ] in
  Alcotest.(check (list (pair string string)))
    "no base: whole manifest" m (push_paths ~base:[] m)

let test_unchanged_nodes_skip_bodies () =
  let base = [ ("data.u.a.x.1", "h1"); ("data.u.a.x.2", "h2") ] in
  let m = [ ("data.u.a.x.1", "h1"); ("data.u.a.x.2", "h2") ] in
  Alcotest.(check (list (pair string string)))
    "quiet round: manifest matches base, nothing travels" []
    (push_paths ~base m)

let test_changed_and_new_travel () =
  let base = [ ("data.u.a.x.1", "h1"); ("data.u.a.x.2", "h2") ] in
  (* x1 edited locally (hash moved), x2 untouched, x3 written offline *)
  let m =
    [ ("data.u.a.x.1", "h1-local"); ("data.u.a.x.2", "h2"); ("data.u.a.x.3", "h3") ]
  in
  Alcotest.(check (list (pair string string)))
    "only the edit + the addition travel"
    [ ("data.u.a.x.1", "h1-local"); ("data.u.a.x.3", "h3") ]
    (push_paths ~base m)

let test_locally_written_unstamped_travel () =
  (* a locally-written envelope's manifest hash is "" until the
     convergence pull stamps it; base holds the server hash, so the
     pair differs and the body MUST travel (else the edit never lands) *)
  let base = [ ("data.u.a.x.1", "h1") ] in
  let m = [ ("data.u.a.x.1", "") ] in
  Alcotest.(check (list (pair string string)))
    "unstamped local write travels" [ ("data.u.a.x.1", "") ]
    (push_paths ~base m)

let test_server_side_delete_stays_quiet () =
  (* node deleted server-side since base, client copy untouched: the
     three-way plan mirrors the deletion from the BASE — no body needed *)
  let base = [ ("data.u.a.x.1", "h1"); ("data.u.a.x.2", "h2") ] in
  let m = [ ("data.u.a.x.1", "h1") ] in
  Alcotest.(check (list (pair string string)))
    "client-side-unchanged node needs no body" []
    (push_paths ~base m)

(* ---- delta_of: the client's delta against its recorded base ---- *)

let test_delta_empty () =
  let base = [ ("data.u.a.x.1", "h1") ] in
  let changes, deletes = delta_of ~base base in
  Alcotest.(check (list (pair string string)))
    "manifest == base: no changes" [] changes;
  Alcotest.(check (list string)) "no deletions" [] deletes

let test_delta_change_and_add () =
  let base = [ ("a", "h1"); ("b", "h2") ] in
  let manifest = [ ("a", "h1-new"); ("b", "h2"); ("c", "h3") ] in
  let changes, deletes = delta_of ~base manifest in
  Alcotest.(check (list (pair string string)))
    "edit + addition travel"
    [ ("a", "h1-new"); ("c", "h3") ]
    changes;
  Alcotest.(check (list string)) "no deletions" [] deletes

let test_delta_delete () =
  let base = [ ("a", "h1"); ("b", "h2") ] in
  let manifest = [ ("b", "h2") ] in
  let changes, deletes = delta_of ~base manifest in
  Alcotest.(check (list (pair string string))) "no changes" [] changes;
  Alcotest.(check (list string)) "dropped base path is a deletion" [ "a" ] deletes

(* ---- chunk_bodies: request-sized body chunks (edge-proxy ~1MB cap) ---- *)

let test_chunk_small_single () =
  let bodies = [ ("p1", "{v:1}"); ("p2", "{v:2}") ] in
  (match chunk_bodies ~max_bytes:100_000 bodies with
   | [ only ] ->
       Alcotest.(check int) "one chunk holds both" 2 (List.length only)
   | _ -> Alcotest.fail "expected a single chunk")

let test_chunk_respects_cap () =
  let env = String.make 5000 'x' in
  let bodies = List.init 40 (fun i -> (Printf.sprintf "p%d" i, env)) in
  let chunks = chunk_bodies ~max_bytes:60_000 bodies in
  (* 40 x ~5KB = ~200KB; 60KB cap => 4 chunks *)
  Alcotest.(check int) "splits into 4 chunks" 4 (List.length chunks);
  List.iter
    (fun c -> Alcotest.(check bool) "chunk nonempty" true (c <> []))
    chunks;
  let total =
    List.fold_left (fun acc c -> acc + List.length c) 0 chunks
  in
  Alcotest.(check int) "all bodies preserved across chunks" 40 total

let test_chunk_exact_one () =
  let bodies = [ ("p1", String.make 100 'x') ] in
  (match chunk_bodies ~max_bytes:50 bodies with
   | [ [ _ ] ] -> ()
   | _ -> Alcotest.fail "an oversized single body still travels (own chunk)")

(* ------ the space scope: PULL + PROPOSE, never client-pushed ------ *)

let test_pushable_paths_drop_space_rows () =
  (* space rows (the data.s prefix family) join the manifest for pulls and
     the base, but NEVER travel in a client push — the server is sole
     write authority for spaces (borge/local-first.borg sync, SPACE
     SUBTREES subsection) *)
  let m =
    [ ("data.u." ^ "anon5.testty.1", "h1")
    ; ("data.s.cactus5.memty.9", "h2")
    ; ("data.shared.seedty.4", "h3") ]
  in
  Alcotest.(check (list (pair string string)))
    "space rows dropped, everything else kept"
    [ ("data.u." ^ "anon5.testty.1", "h1"); ("data.shared.seedty.4", "h3") ]
    (pushable_paths m)

(* ---- phasing: Phase 1 read-only refresh, Phase 2 background loop backoff,
   and code-lens branch-pointer sync separation ---- *)

let with_tmpdir f =
  let base = Filename.get_temp_dir_name () in
  let dir =
    Filename.concat base
      (Printf.sprintf "sync-client-test-%d-%d" (Unix.getpid ()) (Random.int 100000))
  in
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> (try Unix.rmdir dir with _ -> ())) (fun () -> f dir)

let test_phase1_readonly_refresh () =
  with_tmpdir (fun root ->
    let lens : Lens_store.lens =
      { root; owner = "admin"; device = "laptop"; branch = "admin/lens-laptop"; generation = 1L }
    in
    let u = Lens_store.enc_label "admin" in
    let p_stale = "data.u." ^ u ^ ".todo.stale" in
    let p_new = "data.u." ^ u ^ ".todo.srv1" in
    Lens_store.put_body ~lens ~path:p_stale ~kind:"datum" ~type_:"todo"
      ~author:"admin" ~body:(`Assoc [ ("title", `String "local only") ]);
    let srv_env =
      Yojson.Safe.to_string
        (`Assoc [ ("v", `Int 1); ("kind", `String "datum");
                  ("path", `String p_new); ("type", `String "todo");
                  ("body", `Assoc [ ("title", `String "from server") ]);
                  ("author", `String "admin"); ("hash", `String "hsrv1");
                  ("created_at", `String "t"); ("updated_at", `String "t") ])
    in
    let push_called = ref false in
    let transport prim args =
      let open Pricklypear_lisp.Ast in
      match prim, args with
      | "sync/push", _ | "sync/push2", _ ->
          push_called := true;
          Error (Failure "Phase 1 readonly must never push")
      | "sync/plan", _ ->
          Ok
            (VStr
               (Yojson.Safe.to_string
                  (`Assoc
                     [ ("same", `Int 0)
                     ; ("client_only", `Int 1)
                     ; ("server_only", `Int 1)
                     ; ("diverge", `Int 0)
                     ; ("client_only_paths", `List [ `String p_stale ])
                     ; ("server_only_paths", `List [ `String p_new ])
                     ; ("diverge_paths", `List [])
                     ])))
      | "tree/get", [ VStr p ] when p = p_new -> Ok (VStr srv_env)
      | "current-branch", [] -> Ok (VStr "admin/personal")
      | "gen-now", [] -> Ok (VInt 11L)
      | _ -> Error (Failure ("unexpected prim " ^ prim))
    in
    let r = run_readonly_refresh ~transport ~lens ~quiet:true () in
    Alcotest.(check bool) "readonly refresh ok" true r.ok;
    Alcotest.(check bool) "never pushed" false !push_called;
    Alcotest.(check int) "pushed = 0" 0 r.pushed;
    Alcotest.(check int) "pulled = 1" 1 r.pulled;
    Alcotest.(check int) "stale local deleted" 1 r.deleted_local;
    Alcotest.(check bool) "server node materialized" true
      (Lens_store.get ~lens p_new <> None);
    Alcotest.(check bool) "stale local removed" true
      (Lens_store.get ~lens p_stale = None);
    (match Lens_store.snapshot_full ~lens with
     | Some (b, g, sem) ->
         Alcotest.(check string) "pinned branch" "admin/personal" b;
         Alcotest.(check int64) "pinned gen" 11L g;
         Alcotest.(check int) "pinned semantics" Lens_store.current_semantics_version sem
     | None -> Alcotest.fail "snapshot not pinned"))

let test_code_lens_sync_uses_merge_branch () =
  with_tmpdir (fun root ->
    let lens : Lens_store.lens =
      { root; owner = "admin"; device = "laptop"; branch = "admin/lens-laptop"; generation = 1L }
    in
    let seen_merge = ref None in
    let transport prim args =
      let open Pricklypear_lisp.Ast in
      match prim, args with
      | "merge-branch", [ VStr src; VStr dst ] ->
          seen_merge := Some (src, dst);
          Ok (VStr "merged 2 functions")
      | "gen-now", [] -> Ok (VInt 19L)
      | _ -> Error (Failure ("unexpected prim " ^ prim))
    in
    match
      sync_code_lens ~transport ~lens ~source_branch:"admin/lens-laptop"
        ~target_branch:"admin/personal" ()
    with
    | Ok msg ->
        Alcotest.(check string) "merge msg" "merged 2 functions" msg;
        Alcotest.(check (option (pair string string))) "merge-branch args"
          (Some ("admin/lens-laptop", "admin/personal")) !seen_merge;
        (match Lens_store.snapshot_full ~lens with
         | Some (b, g, _) ->
             Alcotest.(check string) "snapshot moved to target" "admin/personal" b;
             Alcotest.(check int64) "snapshot gen" 19L g
         | None -> Alcotest.fail "expected snapshot")
    | Error e -> Alcotest.fail e)

let test_background_loop_backoff_scheduler () =
  let d1, s1 =
    next_backoff ~base_interval:30.0 ~state:initial_loop_state ~round_ok:false ()
  in
  let d2, s2 =
    next_backoff ~base_interval:30.0 ~state:s1 ~round_ok:false ()
  in
  let d3, s3 =
    next_backoff ~base_interval:30.0 ~state:s2 ~round_ok:false ()
  in
  let d4, s4 =
    next_backoff ~base_interval:30.0 ~state:s3 ~round_ok:true ()
  in
  Alcotest.(check (float 0.01)) "fail 1 -> 2s" 2.0 d1;
  Alcotest.(check (float 0.01)) "fail 2 -> 4s" 4.0 d2;
  Alcotest.(check (float 0.01)) "fail 3 -> 8s" 8.0 d3;
  Alcotest.(check int) "3 consecutive fails tracked" 3 s3.consecutive_failures;
  Alcotest.(check (float 0.01)) "reconnect -> base interval" 30.0 d4;
  Alcotest.(check int) "reconnect resets consecutive failures" 0 s4.consecutive_failures;
  Alcotest.(check int) "rounds_ok incremented" 1 s4.rounds_ok;
  Alcotest.(check int) "rounds_failed preserved" 3 s4.rounds_failed

let () =
  Random.self_init ();
  let open Alcotest in
  run "sync_client"
    [ ( "delta"
      , [ test_case "empty" `Quick test_delta_empty
        ; test_case "change-and-add" `Quick test_delta_change_and_add
        ; test_case "delete" `Quick test_delta_delete
        ] )
    ; ( "chunk_bodies"
      , [ test_case "small-single" `Quick test_chunk_small_single
        ; test_case "respects-cap" `Quick test_chunk_respects_cap
        ; test_case "oversized-single" `Quick test_chunk_exact_one
        ] )
    ; ( "push_paths"
      , [ test_case "no-base sends everything" `Quick test_no_base_sends_everything
          ; test_case "unchanged nodes skip bodies" `Quick
              test_unchanged_nodes_skip_bodies
          ; test_case "changed + new travel" `Quick test_changed_and_new_travel
          ; test_case "unstamped local write travels" `Quick
              test_locally_written_unstamped_travel
          ; test_case "server-side delete stays quiet" `Quick
                test_server_side_delete_stays_quiet
          ] )
    ; ( "pushable_paths"
      , [ test_case "space rows are dropped, others kept" `Quick
              test_pushable_paths_drop_space_rows ] )
    ; ( "phasing"
      , [ test_case "phase1-readonly-refresh" `Quick test_phase1_readonly_refresh
        ; test_case "code-lens-sync-merge-branch" `Quick test_code_lens_sync_uses_merge_branch
        ; test_case "background-loop-backoff" `Quick test_background_loop_backoff_scheduler
        ] ) ]
