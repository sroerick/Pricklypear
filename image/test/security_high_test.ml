(** Real runtime tests for borge/security.borg#laws/high-level:
    1. signing (Ed25519 branch-root + sync-manifest + Sync + Prims_sync)
    2. partition (network-independent posture + Sync.admit_peer_manifest)
    3. convergent-replication (typed kind policies + logical clock + stale-gen replay)
    4. exit (signed single-file bundle + Sync.ingest_exit_bundle + exit/verify prim)
    5. residences (def_gen custody lease + revocable tokens + snapshot-pinned effects)
    6. abundance (bounded-LRU Ed25519 token cache + resource-unit rate limiter)
    7. issuer-gate (self-certifying root key + deduped attestation cache + ingress gate)
    8. van (SHA256(Ed25519.pub) mesh address + authenticated store-and-forward)
    9. cactus (Ed25519 sentinel reports -> Quorum.tally_signed -> Ops_incidents) *)

open Pricklypear_lisp.Ast

module SH = Pricklypear_image_lib.Security_high
module SM = Pricklypear_image_lib.Security_mid
module Sync = Pricklypear_image_lib.Sync
module Auth_store = Pricklypear_image_lib.Auth_store
module Auth_throttle = Pricklypear_image_lib.Auth_throttle
module Http_core = Pricklypear_image_lib.Http_core
module Quorum = Pricklypear_image_lib.Quorum
module OI = Pricklypear_image_lib.Ops_incidents
module Authz = Pricklypear_image_lib.Authz
module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module Reader = Pricklypear_lisp.Reader

let () = Mirage_crypto_rng_unix.use_default ()

let main_id = "00000000-0000-0000-0000-000000000001"

let make_session ?(username = "alice") () =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name:"main" ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let assert_err ~label ~needle = function
  | Ok _ -> Alcotest.failf "%s: expected Error, got Ok" label
  | Error msg ->
      if not (contains msg needle) then
        Alcotest.failf "%s: expected error containing %S, got %S" label needle
          msg

(* ---- 1. Signing -------------------------------------------------------- *)

let test_signing_and_sync_prims () =
  let kp1 = SH.Signing.generate_keypair () in
  let kp2 = SH.Signing.generate_keypair () in
  let m =
    [ ("data.u.alice.note.2", SH.Signing.sha256_hex "body-2");
      ("data.u.alice.note.1", SH.Signing.sha256_hex "body-1") ]
  in
  let sm =
    Sync.sign_manifest ~priv:kp1.priv ~branch:"alice/personal" ~generation:42L m
  in
  (* Verify offline with ONLY public key kp1.pub *)
  (match Sync.verify_signed_manifest ~expected_pub:kp1.pub sm with
   | Ok pub ->
       Alcotest.(check bool) "verified pubkey matches kp1" true
         (SH.Signing.pub_equal pub kp1.pub)
   | Error e -> Alcotest.fail ("valid manifest verify failed: " ^ e));
  (* Wrong public key must fail *)
  assert_err ~label:"wrong pubkey" ~needle:"does not match"
    (Sync.verify_signed_manifest ~expected_pub:kp2.pub sm);
  (* Tampered manifest entry fails *)
  let tampered_m =
    { sm with manifest = [ ("data.u.alice.note.1", "deadbeef") ] }
  in
  assert_err ~label:"tampered manifest" ~needle:"root_hash"
    (Sync.verify_signed_manifest ~expected_pub:kp1.pub tampered_m);
  (* Tampered signature fails *)
  let tampered_sig = { sm with sig_b64 = String.make 86 'A' } in
  assert_err ~label:"tampered sig" ~needle:"signature"
    (Sync.verify_signed_manifest ~expected_pub:kp1.pub tampered_sig);
  (* Branch root signing *)
  let root =
    Sync.sign_branch_root ~priv:kp1.priv ~branch_id:main_id
      ~branch_name:"alice/personal" ~head_hash:sm.root_hash ~def_gen:7L ()
  in
  Alcotest.(check bool) "branch root verifies with kp1.pub" true
    (Result.is_ok (Sync.verify_branch_root ~expected_pub:kp1.pub root));
  assert_err ~label:"branch root wrong pub" ~needle:"does not match"
    (Sync.verify_branch_root ~expected_pub:kp2.pub root);
  assert_err ~label:"branch root tampered gen" ~needle:"signature"
    (Sync.verify_branch_root ~expected_pub:kp1.pub { root with def_gen = 8L });
  (* Real runtime prims in Session: sync/manifest-hash + sync/verify-manifest *)
  let t = make_session () in
  let h_val =
    S.eval_string_rim t
      (Printf.sprintf
         {|(sync/manifest-hash (list (list "data.u.alice.note.2" %S) (list "data.u.alice.note.1" %S)))|}
         (SH.Signing.sha256_hex "body-2")
         (SH.Signing.sha256_hex "body-1"))
  in
  Alcotest.(check bool) "sync/manifest-hash matches Sync.compute_head_hash" true
    (h_val = VStr sm.root_hash);
  let sm_json = Yojson.Safe.to_string (Sync.signed_manifest_to_yojson sm) in
  let pub1_b64 = SH.Signing.pub_to_b64 kp1.pub in
  let pub2_b64 = SH.Signing.pub_to_b64 kp2.pub in
  let v_ok =
    S.eval_string_rim t
      (Printf.sprintf "(sync/verify-manifest %S %S)" sm_json pub1_b64)
  in
  (match v_ok with
   | VStr s ->
       Alcotest.(check bool) "sync/verify-manifest valid=true" true
         (contains s "\"valid\":true")
   | other -> Alcotest.failf "expected VStr, got %s" (Reader.pp_value other));
  match
    S.eval_string_rim t
      (Printf.sprintf "(sync/verify-manifest %S %S)" sm_json pub2_b64)
  with
  | other ->
      Alcotest.failf "wrong key should deny, got %s" (Reader.pp_value other)
  | exception Interp_error (Prim_error ("sync/verify-manifest", _, "denied")) ->
      ()

(* ---- 2. Partition ------------------------------------------------------ *)

let test_partition_merge_boundary () =
  Alcotest.(check bool) "single-image posture invariant" true
    (Result.is_ok
       (SH.Partition.verify_single_image_invariant
          SH.Partition.single_image_posture));
  let trusted = SH.Signing.generate_keypair () in
  let stranger = SH.Signing.generate_keypair () in
  let base = [ ("data.u.alice.n.1", "h1") ] in
  let ours = [ ("data.u.alice.n.1", "h1") ] in
  let peer_m = [ ("data.u.alice.n.1", "h1"); ("data.u.alice.n.2", "h2") ] in
  let sm =
    Sync.sign_manifest ~priv:trusted.priv ~branch:"alice/personal" ~generation:5L
      peer_m
  in
  (match
     Sync.admit_peer_manifest ~trusted_pubs:[ trusted.pub ] ~last_seen_gen:4L
       ~expected_hashes:peer_m ~base ~ours sm
   with
   | Ok (plans, verdict) ->
       Alcotest.(check string) "verdict root_hash" sm.root_hash verdict.root_hash;
       Alcotest.(check bool) "plans include Theirs_add for n.2" true
         (List.exists
            (fun (p : Sync.plan) ->
              p.path = "data.u.alice.n.2" && p.outcome = Sync.Theirs_add)
            plans)
   | Error e -> Alcotest.fail ("trusted peer merge boundary failed: " ^ e));
  (* Untrusted peer key rejected *)
  let bad_sm =
    Sync.sign_manifest ~priv:stranger.priv ~branch:"alice/personal"
      ~generation:6L peer_m
  in
  assert_err ~label:"untrusted peer" ~needle:"not trusted"
    (Sync.admit_peer_manifest ~trusted_pubs:[ trusted.pub ] ~base ~ours bad_sm);
  (* Stale generation under partition reconnect rejected *)
  assert_err ~label:"stale gen reconnect" ~needle:"stale generation"
    (Sync.admit_peer_manifest ~trusted_pubs:[ trusted.pub ] ~last_seen_gen:5L
       ~base ~ours sm);
  (* Hash mismatch against expected content rejected *)
  assert_err ~label:"expected hash mismatch" ~needle:"hash mismatch"
    (Sync.admit_peer_manifest ~trusted_pubs:[ trusted.pub ]
       ~expected_hashes:[ ("data.u.alice.n.2", "wrong") ] ~base ~ours sm)

(* ---- 3. Convergent replication ----------------------------------------- *)

let test_convergent_replication () =
  (* Typed per-kind semantics: note -> Union_and_order; chain -> Conflict_and_surface *)
  let base_note =
    `Assoc
      [ ("body", `String "alpha\nbeta\ngamma");
        ("tags", `List [ `String "t1" ]) ]
  in
  let ours_note =
    `Assoc
      [ ("body", `String "alpha-ours\nbeta\ngamma");
        ("tags", `List [ `String "t1"; `String "ours" ]) ]
  in
  let theirs_note =
    `Assoc
      [ ("body", `String "alpha\nbeta\ngamma-theirs");
        ("tags", `List [ `String "t1"; `String "theirs" ]) ]
  in
  let res_note =
    Sync.resolve_conflict ~policy:Sync.default_lww_policy ~kind:"note"
      ~path:"data.u.alice.note.1" ~base_body:base_note ~ours_body:ours_note
      ~theirs_body:theirs_note ~ours_updated:100.0 ~theirs_updated:(Some 90.0)
      ()
  in
  Alcotest.(check bool) "note converges via Merged" true
    (res_note.winner = `Merged);
  (match res_note.merged_body with
   | `Assoc kvs ->
       let body =
         match List.assoc_opt "body" kvs with Some (`String s) -> s | _ -> ""
       in
       Alcotest.(check string) "3-way text converges"
         "alpha-ours\nbeta\ngamma-theirs" body
   | _ -> Alcotest.fail "expected Assoc");
  (* Ordered/chained kind refuses silent overwrite -> Keep_both *)
  let res_chain =
    Sync.resolve_conflict ~policy:Sync.default_lww_policy ~kind:"chain"
      ~stamp:"s1" ~path:"data.u.alice.chain.1"
      ~base_body:(`Assoc [ ("v", `Int 1) ])
      ~ours_body:(`Assoc [ ("v", `Int 2) ])
      ~theirs_body:(`Assoc [ ("v", `Int 3) ])
      ~ours_updated:10.0 ~theirs_updated:(Some 999.0) ()
  in
  Alcotest.(check bool) "chain conflicts and surfaces copy" true
    (match res_chain.winner with `Keep_both _ -> true | _ -> false);
  (* Logical clock arbitrates settings independently of wall clock *)
  let res_lww =
    Sync.resolve_conflict ~policy:Sync.default_lww_policy ~kind:"setting"
      ~ours_clock:{ gen = 4L; replica_id = "r1" }
      ~theirs_clock:{ gen = 5L; replica_id = "r2" }
      ~path:"data.u.alice.setting.theme"
      ~base_body:(`Assoc [ ("v", `String "a") ])
      ~ours_body:(`Assoc [ ("v", `String "b") ])
      ~theirs_body:(`Assoc [ ("v", `String "c") ])
      ~ours_updated:9999.0 ~theirs_updated:(Some 1.0) ()
  in
  Alcotest.(check bool) "higher logical clock wins despite older wall clock" true
    (res_lww.winner = `Client);
  (* Stale-generation replay of an OLD VALID signature must be rejected *)
  let kp = SH.Signing.generate_keypair () in
  let tracker = SH.Convergent.create_generation_tracker ~max_entries:2 () in
  let sm10 =
    Sync.sign_manifest ~priv:kp.priv ~branch:"alice/personal" ~generation:10L
      [ ("a", "h1") ]
  in
  let sm11 =
    Sync.sign_manifest ~priv:kp.priv ~branch:"alice/personal" ~generation:11L
      [ ("a", "h2") ]
  in
  Alcotest.(check bool) "gen 11 admitted" true
    (Result.is_ok
       (Sync.reconcile_signed_manifest ~tracker ~expected_pub:kp.pub ~base:[]
          ~ours:[] sm11));
  (* Now replay the completely valid sm10 *)
  assert_err ~label:"stale-generation replay" ~needle:"stale-generation replay"
    (Sync.reconcile_signed_manifest ~tracker ~expected_pub:kp.pub ~base:[]
       ~ours:[] sm10)

(* ---- 4. Exit ----------------------------------------------------------- *)

let test_exit_bundle_offline () =
  let kp = SH.Signing.generate_keypair () in
  let other = SH.Signing.generate_keypair () in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let pkgs : SH.Exit.exported_package list =
    [ { pkg_name = "garden";
        exports = [ "garden/hello" ];
        source_text = "(package garden (export garden/hello))\n(define (garden/hello) \"hi\")\n";
        source_sha256 = "" } ]
  in
  let nodes : SH.Exit.exported_node list =
    [ { path = "data.u.alice.note.1";
        kind = "note";
        type_name = "note";
        body = `Assoc [ ("title", `String "sovereign") ];
        hash = SH.Signing.sha256_hex "{\"title\": \"sovereign\"}";
        author = "alice";
        updated_at = "2026-12-06T00:00:00Z" } ]
  in
  let bundle =
    Sync.export_exit_bundle store ~priv:kp.priv ~owner:"alice"
      ~branch:"alice/personal" ~generation:17L ~exported_at:"2026-12-06T00:00:00Z"
      ~packages:pkgs ~nodes ()
  in
  let encoded = SH.Exit.encode_bundle bundle in
  (* Ingest offline using ONLY kp.pub *)
  (match Sync.ingest_exit_bundle store ~expected_pub:kp.pub encoded with
   | Ok (verified, _) ->
       Alcotest.(check string) "bundle owner" "alice" verified.owner;
       Alcotest.(check int) "bundle node count" 1 (List.length verified.nodes)
   | Error e -> Alcotest.fail ("valid exit bundle ingest failed: " ^ e));
  (* Wrong pubkey rejected *)
  assert_err ~label:"exit wrong pubkey" ~needle:"does not match"
    (Sync.ingest_exit_bundle store ~expected_pub:other.pub encoded);
  (* Tamper node body -> fails *)
  let tampered_node_body =
    SH.Exit.encode_bundle
      { bundle with
        nodes =
          [ { (List.hd bundle.nodes) with
              body = `Assoc [ ("title", `String "evil") ] } ] }
  in
  assert_err ~label:"exit tampered body" ~needle:"signature"
    (Sync.ingest_exit_bundle store ~expected_pub:kp.pub tampered_node_body);
  (* Tamper node hash -> fails tree_root_hash check *)
  let tampered_node_hash =
    SH.Exit.encode_bundle
      { bundle with
        nodes = [ { (List.hd bundle.nodes) with hash = "0000" } ] }
  in
  assert_err ~label:"exit tampered hash" ~needle:"tree_root_hash"
    (Sync.ingest_exit_bundle store ~expected_pub:kp.pub tampered_node_hash);
  (* Tamper package source -> fails source_sha256 check *)
  let tampered_pkg =
    SH.Exit.encode_bundle
      { bundle with
        packages =
          [ { (List.hd bundle.packages) with source_text = "(define (x) 0)" } ] }
  in
  assert_err ~label:"exit tampered package" ~needle:"source_sha256"
    (Sync.ingest_exit_bundle store ~expected_pub:kp.pub tampered_pkg);
  (* Runtime Lisp prim exit/verify *)
  let t = make_session () in
  let pub_b64 = SH.Signing.pub_to_b64 kp.pub in
  let v =
    S.eval_string_rim t
      (Printf.sprintf "(exit/verify %S %S)" encoded pub_b64)
  in
  (match v with
   | VStr s ->
       Alcotest.(check bool) "exit/verify valid=true" true
         (contains s "\"valid\":true")
   | other -> Alcotest.failf "expected VStr, got %s" (Reader.pp_value other));
  match
    S.eval_string_rim t
      (Printf.sprintf "(exit/verify %S %S)" tampered_pkg pub_b64)
  with
  | other ->
      Alcotest.failf "tampered exit bundle should deny, got %s"
        (Reader.pp_value other)
  | exception Interp_error (Prim_error ("exit/verify", _, "denied")) -> ()

(* ---- 5. Residences ----------------------------------------------------- *)

let test_residences_custody_revocation_and_pins () =
  let owner_kp = SH.Signing.generate_keypair () in
  let other_kp = SH.Signing.generate_keypair () in
  let registry = SH.Residences.create_registry ~max_entries:16 () in
  let revocations = SH.Residences.create_revocations ~max_entries:16 () in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let now = 1000.0 in
  (* Acquire lease for home-node at def_gen = 5 *)
  Alcotest.(check bool) "home-node acquires lease" true
    (Result.is_ok
       (Auth_store.acquire_residence_lease ~registry ~owner_priv:owner_kp.priv
          ~branch_id:main_id ~residence_id:"home-node" ~owner:"alice"
          ~current_def_gen:5L ~now ~ttl_s:300.0 ()));
  (* Split-brain prevention: laptop cannot steal active lease at same/older gen *)
  assert_err ~label:"custody conflict" ~needle:"custody conflict"
    (Auth_store.acquire_residence_lease ~registry ~owner_priv:owner_kp.priv
       ~branch_id:main_id ~residence_id:"laptop" ~owner:"alice"
       ~current_def_gen:5L ~now:(now +. 10.0) ~ttl_s:300.0 ());
  (* Mint scoped tokens *)
  let tok_home =
    Auth_store.mint_residence_token ~owner_priv:owner_kp.priv
      ~token_id:"tok-home-1" ~owner:"alice" ~residence_id:"home-node"
      ~scope:Full_body ~branch_scope:main_id ~issued_gen:5L
      ~expires_at:(now +. 300.0) ()
  in
  let tok_phone =
    Auth_store.mint_residence_token ~owner_priv:owner_kp.priv
      ~token_id:"tok-phone-1" ~owner:"alice" ~residence_id:"phone"
      ~scope:Data_only ~branch_scope:main_id ~issued_gen:5L
      ~expires_at:(now +. 300.0) ()
  in
  let tok_hosted =
    Auth_store.mint_residence_token ~owner_priv:owner_kp.priv
      ~token_id:"tok-hosted-1" ~owner:"alice" ~residence_id:"hosted"
      ~scope:Read_only ~branch_scope:main_id ~issued_gen:5L
      ~expires_at:(now +. 300.0) ()
  in
  (* Token verification checks owner_pub, expiry, and revocation *)
  Alcotest.(check bool) "tok_home verifies" true
    (Result.is_ok
       (Auth_store.verify_residence_token ~owner_pub:owner_kp.pub ~revocations
          ~now tok_home));
  assert_err ~label:"wrong owner_pub" ~needle:"mismatch"
    (Auth_store.verify_residence_token ~owner_pub:other_kp.pub ~revocations
       ~now tok_home);
  assert_err ~label:"expired residence token" ~needle:"expired"
    (Auth_store.verify_residence_token ~owner_pub:owner_kp.pub ~revocations
       ~now:(now +. 400.0) tok_home);
  (* admit_write passes for home-node at current def_gen = 5 *)
  Alcotest.(check bool) "home-node code write admitted" true
    (Result.is_ok
       (Sync.admit_residence_write store ~owner_pub:owner_kp.pub ~revocations
          ~registry ~tok:tok_home ~branch_id:main_id ~write_gen:5L
          ~default_def_gen:5L ~is_code_write:true ~now ()));
  (* Stale def_gen rejected by fencing *)
  assert_err ~label:"stale def_gen write" ~needle:"fencing denied"
    (Sync.admit_residence_write store ~owner_pub:owner_kp.pub ~revocations
       ~registry ~tok:tok_home ~branch_id:main_id ~write_gen:4L
       ~default_def_gen:5L ~is_code_write:false ~now ());
  (* Scope limits: phone (Data_only) denied code write; hosted (Read_only) denied all writes *)
  assert_err ~label:"phone data-only code write" ~needle:"data-only"
    (Sync.admit_residence_write store ~owner_pub:owner_kp.pub ~revocations
       ~registry ~tok:tok_phone ~branch_id:main_id ~write_gen:5L
       ~default_def_gen:5L ~is_code_write:true ~now ());
  assert_err ~label:"hosted read-only write" ~needle:"read-only"
    (Sync.admit_residence_write store ~owner_pub:owner_kp.pub ~revocations
       ~registry ~tok:tok_hosted ~branch_id:main_id ~write_gen:5L
       ~default_def_gen:5L ~is_code_write:false ~now ());
  (* Revoke tok-home-1: BOTH verify AND admit_write MUST reject *)
  SH.Residences.revoke_token revocations ~token_id:"tok-home-1";
  assert_err ~label:"revoked token verify" ~needle:"revoked"
    (Auth_store.verify_residence_token ~owner_pub:owner_kp.pub ~revocations
       ~now tok_home);
  assert_err ~label:"revoked token admit_write" ~needle:"revoked"
    (Sync.admit_residence_write store ~owner_pub:owner_kp.pub ~revocations
       ~registry ~tok:tok_home ~branch_id:main_id ~write_gen:5L
       ~default_def_gen:5L ~is_code_write:false ~now ());
  (* Also test Auth_store.revoke_residence_token + revoke_delegated_token global revocation *)
  Auth_store.revoke_residence_token ~token_id:"tok-phone-1";
  assert_err ~label:"auth_store revoked token" ~needle:"revoked"
    (Auth_store.verify_residence_token ~owner_pub:owner_kp.pub ~now tok_phone);
  (* Snapshot-pinned effects *)
  let eff_ok : SH.Residences.pinned_effect =
    { effect_id = "e1";
      residence_id = "home-node";
      branch_id = main_id;
      decided_at_gen = 5L;
      action = "promote" }
  in
  Alcotest.(check bool) "pinned effect at current gen admitted" true
    (Result.is_ok
       (Sync.admit_snapshot_pinned_effect store ~default_def_gen:5L eff_ok));
  assert_err ~label:"stale snapshot effect" ~needle:"decided at gen"
    (Sync.admit_snapshot_pinned_effect store ~default_def_gen:6L eff_ok)

(* ---- 6. Abundance ------------------------------------------------------ *)

let test_abundance_cache_and_resource_limiter () =
  let kp = SH.Signing.generate_keypair () in
  let wrong_kp = SH.Signing.generate_keypair () in
  let cache = SH.Abundance.create_token_cache ~max_entries:2 ~ttl_s:30.0 () in
  let now = 2000.0 in
  let exp = now +. 60.0 in
  let mk payload =
    ( payload,
      SH.Abundance.sign_scoped_token ~priv:kp.priv ~subject:"alice"
        ~scope:"sync" ~expires_at:exp ~token_payload:payload () )
  in
  let p1, s1 = mk "tok-1" in
  let p2, s2 = mk "tok-2" in
  let p3, s3 = mk "tok-3" in
  (* 1st verify is fresh, 2nd is cache hit *)
  (match
     Auth_throttle.verify_cached_ed25519_token ~cache ~pub:kp.pub
       ~token_payload:p1 ~sig_b64:s1 ~now ~expires_at:exp ~subject:"alice"
       ~scope:"sync" ()
   with
   | Ok (`Verified_fresh, id) -> Alcotest.(check string) "sub" "alice" id.subject
   | _ -> Alcotest.fail "expected Verified_fresh on 1st call");
  (match
     Auth_throttle.verify_cached_ed25519_token ~cache ~pub:kp.pub
       ~token_payload:p1 ~sig_b64:s1 ~now:(now +. 1.0) ~expires_at:exp
       ~subject:"alice" ~scope:"sync" ()
   with
   | Ok (`Cache_hit, _) -> ()
   | _ -> Alcotest.fail "expected Cache_hit on 2nd call");
  (* Wrong key fails and is never cached *)
  assert_err ~label:"abundance wrong pub" ~needle:"signature"
    (Auth_throttle.verify_cached_ed25519_token ~cache ~pub:wrong_kp.pub
       ~token_payload:p1 ~sig_b64:s1 ~now ~expires_at:exp ~subject:"alice"
       ~scope:"sync" ());
  (* Insert tok-2, then touch tok-1 again so tok-2 is LRU, then insert tok-3 *)
  ignore
    (Auth_throttle.verify_cached_ed25519_token ~cache ~pub:kp.pub
       ~token_payload:p2 ~sig_b64:s2 ~now:(now +. 2.0) ~expires_at:exp
       ~subject:"alice" ~scope:"sync" ());
  ignore
    (Auth_throttle.verify_cached_ed25519_token ~cache ~pub:kp.pub
       ~token_payload:p1 ~sig_b64:s1 ~now:(now +. 3.0) ~expires_at:exp
       ~subject:"alice" ~scope:"sync" ());
  ignore
    (Auth_throttle.verify_cached_ed25519_token ~cache ~pub:kp.pub
       ~token_payload:p3 ~sig_b64:s3 ~now:(now +. 4.0) ~expires_at:exp
       ~subject:"alice" ~scope:"sync" ());
  (* Strict bound: size must never exceed max_entries=2 *)
  Alcotest.(check int) "bounded LRU cache size <= 2" 2
    (SH.Abundance.token_cache_size cache);
  (* tok-1 was touched at t+3 so tok-1 stayed cached, tok-2 was evicted *)
  (match
     Auth_throttle.verify_cached_ed25519_token ~cache ~pub:kp.pub
       ~token_payload:p1 ~sig_b64:s1 ~now:(now +. 5.0) ~expires_at:exp
       ~subject:"alice" ~scope:"sync" ()
   with
   | Ok (`Cache_hit, _) -> ()
   | _ -> Alcotest.fail "MRU tok-1 should still be Cache_hit");
  (match
     Auth_throttle.verify_cached_ed25519_token ~cache ~pub:kp.pub
       ~token_payload:p2 ~sig_b64:s2 ~now:(now +. 5.0) ~expires_at:exp
       ~subject:"alice" ~scope:"sync" ()
   with
   | Ok (`Verified_fresh, _) -> ()
   | _ -> Alcotest.fail "LRU tok-2 should have been evicted");
  (* Resource-unit rate limiter binds per resource regardless of attacker identity *)
  let limiter = SH.Abundance.create_resource_limiter ~max_resources:4 () in
  Alcotest.(check bool) "resource call 1 ok" true
    (Result.is_ok
       (Auth_throttle.admit_resource ~limiter ~resource:"branch:alice/main"
          ~limit:2 ~window_s:60.0 ~now:100.0 ()));
  Alcotest.(check bool) "resource call 2 ok" true
    (Result.is_ok
       (Auth_throttle.admit_resource ~limiter ~resource:"branch:alice/main"
          ~limit:2 ~window_s:60.0 ~now:101.0 ()));
  assert_err ~label:"resource cap exceeded" ~needle:"resource rate limit"
    (Auth_throttle.admit_resource ~limiter ~resource:"branch:alice/main"
       ~limit:2 ~window_s:60.0 ~now:102.0 ());
  Alcotest.(check bool) "separate resource still admitted" true
    (Result.is_ok
       (Auth_throttle.admit_resource ~limiter ~resource:"branch:bob/main"
          ~limit:2 ~window_s:60.0 ~now:102.0 ()))

(* ---- 7. Issuer-gate ---------------------------------------------------- *)

let test_issuer_gate () =
  let root_kp = SH.Signing.generate_keypair () in
  let fake_kp = SH.Signing.generate_keypair () in
  let issuer_kp = SH.Signing.generate_keypair () in
  let ctx_kp = SH.Signing.generate_keypair () in
  let root = SH.Issuer_gate.make_root root_kp.pub in
  Alcotest.(check bool) "self-certifying root binding valid" true
    (SH.Issuer_gate.verify_root_binding root);
  (* Unrelated pubkey with claimed root_id must fail *)
  Alcotest.(check bool) "spoofed root pub fails binding" false
    (SH.Issuer_gate.verify_root_binding
       { root with root_pub = fake_kp.pub });
  (* Per-context key binding *)
  let ctx_id =
    SH.Issuer_gate.bind_context_key ~root_priv:root_kp.priv ~context:"habitat-a"
      ~context_pub:ctx_kp.pub
  in
  Alcotest.(check bool) "context key valid for habitat-a" true
    (SH.Issuer_gate.verify_context_key ~root ~expected_context:"habitat-a"
       ctx_id);
  Alcotest.(check bool) "context key invalid for habitat-b" false
    (SH.Issuer_gate.verify_context_key ~root ~expected_context:"habitat-b"
       ctx_id);
  (* Expiring Ed25519 attestations + deduped bounded cache *)
  let cache = SH.Issuer_gate.create_attestation_cache ~max_entries:2 () in
  let now = 5000.0 in
  let att1 =
    SH.Issuer_gate.issue_attestation ~issuer_priv:issuer_kp.priv
      ~attest_id:"att-1" ~issuer_id:"poh-1" ~subject_root_id:root.root_id
      ~context:"habitat-a" ~claims:"human" ~issued_at:(now -. 10.0)
      ~expires_at:(now +. 60.0) ()
  in
  let trusted_issuers = [ ("poh-1", issuer_kp.pub) ] in
  (* Boot, Local_read, Local_loop NEVER require an attestation *)
  List.iter
    (fun surf ->
      Alcotest.(check bool) "local surface never gated" true
        (Result.is_ok
           (Http_core.check_ingress_attestation ~cache ~trusted_issuers ~root
              ~context:"habitat-a" ~now None surf)))
    [ SH.Issuer_gate.Boot;
      SH.Issuer_gate.Local_read;
      SH.Issuer_gate.Local_loop ];
  (* External ingress requires attestation *)
  assert_err ~label:"external ingress missing att" ~needle:"missing attestation"
    (Http_core.check_ingress_attestation ~cache ~trusted_issuers ~root
       ~context:"habitat-a" ~now None
       (SH.Issuer_gate.External_ingress "/federate"));
  (* Repeated verifications of same attest_id dedupe in bounded cache *)
  for _ = 1 to 5 do
    Alcotest.(check bool) "external ingress valid att" true
      (Result.is_ok
         (Http_core.check_ingress_attestation ~cache ~trusted_issuers ~root
            ~context:"habitat-a" ~now (Some att1)
            (SH.Issuer_gate.External_ingress "/federate")))
  done;
  Alcotest.(check int) "deduped cache holds 1 entry for 5 repeats" 1
    (SH.Issuer_gate.attestation_cache_size cache);
  (* Bounded cache eviction at max_entries=2 *)
  let mk_att id =
    SH.Issuer_gate.issue_attestation ~issuer_priv:issuer_kp.priv
      ~attest_id:id ~issuer_id:"poh-1" ~subject_root_id:root.root_id
      ~context:"habitat-a" ~claims:"human" ~issued_at:(now -. 10.0)
      ~expires_at:(now +. 60.0) ()
  in
  ignore
    (Http_core.check_ingress_attestation ~cache ~trusted_issuers ~root
       ~context:"habitat-a" ~now
       (Some (mk_att "att-2"))
       (SH.Issuer_gate.External_ingress "/federate"));
  ignore
    (Http_core.check_ingress_attestation ~cache ~trusted_issuers ~root
       ~context:"habitat-a" ~now
       (Some (mk_att "att-3"))
       (SH.Issuer_gate.External_ingress "/federate"));
  Alcotest.(check int) "attestation cache bounded at 2" 2
    (SH.Issuer_gate.attestation_cache_size cache);
  (* Expired attestation rejected *)
  assert_err ~label:"expired attestation" ~needle:"expired"
    (Http_core.check_ingress_attestation ~cache ~trusted_issuers ~root
       ~context:"habitat-a" ~now:(now +. 120.0) (Some att1)
       (SH.Issuer_gate.External_ingress "/federate"))

(* ---- 8. Van ------------------------------------------------------------ *)

let test_van_mesh_and_store_forward () =
  let alice = SH.Signing.generate_keypair () in
  let bob = SH.Signing.generate_keypair () in
  let alice_addr = SH.Van.address_of_pub alice.pub in
  let bob_addr = SH.Van.address_of_pub bob.pub in
  Alcotest.(check bool) "self-certifying address verifies with alice.pub" true
    (SH.Van.verify_address ~pub:alice.pub alice_addr);
  Alcotest.(check bool) "address fails with bob.pub" false
    (SH.Van.verify_address ~pub:bob.pub alice_addr);
  (* Adjacency handshake *)
  let hs =
    SH.Van.mint_adjacency_handshake ~issuer_priv:alice.priv ~peer_pub:bob.pub
      ~scope:"sync-once" ~issued_at:100.0 ~expires_at:200.0 ()
  in
  Alcotest.(check bool) "handshake verifies" true
    (Result.is_ok
       (SH.Van.verify_adjacency_handshake ~issuer_pub:alice.pub ~now:150.0 hs));
  (* Store-and-forward envelope *)
  let env =
    SH.Van.seal_envelope ~src_priv:alice.priv ~msg_id:"msg-1"
      ~dst_addr:bob_addr ~max_hops:3 ~created_at:100.0 ~expires_at:500.0
      ~payload:"hello-uucp-mesh" ()
  in
  Alcotest.(check bool) "sealed envelope verifies" true
    (Result.is_ok (SH.Van.verify_envelope ~now:120.0 env));
  (* Relay forward preserves end-to-end authentication *)
  (match SH.Van.forward_envelope env with
   | Ok env1 ->
       Alcotest.(check int) "hop incremented" 1 env1.hop_count;
       Alcotest.(check bool) "forwarded envelope still verifies" true
         (Result.is_ok (SH.Van.verify_envelope ~now:120.0 env1))
   | Error e -> Alcotest.fail ("forward failed: " ^ e));
  (* Key-to-address spoofing MUST fail: claim alice's src_addr with bob's key *)
  let spoofed =
    { (SH.Van.seal_envelope ~src_priv:bob.priv ~msg_id:"msg-spoof"
         ~dst_addr:bob_addr ~created_at:100.0 ~expires_at:500.0
         ~payload:"spoof" ())
      with
      src_addr = alice_addr }
  in
  assert_err ~label:"van key-to-address spoof" ~needle:"spoofed address"
    (SH.Van.verify_envelope ~now:120.0 spoofed);
  (* Tampered payload fails *)
  assert_err ~label:"van tampered payload" ~needle:"SHA-256 mismatch"
    (SH.Van.verify_envelope ~now:120.0 { env with payload = "tampered" });
  (* Bounded spool dedup + drain *)
  let spool = SH.Van.create_spool ~max_entries:4 () in
  Alcotest.(check bool) "spool enqueue" true
    (Result.is_ok (SH.Van.spool_enqueue ~spool ~now:120.0 env));
  let drained = SH.Van.spool_drain_for ~spool ~dst_addr:bob_addr ~now:120.0 in
  Alcotest.(check int) "drained 1 message" 1 (List.length drained);
  Alcotest.(check int) "spool empty after drain" 0 (SH.Van.spool_size spool)

(* ---- 9. Cactus --------------------------------------------------------- *)

let test_cactus_immune_system () =
  Eio_main.run @@ fun _env ->
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let s1 = SH.Signing.generate_keypair () in
  let s2 = SH.Signing.generate_keypair () in
  let s3 = SH.Signing.generate_keypair () in
  let mk_report kp actor model action =
    SH.Cactus.sign_sentinel_report ~priv:kp.SH.Signing.priv
      ~report_id:("r-" ^ actor) ~incident_id:"inc-42" ~actor ~model
      ~target:"rogue-bot" ~verdict:"contain" ~proposed_action:action
      ~observed_at:1000.0 ()
  in
  let quarantine = SM.Quarantine { target = "rogue-bot" } in
  (* 50 copies of ONE Ed25519 key = 1 opinion -> dormant at k=1 (threshold 3) *)
  let swarm50 =
    List.init 50 (fun i ->
        mk_report s1 ("copy-" ^ string_of_int i) "claude" quarantine)
  in
  (match
     OI.apply_cactus_response ~store ~compromised:1 ~verdict:"contain"
       ~incident_id:"inc-42" ~actor:"sentinel-loop" ~caller_class:Authz.Self_agent
       ~reports:swarm50 ~proposed_action:quarantine ()
   with
   | Ok (`Dormant (o, dropped)) ->
       Alcotest.(check int) "50 copies" 50 o.copies;
       Alcotest.(check int) "1 distinct key" 1 o.distinct;
       Alcotest.(check int) "0 forged" 0 dropped;
       Alcotest.(check bool) "not corroborated" false o.corroborated
   | _ -> Alcotest.fail "50 copies of one key must remain Dormant");
  (* Forged votes are dropped and cannot tip quorum *)
  let r1 = mk_report s1 "sentinel-1" "model-a" quarantine in
  let r2 = mk_report s2 "sentinel-2" "model-b" quarantine in
  let forged_r3 =
    let valid = mk_report s3 "sentinel-3" "model-c" quarantine in
    { valid with
      signed_vote = { valid.signed_vote with sig_b64 = String.make 86 'B' } }
  in
  (match
     OI.apply_cactus_response ~store ~compromised:1 ~verdict:"contain"
       ~incident_id:"inc-42" ~actor:"sentinel-loop" ~caller_class:Authz.Self_agent
       ~reports:[ r1; r2; forged_r3 ] ~proposed_action:quarantine ()
   with
   | Ok (`Dormant (o, dropped)) ->
       Alcotest.(check int) "2 valid distinct" 2 o.distinct;
       Alcotest.(check int) "1 forged dropped" 1 dropped
   | _ -> Alcotest.fail "2 valid + 1 forged must remain Dormant at k=1");
  (* 3 distinct Ed25519 keys -> reversible countermeasure fires via Ops_incidents *)
  let r3 = mk_report s3 "sentinel-3" "model-c" quarantine in
  (match
     OI.apply_cactus_response ~store ~compromised:1 ~verdict:"contain"
       ~incident_id:"inc-42" ~actor:"sentinel-loop" ~caller_class:Authz.Self_agent
       ~reports:[ r1; r2; r3 ] ~proposed_action:quarantine ()
   with
   | Ok (`Countermeasure_applied (o, dropped, receipt)) ->
       Alcotest.(check bool) "corroborated" true o.corroborated;
       Alcotest.(check int) "0 forged" 0 dropped;
       Alcotest.(check bool) "quarantine applied" true
         (contains receipt "quarantined rogue-bot")
   | _ -> Alcotest.fail "3 independent sentinels must fire reversible quarantine");
  (* 3 distinct keys proposing irreversible Retaliation -> queued for human (LAW 2) *)
  let strike =
    SM.Outbound_strike { inferred_target = "198.51.100.7"; reason = "flood" }
  in
  match
    OI.apply_cactus_response ~store ~compromised:1 ~verdict:"contain"
      ~incident_id:"inc-42" ~actor:"sentinel-loop" ~caller_class:Authz.Admin
      ~reports:[ r1; r2; r3 ] ~proposed_action:strike ()
  with
  | Ok (`Queued_for_human (o, _, msg)) ->
      Alcotest.(check bool) "corroborated" true o.corroborated;
      Alcotest.(check bool) "mentions LAW 2 / human" true
        (contains msg "LAW 2" && contains msg "retaliation denied")
  | _ -> Alcotest.fail "irreversible strike must queue for human"

let () =
  Alcotest.run "security_high"
    [ ( "high-level",
        [ Alcotest.test_case "signing + sync + prims" `Quick
            test_signing_and_sync_prims;
          Alcotest.test_case "partition merge boundary" `Quick
            test_partition_merge_boundary;
          Alcotest.test_case "convergent replication + replay protection" `Quick
            test_convergent_replication;
          Alcotest.test_case "exit signed bundle offline ingest + prim" `Quick
            test_exit_bundle_offline;
          Alcotest.test_case "residences custody + revocation + pinned effects"
            `Quick test_residences_custody_revocation_and_pins;
          Alcotest.test_case "abundance bounded LRU cache + resource limiter"
            `Quick test_abundance_cache_and_resource_limiter;
          Alcotest.test_case "issuer-gate root + deduped cache + ingress"
            `Quick test_issuer_gate;
          Alcotest.test_case "van mesh address + store-and-forward" `Quick
            test_van_mesh_and_store_forward;
          Alcotest.test_case "cactus Ed25519 quorum + immune response" `Quick
            test_cactus_immune_system ] ) ]
