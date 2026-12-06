(** Behavioral tests for borge/run-primitive.borg#identity: the run-primitive
    runner identity boundary.

    - allowlist: DENY-ALL by default, separating (a) the exact read/data
      kernel prims needed by todo/* from (b) the high-level todo/* /
      comments surface allowlist;
    - deny-list floor: anchored directly to Authz.capability_of_prim plus
      branch/sync Data_write prims (fork-data, merge-data, abandon-data,
      sync/push*, lens/fork); refused even when allowlisted or smuggled;
    - credential: ONE identity per runner (normalized, never roerick's,
      finite positive ttl), revocable and expiring, revoke/expiry deny on
      the next call;
    - env file hygiene: real temp-file check_env_file_mode_600 (0600 passes,
      0644/0640/symlinks rejected);
    - secret hygiene: no key/transcript in run rows, logs, or chat; redact
      scrubs Bearer (space/tab), token=/token =, JSON "token":"...",
      api_key=, apikey=, secret=, password=, and PEM blocks;
    - runtime session gate: attach_to_session enforces allowlist + floor
      inside Session.eval_under_rim and authorize_session. *)

module R = Pricklypear_image_lib.Run_primitive_identity
module A = Pricklypear_image_lib.Authz
module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest

let contains_sub ~needle hay =
  let nh = String.length hay and nn = String.length needle in
  let rec go i =
    i + nn <= nh && (String.sub hay i nn = needle || go (i + 1))
  in
  nn = 0 || go 0

let assert_error_contains ~label ~needle = function
  | Ok _ -> Alcotest.fail (label ^ ": expected Error, got Ok")
  | Error msg ->
      Alcotest.(check bool)
        (Printf.sprintf "%s (got %S, expected %S)" label msg needle)
        true (contains_sub ~needle msg)

let ok_credential ?allowlist () =
  match
    R.mint ~issued_at:1000. ?allowlist ~runner:"pp-runner-1"
      ~instance_id:"sidecar-a" ~token_id:"cred-1" ()
  with
  | Ok c -> c
  | Error e -> Alcotest.fail ("mint failed: " ^ e)

let authorized ?(now = 1001.) c prim =
  match R.authorize c ~now ~prim with Ok () -> true | Error _ -> false

(* --- allowlist ---------------------------------------------------------- *)

let test_default_allowlist_separates_kernel_and_surface () =
  (* (a) kernel prims and (b) surface prims are disjoint and compose cleanly *)
  List.iter
    (fun k ->
      Alcotest.(check bool)
        (k ^ " not duplicated in todo_surface_prims")
        false
        (List.mem k R.todo_surface_prims))
    R.todo_kernel_prims;
  Alcotest.(check (list string))
    "todo_kernel_prims exact set"
    [ "get"
    ; "rows"
    ; "find-rows"
    ; "create"
    ; "update"
    ; "update-field"
    ; "whoami"
    ; "current-author"
    ; "current-actor"
    ]
    R.todo_kernel_prims;
  Alcotest.(check (list string))
    "default_allowlist = kernel @ surface"
    (R.todo_kernel_prims @ R.todo_surface_prims)
    R.default_allowlist;
  let c = ok_credential () in
  (* every kernel + surface prim the runner needs is authorized *)
  List.iter
    (fun prim ->
      Alcotest.(check bool) (prim ^ " authorized") true (authorized c prim);
      Alcotest.(check bool) (prim ^ " listed") true (List.mem prim c.R.allowlist))
    (R.todo_kernel_prims
    @ [ "todo/item/get"
      ; "todo/item/queue"
      ; "todo/comment/list"
      ; "todo/item/claim"
      ; "todo/comment/add"
      ]);
  (* allowlists default DENY-ALL: anything unnamed is refused *)
  List.iter
    (fun prim ->
      assert_error_contains
        ~label:(prim ^ " denied by omission")
        ~needle:"denied"
        (R.authorize c ~now:1001. ~prim))
    [ "delete"; "tree/put"; "tree/delete"; "space-create"; "media-put" ]

let test_empty_and_blank_allowlist_refused () =
  assert_error_contains ~label:"empty allowlist" ~needle:"DENY-ALL"
    (R.make_allowlist []);
  assert_error_contains ~label:"mint empty allowlist" ~needle:"DENY-ALL"
    (R.mint ~allowlist:[] ~runner:"pp-runner-1" ~instance_id:"a"
       ~token_id:"cred-1" ());
  assert_error_contains ~label:"whitespace prim entry" ~needle:"non-empty"
    (R.make_allowlist [ "todo/item/get"; "   " ])

let test_allowlist_narrows_and_dedupes () =
  let c =
    ok_credential ~allowlist:[ " todo/item/get "; "todo/item/get" ] ()
  in
  Alcotest.(check (list string)) "deduped" [ "todo/item/get" ] c.R.allowlist;
  Alcotest.(check bool) "named prim allowed" true
    (authorized c "todo/item/get");
  assert_error_contains ~label:"narrow list denies todo write"
    ~needle:"allowlist"
    (R.authorize c ~now:1001. ~prim:"todo/comment/add")

(* --- deny-list floor (anchored to Authz.capability_of_prim) ------------- *)

let test_floor_refuses_even_when_allowlisted () =
  let floor =
    [ "checkout"
    ; "fork"
    ; "merge"
    ; "branch/push"
    ; "branch/pick"
    ; "fork-data"
    ; "merge-data"
    ; "abandon-data"
    ; "lens/fork"
    ; "sync/push"
    ; "sync/push2"
    ; "create-agent"
    ; "set-allow-agent-promote"
    ; "list-ssh-keys"
    ; "agent-session-new"
    ; "declare-public-type"
    ; "ops/knock"
    ; "promote-to-main"
    ; "reseed-package"
    ; "deftype"
    ; "route"
    ; "install-function"
    ; "issue-token"
    ; "revoke-token"
    ; "rotate-token"
    ; "create-user"
    ; "set-user-type"
    ; "set-password"
    ; "add-ssh-key"
    ; "mint-delegated-token"
    ; "bench"
    ; "http-post"
    ; "retention-run"
    ]
  in
  List.iter
    (fun prim ->
      assert_error_contains
        ~label:(prim ^ " refused in allowlist")
        ~needle:"deny-list floor"
        (R.make_allowlist [ "todo/item/get"; prim ]);
      (* and the floor wins even if a row carries an allowlist built by hand
         (bypassing make_allowlist): the seam denies on the floor first *)
      let smuggled = { (ok_credential ()) with R.allowlist = [ prim ] } in
      assert_error_contains
        ~label:(prim ^ " smuggled floor denial")
        ~needle:"deny-list floor"
        (R.authorize smuggled ~now:1001. ~prim))
    floor

let test_floor_anchored_to_authz_prim_capabilities () =
  (* Every privileged capability in Authz.prim_capabilities (all except
     Branch_read, Data_read, Data_write) must automatically be floored by
     R.floor_denies so the floor can never drift from Authz. *)
  List.iter
    (fun (prim, cap) ->
      match cap with
      | A.Branch_read | A.Data_read -> ()
      | A.Data_write -> (
          match prim with
          | "fork-data" | "merge-data" | "abandon-data" | "lens/fork"
          | "sync/push" | "sync/push2" ->
              Alcotest.(check bool)
                (prim ^ " branch/sync data_write is floored")
                true
                (R.floor_denies prim <> None)
          | _ -> ())
      | _ ->
          Alcotest.(check bool)
            (Printf.sprintf "%s (%s) is floored" prim
               (A.string_of_capability cap))
            true
            (R.floor_denies prim <> None))
    A.prim_capabilities

let test_floor_ignores_case_and_threads_the_queue () =
  Alcotest.(check bool) "Checkout is still checkout" true
    (R.floor_denies "Checkout" <> None);
  Alcotest.(check bool) " padded Fork-Data is still floored" true
    (R.floor_denies "  Fork-Data  " <> None);
  Alcotest.(check bool) "checkouts (not checkout) is not floored" true
    (R.floor_denies "checkouts" = None);
  (* the runner READS the queue and WRITES comments: those are not floored *)
  List.iter
    (fun prim ->
      Alcotest.(check bool) (prim ^ " not floored") true
        (R.floor_denies prim = None))
    [ "todo/item/queue"
    ; "todo/comment/add"
    ; "todo/item/claim"
    ; "whoami"
    ; "create"
    ; "update"
    ; "update-field"
    ]

(* --- one identity per runner, revocable --------------------------------- *)

let test_identity_validation_and_normalization () =
  List.iter
    (fun bad_runner ->
      assert_error_contains
        ~label:("reject operator variant " ^ bad_runner)
        ~needle:"never the operator's"
        (R.mint ~runner:bad_runner ~instance_id:"a" ~token_id:"c" ()))
    [ R.operator_identity; "Roerick"; "ROERICK"; " roerick "; "\tRoErIcK\n" ];
  List.iter
    (fun empty_runner ->
      assert_error_contains ~label:"reject blank runner"
        ~needle:"runner identity is required"
        (R.mint ~runner:empty_runner ~instance_id:"a" ~token_id:"c" ()))
    [ ""; "   "; "\t\n" ];
  assert_error_contains ~label:"reject whitespace instance_id"
    ~needle:"instance_id is required"
    (R.mint ~runner:"pp-runner-1" ~instance_id:"   " ~token_id:"c" ());
  assert_error_contains ~label:"reject whitespace token_id"
    ~needle:"token_id is required"
    (R.mint ~runner:"pp-runner-1" ~instance_id:"a" ~token_id:" \t " ());
  match
    R.mint ~runner:" PP-Runner-1 " ~instance_id:" sidecar-a "
      ~token_id:" cred-1 " ()
  with
  | Error e -> Alcotest.fail ("normalized mint failed: " ^ e)
  | Ok c ->
      Alcotest.(check string) "normalized runner" "pp-runner-1" c.R.runner;
      Alcotest.(check string) "trimmed instance" "sidecar-a" c.R.instance_id;
      Alcotest.(check string) "trimmed token_id" "cred-1" c.R.token_id

let test_revocation_denies_on_next_call () =
  let c = ok_credential () in
  Alcotest.(check bool) "live" true (authorized c "todo/item/get");
  let revoked = R.revoke c ~at:1002. in
  Alcotest.(check bool) "usable before revoke" true (R.usable c ~now:1001.);
  Alcotest.(check bool) "not usable after revoke" false
    (R.usable revoked ~now:1003.);
  assert_error_contains ~label:"revoked denial names credential + reason"
    ~needle:"cred-1: credential revoked"
    (R.authorize revoked ~now:1003. ~prim:"todo/item/get")

let test_expiry_and_ttl_validation () =
  let c = ok_credential () in
  Alcotest.(check bool) "live at issue" true
    (authorized ~now:1001. c "todo/item/get");
  assert_error_contains ~label:"denied at ttl" ~needle:"cred-1: credential expired"
    (R.authorize ~now:4600. c ~prim:"todo/item/get");
  assert_error_contains ~label:"denied on NaN now"
    ~needle:"cred-1: credential expired"
    (R.authorize ~now:Float.nan c ~prim:"todo/item/get");
  List.iter
    (fun (label, ttl_s) ->
      assert_error_contains ~label ~needle:"finite and positive"
        (R.mint ~ttl_s ~runner:"r" ~instance_id:"a" ~token_id:"c" ()))
    [ ("zero ttl", 0.)
    ; ("negative ttl", -10.)
    ; ("nan ttl", Float.nan)
    ; ("pos infinity ttl", Float.infinity)
    ; ("neg infinity ttl", Float.neg_infinity)
    ];
  assert_error_contains ~label:"nan issued_at" ~needle:"finite"
    (R.mint ~issued_at:Float.nan ~runner:"r" ~instance_id:"a" ~token_id:"c" ())

(* --- mode-600 env file validation --------------------------------------- *)

let test_env_file_mode_600 () =
  let dir = Filename.temp_dir "pp-env-mode-" "" in
  let env_path = Filename.concat dir "env" in
  let link_path = Filename.concat dir "env-link" in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.unlink link_path with _ -> ());
      (try Unix.unlink env_path with _ -> ());
      try Unix.rmdir dir with _ -> ())
    (fun () ->
      let oc = open_out_bin env_path in
      output_string oc "PP_TOKEN=tok-123\n";
      close_out oc;
      Unix.chmod env_path 0o600;
      (match R.check_env_file_mode_600 env_path with
       | Ok () -> ()
       | Error e -> Alcotest.fail ("0o600 env file rejected: " ^ e));
      Unix.chmod env_path 0o644;
      assert_error_contains ~label:"0o644 rejected" ~needle:"mode 0600"
        (R.check_env_file_mode_600 env_path);
      Unix.chmod env_path 0o640;
      assert_error_contains ~label:"0o640 rejected" ~needle:"mode 0600"
        (R.check_env_file_mode_600 env_path);
      Unix.chmod env_path 0o600;
      Unix.symlink env_path link_path;
      assert_error_contains ~label:"symlink rejected" ~needle:"symlink"
        (R.check_env_file_mode_600 link_path);
      assert_error_contains ~label:"missing rejected"
        ~needle:"No such file or directory"
        (R.check_env_file_mode_600 (Filename.concat dir "missing")))

(* --- keys/transcripts stay out of rows, logs, chat ---------------------- *)

let test_row_refuses_secrets_and_transcripts () =
  (match
     R.check_row
       [ ("id", "b1")
       ; ("runner.identity", "pp-runner-1")
       ; ("brief_hash", "abc123")
       ; ("state", "running")
       ; ("evidence_ref", "run/b1/sidecar-a/driver.log")
       ; ("acted_by", "pp-runner-1")
       ]
   with
   | Ok () -> ()
   | Error e -> Alcotest.fail ("healthy run row refused: " ^ e));
  assert_error_contains ~label:"key field refused"
    ~needle:"secret/transcript surface"
    (R.check_row [ ("api_key", "sk-xyz") ]);
  assert_error_contains ~label:"Bearer value refused"
    ~needle:"carries a credential"
    (R.check_row
       [ ("note", "Authorization: Bearer eyJhbGciOiJIUzI1NiJ9.payload.sig") ]);
  let transcript = String.make (R.max_field_chars + 1) 'x' in
  assert_error_contains ~label:"transcript refused" ~needle:"evidence_ref"
    (R.check_row [ ("last_output", transcript) ])

let test_chat_refuses_a_credential_or_a_transcript () =
  (match R.check_chat "run b1 is at step 2 of 4" with
   | Ok () -> ()
   | Error e -> Alcotest.fail ("a normal comment refused: " ^ e));
  assert_error_contains ~label:"token in chat refused"
    ~needle:"carries a credential"
    (R.check_chat "token=abcdef");
  assert_error_contains ~label:"transcript in chat refused"
    ~needle:"transcript, not a message"
    (R.check_chat (String.make (R.max_field_chars + 1) 'x'))

let test_redact_and_leak_detection_cover_all_secret_shapes () =
  let cases =
    [ ("bearer space", "Authorization: Bearer eyJhbGciOiJIUzI1NiJ9.p.s", "eyJhbGciOiJIUzI1NiJ9")
    ; ("bearer tab", "Authorization: Bearer\ttab-secret-999 done", "tab-secret-999")
    ; ("token=", "err token=tok_secret_1 next", "tok_secret_1")
    ; ("token =", "err token = tok_secret_2 next", "tok_secret_2")
    ; ("json token", {|{"token":"json_secret_3","ok":true}|}, "json_secret_3")
    ; ("api_key=", "cfg api_key=sk_live_abc123 ok", "sk_live_abc123")
    ; ("apikey=", "cfg apikey=sk_live_def456 ok", "sk_live_def456")
    ; ("secret=", "cfg secret=super_secret_val ok", "super_secret_val")
    ; ("password=", "dsn password=hunter2_pass ok", "hunter2_pass")
    ; ( "pem block"
      , "hdr -----BEGIN PRIVATE KEY-----\nMIIEvQIBADANBgkqhkiG9\n-----END PRIVATE KEY----- tail"
      , "MIIEvQIBADANBgkqhkiG9" )
    ; ( "truncated pem"
      , "key=-----BEGIN RSA PRIVATE KEY----- MIIETruncatedBody"
      , "MIIETruncatedBody" )
    ]
  in
  List.iter
    (fun (label, raw, secret_piece) ->
      Alcotest.(check bool)
        (label ^ " detected as leak")
        true (R.value_leaks_secret raw);
      let scrubbed = R.redact raw in
      Alcotest.(check bool)
        (label ^ " scrubbed secret")
        false
        (contains_sub ~needle:secret_piece scrubbed);
      Alcotest.(check bool)
        (label ^ " has [redacted]")
        true
        (contains_sub ~needle:"[redacted]" scrubbed);
      Alcotest.(check bool)
        (label ^ " post-redact no longer leaks")
        false
        (R.value_leaks_secret scrubbed);
      Alcotest.(check string)
        (label ^ " idempotent")
        scrubbed (R.redact scrubbed))
    cases;
  (* PEM tail survives intact *)
  let pem_out =
    R.redact
      "before -----BEGIN PRIVATE KEY-----\nSECRET\n-----END PRIVATE KEY----- after"
  in
  Alcotest.(check string)
    "pem block replaced cleanly"
    "before -----BEGIN [redacted]----- after" pem_out;
  (* log_line carries credential id + runner + instance + redacted message *)
  let c = ok_credential () in
  let line =
    R.log_line c
      ~message:
        "step 1 failed: 401 with Authorization: Bearer\tsecret-xyz api_key=sk-123"
  in
  Alcotest.(check bool)
    "log_line prefix" true
    (contains_sub ~needle:"run[cred-1] runner=pp-runner-1 instance=sidecar-a "
       line);
  Alcotest.(check bool)
    "log_line scrubs bearer and api_key" false
    (R.value_leaks_secret line)

(* --- runtime session gate wiring ---------------------------------------- *)

let test_runtime_session_gate () =
  Eio_main.run @@ fun _env ->
  let main_id = "00000000-0000-0000-0000-000000000001" in
  let manifest =
    M.make ~user_id:"u-runner" ~username:"pp-runner-1" ~branch_id:main_id
      ~branch_name:"main" ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let t = S.make ~manifest ~store () in
  let c = ok_credential () in
  R.attach_to_session ~now:(fun () -> 1001.) t c;
  Alcotest.(check bool) "session marked restricted" true (S.restricted t);
  Alcotest.(check bool) "authorize_session allows whoami" true
    (Result.is_ok (R.authorize_session t ~prim:"whoami"));
  assert_error_contains ~label:"authorize_session floors checkout"
    ~needle:"deny-list floor"
    (R.authorize_session t ~prim:"checkout");
  assert_error_contains ~label:"authorize_session denies delete"
    ~needle:"allowlist"
    (R.authorize_session t ~prim:"delete");
  (match S.eval_one t "(whoami)" with
   | Pricklypear_lisp.Ast.VStr who ->
       Alcotest.(check string) "eval whoami succeeds" "pp-runner-1" who
   | other ->
       Alcotest.fail
         ("unexpected whoami result: "
         ^ Pricklypear_lisp.Reader.pp_value other));
  (match S.eval_one t {|(delete "x")|} with
   | exception
       Pricklypear_lisp.Ast.Interp_error
         (Pricklypear_lisp.Ast.Prim_error ("delete", msg, "denied")) ->
       Alcotest.(check bool) "runtime rim denial names allowlist" true
         (contains_sub ~needle:"allowlist" msg)
   | _ -> Alcotest.fail "expected runtime Prim_error denial on (delete ...)");
  (match S.eval_one t {|(checkout "main")|} with
   | exception
       Pricklypear_lisp.Ast.Interp_error
         (Pricklypear_lisp.Ast.Prim_error ("checkout", msg, "denied")) ->
       Alcotest.(check bool) "runtime rim denial names floor" true
         (contains_sub ~needle:"deny-list floor" msg)
   | _ -> Alcotest.fail "expected runtime Prim_error denial on (checkout ...)");
  R.clear_session_gate t;
  Alcotest.(check bool) "gate cleared" false (S.restricted t)

let () =
  Alcotest.run "run-primitive-identity"
    [ ( "allowlist"
      , [ Alcotest.test_case "separates kernel + surface allowlist" `Quick
            test_default_allowlist_separates_kernel_and_surface
        ; Alcotest.test_case "empty and blank allowlists refused" `Quick
            test_empty_and_blank_allowlist_refused
        ; Alcotest.test_case "narrow + dedupe" `Quick
            test_allowlist_narrows_and_dedupes
        ] )
    ; ( "deny-list-floor"
      , [ Alcotest.test_case "floor refuses even when allowlisted" `Quick
            test_floor_refuses_even_when_allowlisted
        ; Alcotest.test_case "floor anchored to Authz.prim_capabilities" `Quick
            test_floor_anchored_to_authz_prim_capabilities
        ; Alcotest.test_case "floor case + queue passthrough" `Quick
            test_floor_ignores_case_and_threads_the_queue
        ] )
    ; ( "identity"
      , [ Alcotest.test_case "normalized own identity, never roerick's" `Quick
            test_identity_validation_and_normalization
        ; Alcotest.test_case "revocation denies next call" `Quick
            test_revocation_denies_on_next_call
        ; Alcotest.test_case "expiry and ttl validation" `Quick
            test_expiry_and_ttl_validation
        ] )
    ; ( "env-file-mode-600"
      , [ Alcotest.test_case "mode 0600 passes; 0644/0640/symlink rejected"
            `Quick test_env_file_mode_600
        ] )
    ; ( "secret-hygiene"
      , [ Alcotest.test_case "rows: no key, bearer, transcript" `Quick
            test_row_refuses_secrets_and_transcripts
        ; Alcotest.test_case "chat: no credential, transcript" `Quick
            test_chat_refuses_a_credential_or_a_transcript
        ; Alcotest.test_case "redact + leak check cover all secret shapes"
            `Quick test_redact_and_leak_detection_cover_all_secret_shapes
        ] )
    ; ( "runtime-wiring"
      , [ Alcotest.test_case "session gate enforces allowlist + floor" `Quick
            test_runtime_session_gate
        ] )
    ]
