(** Full authorization-matrix & runtime enforcement suite
    (borge/authz-matrix.borg#spec).

    Verifies BOTH the declarative matrix in [Authz] AND real runtime prim
    invocations through [Control_rim.run] + [Eval.eval] (the exact harness
    from [prim_gates_test.ml], no DB required):

    M1. Every [capability x identity_class] cell in [Authz.decision] and
        [Authz.authorize] matches the spec policy, with exact class
        equality (no bypasses) and exact owner + session namespace naming
        in [Owner_scope] denial strings.
    M2. Table completeness: all 8 identity classes and all 19 capabilities
        enumerated without duplicates, [decision] and [authorize] agree.
    M3. Precedence & fail-closed invariants:
        - [admin:true + delegated:true] -> [Delegated] (NEVER [Admin]);
        - empty / whitespace username -> [Anonymous] (NEVER [Self_human]
          or [Admin]);
        - [Request_context.get] overrides stale live [t.manifest];
        - [~verify_db_admin:true] fails closed on stale [t.is_admin];
        - [Authz.authorize_owner] denies delegated admin bypass and blank
          callers while preserving agent tenant-strip.
    M4. Real runtime prim invocations through [Control_rim.run] + [Eval.eval]:
        - delegated denial on [rotate-token], [issue-token], [revoke-token],
          [list-tokens], [add-ssh-key], [list-ssh-keys], [revoke-ssh-key],
          [verify-ssh-key], [mint-delegated-token], [list-delegated-tokens],
          [revoke-delegated-token], [set-allow-agent-promote],
          [set-llm-key], [clear-llm-key], [llm-key-status];
        - [bench] denied for anon/delegated/tenant/factory, allowed for
          self-human;
        - [reseed-package] anon/factory/stranger-namespace/delegated-main/
          stale-admin denials before lookup;
        - [deftype] factory/delegated denials;
        - [promote-to-main] stale-admin and delegated-admin denials;
        - [prims_agent] anon/delegated/factory denials on all 7 prims.
    M5. §5 boot assertion: [Authz.assert_all_privileged_prims_mapped] passes
        on the full [Session.kernel_catalog], covers every privileged prim
        in [Effect], and fails loudly when an unmapped privileged prim is
        present. *)

open Pricklypear_lisp.Ast

module S = Pricklypear_image_lib.Session
module A = Pricklypear_image_lib.Authz
module M = Pricklypear_common.Manifest
module E = Pricklypear_lisp.Effect

let main_id = "00000000-0000-0000-0000-000000000001"

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let make_session ~username ?(branch_name = "main") ?(admin = false)
    ?(delegated = false) () =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let t = S.make ~manifest ~store () in
  t.is_admin <- admin;
  t.delegated <- delegated;
  t

let call t name (args : value list) =
  let prims = t.S.eval_state.prims in
  let env = t.S.eval_state.env in
  Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
      Pricklypear_lisp.Eval.eval
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        ~prims:Pricklypear_lisp.Eval.empty_prims env
        (App (Var name, List.map (fun v -> Lit v) args)))

let pp v = Pricklypear_lisp.Reader.pp_value v

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

(* spec_town_profile: PP_PROFILE set flips every non-admin session to
   tenant. Clear it around non-Tenant cells and set it for Tenant. *)
let with_pp_profile value f =
  let saved = Sys.getenv_opt "PP_PROFILE" in
  Unix.putenv "PP_PROFILE" value;
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "PP_PROFILE" (Option.value saved ~default:""))
    f

let session_of_class (k : A.identity_class) : Pricklypear_image_lib.Session_types.t =
  match k with
  | A.Anonymous -> make_session ~username:"anonymous" ()
  | A.Self_human -> make_session ~username:"alice" ()
  | A.Self_agent -> make_session ~username:"alice/agent" ()
  | A.Factory_build -> make_session ~username:"pp-build" ()
  | A.Factory_review -> make_session ~username:"pp-review" ()
  | A.Delegated -> make_session ~username:"alice" ~delegated:true ()
  | A.Tenant -> make_session ~username:"alice" ()
  | A.Admin -> make_session ~username:"bob" ~admin:true ()

let with_identity (k : A.identity_class) f =
  match k with
  | A.Tenant -> with_pp_profile "town" (fun () -> f (session_of_class k))
  | _ -> with_pp_profile "" (fun () -> f (session_of_class k))

type expect =
  | Ok_
  | Deny_
  | Owner_scope  (** own namespace ok, another namespace denied *)

let deny = Deny_

let expected (c : A.capability) (k : A.identity_class) : expect =
  match (c, k) with
  (* 3.3 reseed: system/main restricted + admin. *)
  | Reseed_main, Admin -> Ok_
  | Reseed_main, (Self_human | Self_agent | Factory_build | Factory_review
                 | Delegated | Tenant | Anonymous) ->
      deny
  (* 3.3 reseed non-main: self/admin open, delegated + tenant owner-scoped,
     anonymous and factory denied. *)
  | Reseed_branch, (Admin | Self_human | Self_agent) -> Ok_
  | Reseed_branch, (Delegated | Tenant) -> Owner_scope
  | Reseed_branch, (Factory_build | Factory_review | Anonymous) -> deny
  (* 3.2 branch ops: anon & factory denied, lock/owner rules at call sites. *)
  | Branch_move, (Admin | Self_human | Self_agent | Tenant | Delegated) -> Ok_
  | Branch_move, (Factory_build | Factory_review | Anonymous) -> deny
  | Branch_push, (Admin | Self_human | Self_agent | Tenant | Delegated) -> Ok_
  | Branch_push, (Factory_build | Factory_review | Anonymous) -> deny
  | Branch_read, Anonymous -> deny
  | Branch_read, (Admin | Self_human | Self_agent | Tenant | Delegated
                 | Factory_build | Factory_review) ->
      Ok_
  (* 3.3 code: delegation is for data, never for code; tenants/factory/anon denied. *)
  | Code_persist, (Admin | Self_human | Self_agent) -> Ok_
  | Code_persist, (Factory_build | Factory_review | Delegated | Tenant
                  | Anonymous) ->
      deny
  | Deftype, (Admin | Self_human | Self_agent) -> Ok_
  | Deftype, (Factory_build | Factory_review | Delegated | Tenant
             | Anonymous) ->
      deny
  (* 3.3 load-library: seeded-only rule for delegated stays at call site. *)
  | Load_library, _ -> Ok_
  (* 3.5 auth prims: delegation is for data, never for credentials. *)
  | Token_own, (Admin | Self_human | Self_agent | Tenant) -> Ok_
  | Token_own, (Delegated | Factory_build | Factory_review | Anonymous) -> deny
  | Token_other, Admin -> Ok_
  | Token_other, (Self_human | Self_agent | Factory_build | Factory_review
                 | Delegated | Tenant | Anonymous) ->
      deny
  (* mint-delegated-token: admin or agent only; delegated/human/tenant/factory/anon denied. *)
  | Delegated_token_manage, (Admin | Self_agent) -> Ok_
  | Delegated_token_manage, (Self_human | Tenant | Delegated
                            | Factory_build | Factory_review | Anonymous) ->
      deny
  | User_admin, Admin -> Ok_
  | User_admin, (Self_human | Self_agent | Factory_build | Factory_review
                | Delegated | Tenant | Anonymous) ->
      deny
  | Retention_admin, Admin -> Ok_
  | Retention_admin, (Self_human | Self_agent | Factory_build
                     | Factory_review | Delegated | Tenant | Anonymous) ->
      deny
  (* 3.4 data: RLS floor + space guards stay at call sites. *)
  | Data_write, (Admin | Self_human | Self_agent | Tenant | Delegated) -> Ok_
  | Data_write, (Factory_build | Factory_review | Anonymous) -> deny
  | Data_read, _ -> Ok_
  (* 3.5 promote: agent -> parent personal branch only (plus admin). *)
  | Promote_own, (Admin | Self_agent) -> Ok_
  | Promote_own, (Self_human | Factory_build | Factory_review | Delegated
                 | Tenant | Anonymous) ->
      deny
  (* 4.7 bench: deny anon, delegated, tenant, factory. *)
  | Bench, (Admin | Self_human | Self_agent) -> Ok_
  | Bench, (Anonymous | Delegated | Tenant | Factory_build | Factory_review) ->
      deny
  (* 3.6/4.10 agent sessions: deny anon, delegated, tenant, factory. *)
  | Agent_session, (Admin | Self_human | Self_agent) -> Ok_
  | Agent_session, (Anonymous | Delegated | Tenant
                   | Factory_build | Factory_review) ->
      deny
  (* outbound net egress: admin or agent only. *)
  | Net_egress, (Admin | Self_agent) -> Ok_
  | Net_egress, (Self_human | Anonymous | Delegated | Tenant
                | Factory_build | Factory_review) ->
      deny

let cell_label (c : A.capability) (k : A.identity_class) =
  Printf.sprintf "%s x %s" (A.string_of_capability c)
    (A.string_of_identity_class k)

let denial_text (t : Pricklypear_image_lib.Session_types.t) c : string option =
  match A.authorize t ~capability:c () with
  | Ok () -> None
  | Error e -> Some e

(* ---- M1 + M2: matrix cells & table completeness ------------------------- *)

let check_cell (c : A.capability) (k : A.identity_class) =
  let label = cell_label c k in
  with_identity k (fun t ->
      let self = t.manifest.username in
      let stranger = "hollis" in
      (* Exact class check for EVERY class, including Tenant (no bypass). *)
      Alcotest.(check string) (label ^ ": exact identity class")
        (A.string_of_identity_class k)
        (A.string_of_identity_class (A.identity_class_of_session t));
      match expected c k with
      | Ok_ -> (
          match A.authorize t ~capability:c () with
          | Ok () -> ()
          | Error e -> Alcotest.fail (label ^ ": expected Ok, got: " ^ e))
      | Deny_ -> (
          match denial_text t c with
          | None -> Alcotest.fail (label ^ ": expected denial, got Ok")
          | Some msg ->
              Alcotest.(check bool) (label ^ ": non-empty denial")
                true (String.length msg > 0);
              (match A.authorize t ~capability:c ~owner:self () with
               | Error _ -> ()
               | Ok () ->
                   Alcotest.fail
                     (label ^ ": owner argument must not open a class denial")))
      | Owner_scope -> (
          (match denial_text t c with
           | None ->
               Alcotest.fail
                 (label ^ ": owner-scope row must deny when no owner is given")
           | Some msg ->
               Alcotest.(check bool) (label ^ ": missing-owner denial names own namespace")
                 true (contains msg self));
          (match A.authorize t ~capability:c ~owner:self () with
           | Ok () -> ()
           | Error e ->
               Alcotest.fail (label ^ ": own namespace denied: " ^ e));
          match A.authorize t ~capability:c ~owner:stranger () with
          | Error msg ->
              Alcotest.(check bool) (label ^ ": denial names asked-for owner")
                true (contains msg stranger);
              Alcotest.(check bool) (label ^ ": denial names session namespace")
                true (contains msg self)
          | Ok () ->
              Alcotest.fail (label ^ ": another namespace was allowed")))

let test_matrix () =
  List.iter
    (fun c -> List.iter (fun k -> check_cell c k) A.all_identity_classes)
    A.all_capabilities

let test_table_complete () =
  let classes = A.all_identity_classes and caps = A.all_capabilities in
  let distinct l = List.sort_uniq compare l in
  Alcotest.(check int) "eight identity classes" 8 (List.length classes);
  Alcotest.(check int) "class list has no duplicates" (List.length classes)
    (List.length (distinct classes));
  Alcotest.(check int) "nineteen capabilities" 19 (List.length caps);
  Alcotest.(check int) "capability list has no duplicates" (List.length caps)
    (List.length (distinct caps));
  List.iter
    (fun c ->
      List.iter
        (fun k ->
          let label = cell_label c k in
          with_identity k (fun t ->
              let from_table =
                match A.decision c (A.identity_class_of_session t) with
                | A.Allow -> true
                | A.Deny _ | A.Owner_scope _ -> false
              in
              let from_entry =
                match A.authorize t ~capability:c () with
                | Ok () -> true
                | Error _ -> false
              in
              Alcotest.(check bool) (label ^ ": decision matches authorize")
                from_table from_entry))
        classes)
    caps

(* ---- M3: precedence & fail-closed invariants ---------------------------- *)

let test_delegated_beats_admin () =
  with_pp_profile "" (fun () ->
      let t = make_session ~username:"admin" ~admin:true ~delegated:true () in
      Alcotest.(check string) "admin:true + delegated:true -> delegated"
        "delegated"
        (A.string_of_identity_class (A.identity_class_of_session t));
      List.iter
        (fun cap ->
          match A.authorize t ~capability:cap () with
          | Error _ -> ()
          | Ok () ->
              Alcotest.fail
                ("delegated+admin must be denied " ^ A.string_of_capability cap))
        [ A.Reseed_main; A.User_admin; A.Retention_admin; A.Token_other
        ; A.Token_own; A.Delegated_token_manage; A.Code_persist; A.Deftype
        ; A.Bench; A.Agent_session; A.Net_egress ];
      (* Unified authorize_owner must NEVER grant admin bypass to a delegated
         session even when its manifest.username is "admin". *)
      Alcotest.(check bool) "delegated admin denied foreign owner" false
        (A.authorize_owner t "victim");
      Alcotest.(check bool) "delegated admin allowed own namespace" true
        (A.authorize_owner t "admin"))

let test_empty_username_fails_closed () =
  with_pp_profile "" (fun () ->
      List.iter
        (fun (label, uname, admin, delegated) ->
          let t = make_session ~username:uname ~admin ~delegated () in
          Alcotest.(check string) (label ^ " -> anonymous")
            "anonymous"
            (A.string_of_identity_class (A.identity_class_of_session t));
          Alcotest.(check bool) (label ^ " denied authorize_owner") false
            (A.authorize_owner t "alice");
          Alcotest.(check bool) (label ^ " denied empty owner") false
            (A.authorize_owner t "");
          List.iter
            (fun cap ->
              match A.authorize t ~capability:cap () with
              | Error _ -> ()
              | Ok () ->
                  Alcotest.fail
                    (label ^ " must be denied " ^ A.string_of_capability cap))
            [ A.Reseed_main; A.Reseed_branch; A.Branch_move; A.Branch_push
            ; A.Branch_read; A.Code_persist; A.Deftype; A.Token_own
            ; A.Token_other; A.Delegated_token_manage; A.User_admin
            ; A.Retention_admin; A.Data_write; A.Promote_own; A.Bench
            ; A.Agent_session; A.Net_egress ])
        [ ("empty", "", false, false)
        ; ("whitespace", "   \t ", false, false)
        ; ("empty+admin", "", true, false)
        ; ("empty+delegated", "", false, true)
        ; ("anonymous+admin", "anonymous", true, false) ])

let test_request_context_and_verified_admin () =
  with_eio (fun () ->
      with_pp_profile "" (fun () ->
          let t = make_session ~username:"bob" ~admin:true () in
          (* verify_db_admin:true fails closed when no PG row confirms admin *)
          Alcotest.(check string) "stale t.is_admin fails closed with verify_db_admin"
            "self-human"
            (A.string_of_identity_class
               (A.identity_class_of_session ~verify_db_admin:true t));
          (* Request_context overrides stale live t.manifest *)
          let anon_manifest =
            M.make ~user_id:"anonymous" ~username:"anonymous" ~branch_id:main_id
              ~branch_name:"system/main" ~boot_mode:M.Boot_on_connect
              ~image_version:"test" ()
          in
          let ctx =
            Pricklypear_image_lib.Request_context.make
              ~manifest:anon_manifest ~env:(S.env t) ~is_admin:false
              ~routes:(Pricklypear_image_lib.Request_context.copy_routes (S.routes t))
              ~source_ip:None
          in
          Pricklypear_image_lib.Request_context.with_current ctx (fun () ->
              Alcotest.(check string) "request context overrides live admin session"
                "anonymous"
                (A.string_of_identity_class (A.identity_class_of_session t)))))

(* ---- M4: real runtime prim invocation tests ----------------------------- *)

let assert_prim_denied ?substr label t prim args =
  match call t prim args with
  | v -> Alcotest.fail (label ^ ": expected Prim_error denied, got: " ^ pp v)
  | exception Interp_error (Prim_error (p, msg, "denied")) ->
      Alcotest.(check string) (label ^ ": prim name") prim p;
      (match substr with
       | Some s ->
           Alcotest.(check bool)
             (Printf.sprintf "%s: msg %S contains %S" label msg s)
             true (contains msg s)
       | None -> ())
  | exception e ->
      Alcotest.fail (label ^ ": unexpected exn: " ^ Printexc.to_string e)

let test_runtime_delegated_credential_denials () =
  with_eio (fun () ->
      with_pp_profile "" (fun () ->
          (* Set admin:true + delegated:true to prove delegated beats admin
             at the real prim boundary too. *)
          let t =
            make_session ~username:"alice" ~admin:true ~delegated:true ()
          in
          let cred_msg = "delegation is for data, never for credentials" in
          assert_prim_denied ~substr:cred_msg "rotate-token delegated"
            t "rotate-token" [ VStr "cred-1" ];
          assert_prim_denied ~substr:cred_msg "issue-token 0-arg delegated"
            t "issue-token" [];
          assert_prim_denied ~substr:cred_msg "issue-token 1-arg delegated"
            t "issue-token" [ VStr "my-tok" ];
          assert_prim_denied ~substr:cred_msg "issue-token 2-arg delegated"
            t "issue-token" [ VStr "u-victim"; VStr "my-tok" ];
          assert_prim_denied ~substr:cred_msg "revoke-token delegated"
            t "revoke-token" [ VStr "cred-1" ];
          assert_prim_denied ~substr:cred_msg "list-tokens delegated"
            t "list-tokens" [];
          assert_prim_denied ~substr:cred_msg "add-ssh-key delegated"
            t "add-ssh-key" [ VStr "ssh-ed25519 AAAA..." ];
          assert_prim_denied ~substr:cred_msg "list-ssh-keys delegated"
            t "list-ssh-keys" [];
          assert_prim_denied ~substr:cred_msg "revoke-ssh-key delegated"
            t "revoke-ssh-key" [ VStr "SHA256:abc" ];
          assert_prim_denied ~substr:cred_msg "verify-ssh-key delegated"
            t "verify-ssh-key" [ VStr "ssh-ed25519 AAAA..." ];
          assert_prim_denied ~substr:cred_msg "mint-delegated-token delegated"
            t "mint-delegated-token" [ VStr "alice"; VStr "lbl" ];
          assert_prim_denied ~substr:cred_msg "list-delegated-tokens delegated"
            t "list-delegated-tokens" [];
          assert_prim_denied ~substr:cred_msg "revoke-delegated-token delegated"
            t "revoke-delegated-token" [ VStr "cred-1" ];
          assert_prim_denied ~substr:cred_msg "set-allow-agent-promote delegated"
            t "set-allow-agent-promote" [ VBool true ];
          assert_prim_denied ~substr:cred_msg "set-llm-key delegated"
            t "set-llm-key" [ VStr "sk-test" ];
          assert_prim_denied ~substr:cred_msg "clear-llm-key delegated"
            t "clear-llm-key" [];
          assert_prim_denied ~substr:cred_msg "llm-key-status delegated"
            t "llm-key-status" [];
          (* Factory identities are also denied token/SSH credential prims *)
          let fb = make_session ~username:"pp-build" () in
          assert_prim_denied ~substr:"factory" "rotate-token factory"
            fb "rotate-token" [ VStr "cred-1" ];
          assert_prim_denied ~substr:"factory" "add-ssh-key factory"
            fb "add-ssh-key" [ VStr "ssh-ed25519 AAAA..." ];
          assert_prim_denied ~substr:"factory" "mint-delegated-token factory"
            fb "mint-delegated-token" [ VStr "pp-build"; VStr "lbl" ]))

let test_runtime_bench_gate () =
  with_eio (fun () ->
      with_pp_profile "" (fun () ->
          let anon = make_session ~username:"anonymous" () in
          assert_prim_denied ~substr:"anonymous" "bench anon"
            anon "bench" [ VStr "(+ 1 1)"; VInt 2L ];
          let empty = make_session ~username:"" () in
          assert_prim_denied ~substr:"anonymous" "bench empty username"
            empty "bench" [ VStr "(+ 1 1)"; VInt 2L ];
          let del = make_session ~username:"alice" ~admin:true ~delegated:true () in
          assert_prim_denied ~substr:"delegated" "bench delegated"
            del "bench" [ VStr "(+ 1 1)"; VInt 2L ];
          let fb = make_session ~username:"pp-build" () in
          assert_prim_denied ~substr:"factory" "bench factory-build"
            fb "bench" [ VStr "(+ 1 1)"; VInt 2L ];
          let fr = make_session ~username:"pp-review" () in
          assert_prim_denied ~substr:"factory" "bench factory-review"
            fr "bench" [ VStr "(+ 1 1)"; VInt 2L ];
          (* Self-human succeeds and returns VFloat >= 0.0 *)
          let human = make_session ~username:"alice" () in
          (match call human "bench" [ VStr "(+ 1 1)"; VInt 2L ] with
           | VFloat f ->
               Alcotest.(check bool) "bench self-human returns float >= 0"
                 true (f >= 0.0)
           | v -> Alcotest.fail ("bench self-human expected VFloat, got: " ^ pp v)));
      with_pp_profile "town" (fun () ->
          let tenant = make_session ~username:"alice" () in
          assert_prim_denied ~substr:"tenants" "bench tenant"
            tenant "bench" [ VStr "(+ 1 1)"; VInt 2L ]))

let test_runtime_reseed_gate () =
  with_eio (fun () ->
      with_pp_profile "" (fun () ->
          (* Anonymous on non-main branch: denied BEFORE branch lookup *)
          let anon = make_session ~username:"anonymous" () in
          (match call anon "reseed-package" [ VStr "std"; VStr "alice/dev" ] with
           | VStr s ->
               Alcotest.(check bool) "reseed non-main anon denied" true
                 (contains s "requires authentication")
           | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v));
          (* Factory identities on non-main branch: denied BEFORE lookup *)
          List.iter
            (fun uname ->
              let f = make_session ~username:uname () in
              match call f "reseed-package" [ VStr "std"; VStr "alice/dev" ] with
              | VStr s ->
                  Alcotest.(check bool) (uname ^ " reseed denied") true
                    (contains s "factory identities cannot reseed")
              | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v))
            [ "pp-build"; "pp-review" ];
          (* Delegated on stranger branch: names BOTH stranger and own namespace *)
          let del = make_session ~username:"alice" ~delegated:true () in
          (match call del "reseed-package" [ VStr "std"; VStr "hollis/dev" ] with
           | VStr s ->
               Alcotest.(check bool) "reseed stranger says outside namespace" true
                 (contains s "outside your namespace");
               Alcotest.(check bool) "reseed stranger names hollis" true
                 (contains s "hollis");
               Alcotest.(check bool) "reseed stranger names alice" true
                 (contains s "alice")
           | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v));
          (* Delegated + admin:true on system/main: denied as delegated *)
          let del_admin =
            make_session ~username:"admin" ~admin:true ~delegated:true ()
          in
          (match call del_admin "reseed-package" [ VStr "std"; VStr "system/main" ] with
           | VStr s ->
               Alcotest.(check bool) "reseed main delegated+admin denied" true
                 (contains s "denied for delegated sessions")
           | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v));
          (* Stale t.is_admin:true on non-admin user fails closed on system/main *)
          let stale = make_session ~username:"someuser" ~admin:true () in
          (match call stale "reseed-package" [ VStr "std"; VStr "system/main" ] with
           | VStr s ->
               Alcotest.(check bool) "reseed main stale admin denied" true
                 (contains s "requires admin")
           | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v))))

let test_runtime_deftype_and_promote_gates () =
  with_eio (fun () ->
      with_pp_profile "" (fun () ->
          let fb =
            make_session ~username:"pp-build" ~branch_name:"pp-build/personal" ()
          in
          assert_prim_denied ~substr:"factory" "deftype factory-build"
            fb "deftype" [ VStr "widget"; VStr "name" ];
          let del_admin =
            make_session ~username:"admin" ~branch_name:"system/main"
              ~admin:true ~delegated:true ()
          in
          assert_prim_denied ~substr:"delegated" "deftype delegated+admin"
            del_admin "deftype" [ VStr "widget"; VStr "name" ];
          (* promote-to-main: stale admin and delegated admin both fail closed *)
          let stale = make_session ~username:"someuser" ~admin:true () in
          assert_prim_denied ~substr:"requires admin"
            "promote-to-main stale admin"
            stale "promote-to-main" [ VStr "alice/dev"; VStr "foo" ];
          assert_prim_denied ~substr:"delegated"
            "promote-to-main delegated+admin"
            del_admin "promote-to-main" [ VStr "alice/dev"; VStr "foo" ]))

let test_runtime_agent_prims_gate () =
  with_eio (fun () ->
      with_pp_profile "" (fun () ->
          let cases =
            [ ("anon", make_session ~username:"anonymous" (), "anonymous")
            ; ("delegated+admin",
               make_session ~username:"admin" ~admin:true ~delegated:true (),
               "delegated")
            ; ("factory-build", make_session ~username:"pp-build" (), "factory")
            ]
          in
          let calls =
            [ ("agent-session-new", [ VStr "seed" ])
            ; ("agent-say", [ VStr "sid-1"; VStr "hi" ])
            ; ("agent-history", [ VStr "sid-1" ])
            ; ("agent-sessions", [])
            ; ("agent-session-delete", [ VStr "sid-1" ])
            ; ("agent", [ VStr "seed"; VStr "hi" ])
            ; ("agent-task", [ VStr "do thing" ])
            ]
          in
          List.iter
            (fun (who, t, substr) ->
              List.iter
                (fun (prim, args) ->
                  assert_prim_denied ~substr (who ^ " " ^ prim) t prim args)
                calls)
            cases))

(* ---- M5: §5 boot assertion ---------------------------------------------- *)

let test_boot_assertion () =
  let t = make_session ~username:"alice" () in
  let catalog = List.map fst (S.kernel_catalog t) in
  (* Full session catalog passes cleanly with zero drift errors *)
  Alcotest.(check (list string)) "full session catalog has zero mapping errors"
    [] (A.privileged_prim_mapping_errors catalog);
  A.assert_all_privileged_prims_mapped catalog;
  (* Every privileged prim declared in Effect is mapped in Authz *)
  let all_effect_privileged =
    E.write_db_prims @ E.branch_prims @ E.publish_prims @ E.ai_prims
    @ E.net_prims
  in
  List.iter
    (fun name ->
      Alcotest.(check bool)
        (Printf.sprintf "Effect privileged prim %S mapped in Authz" name)
        true (A.capability_of_prim name <> None))
    all_effect_privileged;
  (* Negative test: an unmapped privileged prim MUST fail boot with a Failure
     naming the offender *)
  let rogue = "unmapped-privileged-prim-xyz" in
  let is_priv n = n = rogue || A.is_privileged_prim n in
  match A.assert_all_privileged_prims_mapped ~is_privileged:is_priv (rogue :: catalog) with
  | () -> Alcotest.fail "expected boot assertion Failure on unmapped privileged prim"
  | exception Failure msg ->
      Alcotest.(check bool) "Failure names the unmapped prim" true
        (contains msg rogue)

let () =
  Alcotest.run "authz-matrix"
    [
      ( "matrix",
        [
          Alcotest.test_case "every class x capability cell" `Quick test_matrix;
          Alcotest.test_case "table completeness" `Quick test_table_complete;
        ] );
      ( "fail-closed",
        [
          Alcotest.test_case "delegated beats admin" `Quick
            test_delegated_beats_admin;
          Alcotest.test_case "empty/blank username fails closed to anonymous"
            `Quick test_empty_username_fails_closed;
          Alcotest.test_case "request context & verify_db_admin" `Quick
            test_request_context_and_verified_admin;
        ] );
      ( "runtime-enforcement",
        [
          Alcotest.test_case "delegated & factory credential prim denials" `Quick
            test_runtime_delegated_credential_denials;
          Alcotest.test_case "bench gate (anon/delegated/tenant/factory/self)"
            `Quick test_runtime_bench_gate;
          Alcotest.test_case "reseed-package gate (anon/factory/namespace/stale-admin)"
            `Quick test_runtime_reseed_gate;
          Alcotest.test_case "deftype & promote-to-main gates" `Quick
            test_runtime_deftype_and_promote_gates;
          Alcotest.test_case "prims_agent gates (all 7 prims)" `Quick
            test_runtime_agent_prims_gate;
        ] );
      ( "boot-assertion",
        [
          Alcotest.test_case "§5 assert_all_privileged_prims_mapped (pass + fail)"
            `Quick test_boot_assertion;
        ] );
    ]
