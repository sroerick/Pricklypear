(** Write-surface gates (i-1788669791 / i-1788669842).

    undo joins the anonymous gate the rest of the write surface has;
    code-restore gains the same anon gate PLUS the branch-owner rule on
    its target ref (admin-only for system/*, own tenant otherwise)
    BEFORE the branch lookup — closing the promote bypass (RLS does not
    cover non-datum kinds, migration 013, so fn/type/route rows had no
    floor at all).

    Drives the REAL registered prim closures over no-DB sessions (same
    construction as prim_classification_test): denials fire before any
    store call; the authorized-ref path reaches the branch lookup,
    which answers "no such branch" on a no-DB store (lookup returns
    None without a connection). *)

open Pricklypear_lisp.Ast

module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest

let main_id = "00000000-0000-0000-0000-000000000001"

(* Store/session plumbing rides the Eio ctx (Io_eio), so every test
   body runs inside the same harness code_restore_test uses. *)
let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let make_session_branch ~branch_name ~username =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

let make_session ~username = make_session_branch ~branch_name:"main" ~username

(* Call a registered prim by name through the session's rim + env:
   loader_test's driving shape, but on the SESSION's prim table and env
   (the real registration path ran in S.make). *)
let call t name (args : value list) =
  let prims = t.S.eval_state.prims in
  let env = t.S.eval_state.env in
  Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
      Pricklypear_lisp.Eval.eval
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        ~prims:Pricklypear_lisp.Eval.empty_prims env
        (App (Var name, List.map (fun v -> Lit v) args)))

let pp v = Pricklypear_lisp.Reader.pp_value v

let starts_with ~prefix s =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

(* undo: anonymous -> User_error denial (raises: a returned string is
   dropped by (seq ...) and could partial-succeed). *)
let test_undo_anon_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"anonymous" in
      match call t "undo" [ VStr "data:x/y" ] with
      | v -> Alcotest.fail ("expected anon denial, got: " ^ pp v)
      | exception Interp_error (User_error (m, _)) ->
          Alcotest.(check string) "undo anon gate"
            "undo: denied for anonymous" m
      | exception e ->
          Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e))

(* undo: authenticated passes the gate and reaches the store; on a
   no-DB store that is the Prim_error no-DB raise, NOT a denial. *)
let test_undo_authed_reaches_store () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "undo" [ VStr "data:x/y" ] with
      | v -> Alcotest.fail ("no-DB undo should not succeed: " ^ pp v)
      | exception Interp_error (Prim_error (n, m, _)) ->
          Alcotest.(check bool) "undo passed gate to store" true
            (n = "undo" && m = "failed: no DB")
      | exception e ->
          Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e))

(* code-restore: anonymous -> User_error denial, before any lookup. *)
let test_code_restore_anon_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"anonymous" in
      match call t "code-restore" [ VStr "fn" ] with
      | v -> Alcotest.fail ("expected anon denial, got: " ^ pp v)
      | exception Interp_error (User_error (m, _)) ->
          Alcotest.(check string) "code-restore anon gate"
            "code-restore: denied for anonymous" m
      | exception e ->
          Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e))

(* code-restore: non-admin targeting system/* (bare name defaults to
   system/<name> too) -> VStr denial, owner named, before the lookup. *)
let test_code_restore_system_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      let check_one ~label ref =
        match call t "code-restore" [ VStr "fn"; VStr ref ] with
        | VStr s ->
            Alcotest.(check bool) label true
              (starts_with ~prefix:"denied: branch " s)
        | v -> Alcotest.fail (label ^ ": expected VStr denial, got: " ^ pp v)
      in
      check_one ~label:"system/main denied" "system/main";
      check_one ~label:"bare name = system/<name> denied" "main")

(* code-restore: non-admin targeting ANOTHER tenant -> VStr denial. *)
let test_code_restore_other_tenant_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "code-restore" [ VStr "fn"; VStr "somebody/work" ] with
      | VStr s ->
          Alcotest.(check bool) "other-tenant denied" true
            (s = "denied: branch somebody/work is owned by somebody")
      | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v))

(* code-restore: OWN tenant passes the gate and reaches the branch
   lookup; no DB -> the clean "no such branch" answer (proves the ref
   went through, unlike a denial). *)
let test_code_restore_own_tenant_passes () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "code-restore" [ VStr "fn"; VStr "tester/missing" ] with
      | VStr s ->
          Alcotest.(check string) "own tenant reaches lookup"
            "code-restore: no such branch: tester/missing" s
      | v -> Alcotest.fail ("expected no-such-branch, got: " ^ pp v))

(* code-restore: admin keeps system/* access (username admin per the
   branch_owner_authorized admin rule). *)
let test_code_restore_admin_system_passes () =
  with_eio (fun () ->
      let t = make_session ~username:"admin" in
      match call t "code-restore" [ VStr "fn"; VStr "system/main" ] with
      | VStr s ->
          Alcotest.(check string) "admin reaches system/main lookup"
            "code-restore: no such branch: system/main" s
      | v -> Alcotest.fail ("expected no-such-branch, got: " ^ pp v))

(* fork: parent owned by ANOTHER tenant -> VStr denial before the
   lookup (i-1787970640 residue: fork copies the parent's code into the
   caller's readable branch — same exfil shape the merge-source gate
   closes). *)
let test_fork_other_tenant_parent_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "fork" [ VStr "somebody/work"; VStr "tester/copy" ] with
      | VStr s ->
          Alcotest.(check string) "other-tenant fork parent denied"
            "denied: branch somebody/work is owned by somebody" s
      | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v))

(* fork: system/* parent + own-tenant child passes both gates and
   reaches the lookup; no DB -> the clean "no such parent" answer
   (proves the gates let it through, unlike a denial). *)
let test_fork_system_parent_own_child_passes () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "fork" [ VStr "system/main"; VStr "tester/garden" ] with
      | VStr s ->
          Alcotest.(check string) "system parent fork reaches lookup"
            "no such parent: system/main" s
      | v -> Alcotest.fail ("expected no-such-parent, got: " ^ pp v))

(* fork: child owned by ANOTHER tenant still denied (write rule, kept
   from 511ebdf). *)
let test_fork_other_tenant_child_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "fork" [ VStr "system/main"; VStr "somebody/garden" ] with
      | VStr s ->
          Alcotest.(check string) "other-tenant fork child denied"
            "denied: branch somebody/garden is owned by somebody" s
      | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v))

(* merge: source owned by ANOTHER tenant -> VStr denial (kept from
   511ebdf; blocks reading others' code via merge results). *)
let test_merge_other_tenant_source_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "merge" [ VStr "somebody/work"; VStr "tester/main" ] with
      | VStr s ->
          Alcotest.(check string) "other-tenant merge source denied"
            "denied: branch somebody/work is owned by somebody" s
      | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v))

(* merge: system/* SOURCE into own tenant now PASSES (spec
   branching.merge: "per-user can merge into their own branches
   freely" — the 511ebdf source gate over-denied this); no DB -> the
   "source or target branch not found" answer, not a denial. *)
let test_merge_system_source_own_target_passes () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "merge" [ VStr "system/main"; VStr "tester/garden" ] with
      | VStr s ->
          Alcotest.(check string) "system source merge reaches lookup"
            "source or target branch not found" s
      | v -> Alcotest.fail ("expected not-found, got: " ^ pp v))

(* merge: target system/* stays admin-only for non-admins (kept). *)
let test_merge_system_target_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "merge" [ VStr "tester/work"; VStr "system/main" ] with
      | VStr s ->
          Alcotest.(check string) "merge to system denied"
            "denied: admin-only merge to system branch" s
      | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v))

(* 2026-10 security pass (jobs-runner staleness): a session whose
   manifest.username is an ordinary tenant but whose t.is_admin is
   TRUE — exactly the shared-boot-session shape the jobs runner leaves
   behind when it flips the manifest to the submitter — must NOT
   authorize another tenant's branch unless the DB confirms the
   USERNAME is admin. Fail-closed (no-DB store ⇒ no verified admin ⇒
   denied). Before the Prims_db_common.is_verified_admin re-check this
   test FAILED: the stale flag sailed straight through the owner gate
   to the lookup (Prim_error "no such branch"). *)
let test_checkout_stale_admin_flag_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"someuser" in
      t.S.is_admin <- true; (* stale/boot-derived — never DB-verified *)
      match call t "checkout" [ VStr "victim/personal" ] with
      | VStr s ->
          Alcotest.(check string) "stale admin flag denied, owner named"
            "denied: branch victim/personal is owned by victim" s
      | v -> Alcotest.fail ("expected denial, got: " ^ pp v))

(* set-password: anonymous -> VStr denial (require_admin shape shared
   with create-user/delete-user/set-user-type), before any store call. *)
let test_set_password_anon_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"anonymous" in
      match call t "set-password" [ VStr "marcus"; VStr "new-word" ] with
      | VStr s ->
          Alcotest.(check string) "set-password anon gate"
            "set-password: denied for anonymous" s
      | v -> Alcotest.fail ("expected anon denial, got: " ^ pp v))

(* set-password: authenticated non-admin -> admin-only VStr denial. *)
let test_set_password_non_admin_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "set-password" [ VStr "marcus"; VStr "new-word" ] with
      | VStr s ->
          Alcotest.(check string) "set-password admin gate"
            "set-password: denied: admin only" s
      | v -> Alcotest.fail ("expected admin denial, got: " ^ pp v))

(* deftype: anonymous -> User_error denial (deny_anon raise), before any
   store call. The garden-branch ownership gate replaces the require_admin
   shape (BORGE-1785213343). *)
let test_deftype_anon_denied () =
  with_eio (fun () ->
    let t = make_session ~username:"anonymous" in
    match call t "deftype" [ VStr "widget"; VStr "name" ] with
    | v -> Alcotest.fail ("expected anon denial, got: " ^ pp v)
    | exception Interp_error (User_error (m, _)) ->
        Alcotest.(check string) "deftype anon gate"
          "deftype: denied for anonymous" m
    | exception e ->
        Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e))

(* deftype: non-admin whose CURRENT branch is system/* -> VStr denial naming
   the owner, before any store call (a garden author may not declare types
   into the shared defaults tree). *)
let test_deftype_system_branch_denied () =
  with_eio (fun () ->
      let t = make_session_branch ~username:"tester" ~branch_name:"system/main" in
    match call t "deftype" [ VStr "widget"; VStr "name" ] with
    | VStr s ->
        Alcotest.(check string) "deftype system-branch denial"
          "deftype: denied: branch system/main is owned by system" s
    | v -> Alcotest.fail ("expected VStr denial, got: " ^ pp v))

(* deftype: non-admin on their OWN garden branch passes the gate and reaches
   Crud.deftype (no-DB persist is a no-op, so the answer is "defined type
   ...", proving it was not denied). *)
let test_deftype_own_garden_passes () =
  with_eio (fun () ->
      let t = make_session_branch ~username:"tester" ~branch_name:"tester/personal" in
    match call t "deftype" [ VStr "widget"; VStr "name" ] with
    | VStr s ->
        Alcotest.(check string) "deftype own-garden passes"
          "defined type widget" s
    | v -> Alcotest.fail ("expected defined-type, got: " ^ pp v))

(* deftype: admin keeps system/* access (branch_owner_authorized admin rule;
   the textual "admin" fallback carries on a no-DB store). *)
let test_deftype_admin_system_passes () =
  with_eio (fun () ->
      let t = make_session_branch ~username:"admin" ~branch_name:"system/main" in
    match call t "deftype" [ VStr "widget"; VStr "name" ] with
    | VStr s ->
        Alcotest.(check string) "deftype admin system passes"
          "defined type widget" s
    | v -> Alcotest.fail ("expected defined-type, got: " ^ pp v))

(* set-password: missing/empty password while admin -> bad-args raise
   (never a silent no-op that would look like a successful reset). The
   gate runs first, so this only fires for an admin caller. *)

(* authz-matrix gaps 3-5 (2026-10-21): read-ref + note-garden gates.
   code-history and diff resolve ARBITRARY owner/branch refs; both now
   honor branch_read_scope - denial fires BEFORE the lookup, so the
   no-DB store still exercises it. tree/garden-root and
   tree/children-html confine to the caller's note garden (82871ca1).
   revoke-token (gap 6) needs Auth_store, so it is verified on prod,
   not here. *)

let test_code_history_stranger_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "code-history" [ VStr "f"; VStr "hollis/personal" ] with
    | VStr s ->
        Alcotest.(check bool) "code-history stranger denied" true
          (starts_with ~prefix:"denied: branch" s)
    | v -> Alcotest.fail ("expected denial, got: " ^ pp v))

let test_code_history_own_ref_passes_gate () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "code-history" [ VStr "f"; VStr "tester/x" ] with
    | VStr s ->
        Alcotest.(check bool) "code-history own ref passes gate" true
          (starts_with ~prefix:"code-history: no such branch" s)
    | v -> Alcotest.fail ("expected no-such-branch, got: " ^ pp v))

let test_diff_stranger_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "diff" [ VStr "hollis/personal"; VStr "tester/x" ] with
    | VStr s ->
        Alcotest.(check bool) "diff stranger denied" true
          (starts_with ~prefix:"denied: branch" s)
    | v -> Alcotest.fail ("expected denial, got: " ^ pp v))

let test_diff_own_pair_passes_gate () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "diff" [ VStr "tester/a"; VStr "tester/b" ] with
    | VStr s ->
        Alcotest.(check string) "diff own pair passes gate"
          "diff: no such branch pair (tester/a, tester/b)" s
    | v -> Alcotest.fail ("expected no-such-pair, got: " ^ pp v))

let test_garden_root_stranger_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "tree/garden-root" [ VStr "hollis" ] with
    | v -> Alcotest.fail ("expected denial, got: " ^ pp v)
    | exception Interp_error (Prim_error (_, m, _)) ->
        Alcotest.(check string) "garden-root stranger denied"
          "denied: hollis is not your garden" m)

let test_garden_root_self_passes () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "tree/garden-root" [ VStr "tester" ] with
    | VStr s ->
        Alcotest.(check bool) "garden-root self passes" true
          (starts_with ~prefix:"data." s)
    | v -> Alcotest.fail ("expected garden root, got: " ^ pp v))

let test_children_html_stranger_prefix_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      match call t "tree/children-html" [ VStr "data.note.u.hollis" ] with
    | v -> Alcotest.fail ("expected denial, got: " ^ pp v)
    | exception Interp_error (Prim_error (_, m, _)) ->
        Alcotest.(check bool) "children-html stranger prefix denied" true
          (starts_with ~prefix:"note prefix data.note.u.hollis is outside" m))
(* sharing-grants verify line 4, search half: a stranger's garden prefix is
   refused before any lookup, so search reveals nothing about what lives
   there (hit or miss alike). *)
let test_search_text_stranger_prefix_denied () =
  with_eio (fun () ->
      let t = make_session ~username:"tester" in
      List.iter
        (fun args ->
          match call t "tree/search-text" args with
          | v -> Alcotest.fail ("expected denial, got: " ^ pp v)
          | exception Interp_error (Prim_error (_, m, _)) ->
              Alcotest.(check bool) "search-text stranger prefix denied" true
                (starts_with ~prefix:"note prefix data.note.u.hollis is outside" m))
        [ [ VStr "data.note.u.hollis"; VStr "secret" ];
          [ VStr "data.note.u.hollis"; VStr "secret"; VInt 5L ] ])

let () =
  Alcotest.run "pricklypear-prim-gates"
    [
      ( "gates"
      , [ ("undo-anon-denied", `Quick, test_undo_anon_denied)
        ; ("undo-authed-reaches-store", `Quick, test_undo_authed_reaches_store)
        ; ("code-restore-anon-denied", `Quick, test_code_restore_anon_denied)
        ; ("code-restore-system-denied", `Quick, test_code_restore_system_denied)
        ; ( "code-restore-other-tenant-denied"
          , `Quick
          , test_code_restore_other_tenant_denied )
        ; ( "code-restore-own-tenant-passes"
          , `Quick
          , test_code_restore_own_tenant_passes )
          ; ( "code-restore-admin-system-passes"
            , `Quick
            , test_code_restore_admin_system_passes )
          ; ( "fork-other-tenant-parent-denied"
            , `Quick
            , test_fork_other_tenant_parent_denied )
          ; ( "fork-system-parent-own-child-passes"
            , `Quick
            , test_fork_system_parent_own_child_passes )
          ; ( "fork-other-tenant-child-denied"
            , `Quick
            , test_fork_other_tenant_child_denied )
          ; ( "merge-other-tenant-source-denied"
            , `Quick
            , test_merge_other_tenant_source_denied )
          ; ( "merge-system-source-own-target-passes"
            , `Quick
            , test_merge_system_source_own_target_passes )
          ; ( "merge-system-target-denied"
            , `Quick
            , test_merge_system_target_denied )
          ; ( "checkout-stale-admin-flag-denied"
            , `Quick
            , test_checkout_stale_admin_flag_denied )
          ; ( "set-password-anon-denied"
            , `Quick
            , test_set_password_anon_denied )
          ; ( "set-password-non-admin-denied"
            , `Quick
            , test_set_password_non_admin_denied )
          ; ( "deftype-anon-denied"
            , `Quick
            , test_deftype_anon_denied )
          ; ( "deftype-system-branch-denied"
            , `Quick
            , test_deftype_system_branch_denied )
          ; ( "deftype-own-garden-passes"
            , `Quick
            , test_deftype_own_garden_passes )
          ; ( "deftype-admin-system-passes"
            , `Quick
            , test_deftype_admin_system_passes )
          ; ( "code-history-stranger-denied"
            , `Quick
            , test_code_history_stranger_denied )
          ; ( "code-history-own-ref-passes-gate"
            , `Quick
            , test_code_history_own_ref_passes_gate )
          ; ( "diff-stranger-denied"
            , `Quick
            , test_diff_stranger_denied )
          ; ( "diff-own-pair-passes-gate"
            , `Quick
            , test_diff_own_pair_passes_gate )
          ; ( "garden-root-stranger-denied"
            , `Quick
            , test_garden_root_stranger_denied )
          ; ( "garden-root-self-passes"
            , `Quick
            , test_garden_root_self_passes )
          ; ( "children-html-stranger-prefix-denied"
            , `Quick
            , test_children_html_stranger_prefix_denied )
          ; ( "search-text-stranger-prefix-denied"
            , `Quick
            , test_search_text_stranger_prefix_denied )
          ; ( "migrate-type-delegated-denied"
            , `Quick
            , fun () ->
                with_eio (fun () ->
                    let t = make_session ~username:"admin" in
                    t.S.delegated <- true;
                    match call t "migrate-type" [ VStr "alice/dev"; VStr "item" ] with
                    | v -> Alcotest.fail ("expected delegated denial, got: " ^ pp v)
                    | exception Interp_error (Prim_error ("migrate-type", msg, "denied")) ->
                        Alcotest.(check string) "delegated denied"
                          "denied for delegated sessions" msg
                    | exception e ->
                        Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e)) )
          ; ( "migrate-type-non-admin-denied"
            , `Quick
            , fun () ->
                with_eio (fun () ->
                    let t = make_session ~username:"tester" in
                    match call t "migrate-type" [ VStr "tester/dev"; VStr "item" ] with
                    | v -> Alcotest.fail ("expected non-admin denial, got: " ^ pp v)
                    | exception Interp_error (Prim_error ("migrate-type", msg, "denied")) ->
                        Alcotest.(check string) "non-admin denied"
                          "requires admin" msg
                    | exception e ->
                        Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e)) )
          ; ( "migrate-type-unverified-admin-fails-closed"
            , `Quick
            , fun () ->
                with_eio (fun () ->
                    (* Even when t.manifest.username is "admin", without DB-verified
                       users.is_admin, migrate-type must fail closed (never trust
                       stale t.manifest.username). *)
                    let t = make_session ~username:"admin" in
                    match call t "migrate-type" [ VStr "alice/dev"; VStr "item" ] with
                    | v -> Alcotest.fail ("expected unverified admin denial, got: " ^ pp v)
                    | exception Interp_error (Prim_error ("migrate-type", msg, "denied")) ->
                        Alcotest.(check string) "unverified admin fails closed"
                          "requires admin" msg
                    | exception e ->
                        Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e)) )
          ; ( "migrate-type-system-reaches-lookup"
            , `Quick
            , fun () ->
                with_eio (fun () ->
                    let t = make_session ~username:"system" in
                    match call t "migrate-type" [ VStr "alice/dev"; VStr "item" ] with
                    | v -> Alcotest.fail ("no-DB lookup should fail not-found, got: " ^ pp v)
                    | exception Interp_error (Prim_error ("migrate-type", msg, "not-found")) ->
                        Alcotest.(check string) "system passes gate to branch lookup"
                          "no such source branch: alice/dev" msg
                    | exception e ->
                        Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e)) )
        ] )
    ]