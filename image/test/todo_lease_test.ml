(** borge/workstreams.borg § claim-brief-protocol — the claim LEASE, DB-backed.

    The claim is the assignee field and the lease is lease_until beside it.
    These tests pin the contract the factory's shared lease depends on:

      1. one holder wins a claim; a second holder is refused and told who
         holds it;
      2. the owner can renew; another holder's heartbeat never takes it;
      3. an EXPIRED lease is claimable by anyone, and the reader says so;
      4. release is the holder's alone; after it the card is claimable again;
      5. two connections racing the same unleased card yield exactly one
         winner (the tree/put-if CAS, through the interpreter);
      6. (tree/put-if …) itself answers ok/conflict through the interpreter.

    Needs Postgres (scripts/dev.sh). Fails (UNVERIFIED) when unreachable. *)

module S = Pricklypear_image_lib.Store
module Session = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module Db = Pricklypear_image_lib.Store_db
module Crud = Pricklypear_image_lib.Crud
open Pricklypear_lisp.Ast

let main_id = "00000000-0000-0000-0000-000000000001"

let uniq p =
  Printf.sprintf "lease_%s_%d_%d" p (Unix.getpid ()) (Random.int 1_000_000_000)

let point_pp_libs_dir () : unit =
  let rec up n dir =
    if n > 10 then failwith "todo_lease_test: libs/ not found"
    else
      let p = Filename.concat dir "libs/todo/lib.pp" in
      if Sys.file_exists p then
        Unix.putenv "PP_LIBS_DIR" (Filename.concat dir "libs")
      else up (n + 1) (Filename.dirname dir)
  in
  up 0 (Sys.getcwd ())

(* todo/ensure-space is best-effort for a NON-admin: the space and its type
   admissions are owner/admin work, so a session that lacks them silently
   routes cards to its garden and a second connection answers "missing". The
   suite establishes both as kernel admin, so it does not depend on whatever an
   earlier session happened to leave in the shared dev DB. *)
let ensure_open_space store =
  (try ignore (Crud.space_create store ~caller:"tester" ~name:"todo" ())
   with _ -> ());
  List.iter
    (fun type_name ->
      try
        ignore
          (Crud.space_admit store ~caller:"tester" ~kernel_admin:true
             ~space:"todo" ~type_name)
      with _ -> ())
    [ "todo-list"; "todo-item"; "todo-comment"; "todo-event"; "todo-dep" ]

let with_store f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx (fun () ->
      let cfg = S.config_from_env () in
      let store = S.make ~cfg ~branch_id:main_id () in
      S.connect store;
      match S.conn_of store with
      | None -> Alcotest.fail "UNVERIFIED: no postgres (set PP_DB_* / run scripts/dev.sh)"
      | Some _ ->
          ensure_open_space store;
          f env store)

let with_two_stores f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx (fun () ->
      let cfg = S.config_from_env () in
      let a = S.make ~cfg ~branch_id:main_id () in
      let b = S.make ~cfg ~branch_id:main_id () in
      S.connect a;
      S.connect b;
      match (S.conn_of a, S.conn_of b) with
      | Some _, Some _ ->
          ensure_open_space a;
          ensure_open_space b;
          f env a b
      | _ -> Alcotest.fail "UNVERIFIED: no postgres (set PP_DB_* / run scripts/dev.sh)")

let make_session store ~username : Session.t =
  let manifest =
    M.make ~user_id:username ~username ~branch_id:main_id
      ~branch_name:"system/main" ~boot_mode:M.Boot_on_connect
      ~image_version:"test" ()
  in
  Session.make ~manifest ~store ()

let scratch_branch store ~owner : string =
  let name = uniq "scratch" in
  match S.fork_branch store ~parent_id:main_id ~owner ~child_name:name with
  | Some id -> id
  | None -> Alcotest.fail "fork_branch failed"

let drop_branch store ~branch_id =
  match S.conn_of store with
  | None -> ()
  | Some conn ->
      List.iter
        (fun sql ->
          try ignore (Db.exec conn ~params:[ Pgx.Value.of_string branch_id ] sql)
          with _ -> ())
        [ "DELETE FROM view_bindings WHERE branch_id = $1";
          "DELETE FROM type_defs WHERE branch_id = $1";
          "DELETE FROM function_defs WHERE branch_id = $1";
          "DELETE FROM branches WHERE id = $1" ]

(* The dev DB is shared: every card this test creates carries a title unique
   to the run and is deleted by that title, so a repeated run does not pile
   cards into the board the other suites read. *)
(* A datum/folder path is branch-free, so drop_branch cannot remove such a
   row; the put-if probe deletes itself by exact path. *)
let drop_path store ~path =
  match S.conn_of store with
  | None -> ()
  | Some conn ->
      (try
         ignore
           (Db.exec conn
              ~params:[ Pgx.Value.of_string path ]
              "DELETE FROM tree_nodes WHERE path = $1::ltree")
       with _ -> ())

let drop_card store ~title =
  match S.conn_of store with
  | None -> ()
  | Some conn ->
      (try
         ignore
           (Db.exec conn
              ~params:[ Pgx.Value.of_string title ]
              "DELETE FROM tree_nodes WHERE payload->'body'->>'title' = $1")
       with _ -> ())

let make_session_on store ~username ~branch_id : Session.t =
  let manifest =
    M.make ~user_id:username ~username ~branch_id ~branch_name:"scratch"
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let t = Session.make ~manifest ~store () in
  Session.rehydrate t;
  t

let load_todo t =
  match Session.load_library t "todo" with
  | Ok msg ->
      Printf.printf "[test] todo load: %s\n%!" msg;
      if String.length msg >= 14 && String.sub msg 0 14 = "load-library: " then
        Alcotest.fail ("todo partial load: " ^ msg)
  | Error e -> Alcotest.fail ("todo load: " ^ e)

(* Every eval runs under a request context built from the session's own
   manifest, so whoami/author are this identity and the RLS floor admits the
   rows this session writes. Without it a direct eval_string_rim writes an
   anonymous row that tree/get then hides. *)
let eval_v (t : Session.t) (src : string) : value =
  let ctx =
    Pricklypear_image_lib.Request_context.make ~manifest:t.manifest
      ~env:t.eval_state.env ~is_admin:false
      ~routes:(Pricklypear_image_lib.Request_context.copy_routes t.routes)
      ~source_ip:None
  in
  Pricklypear_image_lib.Request_context.with_current ctx (fun () ->
      try Session.eval_string_rim t src with
      | Pricklypear_lisp.Ast.Interp_error e ->
          Alcotest.fail
            (Printf.sprintf "%s: %s" src
               (Pricklypear_lisp.Ast.pp_interp_error e)))

let eval_str (t : Session.t) (src : string) : string =
  match eval_v t src with
  | VStr s -> s
  | v ->
      Alcotest.fail
        (Printf.sprintf "%s: expected VStr, got %s" src
           (Pricklypear_lisp.Reader.pp_value v))

let eval_bool (t : Session.t) (src : string) : bool =
  match eval_v t src with
  | VBool b -> b
  | v ->
      Alcotest.fail
        (Printf.sprintf "%s: expected VBool, got %s" src
           (Pricklypear_lisp.Reader.pp_value v))

(* One claim call is ONE write: bind its answer once and assert on the
   binding, or every field read would claim again (and the second answer is
   "renewed", not "claimed"). dict-get hands JSON booleans back as text. *)
let bind t name call = ignore (eval_v t (Printf.sprintf "(define %s %s)" name call))

let field t name key =
  eval_str t (Printf.sprintf "(as-str (dict-get %s %S))" name key)

let claimed t name = field t name "claimed" = "true"

let claim_call id holder ttl =
  Printf.sprintf "(todo/item/claim %S %S %d)" id holder ttl

let card t label =
  let title = Printf.sprintf "lease %s %d" label (Random.int 1_000_000_000) in
  let id = eval_str t (Printf.sprintf "(todo/item/add \"\" %S)" title) in
  (id, title)

(* ---- the sequential contract ---- *)

let test_one_holder_wins () =
  with_store (fun _env store ->
      Db.with_pp_user "tester" (fun () ->
      point_pp_libs_dir ();
      let branch = scratch_branch store ~owner:"tester" in
      let t = make_session_on store ~username:"tester" ~branch_id:branch in
      load_todo t;
      let id, title = card t "one" in
      Fun.protect
        ~finally:(fun () ->
          drop_card store ~title;
          drop_branch store ~branch_id:branch)
        (fun () ->
      bind t "lease-a" (claim_call id "executor:chereb:code:1" 600);
      Alcotest.(check bool) "first claim wins" true (claimed t "lease-a");
      Alcotest.(check string) "reason is claimed" "claimed"
        (field t "lease-a" "reason");
      Alcotest.(check string) "holder is the claimant" "executor:chereb:code:1"
        (field t "lease-a" "holder");
      Alcotest.(check bool) "the lease runs into the future" true
        (eval_bool t
           (Printf.sprintf "(todo/lease/live? (todo/item/get %S) (now))" id));
      bind t "lease-b" (claim_call id "executor:town:code:2" 600);
      Alcotest.(check bool) "second claim is refused" false (claimed t "lease-b");
      Alcotest.(check string) "reason is held" "held" (field t "lease-b" "reason");
      Alcotest.(check string) "the refusal names the holder"
        "executor:chereb:code:1" (field t "lease-b" "holder");
      (* the owner's own re-claim renews, it does not conflict *)
      bind t "lease-again" (claim_call id "executor:chereb:code:1" 600);
      Alcotest.(check bool) "owner re-claim succeeds" true (claimed t "lease-again");
      Alcotest.(check string) "and reports renewed" "renewed"
        (field t "lease-again" "reason");
        ())))

let test_heartbeat_never_takes () =
  with_store (fun _env store ->
      Db.with_pp_user "tester" (fun () ->
      point_pp_libs_dir ();
      let branch = scratch_branch store ~owner:"tester" in
      let t = make_session_on store ~username:"tester" ~branch_id:branch in
      load_todo t;
      let id, title = card t "heartbeat" in
      Fun.protect
        ~finally:(fun () ->
          drop_card store ~title;
          drop_branch store ~branch_id:branch)
        (fun () ->
      ignore (eval_v t (claim_call id "executor:chereb:code:1" 600));
      bind t "beat-other"
        (Printf.sprintf "(todo/item/heartbeat %S %S 600)" id "executor:town:code:2");
      (* A live other lease is "held"; "not-holder" is for an expired one. *)
      Alcotest.(check string) "another holder's heartbeat is refused"
        "held" (field t "beat-other" "reason");
      Alcotest.(check bool) "and it did not claim" false
        (claimed t "beat-other");
      bind t "beat-own"
        (Printf.sprintf "(todo/item/heartbeat %S %S 600)" id "executor:chereb:code:1");
      Alcotest.(check string) "the owner's heartbeat renews" "renewed"
        (field t "beat-own" "reason");
      (* An empty holder is not a claim, for heartbeat and release too: an
         assignee "" with a live lease_until reads as unleased but still
         leased. lease/write refuses it once, before any write. *)
      Alcotest.(check string) "an empty holder is refused" "raised"
        (eval_str t
           (Printf.sprintf
              "(guard (lambda (e) \"raised\") \
                  (as-str (dict-get (todo/item/heartbeat %S \"\" 600) \
                             \"reason\")))" id));
      Alcotest.(check string) "and the lease still belongs to its holder"
        "executor:chereb:code:1"
        (eval_str t
           (Printf.sprintf "(as-str (dict-get (todo/item/lease %S) \"holder\"))" id));
        ())))

let test_expired_lease_is_claimable () =
  with_store (fun _env store ->
      Db.with_pp_user "tester" (fun () ->
      point_pp_libs_dir ();
      let branch = scratch_branch store ~owner:"tester" in
      let t = make_session_on store ~username:"tester" ~branch_id:branch in
      load_todo t;
      let id, title = card t "expiry" in
      Fun.protect
        ~finally:(fun () ->
          drop_card store ~title;
          drop_branch store ~branch_id:branch)
        (fun () ->
      ignore (eval_v t (claim_call id "executor:chereb:code:1" 600));
      (* Age the lease deterministically instead of sleeping. *)
      ignore (eval_v t
                (Printf.sprintf "(todo/tree/set-field \"todo-item\" %S \
                                 \"lease_until\" \"1\")" id));
      Alcotest.(check string) "the reader says the lease is not live" "false"
        (eval_str t (Printf.sprintf
                       "(as-str (dict-get (todo/item/lease %S) \"live\"))" id));
      bind t "takeover" (claim_call id "executor:town:code:2" 600);
      Alcotest.(check bool) "an expired lease is claimable" true
        (claimed t "takeover");
      Alcotest.(check string) "and the new holder owns it"
        "executor:town:code:2" (field t "takeover" "holder");
        ())))

let test_release_is_the_holders () =
  with_store (fun _env store ->
      Db.with_pp_user "tester" (fun () ->
      point_pp_libs_dir ();
      let branch = scratch_branch store ~owner:"tester" in
      let t = make_session_on store ~username:"tester" ~branch_id:branch in
      load_todo t;
      let id, title = card t "release" in
      Fun.protect
        ~finally:(fun () ->
          drop_card store ~title;
          drop_branch store ~branch_id:branch)
        (fun () ->
      ignore (eval_v t (claim_call id "executor:chereb:code:1" 600));
      bind t "stolen"
        (Printf.sprintf "(todo/item/release %S %S)" id "executor:town:code:2");
      Alcotest.(check string) "a stranger cannot release" "held"
        (field t "stolen" "reason");
      Alcotest.(check string) "the lease still stands" "true"
        (eval_str t (Printf.sprintf
                       "(as-str (dict-get (todo/item/lease %S) \"live\"))" id));
      bind t "released"
        (Printf.sprintf "(todo/item/release %S %S)" id "executor:chereb:code:1");
      Alcotest.(check string) "the holder releases" "released"
        (field t "released" "reason");
      Alcotest.(check string) "and the assignee is cleared" ""
        (eval_str t (Printf.sprintf "(as-str (dict-get (todo/item/get %S) \
                                      \"assignee\"))" id));
      bind t "next" (claim_call id "executor:town:code:2" 600);
      Alcotest.(check bool) "the card is claimable again" true
        (claimed t "next");
        ())))

let test_put_if_through_the_interpreter () =
  with_store (fun _env store ->
      Db.with_pp_user "tester" (fun () ->
      point_pp_libs_dir ();
      let branch = scratch_branch store ~owner:"tester" in
      let t = make_session_on store ~username:"tester" ~branch_id:branch in
      load_todo t;
      let path =
        Printf.sprintf "claims.u.tester.putif%d" (Random.int 1_000_000)
      in
      let body = "{\"probe\":\"first\"}" in      Fun.protect
        ~finally:(fun () ->
          drop_path store ~path;
          drop_branch store ~branch_id:branch)
        (fun () ->
      bind t "putif-first"
        (Printf.sprintf
           "(tree/put-if %S \"\" (json-parse %S) \"folder\" \"probe\")" path body);
      Alcotest.(check string) "the interpreter reaches tree/put-if" "ok"
        (field t "putif-first" "status");
      let hash = field t "putif-first" "hash" in
      bind t "putif-second"
        (Printf.sprintf
           "(tree/put-if %S \"\" (json-parse %S) \"folder\" \"probe\")" path body);
      Alcotest.(check string) "a second create-only conflicts" "conflict"
        (field t "putif-second" "status");
      Alcotest.(check string) "and reports the current hash" hash
        (field t "putif-second" "hash");
        ())))

(* ---- two connections racing the same card ---- *)

let test_two_connections_one_winner () =
  with_two_stores (fun env a b ->
      point_pp_libs_dir ();
      let branch = scratch_branch a ~owner:"tester" in
      let ta = make_session_on a ~username:"tester" ~branch_id:branch in
      (* Same actor on the second connection: a card leases between sessions
         that can READ it. A different actor that the open space does not
         admit answers reason "missing" — the space's visibility rule, not a
         lease outcome (pp/borge/workstreams.borg says so). A todo lane shares
         one actor, and factory/NODES.md keeps the lane on one node. *)
      let tb = make_session_on b ~username:"tester" ~branch_id:branch in
      load_todo ta;
      load_todo tb;
      let id, title = card ta "race" in      Fun.protect
        ~finally:(fun () ->
          drop_card a ~title;
          drop_branch a ~branch_id:branch)
        (fun () ->
      let ready, ready_u = Eio.Promise.create () in
      let knock, knock_u = Eio.Promise.create () in
      let claimed_a = ref false and claimed_b = ref false in
      let reply_a = ref "" and reply_b = ref "" in
      let reason_a = ref "" and reason_b = ref "" in
      let go t holder claimed_ref reply reason announce wait =
        Pricklypear_image_lib.Store_db.with_pp_user "tester" (fun () ->
            announce ();
            Eio.Promise.await wait;
            (* ONE claim per fiber: bind its answer, then read it. *)
            bind t "race-reply"
              (Printf.sprintf "(todo/item/claim %S %S 600)" id holder);
            bind t "race-holder" "(dict-get race-reply \"holder\")";
            bind t "race-reason" "(dict-get race-reply \"reason\")";
            reply := eval_str t "(as-str race-holder)";
            reason := eval_str t "(as-str race-reason)";
            claimed_ref := field t "race-reply" "claimed" = "true";
            !claimed_ref)
      in
      Eio.Fiber.both
        (fun () ->
          ignore
            (go ta "executor:chereb:code:1" claimed_a reply_a reason_a
               (fun () -> Eio.Promise.resolve ready_u ()) knock))
        (fun () ->
          ignore
            (go tb "executor:town:code:2" claimed_b reply_b reason_b
               (fun () -> Eio.Promise.resolve knock_u ()) ready));
      let winner_holder = if !claimed_a then !reply_a else !reply_b in
      let loser_holder = if !claimed_a then !reply_b else !reply_a in
      let loser_reason = if !claimed_a then !reason_b else !reason_a in
      Alcotest.(check bool) "the winner names itself" true
        (String.length winner_holder > 0);
      (* A loser that lost the CAS retries and re-enters as "held", naming the
         winner; a loser that spent the retry budget answers "conflict", whose
         holder is its own last read and may be stale or empty. *)
      if loser_reason <> "held" && loser_reason <> "conflict" then
        Alcotest.failf "loser reason %S (winner %S, loser holder %S)"
          loser_reason winner_holder loser_holder;
      if loser_reason = "held" then
        Alcotest.(check string) "a held loser names the winner" winner_holder
          loser_holder;
      Alcotest.(check int) "exactly one claimant wins" 1
        (List.length (List.filter (fun b -> b) [ !claimed_a; !claimed_b ]));
      let holder =
        eval_str ta
          (Printf.sprintf "(as-str (dict-get (todo/item/lease %S) \"holder\"))" id)
      in
      let expect =
        if !claimed_a then "executor:chereb:code:1" else "executor:town:code:2"
      in
      Alcotest.(check string) "the recorded holder is the winner" expect holder;
      Alcotest.(check string) "the recorded lease is live" "true"
        (eval_str ta
           (Printf.sprintf "(as-str (dict-get (todo/item/lease %S) \"live\"))" id));
      ignore env;
      ()))

let () =
  Random.self_init ();
  point_pp_libs_dir ();
  Alcotest.run "todo_lease"
    [ ( "claim-lease",
        [ Alcotest.test_case "one holder wins a claim" `Quick
            test_one_holder_wins;
          Alcotest.test_case "heartbeat never takes" `Quick
            test_heartbeat_never_takes;
          Alcotest.test_case "an expired lease is claimable" `Quick
            test_expired_lease_is_claimable;
          Alcotest.test_case "release is the holder's" `Quick
            test_release_is_the_holders;
          Alcotest.test_case "tree/put-if through the interpreter" `Quick
            test_put_if_through_the_interpreter;
          Alcotest.test_case "two connections, one winner" `Slow
            test_two_connections_one_winner;
        ] )
    ]
