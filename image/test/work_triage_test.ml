(** Offline no-DB Alcotest suite for borge/work-triage.borg.

    Loads the REAL libs/std + libs/triage/lib.pp into a Nopales interpreter
    (no DB, no Postgres), validates the package manifest and boot seed order,
    and exercises each of the chapter's four sections against its verify
    criteria with both positive and negative assertions:

      1. triage-pass: ONE consolidated lobby line listing every move, flag,
         link, and close with refs; planner output precedes every mutation
         (flags are never mutations, no card moves without a plan entry);
         newest data-history activity overrides stale created_at; PARKED/DONE
         cards are never placed or flagged; stream placement rule picks
         AUTO < KERNEL < FACES and defaults to the safer gated stream.
      2. issue-board-bridge: issue -> card tracks edge renders linked:<id>
         for its owner (both fixture edges and out-links JSON shape), a
         dangling to-path renders `unlinked` without erroring, closed/missing
         links are skipped, and a DONE card + tracks edge resolves the issue
         in the same pass.
      3. shared-ledger: exactly one ledger convention is live and the other
         is recorded as retired; card-row handles (id . fields) pairs (no
         assumed body.id) and tree/list node JSON (path-derived redashed id).
      4. unification-handoff: effective pipeline = list columns (stripping
         blanks) else global default; issue nodes referencing the pipeline
         render in board columns while off-pipeline items stay in the other
         bucket. *)

module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module Ast = Pricklypear_lisp.Ast

let main_id = "00000000-0000-0000-0000-000000000001"

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let contains ~needle hay =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let find_pp_root () =
  let rec go n dir =
    if n > 10 then failwith "work_triage_test: could not locate libs"
    else if Sys.file_exists (Filename.concat dir "libs/triage/lib.pp") then dir
    else
      let nested = Filename.concat dir "pp" in
      if Sys.file_exists (Filename.concat nested "libs/triage/lib.pp") then nested
      else go (n + 1) (Filename.dirname dir)
  in
  go 0 (Sys.getcwd ())

let resolve_rel (rel : string) : string =
  if Sys.file_exists rel then rel
  else if Sys.file_exists ("../../" ^ rel) then "../../" ^ rel
  else Filename.concat (find_pp_root ()) rel

let make_session ~username =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name:(username ^ "/personal")
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

let load_pp (t : S.t) (rel : string) : unit =
  let path = resolve_rel rel in
  let src = read_file path in
  match S.load_string t src with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "load %s failed: %s" path e

let eval_str (t : S.t) (src : string) : string =
  match S.eval_one t src with
  | Ast.VStr s -> s
  | v -> Pricklypear_lisp.Reader.pp_value v
  | exception Ast.Interp_error (Ast.User_error (m, _)) ->
      Alcotest.failf "eval %s failed: %s" src m

(* One booted session with std + triage loaded; fixtures defined in-session so
   the test exercises the SHIPPED lib.pp, not a copy of it. *)
let with_triage f =
  with_eio (fun () ->
      let t = make_session ~username:"alice" in
      t.S.ui_shell.suppress_refresh_on_define <- true;
      load_pp t "libs/std/lib.pp";
      load_pp t "libs/triage/lib.pp";
      (match
         S.load_string t
           {|
             (define fx-cards
               (list
                 (dict-set* "{}" (list "id" "c1" "state" "TODO" "kind" ""
                                       "created_at" "2026-09-01T00:00:00Z"))
                 (dict-set* "{}" (list "id" "c2" "state" "CODE" "kind" ""
                                       "created_at" "2026-09-02T00:00:00Z"))
                 (dict-set* "{}" (list "id" "c3" "state" "DONE" "kind" ""
                                       "created_at" "2026-09-01T00:00:00Z"))
                 (dict-set* "{}" (list "id" "c4" "state" "TODO" "kind" ""
                                       "created_at" "2026-09-01T00:00:00Z"))
                 (dict-set* "{}" (list "id" "c5" "state" "PARKED" "kind" ""
                                       "created_at" "2026-08-01T00:00:00Z"))
                 (dict-set* "{}" (list "id" "c6" "state" "CODE" "kind" ""
                                       "created_at" "2026-08-01T00:00:00Z"
                                       "history" "[{\"gen\":2,\"created_at\":\"2026-09-04T00:00:00Z\"}]"))))
             (define fx-cols (list "SPEC" "CODE" "DONE"))
             (define fx-issues
               (list
                 (dict-set* "{}" (list "id" "i1" "state" "CODE" "kind" "BUG"
                                       "created_at" "2026-09-03T00:00:00Z"))
                 (dict-set* "{}" (list "id" "i2" "state" "CODE" "kind" "SMELL"
                                       "created_at" "2026-09-03T00:00:00Z"))
                 (dict-set* "{}" (list "id" "i3" "state" "CODE" "kind" "CLEANUP"
                                       "created_at" "2026-09-03T00:00:00Z"))
                 (dict-set* "{}" (list "id" "i4" "state" "CODE" "kind" "issue"
                                       "created_at" "2026-09-03T00:00:00Z"
                                       "card_id" "c2"))
                 (dict-set* "{}" (list "id" "i5" "state" "DONE" "kind" "BUG"
                                       "created_at" "2026-09-03T00:00:00Z"
                                       "card_id" "c2"))
                 (dict-set* "{}" (list "id" "i6" "state" "CODE" "kind" "BUG"
                                       "created_at" "2026-09-03T00:00:00Z"
                                       "card_id" "missing"))))
             (define fx-edges
               (list
                 (triage/bridge-edge "i1" "c2")
                 (triage/bridge-edge "i2" "gone")
                 (triage/bridge-edge "i3" "c3")))
           |}
       with
      | Ok _ -> ()
      | Error e -> Alcotest.fail ("load triage fixture failed: " ^ e));
      f t)

(* ---- 0. manifest & boot seed order --------------------------------------- *)

let test_package_manifest () =
  let src = read_file (resolve_rel "libs/triage/lib.pp") in
  match Pricklypear_lisp.Package_manifest.parse_source src with
  | Error e -> Alcotest.failf "Package_manifest.parse_source failed: %s" e
  | Ok None -> Alcotest.fail "libs/triage/lib.pp missing (package triage ...)"
  | Ok (Some m) ->
      Alcotest.(check string) "package name" "triage" m.name;
      Alcotest.(check (list string)) "requires std/todo/notes/kanban"
        [ "std"; "todo"; "notes"; "kanban" ] m.requires;
      Alcotest.(check bool) "non-empty exports" true (List.length m.exports > 0);
      let pp_root = find_pp_root () in
      let libs = Filename.concat pp_root "libs" in
      let plugins = Filename.concat (Filename.dirname pp_root) "plugins" in
      let path =
        if Sys.file_exists plugins then libs ^ ":" ^ plugins else libs
      in
      Unix.putenv "PP_LIBS_DIR" libs;
      Unix.putenv "PP_LIBS_PATH" path;
      let candidates = Pricklypear_image_lib.Boot_seed.full_seed_packages () in
      let plan = Pricklypear_image_lib.Boot_seed.resolve_seed_order candidates in
      List.iter
        (fun pkg ->
           match List.assoc_opt pkg plan.failures with
           | Some msg -> Alcotest.failf "%s seed order failure: %s" pkg msg
           | None -> ())
        [ "triage"; "std"; "todo"; "notes"; "kanban" ];
      let idx name =
        let rec go i = function
          | [] -> Alcotest.failf "%s missing from seed order" name
          | x :: xs -> if x = name then i else go (i + 1) xs
        in
        go 0 plan.order
      in
      let ti = idx "triage" in
      List.iter
        (fun dep ->
           Alcotest.(check bool) (dep ^ " precedes triage") true (idx dep < ti))
        [ "std"; "todo"; "notes"; "kanban" ]

(* ---- 1. triage-pass ---------------------------------------------------- *)

let test_triage_pass t =
  (* the report is ONE line: every placement, flag, link and close, with refs *)
  let line =
    eval_str t
      "(triage/report-line (triage/plan fx-cards fx-cols fx-issues fx-edges \"2026-09-01\"))"
  in
  Alcotest.(check bool) "report is one lobby line" true
    (String.length (String.trim line) > 0 && not (contains ~needle:"\n" line));
  Alcotest.(check bool) "report lists c1 placement with ref" true
    (contains ~needle:"move c1 (TODO->SPEC)" line);
  Alcotest.(check bool) "report lists c4 placement with ref" true
    (contains ~needle:"move c4 (TODO->SPEC)" line);
  Alcotest.(check bool) "report lists the stuck card as a flag" true
    (contains ~needle:"flag c4 (stale)" line);
  Alcotest.(check bool) "report lists the link with refs" true
    (contains ~needle:"link i4 (to c2)" line);
  Alcotest.(check bool) "report lists the issue close with refs" true
    (contains ~needle:"close i3 (card c3 DONE)" line);
  Alcotest.(check bool) "report has no empty op artifact" false
    (contains ~needle:"()" line);
  (* negative: DONE (c3), PARKED (c5), and recently-active via data-history (c6)
     are NOT flagged as stale or moved *)
  Alcotest.(check bool) "DONE card c3 is not flagged" false
    (contains ~needle:"flag c3" line);
  Alcotest.(check bool) "PARKED card c5 is not flagged" false
    (contains ~needle:"flag c5" line);
  Alcotest.(check bool) "PARKED card c5 is not moved" false
    (contains ~needle:"move c5" line);
  Alcotest.(check bool) "data-history fresh card c6 is not flagged" false
    (contains ~needle:"flag c6" line);

  (* input order preserved in placements *)
  Alcotest.(check string) "placements preserve input order (c1,c4)" "c1,c4"
    (eval_str t
       "(triage/join \",\" (list/map (lambda (e) (dict-get e \"ref\")) (triage/plan-part (triage/plan fx-cards fx-cols fx-issues fx-edges \"2026-09-01\") \"placements\")))");

  (* the planner is PURE: placing/flagging wrote nothing, and flags are NEVER mutations *)
  Alcotest.(check string) "two placements (c1 and c4)" "2"
    (eval_str t
       "(count (triage/plan-part (triage/plan fx-cards fx-cols fx-issues fx-edges \"2026-09-01\") \"placements\"))");
  Alcotest.(check string) "two flags (c1 and c4)" "2"
    (eval_str t
       "(count (triage/plan-part (triage/plan fx-cards fx-cols fx-issues fx-edges \"2026-09-01\") \"flags\"))");
  Alcotest.(check string) "no flag is a mutation" "0"
    (eval_str t
       "(count (list/filter (lambda (e) (string-eq (as-str (dict-get e \"op\")) \"flag\")) (triage/mutations (triage/plan fx-cards fx-cols fx-issues fx-edges \"2026-09-01\"))))");
  Alcotest.(check string) "mutations == plan entries minus flags (2 moves + 1 link + 1 close)" "4"
    (eval_str t
       "(count (triage/mutations (triage/plan fx-cards fx-cols fx-issues fx-edges \"2026-09-01\")))");
  Alcotest.(check string) "c2 (CODE) is not placed" "0"
    (eval_str t
       "(count (list/filter (lambda (e) (string-eq (as-str (dict-get e \"ref\")) \"c2\")) (triage/plan-part (triage/plan fx-cards fx-cols fx-issues fx-edges \"2026-09-01\") \"placements\")))");

  (* triage/apply-with strictly follows plan mutations (no flag, no off-plan move) *)
  Alcotest.(check string) "apply-with executes move,link,close and never flags"
    "move:c1->SPEC,move:c4->SPEC,link:i4->c2,close:i3"
    (eval_str t
       "(triage/join \",\" (triage/apply-with (triage/plan fx-cards fx-cols fx-issues fx-edges \"2026-09-01\") (lambda (id col _e) (string-append \"move:\" id \"->\" col)) (lambda (f to _e) (string-append \"link:\" f \"->\" to)) (lambda (id _e) (string-append \"close:\" id))))");

  (* empty plan still yields the one-line summary *)
  Alcotest.(check string) "empty plan still yields summary line"
    "triage: nothing to do -- board placed, nothing stuck, no closed links"
    (eval_str t "(triage/report-line (triage/plan (list) fx-cols (list) (list) \"2026-09-05\"))");

  (* stream placement rule: AUTO < KERNEL < FACES *)
  Alcotest.(check string) "qualifying mechanical BUG lands in AUTO" "AUTO"
    (eval_str t
       "(triage/stream-for (dict-set* \"{}\" (list \"kind\" \"BUG\" \"machine_checkable\" \"true\" \"ui\" \"false\" \"migration\" \"false\")))");
  Alcotest.(check string) "UI BUG lands in FACES" "FACES"
    (eval_str t
       "(triage/stream-for (dict-set* \"{}\" (list \"kind\" \"BUG\" \"machine_checkable\" \"true\" \"ui\" \"true\")))");
  Alcotest.(check string) "migration/auth BUG lands in KERNEL" "KERNEL"
    (eval_str t
       "(triage/stream-for (dict-set* \"{}\" (list \"kind\" \"BUG\" \"machine_checkable\" \"true\" \"area\" \"auth\")))");
  Alcotest.(check string) "doubtful BUG (uncheckable) escalates to FACES, never AUTO" "FACES"
    (eval_str t
       "(triage/stream-for (dict-set* \"{}\" (list \"kind\" \"BUG\")))")

(* ---- 2. issue-board-bridge -------------------------------------------- *)

let test_issue_board_bridge t =
  Alcotest.(check string) "resolvable edge renders linked for its owner"
    "linked:c2"
    (eval_str t "(triage/bridge-ref (triage/bridge-edge \"i1\" \"c2\") fx-cards)");
  Alcotest.(check string) "dangling to-path renders unlinked, never errors"
    "unlinked"
    (eval_str t "(triage/bridge-ref (triage/bridge-edge \"i2\" \"gone\") fx-cards)");
  (* real out-links JSON shape (path + status, no from key) *)
  Alcotest.(check string) "out-links dangling edge renders unlinked"
    "unlinked"
    (eval_str t
       "(triage/bridge-ref (dict-set* \"{}\" (list \"path\" \"data.u.alice.todo-item.i2.lnk.1\" \"to\" \"data.u.alice.todo-item.c2\" \"kind\" \"tracks\" \"status\" \"dangling\")) fx-cards)");
  Alcotest.(check string) "out-links resolved edge extracts from-path and renders linked"
    "data.u.alice.todo-item.i1|linked:c2"
    (eval_str t
       "(let ((e (dict-set* \"{}\" (list \"path\" \"data.u.alice.todo-item.i1.lnk.1\" \"to\" \"c2\" \"kind\" \"tracks\" \"status\" \"resolved\")))) (string-append (triage/edge-from e) \"|\" (triage/bridge-ref e fx-cards)))");
  Alcotest.(check string) "existing tracks edge is detected" "1"
    (eval_str t "(if (triage/linked? fx-edges \"i1\") \"1\" \"0\")");
  Alcotest.(check string) "existing out-links tracks edge matches issue path and id" "1"
    (eval_str t
       "(if (triage/linked? (list (dict-set* \"{}\" (list \"path\" \"data.u.alice.todo-item.i4.lnk.1\" \"to\" \"c2\" \"kind\" \"tracks\"))) (dict-set* \"{}\" (list \"id\" \"i4\" \"path\" \"data.u.alice.todo-item.i4\"))) \"1\" \"0\")");
  Alcotest.(check string) "missing tracks edge is detected" "0"
    (eval_str t "(if (triage/linked? fx-edges \"i4\") \"1\" \"0\")");
  (* card DONE + tracks edge -> issue resolved in the same pass *)
  Alcotest.(check string) "DONE card closes its linked issue" "1"
    (eval_str t "(count (triage/close-entries fx-edges fx-cards fx-issues))");
  Alcotest.(check string) "the close names i3" "i3"
    (eval_str t
       "(as-str (dict-get (car (triage/close-entries fx-edges fx-cards fx-issues)) \"ref\"))");
  (* out-links shape edge without explicit from still closes matching path-bearing issue *)
  Alcotest.(check string) "out-links edge closes path-bearing issue" "i3"
    (eval_str t
       "(as-str (dict-get (car (triage/close-entries (list (dict-set* \"{}\" (list \"path\" \"data.u.alice.todo-item.i3.lnk.9\" \"to\" \"c3\" \"kind\" \"tracks\" \"status\" \"resolved\"))) fx-cards (list (dict-set* \"{}\" (list \"id\" \"i3\" \"path\" \"data.u.alice.todo-item.i3\" \"state\" \"CODE\"))))) \"ref\"))");
  (* open issue i4 with live card c2 gets link; closed i5 and missing-card i6 do NOT *)
  Alcotest.(check string) "only open unbridged issue with live card gets link" "i4"
    (eval_str t
       "(triage/join \",\" (list/map (lambda (e) (dict-get e \"ref\")) (triage/link-entries fx-edges fx-cards fx-issues)))")

(* ---- 3. shared-ledger -------------------------------------------------- *)

let test_shared_ledger t =
  Alcotest.(check string) "exactly one live ledger convention" "1"
    (eval_str t "(count (triage/ledger-live))");
  Alcotest.(check string) "the retired convention is recorded" "1"
    (eval_str t "(count (triage/ledger-retired))");
  Alcotest.(check string) "ledger census is consistent" "1"
    (eval_str t "(if (triage/ledger-ok?) \"1\" \"0\")");
  let line = eval_str t "(triage/ledger-line)" in
  Alcotest.(check bool) "census names the live convention" true
    (contains ~needle:"board-issue-cards=live" line);
  Alcotest.(check bool) "census names the retired convention" true
    (contains ~needle:"notes/issues-archive=retired" line);

  (* card-row normalization against real PP shapes: (id . fields) pair without body.id,
     and tree/list node JSON whose logical id comes from redashed path tail, NOT node PK id *)
  Alcotest.(check string) "pair row keeps car id even when fields lack id"
    "card-abc|CODE|BUG"
    (eval_str t
       "(let ((r (triage/card-row (cons \"card-abc\" (dict-set* \"{}\" (list \"state\" \"CODE\" \"kind\" \"BUG\")))))) (string-append (dict-get r \"id\") \"|\" (dict-get r \"state\") \"|\" (dict-get r \"kind\")))");
  Alcotest.(check string) "tree/list node derives redashed path id, not node PK id"
    "11111111-2222-3333-4444-555555555555|SPEC|2026-09-01T00:00:00Z"
    (eval_str t
       "(let ((r (triage/card-row (dict-set* \"{}\" (list \"id\" \"wrong-pk-id\" \"path\" \"data.s.board.todo-item.11111111222233334444555555555555\" \"created_at\" \"2026-09-01T00:00:00Z\" \"body\" (dict-set* \"{}\" (list \"state\" \"SPEC\" \"kind\" \"\"))))))) (string-append (dict-get r \"id\") \"|\" (dict-get r \"state\") \"|\" (dict-get r \"created_at\")))")

(* ---- 4. unification-handoff ------------------------------------------- *)

let test_unification_handoff t =
  (* one source: the effective pipeline is the list's columns (ignoring "" and "TODO"), else global default *)
  Alcotest.(check string) "list columns win (and strip empty and TODO intake slots)" "SPEC,CODE,DONE"
    (eval_str t "(triage/join \",\" (triage/pipeline (list \"\" \"TODO\" \"SPEC\" \"CODE\" \"DONE\")))");
  Alcotest.(check string) "TODO-only list falls back to global default pipeline" "SPEC"
    (eval_str t "(car (triage/pipeline (list \"\" \"TODO\")))");
  Alcotest.(check string) "global default when the list has no columns" "7"
    (eval_str t "(count (triage/pipeline (list)))");
  Alcotest.(check string) "default pipeline head is SPEC" "SPEC"
    (eval_str t "(car (triage/pipeline (list)))");
  (* issue nodes referencing the work-triage pipeline render alongside cards *)
  Alcotest.(check string) "issue nodes render in pipeline column CODE"
    "i1,i2,i3,i4,i6,c2,c6"
    (eval_str t
       "(triage/join \",\" (triage/column-ids (triage/board fx-cols (append fx-issues fx-cards)) \"CODE\"))");
  Alcotest.(check string) "off-pipeline items go to the other bucket" "c1,c4,c5"
    (eval_str t
       "(triage/join \",\" (triage/off-pipeline fx-cols (append fx-issues fx-cards)))");
  Alcotest.(check string) "board has one row per non-empty column" "2"
    (eval_str t "(count (triage/board fx-cols (append fx-issues fx-cards)))")

(* ---- 5. end-to-end live pass-plan ------------------------------------- *)

let test_live_pass_plan () =
      let t = make_session ~username:"alice" in
      t.S.ui_shell.suppress_refresh_on_define <- true;
      load_pp t "libs/std/lib.pp";
      load_pp t "libs/triage/lib.pp";
      (match
         S.load_string t
           {|
             (define todo/state/columns-for-list
               (lambda (lid)
                 (if (string-eq lid "list-1")
                   (list "" "TODO" "SPEC" "CODE" "DONE" "PARKED")
                   (list "" "TODO" "SPEC" "DONE"))))
             (define todo/item/all
               (lambda ()
                 (list
                   (cons "c-todo"
                     (dict-set* "{}" (list "list_id" "list-1" "title" "New intake"
                                           "state" "TODO" "kind" ""
                                           "created_at" "2026-09-04T00:00:00Z")))
                   (cons "c-done"
                     (dict-set* "{}" (list "list_id" "list-1" "title" "Shipped work"
                                           "state" "DONE" "kind" ""
                                           "created_at" "2026-09-01T00:00:00Z")))
                   (cons "c-other"
                     (dict-set* "{}" (list "list_id" "list-other" "title" "Other list card"
                                           "state" "TODO" "kind" ""
                                           "created_at" "2026-09-04T00:00:00Z"))))))
             (define notes/issues/cards
               (lambda ()
                 (list
                   (cons "i-linked-done"
                     (dict-set* "{}" (list "list_id" "list-1" "title" "Fix shipped"
                                           "state" "CODE" "kind" "BUG"
                                           "created_at" "2026-09-03T00:00:00Z")))
                   (cons "i-unlinked"
                     (dict-set* "{}" (list "list_id" "list-1" "title" "Track intake"
                                           "state" "CODE" "kind" "SMELL"
                                           "card_id" "c-todo"
                                           "created_at" "2026-09-03T00:00:00Z"))))))
             (define triage/out-links
               (lambda (path)
                 (if (string-eq path (node-path (quote todo-item) "i-linked-done"))
                   (list
                     (dict-set* "{}"
                       (list "path" (string-append path ".lnk.1")
                             "to" "data.u.alice.todo-item.c-done"
                             "kind" "tracks"
                             "status" "resolved")))
                   (list))))
           |}
       with
      | Ok _ -> ()
      | Error e -> Alcotest.fail ("load live pass-plan mocks failed: " ^ e));
      let plan_report =
        eval_str t "(triage/report-line (triage/pass-plan \"list-1\" \"2026-09-01\"))"
      in
      Alcotest.(check bool) "pass-plan places TODO card c-todo into SPEC" true
        (contains ~needle:"move c-todo (TODO->SPEC)" plan_report);
      Alcotest.(check bool) "pass-plan scopes out card c-other from another list" false
        (contains ~needle:"c-other" plan_report);
      Alcotest.(check bool) "pass-plan does not place or flag DONE card c-done" false
        (contains ~needle:"move c-done" plan_report || contains ~needle:"flag c-done" plan_report);
      Alcotest.(check bool) "pass-plan closes issue linked to DONE card in same pass" true
        (contains ~needle:"close i-linked-done (card c-done DONE)" plan_report);
      Alcotest.(check bool) "pass-plan links open unbridged issue to c-todo" true
        (contains ~needle:"link i-unlinked (to c-todo)" plan_report);
      Alcotest.(check string) "live pass-plan mutations are move + link + close"
        "move:c-todo->SPEC,link:i-unlinked->c-todo,close:i-linked-done"
        (eval_str t
           "(triage/join \",\" (triage/apply-with (triage/pass-plan \"list-1\" \"2026-09-01\") (lambda (id col _e) (string-append \"move:\" id \"->\" col)) (lambda (f to _e) (string-append \"link:\" f \"->\" to)) (lambda (id _e) (string-append \"close:\" id))))")

let () =
  with_triage (fun t ->
      Alcotest.run "work-triage"
        [
          ( "package-manifest",
            [ Alcotest.test_case "manifest parses and boot seed orders triage" `Quick
                test_package_manifest ] );
          ( "triage-pass",
            [ Alcotest.test_case "plan, report line, history staleness, stream rule, flags-not-mutations" `Quick
                (fun () -> test_triage_pass t) ] );
          ( "issue-board-bridge",
            [ Alcotest.test_case "linked / unlinked / out-links / close-in-same-pass" `Quick
                (fun () -> test_issue_board_bridge t) ] );
          ( "shared-ledger",
            [ Alcotest.test_case "one live convention, one retired, real Crud row shapes" `Quick
                (fun () -> test_shared_ledger t) ] );
          ( "unification-handoff",
            [ Alcotest.test_case "effective pipeline + issue nodes on the board"
                `Quick (fun () -> test_unification_handoff t) ] );
          ( "live-pass-plan",
            [ Alcotest.test_case "end-to-end pass-plan places TODO->SPEC and closes DONE-linked issue"
                `Quick test_live_pass_plan ] );
        ])
