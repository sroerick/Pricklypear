(** Bumpers end-to-end session tests (no DB): covers
    borge/bumpers.borg#discovery-surfaces and #notice-budget against a real
    Session.make + Session.eval_one pipeline. *)

module S = Pricklypear_image_lib.Session
module St = Pricklypear_image_lib.Store
module M = Pricklypear_common.Manifest
module E = Pricklypear_lisp.Effect
module Ast = Pricklypear_lisp.Ast
module WC = Wire_codec

let main_id = "00000000-0000-0000-0000-000000000001"

let make_session () =
  let manifest =
    M.make ~user_id:"anonymous" ~username:"anonymous" ~branch_id:main_id
      ~branch_name:"system/main" ~boot_mode:M.Boot_on_connect
      ~image_version:"test" ()
  in
  let store =
    St.make ~cfg:(St.config_from_env ()) ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  n = 0 || go 0

(* ---- discovery-surfaces: (help), (describe), (docs-missing), hints ---- *)

let test_help_orientation_loop () =
  let s = make_session () in
  (* (help) renders start-here from Special_forms.catalog + discovery prims *)
  (match S.eval_one s "(help)" with
   | Ast.VStr text ->
       List.iter
         (fun (e : Pricklypear_lisp.Special_forms.entry) ->
           Alcotest.(check bool) ("help mentions " ^ e.name) true
             (contains ~sub:e.name text))
         Pricklypear_lisp.Special_forms.catalog;
       Alcotest.(check bool) "mentions describe" true (contains ~sub:"(describe" text);
       Alcotest.(check bool) "mentions docs-missing" true (contains ~sub:"(docs-missing" text);
       Alcotest.(check bool) "mentions quiet!" true (contains ~sub:"(quiet!" text)
   | v -> Alcotest.failf "expected VStr from (help), got %s" (Pricklypear_lisp.Reader.pp_value v));
  (* (help "define") and (help 'if) *)
  (match S.eval_one s "(help \"define\")" with
   | Ast.VStr card ->
       Alcotest.(check bool) "define card" true (contains ~sub:"special form" card)
   | _ -> Alcotest.fail "expected VStr from (help \"define\")");
  (match S.eval_one s "(help 'if)" with
   | Ast.VStr card ->
       Alcotest.(check bool) "if card" true (contains ~sub:"(if test then else)" card)
   | _ -> Alcotest.fail "expected VStr from (help 'if)");
  (* (help "docs-missing") returns prim card with effect badge *)
  (match S.eval_one s "(help \"docs-missing\")" with
   | Ast.VStr card ->
       Alcotest.(check bool) "docs-missing badge" true (contains ~sub:"[db-read]" card)
   | _ -> Alcotest.fail "expected VStr from (help \"docs-missing\")");
  (* Complete orientation loop: (help) -> (describe "help") -> (docs-missing) *)
  (match S.eval_one s "(describe \"help\")" with
   | Ast.VStr text ->
       Alcotest.(check bool) "describe help mentions pure" true (contains ~sub:"[pure]" text)
   | _ -> Alcotest.fail "expected VStr from (describe \"help\")");
  (match S.eval_one s "(function-doc \"help\")" with
   | Ast.VStr doc ->
       Alcotest.(check bool) "function-doc help non-empty" true (String.length doc > 0)
   | _ -> Alcotest.fail "expected VStr from (function-doc \"help\")");
  (match S.eval_one s "(docs-missing)" with
   | Ast.VList _ -> ()
   | _ -> Alcotest.fail "expected VList from (docs-missing)");
  (match S.eval_one s "(docs-missing \"todo\")" with
   | Ast.VList _ -> ()
   | _ -> Alcotest.fail "expected VList from (docs-missing \"todo\")")

let test_bad_args_error_hints () =
  let s = make_session () in
  let check_hint expr expected_hint =
    match S.eval_one s expr with
    | _ -> Alcotest.failf "expected bad-args error for %s" expr
    | exception exn ->
        Alcotest.(check (option string)) ("hint for " ^ expr)
          (Some expected_hint) (WC.error_hint exn)
  in
  check_hint "(help 1 2)" "(function-doc \"help\")";
  check_hint "(describe)" "(function-doc \"describe\")";
  check_hint "(quiet! 123)" "(function-doc \"quiet!\")";
  check_hint "(docs-missing 1 2)" "(function-doc \"docs-missing\")"

(* ---- notice-budget: cap <= 2, once-per-tip-kind, eval taper, 3-tier quiet ---- *)

let test_budget_cap_and_out_of_band () =
  let s = make_session () in
  (* define return value never changes; begin-wrapped 3 defines cap at 2 notices *)
  let v =
    S.eval_one s
      "(begin (define a 1) (define b 2) (define c 3))"
  in
  Alcotest.(check string) "define return untouched" "3"
    (Pricklypear_lisp.Reader.pp_value v);
  let ns = S.take_notices s in
  Alcotest.(check int) "capped at notice_budget (2)" E.notice_budget
    (List.length ns);
  (* draining clears the buffer *)
  Alcotest.(check int) "second drain is empty" 0 (List.length (S.take_notices s))

let test_tip_fires_once_per_session () =
  let s = make_session () in
  let count_tips ns =
    List.length (List.filter (fun (n : WC.notice) -> n.kind = "tip") ns)
  in
  let total_tips = ref 0 in
  for i = 1 to 5 do
    ignore (S.eval_one s (Printf.sprintf "(define (f%d x) (+ x %d))" i i));
    let ns = S.take_notices s in
    total_tips := !total_tips + count_tips ns;
    (* define notice still fires on every bare define before taper *)
    Alcotest.(check bool) "define notice present" true
      (List.exists (fun (n : WC.notice) -> n.kind = "define") ns)
  done;
  Alcotest.(check int) "docstring tip fired exactly once across 5 defines"
    1 !total_tips

let test_eval_count_taper () =
  let s = make_session () in
  (* Run N-1 simple evals, then eval #N is a define -> still gets notice *)
  for _ = 1 to E.notice_taper_evals - 1 do
    ignore (S.eval_one s "(+ 1 1)");
    ignore (S.take_notices s)
  done;
  Alcotest.(check int) "eval_count before N" (E.notice_taper_evals - 1)
    (S.eval_count s);
  ignore (S.eval_one s "(define (at-limit x) (+ x 1))");
  Alcotest.(check int) "eval_count at N" E.notice_taper_evals (S.eval_count s);
  Alcotest.(check bool) "not tapered at eval N" false (S.effective_quiet s);
  let ns_at_n = S.take_notices s in
  Alcotest.(check bool) "eval N still emits notices" true (List.length ns_at_n > 0);
  (* Eval N+1 auto-mutes *)
  ignore (S.eval_one s "(define (past-limit x) (+ x 2))");
  Alcotest.(check int) "eval_count at N+1" (E.notice_taper_evals + 1)
    (S.eval_count s);
  Alcotest.(check bool) "tapered at eval N+1" true (S.effective_quiet s);
  let ns_after = S.take_notices s in
  Alcotest.(check int) "eval N+1 auto-muted" 0 (List.length ns_after);
  (* Tier (b) explicit (quiet! #f) overrides auto-taper *)
  Alcotest.(check string) "(quiet! #f) returns #f" "#f"
    (Pricklypear_lisp.Reader.pp_value (S.eval_one s "(quiet! #f)"));
  ignore (S.eval_one s "(define (after-unmute x) (+ x 3))");
  let ns_unmuted = S.take_notices s in
  Alcotest.(check bool) "notices resume after (quiet! #f)" true
    (List.length ns_unmuted > 0);
  (* (quiet! 'auto) restores auto-taper *)
  Alcotest.(check string) "(quiet! 'auto) returns #t (tapered)" "#t"
    (Pricklypear_lisp.Reader.pp_value (S.eval_one s "(quiet! 'auto)"));
  ignore (S.eval_one s "(define (back-to-auto x) (+ x 4))");
  Alcotest.(check int) "back to auto-muted" 0 (List.length (S.take_notices s))

let test_three_tier_quiet_precedence () =
  let s = make_session () in
  (* Default: not quiet *)
  Alcotest.(check string) "(quiet!) starts #f" "#f"
    (Pricklypear_lisp.Reader.pp_value (S.eval_one s "(quiet!)"));
  (* Tier (c): durable quiet via (agent-profile 'quiet #t) *)
  ignore (S.eval_one s "(agent-profile 'quiet #t)");
  Alcotest.(check bool) "durable quiet true" true (S.durable_quiet s);
  Alcotest.(check bool) "effective quiet true from tier c" true
    (S.effective_quiet s);
  ignore (S.eval_one s "(define (d1 x) (+ x 1))");
  Alcotest.(check int) "tier c suppresses notices" 0
    (List.length (S.take_notices s));
  (* Tier (b) overrides Tier (c): (quiet! #f) enables notices for this session *)
  ignore (S.eval_one s "(quiet! #f)");
  Alcotest.(check bool) "tier b false overrides tier c true" false
    (S.effective_quiet s);
  ignore (S.eval_one s "(define (d2 x) (+ x 2))");
  Alcotest.(check bool) "notices fire under tier b false" true
    (List.length (S.take_notices s) > 0);
  (* Tier (a) overrides Tier (b): request_quiet=true suppresses even when session_quiet=false *)
  ignore (S.eval_one s "(define (d3 x) (+ x 3))");
  Alcotest.(check bool) "tier a true wins over tier b false" true
    (S.effective_quiet ~request_quiet:true s);
  Alcotest.(check int) "tier a true suppresses notices" 0
    (List.length (S.take_notices ~request_quiet:true s));
  (* Tier (a) false overrides Tier (b) true + Tier (c) true *)
  ignore (S.eval_one s "(quiet! #t)");
  Alcotest.(check bool) "tier b true is quiet" true (S.effective_quiet s);
  ignore (S.eval_one s "(define (d4 x) (+ x 4))");
  Alcotest.(check bool) "tier a false wins over tier b true" false
    (S.effective_quiet ~request_quiet:false s);
  Alcotest.(check bool) "tier a false returns notices" true
    (List.length (S.take_notices ~request_quiet:false s) > 0)

let () =
  Alcotest.run "pricklypear-image-bumpers"
    [ ( "discovery-surfaces"
      , [ ("help orientation loop + describe + docs-missing", `Quick, test_help_orientation_loop)
        ; ("bad-args error hints for discovery/quiet prims", `Quick, test_bad_args_error_hints)
        ] )
    ; ( "notice-budget"
      , [ ("cap <= 2 and define return value untouched", `Quick, test_budget_cap_and_out_of_band)
        ; ("docstring tip fires once per session", `Quick, test_tip_fires_once_per_session)
        ; ("taper after N evals + (quiet! #f|'auto)", `Quick, test_eval_count_taper)
        ; ("3-tier quiet mode precedence (narrowest wins)", `Quick, test_three_tier_quiet_precedence)
        ] )
    ]
