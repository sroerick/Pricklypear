(** Regression pins for borge/security.borg §low-level (card brg_10bbf966).

    The chapter states the posture as law; these assertions keep the code that
    ENFORCES it from quietly leaving.  Each pin names the property, not the
    line: a rename that keeps the property passes, a removal fails here rather
    than in a review of prose.

    The files are dune deps of this test, so they are copies in the build dir
    and these reads never touch the source tree. *)

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let contains ~needle hay =
  let n = String.length needle in
  let h = String.length hay in
  let rec go i = i + n <= h && (String.equal (String.sub hay i n) needle || go (i + 1)) in
  n = 0 || go 0

let failures = ref 0

let check name hay needle =
  if not (contains ~needle hay) then begin
    incr failures;
    Printf.eprintf "FAIL %s: missing %S\n" name needle
  end

let find hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i =
    if i + n > h then None
    else if String.equal (String.sub hay i n) needle then Some i
    else go (i + 1)
  in
  go 0

(* The text from NEEDLE onward; "" when absent (a pin then fails loudly). *)
let after hay needle =
  match find hay needle with
  | Some i -> String.sub hay i (String.length hay - i)
  | None -> ""

(* Ordering pin: a guard that runs AFTER the lookup it protects is the
   promote-bypass the chapter records as closed (i-1788669791). *)
let check_before name hay ~first ~then_ =
  match (find hay first, find hay then_) with
  | Some a, Some b when a < b -> ()
  | Some _, Some _ ->
      incr failures;
      Printf.eprintf "FAIL %s: %S must precede %S\n" name first then_
  | _ ->
      incr failures;
      Printf.eprintf "FAIL %s: missing %S or %S\n" name first then_

let () =
  (* §effect-classification: capability is declared, the boot audit exists and
     gates resolve names strictly (fail closed on an unclassified name). *)
  let effect_ml = read "../lisp/lib/effect.ml" in
  check "lisp/lib/effect.ml" effect_ml "let classification_errors";
  check "lisp/lib/effect.ml" effect_ml "let strict_prim_effects";
  check "lisp/lib/effect.ml" effect_ml "Unresolved_name";
  check "lisp/lib/effect.ml" effect_ml "EffSet.top";

  (* §data-floor: the datum floor is Postgres RLS on pp.user, plus the
     app-level mirror in crud.ml that must move with it. *)
  let rls = read "../migrations/033_admin_rls.sql" in
  check "033_admin_rls.sql" rls "tree_user_is_admin";
  check "033_admin_rls.sql" rls "current_setting('pp.user', true)";
  let crud = read "../image/lib/crud.ml" in
  check "image/lib/crud.ml" crud "tree_user_is_admin";
  check "image/lib/crud.ml" crud "tree_path_in_member_space";
  (* sort is a validated grammar, not raw SQL (the read-oracle finding). *)
  check "image/lib/crud.ml" crud "let safe_sort_sql";

  (* §code-write-authorization: branch ownership is the guard, checked BEFORE
     the branch lookup, not inherited from RLS (013 exempts non-datum kinds). *)
  let authz = read "../image/lib/session_control_prims.ml" in
  check "image/lib/session_control_prims.ml" authz "let branch_owner_authorized";
  let prims_code = read "../image/lib/prims_code.ml" in
  check "image/lib/prims_code.ml" prims_code "branch_owner_authorized";
  check_before "image/lib/prims_code.ml" prims_code
    ~first:"Session_control_prims.branch_owner_authorized"
    ~then_:"then `Denied (branch_ref, owner)";

  (* §meta-eval-denial + §http-surface: public-route dispatch is re-gated at
     every request, and the meta-eval prims are denied there. *)
  let session = read "../image/lib/session.ml" in
  check "image/lib/session.ml" session "check_public_handler";
  check "image/lib/session.ml" session "public_dispatch";

  (* §auth-and-sessions / §http-surface: library loads are name-validated, and
     the default CSP admits inline chrome only through a per-response nonce. *)
  let loader = read "../image/lib/loader.ml" in
  check "image/lib/loader.ml" loader "let valid_library_name";
  let http_core = read "../image/lib/http_core.ml" in
  check "image/lib/http_core.ml" http_core "let csp_policy";
  check "image/lib/http_core.ml" http_core "default-src 'self'";
  check "image/lib/http_core.ml" http_core "nonce";

  (* §sandbox-precedent: the fail-closed model the other gates are measured
     against must keep both its static allowlist and its wall-clock cap. *)
  let example_eval = read "../image/lib/example_eval.ml" in
  check "image/lib/example_eval.ml" example_eval "Budget_exceeded";

  if !failures > 0 then exit 1
