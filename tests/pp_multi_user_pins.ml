(** Regression pins for the multi-user section (pp/pricklypear.borg#multi-user).

    The section is the requirement for the chapter borge/multi-user.borg: it
    declares that the chapter is inlined whole and that the project gate
    verifies it.  An OCaml test cannot evaluate the book, so it holds the
    things that CAN rot silently:

      (a) the requirement still inlines the chapter (the only link between
          pp/pricklypear.borg#multi-user and the chapter text) and still
          declares itself implemented;
      (b) the chapter still states the shipping isolation model — session +
          branch scoped in ONE process — and still carries the subsections
          whose code the gate builds;
      (c) the surfaces named by the chapter's (implements ...) lines stay
          named;
      (d) permissions and user-plan stay named and pinned as implemented
          (open-space admission + /u/:username + unit tests landed).

    The files are dune deps of this test, so they are copies in the build
    dir and these reads never touch the source tree. *)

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

let () =
  let borg = read "../borge/multi-user.borg" in
  (* (a) the requirement inlines the chapter and declares itself implemented. *)
  let req = read "../pricklypear.borg" in
  check "pricklypear.borg" req "(inline borge/multi-user.borg)";
  check "pricklypear.borg" req
    {|(doc "Book chapter — full text inlined from borge/multi-user.borg")
  (status implemented)|};
  (* (b) the shipping isolation model and the subsections the gate builds. *)
  check "multi-user.borg" borg
    "One image process serves many authenticated sessions.";
  check "multi-user.borg" borg "Isolation is session + branch scoped";
  check "multi-user.borg" borg "(subsection cotenant-isolation";
  check "multi-user.borg" borg "(subsection isolation";
  check "multi-user.borg" borg "(subsection namespaces";
  check "multi-user.borg" borg "(subsection budgets";
  check "multi-user.borg" borg "(subsection chat";
  (* (c) the implementer-facing surface the built subsections claim. *)
  check "multi-user.borg" borg
    "(implements libs/chat/lib.pp image/lib/http.ml)";
  check "multi-user.borg" borg
    "(implements libs/plan/lib.pp image/lib/http.ml image/test/user_plan_test.ml)";
  (* (d) permissions and user-plan are implemented and verified. *)
  check "multi-user.borg" borg "(subsection permissions";
  check "multi-user.borg" borg
    {|(status implemented)
   (execution
    (scope m1)
    (kind code))
   (verify
    (test "Spec section pp/borge/multi-user.borg#multi-user/permissions|};
  check "multi-user.borg" borg
    {|(subsection user-plan
   (doc "Unix-style .plan: short per-user status of what they intend to work on")
   (status implemented)|};
  if !failures > 0 then exit 1
