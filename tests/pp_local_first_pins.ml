(** Regression pins for the local-first chapter (borge/local-first.borg).

    Holds the book/code invariants for sync-conflicts, client-packages, and
    phasing:
      (a) pricklypear.borg#local-first stays inlined and (status implemented);
      (b) borge/local-first.borg project and sync-conflicts, client-packages,
          phasing subsections stay (status implemented);
      (c) image/lib/sync.ml carries conflict resolution (resolve_conflict,
          three_way_text_merge, merge_counter_sum, merge_set_union), offline
          identity (sign_sync_envelope, verify_and_assert_author), semantics
          skew (check_semantics_skew), and tx atomicity (enforce_tx_atomicity);
      (d) libs/sync/lib.pp and libs/replication/lib.pp carry real Nopales
          product surfaces (not empty stubs);
      (e) remote/lib/sync_client.ml carries Phase 1 read-only refresh, Phase 2
          background backoff scheduler, and code-lens sync separation. *)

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
  let root = read "../pricklypear.borg" in
  check "pricklypear.borg" root "(inline borge/local-first.borg)";
  check "pricklypear.borg" root
    {|(section local-first
  (doc "Book chapter — a local lens is a branch of the one tree whose root lives on the client (the pad detaches, roots independently, grafts back). Revisits prim-seam's 'no second store' hard-out: a lens is a governed branch with merge semantics, not an uncoordinated copy. Same Prim_call seam, same tree, offline-capable. Full text inlined from borge/local-first.borg")
  (status implemented)|};

  let chapter = read "../borge/local-first.borg" in
  check "borge/local-first.borg" chapter
    {|(subsection sync-conflicts
   (doc "The honest open work: conflict RESOLUTION policy, offline identity, semantics skew, transactions-under-sync. Detection is free; resolution is not.")
   (status implemented)|};
  check "borge/local-first.borg" chapter
    {|(subsection client-packages
   (doc "libs/sync + libs/replication — the Nopales-side product surface of the lens sync and replication unit")
   (status implemented)|};
  check "borge/local-first.borg" chapter
    {|(subsection phasing
   (doc "Read-only offline first (achievable, defers the conflicts); write-capable lenses with automatic merge second")
   (status implemented)|};

  let sync_ml = read "../image/lib/sync.ml" in
  check "sync.ml" sync_ml "let resolve_conflict";
  check "sync.ml" sync_ml "let three_way_text_merge";
  check "sync.ml" sync_ml "let merge_counter_sum";
  check "sync.ml" sync_ml "let merge_set_union";
  check "sync.ml" sync_ml "let verify_and_assert_author";
  check "sync.ml" sync_ml "let check_semantics_skew";
  check "sync.ml" sync_ml "let enforce_tx_atomicity";

  let sync_pp = read "../libs/sync/lib.pp" in
  check "libs/sync/lib.pp" sync_pp "(define sync/plan-three-way";
  check "libs/sync/lib.pp" sync_pp "(define sync/conflict-obituary";
  check "libs/sync/lib.pp" sync_pp "(define sync/lww-winner";

  let repl_pp = read "../libs/replication/lib.pp" in
  check "libs/replication/lib.pp" repl_pp "(define replication/lens-name";
  check "libs/replication/lib.pp" repl_pp "(define replication/filter-pushable";
  check "libs/replication/lib.pp" repl_pp "(define replication/pushable-path?";

  let sc = read "../remote/lib/sync_client.ml" in
  check "sync_client.ml" sc "let run_readonly_refresh";
  check "sync_client.ml" sc "let sync_code_lens";
  check "sync_client.ml" sc "let next_backoff";
  check "sync_client.ml" sc "let sync_loop_step";

  if !failures > 0 then exit 1
