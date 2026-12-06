(** Pricklypear Image — Store: branch lifecycle (i-1788671083-c split).
    Branch status/classification, persist + pin-hygiene, promote, merge,
    diff, fork/ensure, routes/types registration. *)
(* ---- branch status (branching.branch-status) ----

   Git-style per-name status of a branch against its parent chain, as ONE
   derived read of the tree-time substrate (tree_versions, migrations
   018-021) keyed on the base_gen merge-base coordinate (migration 024).
   Hash-first per tree-time: equal hash = prune; bodies are never fetched.

   Per name (fn | type | route), with values resolved closest-ancestor-wins
   (a tombstone or missing newest version on one branch means that branch
   is dead for the name and the walk continues up, matching the
   scaffolding/unbind semantics):
     b = branch value at own head
     p = parent-chain value at parent head
     a = parent-chain value at base_gen (the fork-time base)
     own = a live scaffolding row exists on the branch (the pin)

   HASH DOMAIN (unified 2026-09, migration 027 / one-tree.hash-domain):
   every writer — Tree_store upserts AND the 009 mirror triggers — now
   computes the hash DB-SIDE over PG's canonical jsonb text of the body
   (digest(body_jsonb::text)). One canonicalization, writer-independent.
   The 2026-08-28 cross-writer mismatch (OCaml compact-JSON digests vs
   mirror jsonb::text digests) is gone, the 027 backfill converted old
   rows, so status reads the STORED tree_versions.hash column directly
   (no more per-row query-time re-digest). The stored column is guarded
   by the cross-writer hash-equality test in tree_store_test.

   Tombstones are the reserved 019/020 marker (body->_tombstone). Deletion
   on a branch REVEALS the parent binding (unbind semantics), so there is
   no "locally deleted" status — a delete is a pin removal, not a divergent
   state.

   APPROXIMATION (documented in the spec): base_gen bounds ONLY the direct
   parent's versions; ancestors above the parent contribute their full
   head. Exact for the dominant topology (empty child of system/main);
   for deeper chains, post-fork writes on grandparents fold into the base.
   Accepted v1; revisit with per-ancestor bounds if it ever misleads. *)

type diff_kind = DiffFn | DiffType | DiffRoute

type st_status = SClean | SAheadNew | SAhead | SBehind | SDiverged | SSynced

let st_status_s = function
  | SClean -> "clean"
  | SAheadNew -> "ahead-new"
  | SAhead -> "ahead"
  | SBehind -> "behind"
  | SDiverged -> "diverged"
  | SSynced -> "synced"

type branch_status_row = {
  st_kind : diff_kind;              (* DiffFn | DiffType | DiffRoute *)
  st_name : string;                 (* fn/type name, or the route path *)
  st_status : st_status;
  st_own : bool;                    (* live pin on the branch *)
  st_branch_hash : string option;   (* b *)
  st_parent_hash : string option;   (* p *)
  st_base_hash : string option;     (* a *)
}

(* The spec's decision table, as code. Comparisons are hash equality with
   ABSENT (None) as its own value. DELEGATES to Branch_algebra.classify —
   the pure decision table lives there (formal-verification island 1, one
   table shared by the property tests and the store). *)
let classify_status ~(own : bool) ~(b : string option) ~(p : string option)
    ~(a : string option) : st_status =
  match Branch_algebra.classify ~own ~b ~p ~a with
  | Branch_algebra.Clean -> SClean
  | Branch_algebra.AheadNew -> SAheadNew
  | Branch_algebra.Ahead -> SAhead
  | Branch_algebra.Behind -> SBehind
  | Branch_algebra.Diverged -> SDiverged
  | Branch_algebra.Synced -> SSynced

(* One round trip per call: chain walk + status resolution for all three
   kinds (fn/type/route) + live-pin existence from the scaffolding tables.
   Read-only (plain Store_db.exec on the given conn — callers inside a transaction
   pass the tx conn so the read shares its snapshot).

   log/issues "/branches 21s" (2026-09-08): b_res and p_res were resolved
   from tree_versions — a full scan of EVERY gen of EVERY def on the
   chain, per branch, per page load. The live head of a code path IS the
   tree_nodes row (delete_fn physically removes the row; only the VERSION
   trail keeps a tombstone), so:
     - b_res (the body the branch RESOLVES to: own pin first, else the
       nearest ancestor) = closest-depth live row over own + ancestor
       prefixes \u2014 tombstone-free by construction (a deleted fn has
       no live row, exactly like the old tombstone-filtered DISTINCT ON
       over version heads).
     - p_res (closest ancestor's defs) = live rows under ancestor
       prefixes, closest depth wins — the same closest-wins the old
       heads/p_res computed, minus the history scan.
   a_res (base-resolved state) KEEPS the tree_versions walk: it must read
   historical gens (gen <= base_gen at depth 1) with the exact old
   tombstone-fallback semantics, and that scan is gen-bounded for the
   common (parent) case.
   keys reads b_res now: ancestor-only keys were joined and then dropped
   by the OCaml filter ((not own) && b = None), so excluding them from
   the key set changes nothing observable. $1 anchors the chain (uuid
   context); $2 is the same branch id in TEXT context for the live-path
   prefixes. *)
let branch_status_conn (conn : Store_db.conn) ~(branch_id : string)
  : branch_status_row list =
  (try
        let sql =
          Store_common.chain_sql (", own_live AS MATERIALIZED ( "^
          "  SELECT (string_to_array(path::text, '.'))[3] AS kind, "^
          "         (string_to_array(path::text, '.'))[4] AS key, hash "^
          "  FROM tree_nodes "^
          "  WHERE path <@ ('b.' || replace($2::text, '-', ''))::ltree "^
          "    AND (string_to_array(path::text, '.'))[3] IN ('fn','type','route') "^
          "), live_all AS MATERIALIZED ( "^
          "  SELECT 0 AS depth, kind, key, hash FROM own_live "^
          "  UNION ALL "^
          "  SELECT depth, kind, key, hash FROM anc_live "^
          "), b_res AS MATERIALIZED ( "^
          "  SELECT DISTINCT ON (kind, key) kind, key, hash AS b_hash "^
          "  FROM live_all ORDER BY kind, key, depth ASC "^
          "), anc_live AS ( "^
          "  SELECT c.depth, "^
          "         (string_to_array(tn.path::text, '.'))[3] AS kind, "^
          "         (string_to_array(tn.path::text, '.'))[4] AS key, tn.hash "^
          "  FROM chain c "^
          "  JOIN tree_nodes tn "^
          "    ON tn.path <@ ('b.' || replace(c.id::text, '-', ''))::ltree "^
          "  WHERE c.depth >= 1 "^
          "    AND (string_to_array(tn.path::text, '.'))[3] IN ('fn','type','route') "^
          "), p_res AS MATERIALIZED ( "^
          "  SELECT DISTINCT ON (kind, key) kind, key, hash AS p_hash "^
          "  FROM anc_live ORDER BY kind, key, depth ASC "^
          "), vers_base AS ( "^
          "  SELECT v.kind, "^
          "         (string_to_array(v.path::text, '.'))[4] AS key, "^
          "         c.depth, v.gen, v.hash, v.body "^
          "  FROM tree_versions v "^
          "  JOIN chain c ON c.id = v.branch_id "^
          "  WHERE v.kind IN ('fn','type','route') "^
          "    AND c.depth >= 1 "^
          "    AND (c.depth > 1 OR v.gen <= (SELECT COALESCE(base_gen, 0) "^
          "                                   FROM branches WHERE id = $1)) "^
          "), heads_base AS ( "^
          "  SELECT DISTINCT ON (kind, key, depth) kind, key, depth, "^
          "         hash AS chash, body "^
          "  FROM vers_base ORDER BY kind, key, depth, gen DESC "^
          "), a_res AS ( "^
          "  SELECT DISTINCT ON (kind, key) kind, key, chash AS a_hash "^
          "  FROM heads_base WHERE depth >= 1 AND (body->>'_tombstone') IS NULL "^
          "  ORDER BY kind, key, depth ASC "^
          "), own_fn AS ( "^
          "  SELECT tree_enc_label(name) AS key FROM " ^ Store_common.fn_rel () ^ " "^
          "  WHERE branch_id = $1 "^
          "), own_ty AS ( "^
          "  SELECT tree_enc_label(name) AS key FROM " ^ Store_common.ty_rel () ^ " "^
          "  WHERE branch_id = $1 "^
          "), own_rt AS ( "^
          "  SELECT tree_enc_label(route) AS key FROM " ^ Store_common.rt_rel () ^ " "^
          "  WHERE branch_id = $1 "^
          "), keys AS ( "^
          "  SELECT kind, key FROM live_all "^
          "  UNION SELECT 'fn', key FROM own_fn "^
          "  UNION SELECT 'type', key FROM own_ty "^
          "  UNION SELECT 'route', key FROM own_rt "^
          ") SELECT k.kind, tree_dec_label(k.key) AS name, "^
          "       b.b_hash, p.p_hash, a.a_hash, "^
          "       (o1.key IS NOT NULL) AS own_fn, "^
          "       (o2.key IS NOT NULL) AS own_ty, "^
          "       (o3.key IS NOT NULL) AS own_rt "^
          "FROM keys k "^
          "LEFT JOIN b_res b ON b.kind = k.kind AND b.key = k.key "^
          "LEFT JOIN p_res p ON p.kind = k.kind AND p.key = k.key "^
          "LEFT JOIN a_res a ON a.kind = k.kind AND a.key = k.key "^
          "LEFT JOIN own_fn o1 ON o1.key = k.key "^
          "LEFT JOIN own_ty o2 ON o2.key = k.key "^
          "LEFT JOIN own_rt o3 ON o3.key = k.key "^
          "ORDER BY k.kind, name")
        in
        let rows =
          Store_db.exec conn
            ~params:[
              Pgx.Value.of_string branch_id;
              Pgx.Value.of_string branch_id;
            ]
            sql
        in
        List.filter_map
          (fun row ->
            match row with
            | [ kind_c; name_c; bh_c; ph_c; ah_c; ofn_c; oty_c; ort_c ] ->
                let kind =
                  match Pgx.Value.to_string kind_c with
                  | Some "type" -> DiffType
                  | Some "route" -> DiffRoute
                  | _ -> DiffFn
                in
                let name = Pgx.Value.to_string name_c in
                let h c = Pgx.Value.to_string c in
                let b = h bh_c and p = h ph_c and a = h ah_c in
                let own =
                  match kind with
                  | DiffFn -> Pgx.Value.to_bool ofn_c = Some true
                  | DiffType -> Pgx.Value.to_bool oty_c = Some true
                  | DiffRoute -> Pgx.Value.to_bool ort_c = Some true
                in
                (match name with
                 | None -> None
                 | Some name ->
                     (* Nothing live anywhere (tombstoned on every head):
                        both sides agree it is gone - nothing to report. *)
                     if (not own) && b = None then None
                     else
                       Some
                         { st_kind = kind;
                           st_name = name;
                           st_status =
                             classify_status ~own ~b ~p ~a;
                           st_own = own;
                           st_branch_hash = b;
                           st_parent_hash = p;
                           st_base_hash = a })
            | _ -> None)
          rows
        with exn -> Store_db.reraise ~op:"branch_status" exn)

(* log/issues "/branches 21s" (2026-09-08): the page recomputes
   branch_status for EVERY branch per render — N chain-walk queries.
   A result is a pure function of (chain live defs, own pins, base_gens);
   all three are covered by the trigger-maintained monotonic def_gen
   stamps (migration 028; fn/type/route tree writes AND the reverse
   mirror that reaches tree_nodes from scaffolding-direct promote/merge
   writes) plus base_gen over the chain. So: stamp-keyed memo.
     - stamp query is one aggregate over the (tiny) branches join;
     - pre-migration (no def_gen column) or any stamp failure → "" →
       compute directly, no caching (visible_stamp's fallback shape);
     - inside a transaction (share-snapshot callers) → compute directly,
       never cached — a deferred-mirror window must read its own tx;
     - single-domain fibers: find/replace are non-yielding, so plain
       mutable state is fiber-atomic; a lost update just recomputes;
     - cap 256 branches, clear-on-overflow. *)
let bs_cache : (string, string * branch_status_row list) Hashtbl.t =
  Hashtbl.create 16

let bs_stamp_sql =
  (* SUM, not MAX: main's counter dwarfs a garden branch's, so a bump on
     the branch itself must move the aggregate. Sum over the chain moves
     on ANY member's bump; the counts catch tree_branches-row appear/
     disappear (fork/delete) and base_gen moves (merge advance). *)
  "WITH RECURSIVE chain AS ( "
  ^ "  SELECT id, parent_id, 0 AS depth FROM branches WHERE id = $1::uuid "
  ^ "  UNION ALL "
  ^ "  SELECT b.id, b.parent_id, c.depth + 1 "
  ^ "  FROM branches b JOIN chain c ON b.id = c.parent_id "
  ^ ") SELECT COALESCE(sum(d.def_gen), -1)::text || '|' || "
  ^ "count(d.def_gen)::text || '|' || "
  ^ "COALESCE(sum(b.base_gen), -1)::text || '|' || count(*)::text "
  ^ "FROM chain c "
  ^ "JOIN branches b ON b.id = c.id "
  ^ "LEFT JOIN tree_branches d ON d.branch_id = c.id"

let branch_status (t : Store_db.t) ~(branch_id : string) : branch_status_row list =
  match t.conn with
  | None -> []
  | Some conn ->
      if Store_db.in_transaction t then branch_status_conn conn ~branch_id
      else
        let stamp =
          match
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string branch_id ]
              bs_stamp_sql
          with
          | [ [ c ] ] -> (match Pgx.Value.to_string c with Some s -> s | None -> "")
          | _ -> ""
        in
        if stamp = "" || String.starts_with ~prefix:"|" stamp then
          branch_status_conn conn ~branch_id
        else
          (match Hashtbl.find_opt bs_cache branch_id with
           | Some (k, rows) when k = stamp -> rows
           | _ ->
               let rows = branch_status_conn conn ~branch_id in
               if Hashtbl.length bs_cache >= 256 then Hashtbl.reset bs_cache;
               Hashtbl.replace bs_cache branch_id (stamp, rows);
               rows)


(* Opaque-body contract (i-1788671083-c): returns the RAW jsonb body text;
   the caller parses via [Ast.expr_of_body_json]. *)
let lookup_function_on_branch (t : Store_db.t) ~(branch_id : string) ~(name : string)
  : (string * string * string * string option) option =
  match t.conn with
  | None -> None
  | Some conn ->
      (try
      let sql =
            "SELECT body::text, author, updated_at::text, doc FROM " ^ Store_common.fn_rel () ^ " " ^
            "WHERE branch_id = $1 AND name = $2" in
          let rows =
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string branch_id;
                        Pgx.Value.of_string name ]
              sql
          in
          (match rows with
           | [ [ body_c; author_c; upd_c; doc_c ] ] ->
               (match Pgx.Value.to_string body_c,
                       Pgx.Value.to_string author_c,
                       Pgx.Value.to_string upd_c with
                | Some body_str, Some author, Some updated ->
                    let doc = Pgx.Value.to_string doc_c in
                    Some (body_str, author, updated, doc)
                | _ -> None)
           | _ -> None)
    with exn -> Store_db.reraise ~op:"lookup_function_on_branch" exn)

let delete_function_on_branch (t : Store_db.t) ~(branch_id : string) ~(name : string)
  : bool =
  match t.conn with
  | None -> false
  | Some conn ->
      (try
        match Tree_store.delete_fn conn ~branch_id ~name with
        | Ok _ -> true
        | Error _ -> false
     with exn -> Store_db.reraise ~op:"delete_function_on_branch" exn)

(** Copy selected function names from source branch to target (upsert).
    ATOMIC (branching.promote): the whole promote — fn upserts, route
    upserts, head-hash refresh — runs in ONE SERIALIZABLE transaction;
    any failure rolls back everything, so a crash mid-promote can no
    longer leave a half-promoted target (merge_branch already had this
    shape; this closes the same gap for promote). *)
let promote_functions (t : Store_db.t) ~(source_id : string) ~(target_id : string)
    ~(names : string list) : int =
  match t.conn with
  | None -> 0
  | Some _ when names = [] -> 0
  | Some _ ->
      (try
        Store_db.with_transaction t (fun conn ->
        match conn with
        | None -> 0
        | Some conn ->
      let n =
            List.fold_left
              (fun acc name ->
                (* Phase 3 tree-truth promote: read from tree_function_defs and
                   write directly to tree_nodes via Tree_store.upsert_fn (the
                   055 reverse mirror keeps function_defs warm). Preserve target
                   package provenance if already set, else inherit source's. *)
                let src_sql =
                  "SELECT body::text, author, doc, package FROM "
                  ^ Store_common.fn_rel ()
                  ^ " WHERE branch_id = $1 AND name = $2 LIMIT 1"
                in
                let rows =
                  Store_db.exec conn
                    ~params:[ Pgx.Value.of_string source_id;
                              Pgx.Value.of_string name ]
                    src_sql
                in
                match rows with
                | [ [ body_c; author_c; doc_c; pkg_c ] ] -> (
                    match Pgx.Value.to_string body_c, Pgx.Value.to_string author_c with
                    | Some body_json, Some author ->
                        let doc = Pgx.Value.to_string doc_c in
                        let src_pkg = Pgx.Value.to_string pkg_c in
                        let tgt_pkg =
                          match
                            Store_db.exec conn
                              ~params:[ Pgx.Value.of_string target_id;
                                        Pgx.Value.of_string name ]
                              ("SELECT package FROM " ^ Store_common.fn_rel ()
                               ^ " WHERE branch_id = $1 AND name = $2 LIMIT 1")
                          with
                          | [ [ c ] ] -> Pgx.Value.to_string c
                          | _ -> None
                        in
                        let eff_pkg =
                          match tgt_pkg with Some _ -> tgt_pkg | None -> src_pkg
                        in
                        (match
                           Tree_store.upsert_fn ?package:eff_pkg conn
                             ~branch_id:target_id ~name ~body_json ~author ~doc
                         with
                         | Ok _ -> acc + 1
                         | Error _ -> acc)
                    | _ -> acc)
                | _ -> acc)
              0 names
          in
          (* branching.promote ROUTES TRAVEL WITH THEIR HANDLER:
             read source routes from tree_view_bindings and upsert onto target
             via Tree_store.upsert_route (tree is truth). *)
          let () =
            List.iter
              (fun name ->
                let sql =
                  "SELECT route, handler, COALESCE(visibility, 'private') " ^
                  "FROM " ^ Store_common.rt_rel () ^ " " ^
                  "WHERE branch_id = $1 AND handler = $2"
                in
                let rrows =
                  Store_db.exec conn
                    ~params:[ Pgx.Value.of_string source_id
                            ; Pgx.Value.of_string name ]
                    sql
                in
                List.iter
                  (function
                    | [ r_c; h_c; v_c ] -> (
                        match Pgx.Value.to_string r_c, Pgx.Value.to_string h_c with
                        | Some route, Some handler ->
                            let visibility =
                              Option.value ~default:"private" (Pgx.Value.to_string v_c)
                            in
                            ignore
                              (Tree_store.upsert_route conn ~branch_id:target_id
                                 ~route ~handler ~visibility)
                        | _ -> ())
                    | _ -> ())
                  rrows;
                (* tmp/eval-fast-path: promoted routes dirty the target. *)
                Def_journal.record_routes ~branch_id:target_id;
                ())
              names
          in
          (* 009 mirror triggers are DEFERRED to COMMIT; force them to fire
             NOW inside the tx so the head-hash refresh sees the promoted
             nodes. Firing early is safe — same triggers, same order, just
             before commit instead of at it — and a mirror failure here
             rolls the WHOLE promote back, which is the point. *)
          let (_ : Pgx.row list) =
            Store_db.exec conn "SET CONSTRAINTS ALL IMMEDIATE"
          in
          let () = Tree_store.recompute_head_hash conn ~branch_id:target_id in
          n)
      with exn -> Store_db.reraise ~op:"promote_functions" exn)

(* [inherited_fn_body_matches conn ~branch_id ~name ~body_json]: walks
   the PARENT chain of [branch_id] (the branch itself is excluded, so
   system/main with no parent never matches), first own body closest to
   the branch wins, and is true iff that inherited body is canonically
   identical to [body_json]. Both sides are normalized by PG's
   jsonb::text (key order + spacing), so the comparison is content
   equality regardless of which write path produced the row — the same
   single-domain rule branch_status recorded 2026-08-28.
   branching.pin-hygiene: write-time suppression + unpin-on-resync. *)
let inherited_fn_body_matches (conn : Store_db.conn) ~(branch_id : string)
    ~(name : string) ~(body_json : string) : bool =
  try
    let sql =
      Store_common.chain_sql ~anchor:"(SELECT parent_id FROM branches WHERE id = $1::uuid)"
        ("SELECT fd.body::text = $3::jsonb::text " ^
      "FROM " ^ Store_common.fn_rel () ^ " fd JOIN chain c ON fd.branch_id = c.id " ^
      "WHERE fd.name = $2 ORDER BY c.depth ASC LIMIT 1") in
    (match
       Store_db.exec conn
         ~params:[ Pgx.Value.of_string branch_id;
                   Pgx.Value.of_string name;
                   Pgx.Value.of_string body_json ]
         sql
     with
     | [ [ cell ] ] -> Pgx.Value.to_bool cell = Some true
     | _ -> false)
  with exn -> Store_db.reraise ~op:"inherited_fn_body_matches" exn

(* Persist a function def. INSERT ... ON CONFLICT (branch_id, name)
   DO UPDATE so redefining a name in the same branch upserts. The body
   is serialized to JSONB. [doc] writes function_defs.doc; None clears
   (NULL) so stale docs do not survive a docstring-free redefine.

   branching.pin-hygiene (2026-12-30): NO DIFF => NO PIN. Before writing,
   compare against the body the branch would INHERIT (parent chain,
   closest-wins). If identical: do not write, and if an own pin exists
   UNPIN it (delete_fn), revealing the parent. A contentless pin freezes
   today's parent value with no intent behind it; it must not exist.
    branching.seed-policy MIRROR (2026-10-22): the boot seed now
    upserts THROUGH this path; on system/main the parent chain is
    empty so the no-diff check is vacuous. *)
(* [body_json] is the RAW jsonb body text (opaque store contract,
   i-1788671083-c): the caller serializes via [Ast.expr_to_body_json]. *)
let persist_function (t : Store_db.t) (name : string)
    (body_json : string)
    ?(doc : string option = None)
    ?(package : string option = None)
    (author : string)
  : unit =
  match t.conn with
  | None -> ()  (* no DB; env binding still happened in-memory *)
  | Some conn ->
      (try
          if inherited_fn_body_matches conn ~branch_id:t.branch_id ~name
               ~body_json
          then
            (* No diff => no pin: drop any own row, revealing the parent.
               Never reached on system/main (empty parent chain). *)
            (try
               let _ =
                 Tree_store.delete_fn conn ~branch_id:t.branch_id ~name
               in
               ()
             with exn ->
               (* PROBE (i-1788671060-2 keep): best-effort post-success
                  cleanup — the persist already landed; a failed unpin is
                  logged and retried on the next resync, never blocks the
                  write it trails. *)
               Printf.eprintf
                 "[store] persist_function unpin-on-sync error: %s\n"
                 (Printexc.to_string exn))
          else
          (* tree is truth (Phase 3); package provenance lives in
             tree_nodes.payload and mirrors to function_defs via 055. *)
            let _ =
              Tree_store.upsert_fn ?package conn ~branch_id:t.branch_id ~name
                ~body_json ~author ~doc
            in
            ()
    with exn -> Store_db.reraise ~op:"persist_function" exn)

(** Visible docstring for [name], or None. *)
let lookup_function_doc (t : Store_db.t) (name : string) : string option =
  let found = Store_defs.lookup_function t name in
  match found with
  | Some (_, _, Some d) when String.trim d <> "" -> Some d
  | _ -> None

let list_branches (t : Store_db.t) : Pricklypear_common.Branch.t list =
  match t.conn with
  | None -> []
  | Some conn ->
      (try
      let sql =
            "SELECT id::text, COALESCE(parent_id::text, ''), " ^
            "       owner, name, created_at::text, " ^
            "       COALESCE(last_synced::text, ''), " ^
            "       COALESCE(base_gen, 0)::bigint " ^
            "FROM branches ORDER BY owner, name" in
          let rows = Store_db.exec conn sql in
          (List.filter_map
               (fun row ->
                 match row with
                 | [ id_c; pid_c; owner_c; name_c; created_c; synced_c; bg_c ] ->
                     (match Pgx.Value.to_string id_c,
                              Pgx.Value.to_string owner_c,
                              Pgx.Value.to_string name_c,
                              Pgx.Value.to_string created_c with
                      | Some id, Some owner, Some name, Some created ->
                          let parent_id =
                            match Pgx.Value.to_string pid_c with
                            | Some "" | None -> None
                            | Some s -> Some s
                          in
                          let last_synced =
                            match Pgx.Value.to_string synced_c with
                            | Some "" | None -> None
                            | Some s -> Some s
                          in
                          let base_gen =
                            match Pgx.Value.to_int64 bg_c with
                            | Some g -> g
                            | None -> 0L
                          in
                          let base =
                            Pricklypear_common.Branch.make
                               ~id ~parent_id ~owner ~name
                               ~created_at:created ~base_gen ()
                          in
                          Some
                            (match last_synced with
                             | Some s -> { base with last_synced = Some s }
                             | None -> base)
                      | _ -> None)
                 | _ -> None)
               rows)
    with exn -> Store_db.reraise ~op:"list_branches" exn)

(* Look up a branch id by (owner, name). Used by (fork ...) to find
   the parent's UUID from its Lisp-level reference. Returns None if
   the branch isn't in the DB (or no DB). *)
let lookup_branch_id_by_name (t : Store_db.t) ~(owner : string) ~(name : string)
  : string option =
  match t.conn with
  | None -> None
  | Some conn ->
      (try
      let sql = "SELECT id::text FROM branches WHERE owner = $1 AND name = $2" in
          let rows =
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string owner;
                        Pgx.Value.of_string name ]
              sql
          in
          (match rows with
           | [ [ id_cell ] ] ->
               (Pgx.Value.to_string id_cell)
           | _ -> None)
    with exn -> Store_db.reraise ~op:"lookup_branch_id" exn)

(* Switch the store's branch_id: subsequent lookups/persists/registers
   will target the new branch. Per spec [image.repl-experience]:
   "(checkout branch-id)" keeps REPL locals (env) but changes visibility
   (which (define)d functions are effective). We mutate the field.

   Re-loading the env is the caller's responsibility (session.eval_one
   does it after we return successfully). *)
let checkout_branch (t : Store_db.t) ~(new_branch_id : string) : unit =
  t.branch_id <- new_branch_id;
  ()

(* Get the branch_id the store is currently bound to. *)
let current_branch_id (t : Store_db.t) : string = t.branch_id

(** Current generation counter for [branch_id] (migration 017). The SQL
    helper [current_branch_generation] walks the branch's ancestry chain
    and returns the max generation across it, so a write to an ancestor
    (e.g. main) is automatically visible to every descendant. The remote
    client stores defs under a [(branch, generation)] key and does a
    single cheap round trip against this to decide whether its local
    def cache is stale. Returns None when the DB is unreachable / the
    helper is missing (pre-017), letting callers treat an unknown
    generation as "reload". *)
let current_generation (t : Store_db.t) ~(branch_id : string) : int64 option =
  match t.conn with
  | None -> None
  | Some conn ->
      (try
         let sql =
           "SELECT COALESCE(current_branch_generation($1::uuid), 0)::bigint"
         in
         let rows =
           Store_db.exec conn
             ~params:[ Pgx.Value.of_string branch_id ]
             sql
         in
         match rows with
         | [ [ cell ] ] ->
             Option.bind (Pgx.Value.to_int64 cell) (fun g -> Some g)
         | _ -> None
       with exn -> Store_db.reraise ~op:"current_generation" exn)

(** Canonical system/main UUID — seeded by migrations/001_branches.sql. *)
let system_main_id = "00000000-0000-0000-0000-000000000001"

(** Delete the (branch_id, name) row from function_defs. Used by
    (unbind name): removes the CURRENT branch's override so the name
    resolves via inheritance to the shadowed parent binding. Refuses
    to delete on system/main (the inheritance root). Returns true if
    a row was deleted, false if no branch-local row existed. *)
let delete_function (t : Store_db.t) (name : string) : bool =
  if t.branch_id = system_main_id then
    raise (Failure "unbind: cannot unbind on system/main")
  else
    match t.conn with
    | None -> false
    | Some conn ->
        (try
          (* tree is truth; reverse mirror deletes the function_defs row *)
          match Tree_store.delete_fn conn ~branch_id:t.branch_id ~name with
          | Ok _ -> true
          | Error _ -> false
        with exn -> Store_db.reraise ~op:"delete_function" exn)

(** branching.pin-hygiene: (prune-synced). Removes every SYNCED FN pin on
    the CURRENT branch — pins whose body is canonically identical to the
    parent-chain body (contentless pin noise: historical full-copy forks,
    personal load-library upserts, post-promote residue). ahead /
    ahead-new / diverged pins are untouched (they carry a real diff);
    types and routes are untouched (unbind is fn-only for v1). Deletion
    is unbind semantics: the parent binding is revealed, nothing is lost.
    system/main returns [] (a root pin can never be synced).

    The deletions run in ONE SERIALIZABLE transaction: deferred triggers
    (009 reverse mirror, 018-021 version shadow) flush once at commit,
    so a multi-thousand-pin sweep is a couple of SQL round trips, not a
    per-pin autocommit procession (prod sweep 2026-12-30: ~0.7s/pin
    one-shot -> sub-second for ~1.2k pins in-tx). Returns the names
    unpinned. *)
let prune_synced_fn_pins (t : Store_db.t) : string list =
  if t.branch_id = system_main_id then []
  else
    let rows = branch_status t ~branch_id:t.branch_id in
    let synced =
      List.filter_map
        (fun (r : branch_status_row) ->
          if r.st_kind = DiffFn && r.st_status = SSynced then
            Some r.st_name
          else None)
        rows
    in
    (match synced with
     | [] -> []
     | names ->
         (try
            Store_db.with_transaction t (fun conn ->
              match conn with
              | None -> []
              | Some conn ->
                  List.filter
                    (fun name ->
                      try
                        match
                          Tree_store.delete_fn conn ~branch_id:t.branch_id
                            ~name
                        with
                        | Ok _ -> true
                        | Error _ -> false
                      with exn ->
                        (* PROBE (i-1788671060-2 keep): per-pin batch
                           semantics — one un-prunable pin must not abort
                           the prune of the others; it stays a pin and the
                           failure is logged. *)
                        Printf.eprintf
                          "[store] prune_synced_fn_pins %s: %s\n" name
                          (Printexc.to_string exn);
                        false)
                    names)
          with exn -> Store_db.reraise ~op:"prune_synced_fn_pins" exn))

(** branch-ops STATUS ROW MAPPING (branching-ast-ergonomics branch-ops,
    T3 handoff): project what Store.branch_status read onto the pure
    algebra's status_row so branch/pull consumes A.pull_rows — the ONE
    pull-set computation. Field map: st_kind→r_kind ("fn"|"type"|"route"),
    st_name→r_name, st_own→r_own, st_branch_hash→r_b, st_parent_hash→r_p,
    st_base_hash→r_a. The resolved b/p/a hashes are exactly what the
    algebra's classify consumes. *)
let status_row_of (r : branch_status_row) : Branch_algebra.status_row =
  { Branch_algebra.r_kind =
      (match r.st_kind with
       | DiffFn -> "fn"
       | DiffType -> "type"
       | DiffRoute -> "route");
    r_name = r.st_name;
    r_own = r.st_own;
    r_b = r.st_branch_hash;
    r_p = r.st_parent_hash;
    r_a = r.st_base_hash }

(** branch-ops STATUS REPORT (branch/status face): the pure fold over a
    Store.branch_status read. The classification is NEVER re-derived here
    — the rows ARE the store's classification (the ONE classifier, read
    from the store, never the session snapshot — 2026-10-05/06 stale-
    counter incidents); this only counts and shapes the worklist.

    counts: all six statuses, always present (zero included), so callers
    can render a stable panel. worklist: the DIVERGED rows in store order
    — the names needing a human decision (never auto-resolved).
    pins: the per-pin view worth rendering — every OWN pin plus every
    non-clean row; the clean non-own bulk (the inherited defaults, many
    thousands on a garden) is collapsed into counts. *)
type status_report = {
  counts : (string * int) list;      (* all six, fixed order *)
  worklist : branch_status_row list; (* diverged rows, store order *)
  pins : branch_status_row list;     (* own ∨ non-clean rows *)
}

let status_statuses = [ "clean"; "ahead-new"; "ahead"; "behind"; "diverged"; "synced" ]

let status_report (rows : branch_status_row list) : status_report =
  let count s =
    List.length
      (List.filter
         (fun (r : branch_status_row) ->
            String.equal (st_status_s r.st_status) s)
         rows)
  in
  { counts = List.map (fun s -> (s, count s)) status_statuses;
    worklist =
      List.filter (fun (r : branch_status_row) -> r.st_status = SDiverged) rows;
    pins =
      List.filter
        (fun (r : branch_status_row) ->
           r.st_own || r.st_status <> SClean)
        rows }


(** branch-ops PULL (branch/pull): every BEHIND OWN pin adopts the
    parent's version by UNBINDING the pin — the per-kind delete path
    (fn via Tree_store.delete_fn so the def journal records the remove;
    type/route via the tree-node path delete, whose 009 reverse mirror
    cleans the scaffolding row) — NEVER a body copy: a copied body would
    write a NEW pin (pin hygiene — the pin would be "synced" noise
    instead of inheritance). The pull set is A.pull_rows over the mapped
    store rows: exactly the OWN pins the ONE classify table renders
    Behind. Rows WITHOUT an own pin classify Behind too when the parent
    moved since the fork, but there is no pin to unbind — the branch
    already inherits the parent's body live — so they are never adopted
    (and never pinned by the pull). Diverged pins are untouched
    (obituary rule: no silent reversals); ahead/ahead-new/synced/clean
    likewise.

    The deletions run in ONE SERIALIZABLE transaction (same shape as
    prune_synced_fn_pins: deferred mirrors flush once at commit); a
    per-pin failure is logged and skipped, never aborting the sweep.
    system/main returns ([], []) (no parent — nothing can be behind a
    root; also the hard stop before any delete on the inheritance root).
    Returns (pulled, skipped): (kind, name) pairs, pulled = pins actually
    unbound, skipped = diverged rows left alone. *)
let pull_behind_pins (t : Store_db.t) ~(branch_id : string)
  : (string * string) list * (string * string) list =
  if branch_id = system_main_id then ([], [])
  else
    let rows = branch_status t ~branch_id in
    let behind = Branch_algebra.pull_rows (List.map status_row_of rows) in
    let skipped =
      List.filter_map
        (fun (r : branch_status_row) ->
           if r.st_status = SDiverged then
             Some
               ( (match r.st_kind with
                  | DiffFn -> "fn"
                  | DiffType -> "type"
                  | DiffRoute -> "route")
               , r.st_name )
           else None)
        rows
    in
    let pulled =
      match behind with
      | [] -> []
      | behind -> (
          try
            Store_db.with_transaction t (fun conn ->
                match conn with
                | None -> []
                | Some conn ->
                    List.filter_map
                      (fun (r : Branch_algebra.status_row) ->
                         let unbound =
                           match r.Branch_algebra.r_kind with
                           | "fn" -> (
                               match
                                 Tree_store.delete_fn conn ~branch_id
                                   ~name:r.Branch_algebra.r_name
                               with
                               | Ok _ -> true
                               | Error _ -> false)
                           | "type" ->
                               Tree_store.delete_path conn
                                 ~path:(Tree_store.type_path ~branch_id
                                          ~name:r.Branch_algebra.r_name)
                                 ~recursive:false
                               > 0
                           | "route" ->
                               Tree_store.delete_path conn
                                 ~path:(Tree_store.route_path ~branch_id
                                          ~route:r.Branch_algebra.r_name)
                                 ~recursive:false
                               > 0
                           | _ -> false
                         in
                         if unbound then begin
                           (* route table dirty for live sessions (the fn
                              journal fires inside delete_fn; types ride
                              the def_gen stamp backstop). *)
                           if r.Branch_algebra.r_kind = "route" then
                             Def_journal.record_routes ~branch_id;
                           Some (r.Branch_algebra.r_kind,
                                 r.Branch_algebra.r_name)
                         end
                         else begin
                           Printf.eprintf "[store] pull_behind_pins %s:%s: unbind failed\n"
                             r.Branch_algebra.r_kind r.Branch_algebra.r_name;
                           None
                         end)
                      behind)
          with exn -> Store_db.reraise ~op:"pull_behind_pins" exn)
    in
    (pulled, skipped)

(** Temporarily rebind [t.branch_id] for the duration of [f], then restore.
    Used so seed_stdlib can write package defaults to system/main without
    polluting the user's personal branch. *)
let with_branch (t : Store_db.t) ~(branch_id : string) (f : unit -> 'a) : 'a =
  let old = t.branch_id in
  t.branch_id <- branch_id;
  Fun.protect ~finally:(fun () -> t.branch_id <- old) f

(** Ensure a branch row exists; create an EMPTY child (parent pointer only)
    if missing. Does NOT copy function_defs/types/routes — inheritance via
    the recursive CTE makes parent defs visible, and personal overrides are
    just rows on the child. This is the right shape for user/personal. *)
let ensure_branch (t : Store_db.t) ~(parent_id : string) ~(owner : string)
    ~(name : string) : string option =
  let existing = lookup_branch_id_by_name t ~owner ~name in
  match existing with
  | Some id -> (Some id)
  | None ->
      (match t.conn with
       | None -> None
       | Some conn ->
           (try
      let sql =
            "INSERT INTO branches (id, parent_id, owner, name, base_gen) " ^
            "VALUES (gen_random_uuid(), $1, $2, $3, " ^
            "        COALESCE((SELECT generation FROM branch_generations " ^
            "                  WHERE branch_id = $1), 0)) " ^
            "ON CONFLICT (owner, name) DO UPDATE SET name = EXCLUDED.name " ^
            "RETURNING id::text" in
               let rows =
                 Store_db.exec conn
                   ~params:[ Pgx.Value.of_string parent_id;
                             Pgx.Value.of_string owner;
                             Pgx.Value.of_string name ]
                   sql
               in
               (match rows with
                | [ [ id_cell ] ] -> (Pgx.Value.to_string id_cell)
                | _ ->
                    (* Race: another image created it; re-lookup. *)
                    lookup_branch_id_by_name t ~owner ~name)
    with exn ->
      (* Narrow probe-recovery (i-1788671060-2 keep): only a genuine
         unique race re-looks-up (the loser of a concurrent create).
         ON CONFLICT DO UPDATE above already absorbs the common insert
         race; every other failure is real and propagates — a failed
         create must not masquerade as "some other branch id". *)
      if Store_db.is_unique_violation exn then
        lookup_branch_id_by_name t ~owner ~name
      else Store_db.reraise ~op:"ensure_branch" exn))

(* Fork a branch: create an EMPTY lens with parent_id as its parent.
   one-tree P5 / branching.personal-workspace: NO copy of code rows.
   Inheritance is the recursive-CTE / path-prefix walk; child pins are
   rows written later on the child. Data stays shared (branching.data).
   Returns the new branch_id. Single SERIALIZABLE insert. *)
(* Persist a route binding: (route "/path" 'handler-fn-name).
   INSERT ... ON CONFLICT (branch_id, route) DO UPDATE — so re-defining
   a route overrides the existing binding. *)
let normalize_visibility (v : string) : string =
  match String.lowercase_ascii (String.trim v) with
  | "public" -> "public"
  | _ -> "private"

(** Persist a route. [visibility_opt]:
    - Some v → set visibility (public|private)
    - None → on INSERT default private; on UPDATE keep existing visibility
      (handler-only re-register does not clobber public). *)
let register_route (t : Store_db.t) ~(route : string) ~(handler : string)
    ?visibility ()
  : unit =
  match t.conn with
  | None -> ()
  | Some conn ->
      (try
      let vis =
            match visibility with
            | Some v -> normalize_visibility v
            | None -> "private"
          in
          ignore
            (Tree_store.upsert_route conn ~branch_id:t.branch_id ~route
               ~handler ~visibility:vis)
    with exn -> Store_db.reraise ~op:"register_route" exn)

(* Branch-id-parameterized variant of [list_routes]: list all route bindings
   visible over [branch_id]'s chain WITHOUT checkout (closest ancestor first). *)
let list_routes_at (t : Store_db.t) ~(branch_id : string)
    : (string * string * string) list =
  match t.conn with
  | None -> []
  | Some conn ->
      (try
      let sql =
            Store_common.chain_sql ("SELECT vb.route, vb.handler, " ^
            "COALESCE(vb.visibility, 'private') " ^
            "FROM " ^ Store_common.rt_rel () ^ " vb " ^
            "JOIN chain ON vb.branch_id = chain.id " ^
            "ORDER BY chain.depth ASC") in
          let rows =
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string branch_id ]
              sql
          in
          (List.filter_map
               (fun row ->
                 match row with
                 | [ route_c; handler_c; vis_c ] ->
                     (match Pgx.Value.to_string route_c,
                             Pgx.Value.to_string handler_c with
                      | Some r, Some h ->
                          let vis =
                            match Pgx.Value.to_string vis_c with
                            | Some v -> normalize_visibility v
                            | None -> "private"
                          in
                          Some (r, h, vis)
                      | _ -> None)
                 | _ -> None)
               rows)
    with exn -> Store_db.reraise ~op:"list_routes" exn)

(* List all route bindings visible to this branch (recursive-CTE walk,
   same as list_function_names — annotations from ancestors are visible
   via inheritance, child's definition OVERRIDES parent's). Returns
   (route, handler, visibility) ordered with closest ancestor first. *)
(** session-freshness fix 1 (borge/session-freshness.borg): ONE route's
    binding as the branch RESOLVES it — closest ancestor first over the
    chain, the rule [list_routes_at] folds in memory over the whole chain.
    The session's in-memory route table is a snapshot of these rows plus
    the session's own binds; dispatch calls here on a MISS so a route bound
    in another session (an agent's bind, or one made before a restart)
    still resolves. Read-only, one row; None when no row is visible.
    Bindings stay per-branch (no cross-branch route sharing). *)
let lookup_route_visible (t : Store_db.t) ~(route : string)
  : (string * string) option =
  match t.conn with
  | None -> None
  | Some conn ->
      (try
         let sql =
           Store_common.chain_sql
             ("SELECT vb.handler, COALESCE(vb.visibility, 'private') "
             ^ "FROM " ^ Store_common.rt_rel () ^ " vb "
             ^ "JOIN chain ON vb.branch_id = chain.id "
             ^ "WHERE vb.route = $2 ORDER BY chain.depth ASC LIMIT 1")
         in
         let rows =
           Store_db.exec conn
             ~params:[ Pgx.Value.of_string t.branch_id;
                       Pgx.Value.of_string route ]
             sql
         in
         match rows with
         | [ [ h_c; v_c ] ] -> (
             match Pgx.Value.to_string h_c with
             | Some handler ->
                 let visibility =
                   match Pgx.Value.to_string v_c with
                   | Some v -> normalize_visibility v
                   | None -> "private"
                 in
                 Some (handler, visibility)
             | None -> None)
         | _ -> None
       with exn -> Store_db.reraise ~op:"lookup_route_visible" exn)

(** True when [handler] has at least one effective (closest-ancestor-wins)
    public route binding on [t]'s branch chain. Fail-closed on error? No —
    propagates DB error via [Store_db.reraise]; returns [false] when
    [conn = None]. *)
let is_handler_public (t : Store_db.t) ~(handler : string) : bool =
  match t.conn with
  | None -> false
  | Some conn ->
      (try
         let sql =
           Store_common.chain_sql
             (", effective AS ("
             ^ "SELECT DISTINCT ON (vb.route) vb.route, vb.handler, "
             ^ "COALESCE(vb.visibility, 'private') AS visibility "
             ^ "FROM " ^ Store_common.rt_rel () ^ " vb "
             ^ "JOIN chain ON vb.branch_id = chain.id "
             ^ "ORDER BY vb.route, chain.depth ASC) "
             ^ "SELECT 1 FROM effective "
             ^ "WHERE handler = $2 AND visibility = 'public' LIMIT 1")
         in
         let rows =
           Store_db.exec conn
             ~params:[ Pgx.Value.of_string t.branch_id;
                       Pgx.Value.of_string handler ]
             sql
         in
         rows <> []
       with exn -> Store_db.reraise ~op:"is_handler_public" exn)

let list_routes (t : Store_db.t) : (string * string * string) list =
  list_routes_at t ~branch_id:t.branch_id

(* ---- type_defs ----

   Per spec [storage.types]: user declares a type with (deftype 'name
   field1 field2 ...). The declaration is INSERTed into type_defs with
   branch_id = current branch and fields = JSON array of strings (the
   field names, in declared order).

   The data DOESN'T live in a per-type table: packed in migration 003's
   note that generating one PG table per Lisp type would require
   runtime DDL breaking additive-migrations-only. Instead, all data
   rows are stored in the shared data_rows(type_name, fields jsonb)
     table, and type_defs is pure declaration metadata, load-bearing at
     the datum write boundary (crud.ml check_type_fields rejects an
     undeclared type_name; declarative fields are validated).

   The recursive-CTE override walk applies to type_defs the same as
   function_defs / view_bindings: ancestors' types are visible, child's
   definition wins on name conflict. *)

let parse_field_specs_json (fs : string) : Tree_store.field_spec list =
  try Tree_store.field_specs_of_json (Yojson.Safe.from_string fs)
  with _ -> []

let parse_fields_json (fs : string) : string list =
  List.map (fun (s : Tree_store.field_spec) -> s.field_name)
    (parse_field_specs_json fs)

let parse_pg_bool (s : string) : bool =
  match String.lowercase_ascii (String.trim s) with
  | "t" | "true" | "1" -> true
  | _ -> false

let lookup_type_schema_and_specs_on_conn (conn : Store_db.conn)
    ~(branch_id : string) ~(own_only : bool) ~(name : string)
    : (Tree_store.type_schema * Tree_store.field_spec list) option =
  (* Read directly from tree_nodes.payload (with type_defs fallback for
     pre-054 rows) so migrated/schema_vers writes are immediately visible
     inside the same transaction before deferred mirror triggers fire. *)
  let sql =
    if own_only then
      "SELECT (n.payload->'body')::text, " ^
      "       COALESCE((n.payload->>'schema_vers')::integer, raw_td.schema_vers, 1)::text, " ^
      "       COALESCE((n.payload->>'migrated')::boolean, raw_td.migrated, " ^
      "                tree_path_branch(n.path) = '" ^ system_main_id ^ "'::uuid)::text " ^
      "FROM tree_nodes n " ^
      "LEFT JOIN type_defs raw_td " ^
      "  ON raw_td.branch_id = tree_path_branch(n.path) AND raw_td.name = n.def_name " ^
      "WHERE n.kind = 'type' " ^
      "  AND tree_path_branch(n.path) = $1::uuid AND n.def_name = $2 " ^
      "LIMIT 1"
    else
      Store_common.chain_sql
        ("SELECT (n.payload->'body')::text, " ^
         "       COALESCE((n.payload->>'schema_vers')::integer, raw_td.schema_vers, 1)::text, " ^
         "       COALESCE((n.payload->>'migrated')::boolean, raw_td.migrated, " ^
         "                tree_path_branch(n.path) = '" ^ system_main_id ^ "'::uuid)::text " ^
         "FROM tree_nodes n " ^
         "JOIN chain ON tree_path_branch(n.path) = chain.id " ^
         "LEFT JOIN type_defs raw_td " ^
         "  ON raw_td.branch_id = tree_path_branch(n.path) AND raw_td.name = n.def_name " ^
         "WHERE n.kind = 'type' AND n.def_name = $2 " ^
         "ORDER BY chain.depth ASC LIMIT 1")
  in
  let rows =
    Store_db.exec conn
      ~params:[ Pgx.Value.of_string branch_id; Pgx.Value.of_string name ]
      sql
  in
  match rows with
  | [ [ fields_c; vers_c; mig_c ] ] -> (
      match
        ( Pgx.Value.to_string fields_c
        , Pgx.Value.to_string vers_c
        , Pgx.Value.to_string mig_c )
      with
      | Some fs, Some vs, Some ms ->
          let specs = parse_field_specs_json fs in
          let schema =
            { Tree_store.fields =
                List.map (fun (s : Tree_store.field_spec) -> s.field_name) specs
            ; schema_vers = Option.value ~default:1 (int_of_string_opt vs)
            ; migrated = parse_pg_bool ms
            }
          in
          Some (schema, specs)
      | _ -> None)
  | _ -> None

let lookup_type_schema_on_conn (conn : Store_db.conn) ~(branch_id : string)
    ~(own_only : bool) ~(name : string) : Tree_store.type_schema option =
  Option.map fst
    (lookup_type_schema_and_specs_on_conn conn ~branch_id ~own_only ~name)

(** Look up the effective type schema (fields, schema_vers, migrated) visible
    to the current branch via the recursive CTE walk. *)
let lookup_type_schema (t : Store_db.t) ~(name : string)
    : Tree_store.type_schema option =
  match t.conn with
  | None -> None
  | Some conn -> (
      try
        lookup_type_schema_on_conn conn ~branch_id:t.branch_id
          ~own_only:false ~name
      with exn -> Store_db.reraise ~op:"lookup_type_schema" exn)

(** Look up system/main's current migrated type schema for [name]. *)
let lookup_main_type_schema (t : Store_db.t) ~(name : string)
    : Tree_store.type_schema option =
  match t.conn with
  | None -> None
  | Some conn -> (
      try
        lookup_type_schema_on_conn conn ~branch_id:system_main_id
          ~own_only:true ~name
      with exn -> Store_db.reraise ~op:"lookup_main_type_schema" exn)

(** Look up system/main's current migrated typed field specs for [name]. *)
let lookup_main_type_specs (t : Store_db.t) ~(name : string)
    : Tree_store.field_spec list option =
  match t.conn with
  | None -> None
  | Some conn -> (
      try
        Option.map snd
          (lookup_type_schema_and_specs_on_conn conn ~branch_id:system_main_id
             ~own_only:true ~name)
      with exn -> Store_db.reraise ~op:"lookup_main_type_specs" exn)

let merge_field_specs ~(names : string list)
    ~(preferred : Tree_store.field_spec list)
    ~(fallback : Tree_store.field_spec list) : Tree_store.field_spec list =
  List.map
    (fun fname ->
       match
         List.find_opt
           (fun (s : Tree_store.field_spec) -> String.equal s.field_name fname)
           preferred
       with
       | Some s -> s
       | None -> (
           match
             List.find_opt
               (fun (s : Tree_store.field_spec) ->
                  String.equal s.field_name fname)
               fallback
           with
           | Some s -> s
           | None ->
               { Tree_store.field_name = fname; field_type = Tree_store.TAny }))
    names

let persist_type_specs_checked (t : Store_db.t) ~(name : string)
    ~(specs : Tree_store.field_spec list) ~(author : string)
    : (unit, string) result =
  match t.conn with
  | None -> Ok ()
  | Some conn ->
      (try
          let fields =
            List.map (fun (s : Tree_store.field_spec) -> s.field_name) specs
          in
          let is_main = t.branch_id = system_main_id in
          let main_info =
            lookup_type_schema_and_specs_on_conn conn ~branch_id:system_main_id
              ~own_only:true ~name
          in
          let main_schema = Option.map fst main_info in
          let main_specs =
            match main_info with Some (_, ms) -> ms | None -> []
          in
          let planned =
            if is_main then
              match Tree_store.plan_type_migration ~main:main_schema ~proposal:fields with
              | Ok plan ->
                  let next_specs =
                    merge_field_specs ~names:plan.next_fields
                      ~preferred:specs ~fallback:main_specs
                  in
                  Ok (next_specs, plan.next_schema_vers, true)
              | Error msg -> Error (Printf.sprintf "deftype %s: %s" name msg)
            else
              (* Non-main branch proposes a type change (migrated=false).
                 Does NOT touch system/main or shared data tables until
                 explicitly migrated to main via migrate_type_proposal. *)
              let vers =
                match main_schema with
                | None -> 1
                | Some m ->
                    let added =
                      List.exists (fun f -> not (List.mem f m.fields)) fields
                    in
                    if added then m.schema_vers + 1 else m.schema_vers
              in
              Ok (specs, vers, false)
          in
          match planned with
          | Error msg -> Error msg
          | Ok (next_specs, next_vers, migrated) ->
              let fields_json =
                Yojson.Safe.to_string
                  (Tree_store.field_specs_to_json next_specs)
              in
              ignore
                (Tree_store.upsert_type ~migrated ~schema_vers:next_vers conn
                   ~branch_id:t.branch_id ~name ~fields_json ~author);
              ignore
                (Store_db.exec conn
                   ~params:
                     [ Pgx.Value.of_string (if migrated then "true" else "false")
                     ; Pgx.Value.of_string (string_of_int next_vers)
                     ; Pgx.Value.of_string t.branch_id
                     ; Pgx.Value.of_string name ]
                   "UPDATE type_defs SET migrated = $1::boolean, schema_vers = $2::int \
                    WHERE branch_id = $3 AND name = $4 \
                      AND (migrated IS DISTINCT FROM $1::boolean \
                           OR schema_vers IS DISTINCT FROM $2::int)");
              Ok ()
    with exn -> Store_db.reraise ~op:"persist_type" exn)

let persist_type_specs (t : Store_db.t) ~(name : string)
    ~(specs : Tree_store.field_spec list) ~(author : string) : unit =
  match persist_type_specs_checked t ~name ~specs ~author with
  | Ok () -> ()
  | Error msg -> invalid_arg msg

let persist_type_checked (t : Store_db.t) ~(name : string)
    ~(fields : string list) ~(author : string) : (unit, string) result =
  let specs =
    List.map
      (fun f -> { Tree_store.field_name = f; field_type = Tree_store.TAny })
      fields
  in
  persist_type_specs_checked t ~name ~specs ~author

let persist_type (t : Store_db.t) ~(name : string) ~(fields : string list)
    ~(author : string) : unit =
  match persist_type_checked t ~name ~fields ~author with
  | Ok () -> ()
  | Error msg -> invalid_arg msg

(** Migrate a branch's proposed [type_defs] entry for [name] onto system/main
    (borge/migrations.borg#migrations/branching-interaction).
    Enforces [migrations.additive-only] via [Tree_store.plan_type_migration],
    bumps [schema_vers], marks both main and the source proposal [migrated=true],
    and runs inside one SERIALIZABLE transaction. *)
let migrate_type_proposal (t : Store_db.t) ~(source_id : string)
    ~(name : string) ~(author : string)
    : (Tree_store.schema_proposal_plan, string) result =
  match t.conn with
  | None -> Error "no DB"
  | Some _ -> (
      try
        Store_db.with_transaction t (function
          | None -> Error "no DB"
          | Some conn -> (
              match
                lookup_type_schema_and_specs_on_conn conn ~branch_id:source_id
                  ~own_only:true ~name
              with
              | None ->
                  Error
                    (Printf.sprintf "no type proposal %s on source branch" name)
              | Some (prop, prop_specs) -> (
                  let main_info =
                    lookup_type_schema_and_specs_on_conn conn
                      ~branch_id:system_main_id ~own_only:true ~name
                  in
                  let main_schema = Option.map fst main_info in
                  let main_specs =
                    match main_info with Some (_, ms) -> ms | None -> []
                  in
                  match
                    Tree_store.plan_type_migration ~main:main_schema
                      ~proposal:prop.fields
                  with
                  | Error msg -> Error msg
                  | Ok plan ->
                      let next_specs =
                        merge_field_specs ~names:plan.next_fields
                          ~preferred:prop_specs ~fallback:main_specs
                      in
                      let fields_json =
                        Yojson.Safe.to_string
                          (Tree_store.field_specs_to_json next_specs)
                      in
                      ignore
                        (Tree_store.upsert_type ~migrated:true
                           ~schema_vers:plan.next_schema_vers conn
                           ~branch_id:system_main_id ~name ~fields_json
                           ~author);
                      ignore
                        (Store_db.exec conn
                           ~params:
                             [ Pgx.Value.of_string (string_of_int plan.next_schema_vers)
                             ; Pgx.Value.of_string system_main_id
                             ; Pgx.Value.of_string name ]
                           "UPDATE type_defs SET migrated = true, schema_vers = $1::int \
                            WHERE branch_id = $2 AND name = $3");
                      if source_id <> system_main_id then (
                        ignore
                          (Tree_store.upsert_type ~migrated:true
                             ~schema_vers:plan.next_schema_vers conn
                             ~branch_id:source_id ~name ~fields_json ~author);
                        ignore
                          (Store_db.exec conn
                             ~params:
                               [ Pgx.Value.of_string (string_of_int plan.next_schema_vers)
                               ; Pgx.Value.of_string source_id
                               ; Pgx.Value.of_string name ]
                             "UPDATE type_defs SET migrated = true, schema_vers = $1::int \
                              WHERE branch_id = $2 AND name = $3");
                        Tree_store.recompute_head_hash conn
                          ~branch_id:source_id);
                      Tree_store.recompute_head_hash conn
                        ~branch_id:system_main_id;
                      Ok plan)))
      with exn -> Store_db.reraise ~op:"migrate_type_proposal" exn)

(* List all type declarations visible to this branch via the recursive
   CTE override walk, preserving full typed field specs. *)
let list_type_specs (t : Store_db.t) : (string * Tree_store.field_spec list) list =
  match t.conn with
  | None -> []
  | Some conn ->
      (try
      let sql =
            Store_common.chain_sql ("SELECT td.name, td.fields::text FROM " ^ Store_common.ty_rel () ^ " td " ^
            "JOIN chain ON td.branch_id = chain.id " ^
            "ORDER BY chain.depth ASC") in
          let rows =
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string t.branch_id ]
              sql
          in
          (List.filter_map
               (fun row ->
                 match row with
                 | [ name_cell; fields_cell ] ->
                     (match Pgx.Value.to_string name_cell,
                             Pgx.Value.to_string fields_cell with
                      | Some name, Some fs ->
                          (try
                             let specs =
                               Tree_store.field_specs_of_json
                                 (Yojson.Safe.from_string fs)
                             in
                             Some (name, specs)
                           with _ -> None)
                      | _ -> None)
                 | _ -> None)
               rows)
    with exn -> Store_db.reraise ~op:"list_types" exn)

(* List all type declarations visible to this branch via the recursive
   CTE override walk. Returns (name, field_names) pairs with closest
   ancestor first; caller-side Hashtbl first-occurrence dedup wins. *)
let list_types (t : Store_db.t) : (string * string list) list =
  List.map
    (fun (name, specs) ->
      (name, List.map (fun (s : Tree_store.field_spec) -> s.field_name) specs))
    (list_type_specs t)

(** Typed field specs for a type visible on the current branch (CTE walk).
    None if the type is not declared. *)
let lookup_type_specs (t : Store_db.t) ~(name : string)
    : Tree_store.field_spec list option =
  let types = list_type_specs t in
  match List.find_opt (fun (n, _) -> n = name) types with
  | Some (_, specs) -> Some specs
  | None -> None

(** Field names for a type visible on the current branch (CTE walk).
    None if the type is not declared. *)
let lookup_type_fields (t : Store_db.t) ~(name : string) : string list option =
  match lookup_type_specs t ~name with
  | Some specs ->
      Some (List.map (fun (s : Tree_store.field_spec) -> s.field_name) specs)
  | None -> None

let fork_branch (t : Store_db.t) ~(parent_id : string) ~(owner : string)
    ~(child_name : string) : string option =
  (* one-tree P5: EMPTY LENS fork.
     Create a branch row with parent_id only — NO copy of function_defs /
     type_defs / view_bindings. Inheritance is the recursive-CTE / path-
     prefix walk (child shadows parent). Matches ensure_branch and
     branching.personal-workspace ("empty child of main"). Copy-on-fork
     froze inheritance and contradicted the lens model.
     tree_branches lens registry is maintained by the branches→tree
     deferred trigger (009). head_hash is recomputed (empty → null/empty).
     Single SERIALIZABLE tx; rollback-safe. *)
  (try
      Store_db.with_transaction t (fun conn ->
        match conn with
        | None -> None
        | Some conn ->
            let insert_branch_sql =
              "INSERT INTO branches (id, parent_id, owner, name, base_gen) " ^
              "VALUES (gen_random_uuid(), $1, $2, $3, " ^
              "        COALESCE((SELECT generation FROM branch_generations " ^
              "                  WHERE branch_id = $1), 0)) " ^
              "RETURNING id::text" in
            let rows =
              Store_db.exec conn
                ~params:[ Pgx.Value.of_string parent_id;
                          Pgx.Value.of_string owner;
                          Pgx.Value.of_string child_name ]
                insert_branch_sql
            in
            (match rows with
             | [ [ id_cell ] ] ->
                 (match Pgx.Value.to_string id_cell with
                  | Some new_branch_id ->
                      (* Refresh head_hash on the new empty lens (0 own nodes). *)
                      let () =
                        Tree_store.recompute_head_hash conn
                          ~branch_id:new_branch_id
                      in
                      (Some new_branch_id)
                  | None -> None)
             | _ -> None))
    with exn -> Store_db.reraise ~op:"fork_branch" exn)

(* Merge a source branch's function_defs into a target branch.

   Per spec [branching.merge]:
     (merge 'alice/experiment 'alice/main)
   -> copy all function_defs from source to target (upsert).
   Policy: admin-only merges to main; per-user can merge into their
   own branches. Policy is enforced at the Lisp intercept layer
   (session.ml); Store.merge_branch just does the SQL.

   branching.branch-status S3: status-driven merge. Into the source's
   PARENT: upsert ONLY names the source moved since base_gen that the
   parent did NOT also move (ahead-new / ahead); behind names would
   clobber the parent's newer work and are skipped; synced/clean names
   are already identical. DIVERGED names (both sides moved since the
   fork base) are NEVER auto-applied: they are returned in the conflict
   report and need an explicit human decision (obituary rule — no
   silent reversals; resolution is re-define + re-merge, not LWW).
   Any other target (no shared base): head-vs-head fallback — upsert
   source fns whose body differs from the target's own row, no report.
   Schema-merge for type_defs is deliberately not implemented: only
   main accepts schema changes, via special migration-governed merge.

   Wrapped in a SERIALIZABLE transaction via [Store_db.with_transaction] since
   it16 (previously best-effort atomic — carried-forward since it9). *)
type merge_result = {
  count : int;
  conflicts : string list;
}

(** T5 ast-merge (branching ast-merge): the eval-boundary three-way hook
    injected into [merge_branch]. Three OPAQUE jsonb fn bodies in —
    base (the fork-point body), ours (the source's own pin), theirs
    (the parent-chain live body) — and either the MERGED jsonb body out,
    or the conflict lines (each carrying the exact subtree path + both
    sides' values). The store NEVER decodes bodies itself: the AST codec
    and the pure merge3 live at the eval boundary (store-split
    opaque-body contract, scripts/verify_store_split.sh — no
    Pricklypear_lisp references in store_*.ml). With no hook injected
    the merge keeps the pre-T5 behavior: diverged names come back as
    plain name-level conflicts, bodies untouched. *)
type merge3_hook =
  base:string -> ours:string -> theirs:string ->
  (string, string list) result

(* ---- T5 ast-merge: diverged fn rows through the injected merge3 ---- *)

(** The three opaque jsonb bodies of one diverged fn name, plus the
    author/doc/package metadata the merged-body upsert copies from the
    source row (same fields the ahead-copy upsert carries over).
      ours   = the source branch's own pin row (function_defs) — diverged
               implies own=true, so the row exists;
      theirs = the parent-chain LIVE body, closest ancestor wins (the
               anc walk of branch_status_conn's p_res, bodies read from
               the function_defs mirror — the 009 mirror keeps it in
               lockstep with tree live rows, and fn deletes remove the
               row, so a JOIN is live-only, tombstone-free);
      base   = the fork-point body via the branch-status read path — the
               exact a_res walk (tree_versions at the direct parent,
               gen <= base_gen; deeper ancestors unbounded; per-depth
               newest gen; tombstone-filtered AFTER per-depth head
               selection; closest depth wins). BASE AT BASE_GEN, never
               head — a head-base would manufacture conflicts (the
               classic three-way bug). *)
type diverged_bodies = {
  d_ours : string;
  d_theirs : string;
  d_base : string;
}

let diverged_fn_bodies (conn : Store_db.conn) ~(source_id : string)
    ~(name : string) : (diverged_bodies, string) result =
  let one ~what sql params =
    match Store_db.exec conn ~params sql with
    | [ [ c ] ] -> (match Pgx.Value.to_string c with
        | Some s -> Ok s
        | None -> Error (what ^ ": null body"))
    | _ -> Error (what ^ ": no row")
  in
  (* ours: the source's own pin row (tree_function_defs projection). *)
  let ours =
    one ~what:(name ^ ": own pin")
      ("SELECT body::text FROM " ^ Store_common.fn_rel () ^ " WHERE branch_id = $1 AND name = $2")
      [ Pgx.Value.of_string source_id; Pgx.Value.of_string name ]
  in
  (* theirs: parent-chain live body, closest depth wins (tree_function_defs). *)
  let theirs =
    one ~what:(name ^ ": parent body")
      (Store_common.chain_sql
         (", anc AS ( " ^
          "  SELECT c.depth, fd.body " ^
          "  FROM chain c " ^
          "  JOIN " ^ Store_common.fn_rel () ^ " fd ON fd.branch_id = c.id " ^
          "  WHERE c.depth >= 1 AND fd.name = $2 " ^
          ") SELECT body::text FROM anc ORDER BY depth ASC LIMIT 1"))
      [ Pgx.Value.of_string source_id; Pgx.Value.of_string name ]
  in
  (* base: the fork-point body (mirrors a_res exactly — see the type
     comment). depth 1 is the direct parent, bounded by the source's
     base_gen; deeper ancestors contribute their full head (the
     documented status approximation). tree_versions.body is the NODE
     ENVELOPE ({v,doc,body}); the AST is payload->'body' (the same
     unwrap node_of_row does; hash domain = digest(payload->'body')).
     The tombstone marker lives at the ENVELOPE top level (019/020), so
     the filter reads the envelope while the value unwraps it. *)
  let base =
    one ~what:(name ^ ": base body")
      (Store_common.chain_sql
         (", vers_base AS ( " ^
          "  SELECT c.depth, v.gen, v.body " ^
          "  FROM tree_versions v " ^
          "  JOIN chain c ON c.id = v.branch_id " ^
          "  WHERE v.kind = 'fn' " ^
          "    AND (string_to_array(v.path::text, '.'))[4] = " ^
          "        tree_enc_label($2) " ^
          "    AND (c.depth > 1 OR v.gen <= (SELECT COALESCE(base_gen, 0) " ^
          "         FROM branches WHERE id = $1)) " ^
          "), heads_base AS ( " ^
          "  SELECT DISTINCT ON (depth) depth, gen, body " ^
          "  FROM vers_base ORDER BY depth, gen DESC " ^
          ") SELECT (body->'body')::text FROM heads_base " ^
          "WHERE depth >= 1 AND (body->>'_tombstone') IS NULL " ^
          "ORDER BY depth ASC LIMIT 1"))
      [ Pgx.Value.of_string source_id; Pgx.Value.of_string name ]
  in
  match ours, theirs, base with
  | Ok d_ours, Ok d_theirs, Ok d_base -> Ok { d_ours; d_theirs; d_base }
  | Error e, _, _ | _, Error e, _ | _, _, Error e -> Error e

(** Attempt the three-way merge of ONE diverged fn name (inside the
    merge transaction).
      Ok name  = the merged body was upserted into the target and the
                 source's pin was UNBOUND (the resolved body subsumes
                 the pin — the pull/unbind lifecycle, T4: a kept pin
                 would hold the pre-merge body, re-classify as ahead
                 once base_gen advances, and a re-merge would clobber
                 theirs' subtree back to base).
      Error ls = conflict lines (subtree paths + both sides' values from
                 the hook) or the reason the three-way could not run
                 (missing own pin / parent body / fork-point base — no
                 base means no three-way, the name-level conflict of the
                 pre-T5 behavior), each prefixed with the name. *)
let merge_diverged_fn (conn : Store_db.conn) (hook : merge3_hook)
    ~(source_id : string) ~(target_id : string) ~(name : string) :
  (string, string list) result =
  let conflict_line reason = [ Printf.sprintf "%s: %s" name reason ] in
  match diverged_fn_bodies conn ~source_id ~name with
  | Error e -> Error (conflict_line e)
  | Ok b -> (
      match hook ~base:b.d_base ~ours:b.d_ours ~theirs:b.d_theirs with
      | Error lines ->
          Error (List.map (fun l -> Printf.sprintf "%s: %s" name l) lines)
      | Ok merged_json ->
          (* Phase 3 tree-truth merge: read source metadata from
             tree_function_defs, write merged body directly to target via
             Tree_store.upsert_fn, and unbind source pin via Tree_store.delete_fn. *)
          let meta_rows =
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string source_id; Pgx.Value.of_string name ]
              ("SELECT author, doc, package FROM " ^ Store_common.fn_rel ()
               ^ " WHERE branch_id = $1 AND name = $2 LIMIT 1")
          in
          (match meta_rows with
           | [ [ author_c; doc_c; pkg_c ] ] ->
               let author = Option.value ~default:"system" (Pgx.Value.to_string author_c) in
               let doc = Pgx.Value.to_string doc_c in
               let package = Pgx.Value.to_string pkg_c in
               ignore
                 (Tree_store.upsert_fn ?package conn ~branch_id:target_id
                    ~name ~body_json:merged_json ~author ~doc);
               ignore (Tree_store.delete_fn conn ~branch_id:source_id ~name);
               Ok name
           | _ ->
               Error
                 (conflict_line
                    "source pin row vanished mid-merge; merged body not applied")))

(* ---- branch diff (branching.diff) ---- *)

type diff_status = DiffAdded | DiffRemoved | DiffModified

(** One divergent row across two branches' effective views. [from_body]/
    [to_body] are the RAW stored texts (fn: the jsonb AST body; types: the
    fields JSON; routes: the handler) — opaque-body contract,
    i-1788671083-c: pretty-printing + AST parsing happen at the rendering
    boundary via [Ast.expr_of_body_json] / [Reader.pp_expr].
    [from_updated]/[to_updated] are ISO timestamps (None when the side is
    absent).

    Scope = merge scope: function_defs + type_defs + view_bindings;
    NEVER data_rows (shared, branch-free). *)
type branch_diff_row = {
  diff_name : string;
  diff_kind : diff_kind;
  diff_status : diff_status;
  from_body : string option;
  to_body : string option;
  from_updated : string option;
  to_updated : string option;
}

(** Format merge result for the (merge ...) prim / UI. *)
let format_merge_result (r : merge_result) : string =
  match r.conflicts with
  | [] -> Printf.sprintf "merged %d rows" r.count
  | cs ->
      Printf.sprintf "merged %d rows (%d conflicts: %s)"
        r.count (List.length cs) (String.concat ", " cs)

let merge_branch ?merge3 (t : Store_db.t) ~(source_id : string)
    ~(target_id : string) : merge_result option =
  (* Is this a merge into the source's direct parent? Read BEFORE the tx
     (the value is stable); the base advance runs AFTER the tx commits,
     because the deferred gen-bump triggers (017/019) fire at COMMIT —
     reading branch_generations inside the tx sees the PRE-merge counter. *)
  let src_parent =
    match t.conn with
    | None -> None
    | Some conn -> (
        match
          Store_db.exec conn
            ~params:[ Pgx.Value.of_string source_id ]
            "SELECT parent_id::text FROM branches WHERE id = $1"
        with
        | [ [ c ] ] -> Pgx.Value.to_string c
        | _ -> None)
  in
  let is_parent_merge = src_parent = Some target_id in
  let merged =
    try
      Store_db.with_transaction t (fun conn ->
        match conn with
        | None -> None  (* no DB; can't merge *)
        | Some conn ->
            (* branching.branch-status S3: status-driven merge.
               [is_parent_merge] was resolved before the tx (see above). *)
            let names, merged_names, conflicts =
              if is_parent_merge then begin
                let rows = branch_status_conn conn ~branch_id:source_id in
                let fns =
                  List.filter (fun r -> r.st_kind = DiffFn) rows in
                (* DIVERGED handling depends on the injected hook.
                   Without one (pre-T5 callers: promote, tests), diverged
                   names come back as plain name conflicts, bodies
                   untouched. With the eval-boundary merge3 hook (T5,
                   branching ast-merge), each diverged fn row attempts a
                   three-way merge against the fork-point base:
                   cleanly-merged rows apply BOTH sides' edits (the
                   merged body is upserted into the target by
                   [merge_diverged_fn], the source pin unbound — the
                   resolved body subsumes the pin); conflicting rows
                   come back as conflict lines with the exact subtree
                   paths. Never auto-applied, never LWW — the merged
                   body keeps BASE at conflicted subtrees, and a
                   conflicted name's target row is untouched. *)
                let ups =
                  List.filter_map
                    (fun r ->
                      match r.st_status with
                      | SAheadNew | SAhead -> Some r.st_name
                      | _ -> None)
                    fns
                in
                let diverged =
                  List.filter (fun r -> r.st_status = SDiverged) fns
                in
                (match merge3 with
                 | None ->
                     (ups, [], List.map (fun r -> r.st_name) diverged)
                 | Some hook ->
                     let merged, conf =
                       List.fold_left
                         (fun (merged, conf) (r : branch_status_row) ->
                           match
                             merge_diverged_fn conn hook ~source_id
                               ~target_id ~name:r.st_name
                           with
                           | Ok name -> (name :: merged, conf)
                           | Error lines -> (merged, conf @ lines))
                         ([], []) diverged
                     in
                     (ups, merged, conf))
              end
              else begin
                let sql =
                  "SELECT s.name FROM " ^ Store_common.fn_rel () ^ " s " ^
                  "WHERE s.branch_id = $1 AND NOT EXISTS ( " ^
                  "  SELECT 1 FROM " ^ Store_common.fn_rel () ^ " x " ^
                  "  WHERE x.branch_id = $2 AND x.name = s.name " ^
                  "  AND x.body IS NOT DISTINCT FROM s.body) " ^
                  "ORDER BY s.name" in
                let rows =
                  Store_db.exec conn
                    ~params:[ Pgx.Value.of_string source_id;
                              Pgx.Value.of_string target_id ]
                    sql
                in
                (List.filter_map
                   (function [ c ] -> Pgx.Value.to_string c | _ -> None)
                   rows,
                 [], [] (* no shared base: no conflict report *))
              end
            in
            (* Phase 3 tree-truth merge copy: read ahead names from
               tree_function_defs and upsert onto target via Tree_store.upsert_fn. *)
            let count =
              List.fold_left
                (fun acc name ->
                  let src_rows =
                    Store_db.exec conn
                      ~params:[ Pgx.Value.of_string source_id;
                                Pgx.Value.of_string name ]
                      ("SELECT body::text, author, doc, package FROM "
                       ^ Store_common.fn_rel ()
                       ^ " WHERE branch_id = $1 AND name = $2 LIMIT 1")
                  in
                  match src_rows with
                  | [ [ body_c; author_c; doc_c; pkg_c ] ] -> (
                      match Pgx.Value.to_string body_c, Pgx.Value.to_string author_c with
                      | Some body_json, Some author ->
                          let doc = Pgx.Value.to_string doc_c in
                          let package = Pgx.Value.to_string pkg_c in
                          (match
                             Tree_store.upsert_fn ?package conn
                               ~branch_id:target_id ~name ~body_json ~author ~doc
                           with
                           | Ok _ -> acc + 1
                           | Error _ -> acc)
                      | _ -> acc)
                  | _ -> acc)
                0 names
            in
            let count = count + List.length merged_names in
            (* tmp/eval-fast-path: merge writes scaffolding directly (the
               deferred mirror reaches tree_nodes) — journal the names so
               sessions on the target chain rebind only these. Merged
               diverged names journal like any other applied name (the
               source-side unbind journals its own remove inside
               delete_fn). *)
            List.iter (fun name -> Def_journal.record_upsert ~branch_id:target_id ~name)
              (names @ merged_names);
            (* Advance the source's merge base AFTER commit (see above):
               post-commit, branch_generations carries the merge's own
               bump, so base_gen lands on the parent's true head — git's
               moving merge-base. Only meaningful for parent-merges;
               promote deliberately does NOT advance. *)
            let () = Tree_store.recompute_head_hash conn ~branch_id:target_id in
            (Some { count; conflicts }))
    with exn -> Store_db.reraise ~op:"merge_branch" exn
  in
  let () =
    if is_parent_merge then
        match merged with
        | Some r -> (
            match t.conn with
            | None -> ()
            | Some conn ->
                if r.conflicts <> [] then
                  (* 6998a14e: an UNRESOLVED merge (diverged rows reported as
                     conflicts, bodies untouched) must NOT advance the
                     fork-point base. Advancing would re-classify the
                     still-diverged names as ahead on the next merge, and the
                     ahead-copy loop would land the source bodies without
                     merge3 ever running - the two-merge silent-land path.
                     jj/git semantics: the merge base moves only when the
                     merge resolved cleanly. *)
                  Printf.eprintf
                    "[store] merge base NOT advanced: %d unresolved conflict(s)\n%!"
                    (List.length r.conflicts)
                else
                  (try
                     let _ =
                       Store_db.exec conn
                         ~params:[
                           Pgx.Value.of_string source_id;
                           Pgx.Value.of_string target_id;
                         ]
                         ("UPDATE branches SET base_gen = COALESCE( " ^
                          "  (SELECT generation FROM branch_generations " ^
                          "    WHERE branch_id = $2), 0) WHERE id = $1")
                     in
                     ()
                   with exn ->
                     (* PROBE (i-1788671060-2 keep): best-effort post-merge
                        bookkeeping — the merge already landed; a stale merge
                        base only makes the NEXT merge re-diff
                        (conservative). *)
                     Printf.eprintf "[store] merge base advance: %s\n"
                       (Printexc.to_string exn)))
        | None -> ()
  in
  merged

(** Branch diff (branching.diff). Compares the EFFECTIVE views of two
    branches (closest-ancestor-wins walk per branch, deduped) across
    function_defs + type_defs + view_bindings, and classifies each
    divergent name as added / removed / modified.

    Read-only (NO writes) — matches the read-path style of
    [list_function_names_meta] (plain [Store_db.exec], no transaction). Scope
    mirrors [merge_branch]: never data_rows. *) 
let diff_branches (t : Store_db.t) ~(from_id : string) ~(to_id : string)
  : branch_diff_row list =
  match t.conn with
  | None -> []
  | Some conn ->
      (try
          (* chain_from / chain_to: parent walks for each branch.  Each
             side's *effective* rows are deduped (row_number depth-ASC,
             keep first = closest wins), then FULL OUTER JOINed on the
             key so added/removed/modified fall out naturally.  The body
             payload differs per table (fn=body, type=fields, route=
             handler) so the query is parameterized per kind. *)
          let read_kind (kind : diff_kind) : branch_diff_row list =
            let rel, key_sql, body_expr, is_route =
              match kind with
              | DiffFn ->
                  (Store_common.fn_rel (), "name", "body", false)
              | DiffType ->
                  (Store_common.ty_rel (), "name", "fields", false)
              | DiffRoute ->
                  (Store_common.rt_rel (), "route", "handler", true)
            in
            let sql =
              String.concat ""
                [ Store_common.chain_sql ~cte:"chain_from" (", chain_to AS ( "
                 ^ "  SELECT id, parent_id, 0 AS depth FROM branches WHERE id = $2 "
                 ^ "  UNION ALL "
                 ^ "  SELECT b.id, b.parent_id, c.depth + 1 "
                 ^ "  FROM branches b JOIN chain_to c ON b.id = c.parent_id "
                 ^ "), fromd AS ( ")
                ; "  SELECT " ^ key_sql ^ " AS key, " ^ body_expr ^ " AS body, "
                  ^ "updated_at::text AS up, "
                ; "         row_number() OVER (PARTITION BY " ^ key_sql
                  ^ " ORDER BY chain_from.depth ASC) AS rn "
                ; "  FROM " ^ rel ^ " fd JOIN chain_from ON fd.branch_id = chain_from.id "
                ; "), tod AS ( "
                ; "  SELECT " ^ key_sql ^ " AS key, " ^ body_expr ^ " AS body, "
                  ^ "updated_at::text AS up, "
                ; "         row_number() OVER (PARTITION BY " ^ key_sql
                  ^ " ORDER BY chain_to.depth ASC) AS rn "
                ; "  FROM " ^ rel ^ " fd JOIN chain_to ON fd.branch_id = chain_to.id "
                ; ") SELECT f.key, f.body, f.up::text, t.key, t.body, t.up::text "
                ; "FROM (SELECT * FROM fromd WHERE rn = 1) f "
                ; "FULL OUTER JOIN (SELECT * FROM tod WHERE rn = 1) t ON t.key = f.key "
                ; "WHERE f.key IS NULL OR t.key IS NULL "
                ; "      OR f.body IS DISTINCT FROM t.body "
                ; "ORDER BY COALESCE(f.key, t.key)" ]
            in
            let rows =
              Store_db.exec conn
                ~params:
                  [ Pgx.Value.of_string from_id
                  ; Pgx.Value.of_string to_id ]
                sql
            in
            List.filter_map
              (fun row ->
                match row with
                | [ fk_c; fb_c; fu_c; tk_c; tb_c; tu_c ] ->
                    let from_key = Pgx.Value.to_string fk_c in
                    let to_key = Pgx.Value.to_string tk_c in
                    let name =
                      match from_key, to_key with
                      | Some k, _ | _, Some k -> k
                      | None, None -> ""
                    in
                    let has_from = from_key <> None in
                    let has_to = to_key <> None in
                    if name = "" then None
                    else
                      let status =
                        if has_from && not has_to then DiffRemoved
                        else if has_to && not has_from then DiffAdded
                        else DiffModified
                      in
                      let from_body = if has_from then Pgx.Value.to_string fb_c else None in
                      let to_body = if has_to then Pgx.Value.to_string tb_c else None in
                      let from_updated = if has_from then Pgx.Value.to_string fu_c else None in
                      let to_updated = if has_to then Pgx.Value.to_string tu_c else None in
                      (* Opaque bodies: rows carry the RAW stored text;
                         the /diff renderer pretty-prints + parses at the
                         boundary (i-1788671083-c). *)
                      Some {
                        diff_name = name;
                        diff_kind = kind;
                        diff_status = status;
                        from_body = from_body;
                        to_body = to_body;
                        from_updated;
                        to_updated;
                      }
                | _ -> None)
              rows
          in
          List.concat
            [ read_kind DiffFn
            ; read_kind DiffType
            ; read_kind DiffRoute ]
    with exn -> Store_db.reraise ~op:"diff_branches" exn)

(* ---- branch-ops: tree face, delete, rename, land (branching-ast-ergonomics) ---- *)

(** Pure projection from [Branch.t list] + per-branch own fn bodies onto
    [Branch_algebra.forest_face]. *)
let forest_tree_of_rows ~(branches : Pricklypear_common.Branch.t list)
    ~(own_defs : Branch_algebra.defs) : Branch_algebra.edge_counts list =
  let id_to_ref = Hashtbl.create 16 in
  List.iter
    (fun (b : Pricklypear_common.Branch.t) ->
       Hashtbl.replace id_to_ref b.id (b.owner ^ "/" ^ b.name))
    branches;
  let forest : Branch_algebra.forest =
    List.map
      (fun (b : Pricklypear_common.Branch.t) ->
         let ref_ = b.owner ^ "/" ^ b.name in
         let parent_ref =
           Option.bind b.parent_id (Hashtbl.find_opt id_to_ref)
         in
         (ref_, parent_ref))
      branches
  in
  Branch_algebra.forest_face forest own_defs

(** Tree face: per-edge (ahead / ahead-new / synced / clean) counts across
    the branch forest, using [Branch_algebra.forest_face]. *)
let forest_tree (t : Store_db.t) : Branch_algebra.edge_counts list =
  match t.conn with
  | None -> []
  | Some conn ->
      (try
         let branches = list_branches t in
         let sql =
           "SELECT b.owner || '/' || b.name, fd.name, fd.body::text "
           ^ "FROM branches b JOIN " ^ Store_common.fn_rel ()
           ^ " fd ON fd.branch_id = b.id "
           ^ "ORDER BY b.owner, b.name, fd.name"
         in
         let rows = Store_db.exec conn sql in
         let tbl : (string, (string * string) list) Hashtbl.t =
           Hashtbl.create 16
         in
         List.iter
           (function
             | [ ref_c; name_c; body_c ] -> (
                 match
                   ( Pgx.Value.to_string ref_c,
                     Pgx.Value.to_string name_c,
                     Pgx.Value.to_string body_c )
                 with
                 | Some r, Some n, Some b ->
                     let cur =
                       match Hashtbl.find_opt tbl r with
                       | Some xs -> xs
                       | None -> []
                     in
                     Hashtbl.replace tbl r ((n, b) :: cur)
                 | _ -> ())
             | _ -> ())
           rows;
         let own_defs =
           Hashtbl.fold (fun k v acc -> (k, List.rev v) :: acc) tbl []
         in
         forest_tree_of_rows ~branches ~own_defs
       with exn -> Store_db.reraise ~op:"forest_tree" exn)

(** Checked branch delete (branch-ops delete row): refuses system/main,
    roots, branches with children, and branches owning any code row
    (unbind first via [Branch_algebra.deletable]). *)
let delete_branch (t : Store_db.t) ~(branch_id : string)
    : (unit, string) result =
  if branch_id = system_main_id then Error "cannot delete system/main"
  else
    match t.conn with
    | None -> Error "no database"
    | Some _ -> (
        try
          Store_db.with_transaction t (function
            | None -> Error "no database"
            | Some conn -> (
                let root_rows =
                  Store_db.exec conn
                    ~params:[ Pgx.Value.of_string branch_id ]
                    "SELECT (parent_id IS NULL)::bool FROM branches WHERE id = $1::uuid"
                in
                match root_rows with
                | [] -> Error "no such branch"
                | [ [ root_c ] ] ->
                    let is_root =
                      Option.value ~default:false (Pgx.Value.to_bool root_c)
                    in
                    if is_root then Error "cannot delete root branch"
                    else
                      let scalar_int sql =
                        match
                          Store_db.exec conn
                            ~params:[ Pgx.Value.of_string branch_id ]
                            sql
                        with
                        | [ [ c ] ] -> (
                            match Pgx.Value.to_int32 c with
                            | Some n -> Int32.to_int n
                            | None -> (
                                match Pgx.Value.to_int64 c with
                                | Some n -> Int64.to_int n
                                | None -> 0))
                        | _ -> 0
                      in
                      let children =
                        scalar_int
                          "SELECT count(*)::int FROM branches WHERE parent_id = $1::uuid"
                      in
                      let own_code =
                        scalar_int
                          ("SELECT ((SELECT count(*)::int FROM "
                           ^ Store_common.fn_rel ()
                           ^ " WHERE branch_id = $1::uuid)"
                           ^ " + (SELECT count(*)::int FROM "
                           ^ Store_common.ty_rel ()
                           ^ " WHERE branch_id = $1::uuid)"
                           ^ " + (SELECT count(*)::int FROM "
                           ^ Store_common.rt_rel ()
                           ^ " WHERE branch_id = $1::uuid))::int")
                      in
                      (match Branch_algebra.deletable ~own_code ~children with
                       | Error _ as err -> err
                       | Ok () ->
                           ignore
                             (Store_db.exec conn
                                ~params:[ Pgx.Value.of_string branch_id ]
                                "DELETE FROM sessions WHERE branch_id = $1::uuid");
                           ignore
                             (Store_db.exec conn
                                ~params:[ Pgx.Value.of_string branch_id ]
                                "DELETE FROM branches WHERE id = $1::uuid");
                           Hashtbl.clear bs_cache;
                           Ok ())
                | _ -> Error "no such branch"))
        with exn -> Store_db.reraise ~op:"delete_branch" exn)

(** Checked branch rename (branch-ops rename row): delegates name and
    collision checks to [Branch_algebra.rename_ok] within the branch's
    owner namespace. Returns [Ok "owner/new_name"]. *)
let rename_branch (t : Store_db.t) ~(branch_id : string) ~(new_name : string)
    : (string, string) result =
  match t.conn with
  | None -> Error "no database"
  | Some _ -> (
      try
        Store_db.with_transaction t (function
          | None -> Error "no database"
          | Some conn -> (
              let rows =
                Store_db.exec conn
                  ~params:[ Pgx.Value.of_string branch_id ]
                  "SELECT owner, name, (parent_id IS NULL)::bool FROM branches WHERE id = $1::uuid"
              in
              match rows with
              | [ [ owner_c; _name_c; root_c ] ] -> (
                  match Pgx.Value.to_string owner_c with
                  | None -> Error "no such branch"
                  | Some owner ->
                      let is_root =
                        branch_id = system_main_id
                        || Option.value ~default:false
                             (Pgx.Value.to_bool root_c)
                      in
                      let sib_rows =
                        Store_db.exec conn
                          ~params:
                            [ Pgx.Value.of_string owner
                            ; Pgx.Value.of_string branch_id
                            ]
                          "SELECT name FROM branches WHERE owner = $1 AND id <> $2::uuid"
                      in
                      let siblings =
                        List.filter_map
                          (function
                            | [ c ] -> Pgx.Value.to_string c
                            | _ -> None)
                          sib_rows
                      in
                      match
                        Branch_algebra.rename_ok ~new_name ~is_root ~siblings
                      with
                      | Error _ as err -> err
                      | Ok () ->
                          ignore
                            (Store_db.exec conn
                               ~params:
                                 [ Pgx.Value.of_string branch_id
                                 ; Pgx.Value.of_string new_name
                                 ]
                               "UPDATE branches SET name = $2 WHERE id = $1::uuid");
                          Hashtbl.clear bs_cache;
                          Ok (owner ^ "/" ^ new_name))
              | _ -> Error "no such branch"))
      with exn -> Store_db.reraise ~op:"rename_branch" exn)

(** Apply opaque vault def bodies onto live [system/main] inside one
    SERIALIZABLE transaction stamped [origin='land'] (branch-ops land row). *)
let land_vault_defs (t : Store_db.t) ~(pkg : string) ~(author : string)
    (defs : (string * string * string option) list) : (string list, string) result
    =
  if defs = [] then Ok []
  else
    match t.conn with
    | None -> Error "no database"
    | Some _ -> (
        let exception Land_abort of string in
        try
          Store_db.with_transaction t (function
            | None -> Error "no database"
            | Some conn ->
                ignore
                  (Store_db.exec conn ~params:[]
                     "SELECT set_config('pp.origin', 'land', true)");
                ignore
                  (Store_db.exec conn
                     ~params:[ Pgx.Value.of_string ("vault:" ^ pkg) ]
                     "SELECT set_config('pp.origin_detail', $1, true)");
                let rec go acc = function
                  | [] ->
                      Tree_store.recompute_head_hash conn
                        ~branch_id:system_main_id;
                      List.iter
                        (fun name ->
                           Def_journal.record_upsert
                             ~branch_id:system_main_id ~name)
                        acc;
                      (* Reset is_local GUCs only on normal completion so an
                         ambient transaction sees 'eval' while PG exceptions
                         roll back cleanly without 25P02 masking. *)
                      ignore
                        (Store_db.exec conn ~params:[]
                           "SELECT set_config('pp.origin', 'eval', true)");
                      ignore
                        (Store_db.exec conn ~params:[]
                           "SELECT set_config('pp.origin_detail', '', true)");
                      Ok (List.rev acc)
                  | (name, body_json, doc) :: rest -> (
                      match
                        Tree_store.upsert_fn ~package:pkg conn
                          ~branch_id:system_main_id ~name ~body_json
                          ~author ~doc
                      with
                      | Ok _ -> go (name :: acc) rest
                      | Error why ->
                          raise
                            (Land_abort
                               (Printf.sprintf "land %s failed: %s" name why)))
                in
                go [] defs)
        with
        | Land_abort msg -> Error msg
        | exn -> Store_db.reraise ~op:"land_vault_defs" exn)


