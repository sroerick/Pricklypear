(** image/lib/sync.ml — borge/local-first.borg sync (campaign 8.3).

    The SERVER-SIDE sync merge authority. Sync = three-way tree-diff
    (branching.borg / one-tree.branching-interaction), keyed on subtree
    node hashes (the git protocol in miniature):

       1. Client sends its (path, hash) manifest for the lens subtree.
       2. Server compares against its own subtree hashes; reports which
          paths differ or are missing on each side.
       3. Each side sends the node BODIES the other is missing or has
          stale.
       4. Server applies the three-way merge (common ancestor = the
          last-synced generation) and returns the merged subtree state.

    The envelope hash is the negotiation; the file is the transfer. The
    hash domain is the unified one-tree.hash-domain digest: sha256 over
    PG's CANONICAL jsonb text of the body, computed DB-side in every
    writer (the pre-027 OCaml-side hash_body is deleted — it was a second
    domain for the same body). The client does NOT compute hashes: its
    manifest carries server hashes verbatim from pulled envelopes, and a
    locally-written envelope carries "" until the round's convergence
    pull (sync_client) fetches the server envelope — one hash scheme,
    both sides, so a Same/Diverge classification is meaningful across
    the wire.

    This module owns the pure reconciliation + three-way merge planner
    (the heart of the exchange — classification of a manifest union and
    the conflict-free / LWW-v0 plan), plus the server-side harness:
    reading its own subtree manifest from tree_nodes and applying a
    validated reconcile plan back to the store.

    The client-facing transport/exchange (an HTTP rendezvous that ships
    the manifest + bodies) is owned by the client lens / sync client;
    this module is the server half: given a client's (path, hash)
    manifest for the current lens, it decides what the server must send
    (ServerOnly = pull), what the client must send (ClientOnly = push),
    and where the three-way merge (base = last-synced) conflicts.
*)

(* ==================================================================
   HASH MANIFESTS
   ================================================================== *)

(** A (path, hash) manifest: path -> content hash. This is the exact
    shape [Lens_store.node_manifest] produces on the client and
    [server_manifest] below reads from tree_nodes. The hash is the
    one-tree.hash-domain digest (sha256 over PG's canonical jsonb text
    of the body, computed DB-side); the client carries it verbatim, or
    "" for a locally-written envelope not yet converged. *)
type manifest = (string * string) list

(** Association-list lookup. *)
let assoc_find (m : manifest) (path : string) : string option =
  List.assoc_opt path m

(** Convert a manifest to a sorted association list (path, hash), deduped
    (later wins, matching assoc semantics). *)
let normalize (m : manifest) : manifest =
  let tbl = Hashtbl.create (List.length m) in
  List.iter (fun (p, h) -> Hashtbl.replace tbl p h) m;
  Hashtbl.fold (fun p h acc -> (p, h) :: acc) tbl []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let to_assoc (m : manifest) : (string * string) list = normalize m

let of_assoc (a : (string * string) list) : manifest = a

(* ==================================================================
   CLASSIFICATION (pure)
   ================================================================== *)

(** Per-path delta between a server manifest and a client manifest.
    - [Same]        — both sides hold the node with the same hash.
    - [ClientOnly]  — only the client holds the node (server missing it);
                      the client must PUSH the body to the server.
    - [ServerOnly]  — only the server holds the node (client missing it);
                      the server must PULL (send the body to the client).
    - [Diverge]     — both sides hold the node but with DIFFERENT hashes.
                      Requires the three-way merge (last-synced base) to
                      decide push/pull/conflict; the raw two-way view can
                      only report it.
*)
type delta = Same | ClientOnly | ServerOnly | Diverge

let classify_delta (server : manifest) (client : manifest) (path : string)
    : delta =
  match assoc_find server path, assoc_find client path with
  | Some sh, Some ch when sh = ch -> Same
  | Some _, Some _ -> Diverge
  | Some _, None -> ServerOnly
  | None, Some _ -> ClientOnly
  | None, None -> Same  (* absent on both: nothing to do *)

(** Reconcile a client manifest against the server manifest. Returns the
    (path, hash) lists per delta class. Pure. *)
type classify_report = {
  same_len : int;
  client_only : manifest;   (* client -> server pushes *)
  server_only : manifest;   (* server -> client pulls *)
  diverge : manifest;       (* both changed; needs three-way *)
}

let classify (server : manifest) (client : manifest) : classify_report =
  let all =
    List.fold_left
      (fun acc (p, _) -> if List.mem_assoc p acc then acc else (p, 0) :: acc)
      [] (to_assoc server @ to_assoc client)
  in
  List.fold_left
    (fun r (p, _) ->
      match classify_delta server client p with
      | Same -> { r with same_len = r.same_len + 1 }
      | ClientOnly ->
          { r with client_only = (p, Option.get (assoc_find client p)) :: r.client_only }
      | ServerOnly ->
          { r with server_only = (p, Option.get (assoc_find server p)) :: r.server_only }
      | Diverge ->
          { r with diverge = (p, Option.get (assoc_find client p)) :: r.diverge })
    { same_len = 0; client_only = []; server_only = []; diverge = [] }
    all

(* ==================================================================
   THREE-WAY MERGE PLANNER (pure)
   ================================================================== *)

(** Three-way merge over (base = last-synced, ours = server, theirs =
    client), per the campaign-3 diff philosophy (branching.ast-nodes):
    disjoint changes compose; a same-path change kept identical by both
    sides folds to one; a same-path DIFFERENT change is a CONFLICT —
    report-only (LWW v0 keeps ours=server and surfaces the conflict; the
    obituary rule applies to sync losses too, so the conflict is never
    silently dropped).

    Per-path outcome:
      unchanged  — base = ours = theirs (or absent on all): nothing.
      theirs_add — added on client only since the base (base absent, ours
                   absent, theirs present): apply the client node.
      ours_add   — added on server only since the base (base absent,
                   theirs absent, ours present): keep, nothing to send.
      theirs_mod — ours stayed at base, theirs changed (base = ours ≠
                   theirs): apply the client body (a clean client edit).
      ours_mod   — theirs stayed at base, ours changed (base = theirs ≠
                   ours): keep server, nothing to send.
      identical  — both moved to the same new hash: keep either.
      conflict   — base present, both changed and to different hashes:
                   report; LWW v0 keeps ours (server) and surfaces.
      theirs_del — deleted on client only (base present, ours present,
                   theirs absent): delete the server node (a client
                   deletion applied).
      ours_del   — deleted on server only: nothing to send (server node
                   gone; client still holds a stale copy → client pulls
                   the deletion = the server-only tombstone/pull).
*)
type outcome =
  | Unchanged
  | Theirs_add                 (* client push (server applies) *)
  | Ours_keep                  (* server keeps; no transfer *)
  | Theirs_mod                 (* client push (server applies) *)
  | Identical
  | Conflict of string * string * string * string
                               (* path, base_hash, ours_hash, theirs_hash *)
  | Theirs_del                 (* client deletion applied server-side *)
  | Ours_del

type plan = {
  path : string;
  outcome : outcome;
}

let plan_of (base : manifest) (ours : manifest) (theirs : manifest)
    : plan list =
  let bh = assoc_find base in
  let oh = assoc_find ours in
  let th = assoc_find theirs in
  let all =
    List.fold_left
      (fun acc (p, _) ->
        if List.mem_assoc p acc then acc else (p, ()) :: acc)
      []
      (to_assoc base @ to_assoc ours @ to_assoc theirs)
  in
  List.map
    (fun (p, ()) ->
      let b, o, t = bh p, oh p, th p in
      let outcome =
        match b, o, t with
        (* all agree / all absent *)
        | bo, oo, to_ when bo = oo && oo = to_ -> Unchanged
        (* client added a node both the base and the server lack *)
        | None, None, Some _ -> Theirs_add
        (* server added a node; client never had it (pull provides it) *)
        | None, Some _, None -> Ours_keep
        (* client edited a node the server never moved from base *)
        | Some x, Some oo, Some t_ when oo = x && t_ <> x -> Theirs_mod
        (* server edited a node the client never moved from base *)
        | Some x, Some oo, Some t_ when t_ = x && oo <> x -> Ours_keep
        (* both moved to the SAME new hash: one change, not two *)
        | Some _, Some oo, Some t_ when oo = t_ -> Identical
        (* base present, both moved and to different hashes: conflict *)
        | Some x, Some oo, Some t_ -> Conflict (p, x, oo, t_)
        (* client deleted a node the server still holds *)
        | Some _, Some _, None -> Theirs_del
        (* server deleted a node the client still holds (client pulls) *)
        | Some _, None, Some _ -> Ours_del
        (* contradictory (some/None combos not covered): keep ours *)
        | _ -> Unchanged
      in
      { path = p; outcome })
    all

(** The non-trivial (transfer-or-conflict) subset of a three-way plan:
    the rows a sync round must act on. *)
let actionable (plans : plan list) : plan list =
  List.filter
    (fun { outcome; _ } ->
      match outcome with
      | Unchanged | Ours_keep | Identical -> false
      | Theirs_add | Theirs_mod | Conflict _ | Theirs_del | Ours_del -> true)
    plans

(* ==================================================================
   DELTA EXCHANGE (the chunked protocol's server half, 2026-09-11)

   The v1 exchange carries the client's FULL manifest every round —
   O(subtree) on the wire, 413-bound past nginx's ~1MB request cap and
   unchunkable (a subset manifest classifies its absent paths as
   ServerOnly and inflates the pull list). The delta exchange stores
   the per-client last-synced merged manifest SERVER-SIDE (the merge
   index — sync_bases, migration 032; git's remote-tracking ref in
   miniature) and negotiates deltas against it: the client sends only
   what changed vs its base (changes + deletions); a path ABSENT from
   the delta means "client unchanged = base", so the server can
   reconstruct the client's full manifest locally and feed the SAME
   plan_of / commit machinery as v1. Requests become O(changes);
   chunks compose because every push2 re-derives theirs from the same
   stored base and applies per-path (idempotent).
   ================================================================== *)

(** [merge_delta base changes deleted] — the client's FULL manifest as
    implied by its delta against [base]: start from the base, apply the
    client's changed (path, hash) entries, drop the deleted paths. A
    path absent from both delta lists means the client never touched it
    (its hash is the base hash). Pure — the heart of the delta
    exchange; unit-tested in sync_test.ml. *)
let merge_delta ~(base : manifest) ~(changes : manifest)
    ~(deleted : string list) : manifest =
  let deleted_set =
    let t = Hashtbl.create (List.length deleted + 1) in
    List.iter (fun p -> Hashtbl.replace t p ()) deleted;
    t
  in
  let ch = Hashtbl.create (List.length changes + 1) in
  List.iter (fun (p, h) -> Hashtbl.replace ch p h) changes;
  (* base paths: dropped when deleted, overridden when changed *)
  let kept =
    List.filter
      (fun (p, _) ->
        not (Hashtbl.mem deleted_set p) && not (Hashtbl.mem ch p))
      (normalize base)
  in
  normalize (kept @ normalize changes)

(* ---- the merge index (sync_bases, migration 032) ---- *)

(** Load the stored base manifest for one client lens. Returns None when
    no base was ever committed for (user, lens) — the caller falls back
    to the v1 full-manifest exchange. *)
let load_base (store : Store.t) ~(user_id : string) ~(lens : string)
    : (manifest * string * Int64.t) option =
  match Store.conn_of store with
  | None -> None
  | Some conn -> (
      match
        Store_db.exec conn
          ~params:
            [ Pgx.Value.of_string user_id; Pgx.Value.of_string lens ]
          "SELECT manifest::text, branch, generation FROM sync_bases \
           WHERE user_id = $1::uuid AND lens = $2"
      with
      | [ [ m; b; g ] ] -> (
          let manifest =
            match Yojson.Safe.from_string (Pgx.Value.to_string m |> Option.value ~default:"[]") with
            | `List rows ->
                List.filter_map
                  (function
                    | `List [ `String p; `String h ] -> Some (p, h)
                    | _ -> None)
                  rows
            | _ -> []
          in
          let branch = Pgx.Value.to_string b |> Option.value ~default:"" in
          let gen =
            match Pgx.Value.to_string g with
            | Some s -> (try Int64.of_string s with _ -> 0L)
            | None -> 0L
          in
          Some (manifest, branch, gen))
      | _ -> None)

(** Store the merged manifest this client lens last synced at (upsert —
    one row per (user, lens), the merge index the next round's delta
    negotiates against). *)
let save_base (store : Store.t) ~(user_id : string) ~(lens : string)
    ~(branch : string) ~(generation : Int64.t) (manifest : manifest) : unit =
  match Store.conn_of store with
  | None -> ()
  | Some conn ->
      let rows =
        `List (List.map (fun (p, h) -> `List [ `String p; `String h ]) (normalize manifest))
      in
      ignore
        (Store_db.exec conn
           ~params:
             [ Pgx.Value.of_string user_id
             ; Pgx.Value.of_string lens
             ; Pgx.Value.of_string branch
             ; Pgx.Value.of_string (Int64.to_string generation)
             ; Pgx.Value.of_string (Yojson.Safe.to_string rows)
             ]
           "INSERT INTO sync_bases (user_id, lens, branch, generation, manifest, updated_at) \
            VALUES ($1::uuid, $2, $3, $4::bigint, $5::jsonb, now()) \
            ON CONFLICT (user_id, lens) \
            DO UPDATE SET branch = EXCLUDED.branch, generation = EXCLUDED.generation, \
            manifest = EXCLUDED.manifest, updated_at = now()")

(* ==================================================================
   SERVER-SIDE HARNESS (DB-backed)
   ================================================================== *)

(** Member-space replication prefixes for one identity (borge/local-first
    .borg replication-units, data.s.<space>.* — branching.shared-data-spaces
    membership from migration 029, open spaces from 030): encoded
    data.s.<space> prefixes for every space the user is a member of, plus
    every OPEN space (implicit membership for any authenticated identity,
    'anonymous' excluded), per the same authorized-reads argument as a
    member space's read rights. Empty without a live connection. *)
let member_space_prefixes (store : Store.t) ~(user : string) : string list =
  match Store.conn_of store with
  | None -> []
  | Some conn ->
      let rows =
        Store_db.exec conn
          ~params:[ Pgx.Value.of_string user ]
          "SELECT space FROM data_space_members WHERE username = $1 \
           UNION \
           SELECT name FROM data_spaces WHERE open \
             AND $1 <> '' AND $1 <> 'anonymous' \
           ORDER BY space"
      in
      List.filter_map
        (function
          | [ s ] -> (
              match Pgx.Value.to_string s with
              | Some sp when sp <> "" ->
                  Some ("data.s." ^ Tree_store.enc_label sp)
              | _ -> None)
          | _ -> None)
        rows

(** Read the server's (path, hash) manifest for the subtrees under
    [prefixes] (one-tree path-prefix RLS confinement = the replication
    boundary; the caller passes the replication-unit prefixes: the user's
    data.u.<owner> subtree plus their member-space data.s.<space> subtrees —
    for spaces, PULL + PROPOSE per the data.shared policy, never lens-writes).
    None when there is no live connection. *)
let server_manifest (store : Store.t) ~(prefixes : string list) :
    manifest option =
  match Store.conn_of store with
  | None -> None
  | Some conn ->
      let rows =
        List.concat_map
          (fun prefix ->
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string prefix ]
              "SELECT path::text, hash FROM tree_nodes \
               WHERE path <@ $1::ltree ORDER BY path::text ASC")
          prefixes
      in
      Some
        (List.filter_map
           (function
             | [ p; h ] -> (
                 match Pgx.Value.to_string p, Pgx.Value.to_string h with
                 | Some pp, Some hh -> Some (pp, hh)
                 | _ -> None)
             | _ -> None)
           rows)

(** Apply a client push body for [path] to the store. The client sends
    its node envelope {path, kind, type, body, author, …}; the server
    re-writes it through the typed-boundary-validated tree write surface
    so a datum lands exactly as (tree/upsert) would (cross-checks the
    declared type fields). Kind-aware:

      - fn / type / route / pkg code nodes resolve the branch-lensed path
        under the current lens branch and write via the code write
        surface (upsert_fn / upsert_type / route via upsert_hier).
      - datum nodes write via [Tree_store.upsert_datum] (path-explicit,
        typed-boundary validation preserved).

    Returns [Ok ()] or [Error message]. *)
let apply_client_node ?(asserted_author : string option)
    (store : Store.t) ~(env : Yojson.Safe.t) : (unit, string) result =
  let path, kind, type_name, body, claimed_author =
    match env with
    | `Assoc kv ->
        let str k = List.assoc_opt k kv |> function Some (`String s) -> Some s | _ -> None in
        let get_body =
          List.assoc_opt "body" kv |> function Some b -> Some b | _ -> None
        in
        ( str "path"
        , str "kind"
        , str "type"
        , get_body
        , (match str "author" with Some a -> a | None -> "sync") )
    | _ -> (None, None, None, None, "sync")
  in
  (* local-first.sync-conflicts OFFLINE IDENTITY: identity is server-asserted,
     never client-asserted. When the caller provides the authenticated
     session identity [asserted_author], stamp it onto the merged node instead
     of trusting the client's claimed envelope author. *)
  let author =
    match asserted_author with
    | Some a when a <> "" -> a
    | _ -> claimed_author
  in
  match path, kind with
  | Some p, Some "datum" ->
      (match type_name, body with
       | Some ty, Some b ->
             (* typed-boundary validation: validate the client body against
                the type the SERVER declares for it (the server is the
                merge/index authority, not the client) so a body missing a
                required field is rejected the same way a local create
                would be — the client is a peer, not a bypass. An
                UNDECLARED type is a clean rejection (one-tree
                typed-nodes declared-type gate); a declared type with zero
                fields stays free-form. *)
             (let reject =
                match Store.lookup_type_specs store ~name:ty with
                | None ->
                    Some
                      (Printf.sprintf
                         "sync: undeclared type %s (declare it with (deftype '%s ...))"
                         ty ty)
                | Some specs ->
                    (match
                       Tree_store.validate_fields_typed ~declared:specs
                         (Yojson.Safe.to_string b)
                     with
                    | Ok () -> None
                    | Error msg -> Some msg)
              in
              match reject with
             | Some msg -> Error msg
           | None ->
               (match Store.conn_of store with
                | None -> Error "sync: no DB"
                | Some conn ->
                    ignore
                      (Tree_store.upsert_datum conn ~path:p ~type_name:ty
                         ~body_json:(Yojson.Safe.to_string b) ~author ~rank:None);
                    Ok ()))
       | _ -> Error "sync: datum node missing type/body")
  | Some p, Some ("fn" | "type" | "route" | "pkg" as k) ->
      (* code-lens nodes carry {body:{src,…}}; the server re-writes the
         source through the code write surface so the reverse mirror
         repopulates the scaffolding tables. For v0 the code sync path is
         the branch-pointer move (promote/merge) owned by merge_branch;
         a direct code-node write here is the fallback for a code lens the
         server chose to reconcile in place. *)
      (match Store.conn_of store with
       | None -> Error "sync: no DB"
       | Some conn ->
           let body_json = match body with Some b -> Yojson.Safe.to_string b | None -> "{}" in
           (match k with
            | "fn" ->
                let name =
                  try List.nth (String.split_on_char '.' p) 3 with _ -> p
                in
                ignore
                  (Tree_store.upsert_fn conn
                     ~branch_id:(Store.current_branch_id store)
                     ~name ~body_json ~author ~doc:(Some ("code:" ^ name)));
                Ok ()
            | _ -> Error "sync: code kind not yet reconciled in place"))
  | Some p, Some k ->
      (* hierarchical / other kinds: write via the generic path-explicit
         upsert_hier so headings/folders/notes replicate too. *)
      (match Store.conn_of store with
       | None -> Error "sync: no DB"
       | Some conn ->
           let body_json = match body with Some b -> Yojson.Safe.to_string b | None -> "{}" in
           ignore
             (Tree_store.upsert_hier conn ~path:p ~kind:k
                ~type_name:(match type_name with Some t -> t | None -> k)
                ~body_json ~author ~rank:None);
           Ok ())
  | _ -> Error "sync: node envelope missing path/kind"

(** Apply a whole reconcile/merge plan to the server: for every actionable
    row the plan directs the server to take (Theirs_add / Theirs_mod /
    Theirs_del are applied from the client bodies; a Conflict is LWW-
    arbitrated per sync-conflicts v0 — client envelope strictly newer wins
    and is applied, otherwise the server copy stays), look up the client
    node envelope. Since this server harness applies the PLAN (not the
    bodies it must first receive), the client bodies are passed as an
    assoc path -> envelope JSON. Every resolution is SURFACED: the report
    lists the conflicts with their hashes, which side LWW picked per
    path, and the Ours_del paths the client must mirror-delete locally. *)

(* ---- sync-conflicts v0: LWW-per-node resolution (applied + surfaced) ----

    Detection was 8.3 (hashes classify; conflicts REPORT-only). The v0
    RESOLUTION policy sync-conflicts names is LAST-WRITER-WINS per node,
    updated_at arbitrating, with every loss SURFACED (the obituary rule
    applies to sync losses — no silent drop). One clock, both sides:
    the client lens substrate stamps its envelope updated_at as an epoch
    float (string_of_float Unix.gettimeofday); the server reads its node
    updated_at as the same epoch float (extract(epoch from updated_at)).
    The client wins a diverge/conflict pair iff its stamp is STRICTLY
    newer — ties and missing/unparseable stamps keep the server copy
    (deterministic, conservative; a materialized-from-server envelope
    carries the server's PG-format stamp, which is intentionally not
    parseable as an epoch here, so an unedited pull can never wrongly
    out-vote a newer server edit). Cross-machine clock skew is the
    classic LWW tax; the spec accepts it for v0 and surfaces every
    resolution. `commit` and the sync/push prim both apply this policy. *)

(** The server's updated_at epochs (float seconds since the epoch) for
    the given paths — the LWW arbitration clock. Paths absent from
    tree_nodes are absent from the result. *)
let server_updated_at (store : Store.t) (paths : string list)
    : (string * float) list =
  match Store.conn_of store with
  | None -> []
  | Some conn ->
      List.filter_map
        (fun p ->
          match
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string p ]
              "SELECT extract(epoch from updated_at)::float8 FROM tree_nodes \
               WHERE path = $1::ltree"
          with
          | [ [ v ] ] -> (
              match Pgx.Value.to_float v with
              | Some f -> Some (p, f)
              | None -> None)
          | _ -> None)
        paths

(** A client node envelope's updated_at as an epoch float, or None when
    absent/unparseable. *)
let envelope_updated_at (env : Yojson.Safe.t) : float option =
  match env with
  | `Assoc kv -> (
      match List.assoc_opt "updated_at" kv with
      | Some (`String s) -> (try Some (float_of_string s) with _ -> None)
      | _ -> None)
  | _ -> None

(** LWW v0 for one diverge/conflict pair: the client wins iff its stamp
    is STRICTLY newer than the server node's. *)
let lww_client_wins (client_updated : float option) (server_updated : float)
    : bool =
  match client_updated with Some c -> c > server_updated | None -> false

  type commit_report = {
    applied : int;
    conflicts : (string * string * string) list; (* path, ours_hash, theirs_hash *)
    lww_client_won : string list;  (* conflicts arbitrated TO the client copy (applied) *)
    lww_server_kept : string list; (* conflicts arbitrated TO the server copy (client edit surfaced as lost) *)
    client_deletes : string list;  (* Ours_del: server deleted; client's stale copy must go too *)
    failed : string list;          (* pushes the server REJECTED (typed-boundary validation etc.) —
                                      surfaced so the client keeps + re-pushes them instead of
                                      converging to the server copy (the obituary rule) *)
    failed_reasons : (string * string) list; (* the same paths WITH the apply error text
                                                (undeclared type, validation, space guard) —
                                                the log/ntfy surface; without it a rejection
                                                is silent at every layer (10-07 push outage) *)
  }

(** True for a shared-space data path (data.s.<space>.<type>.<id>,
    migration 029). Space subtrees are NEVER in a lens's write scope
    (borge/local-first.borg sync, lines "SPACE SUBTREES ... INHERIT THE
    data.shared POLICY VERBATIM"): the lens pulls them and the server
    stays sole write authority, so any client-driven apply/delete of a
    space path is rejected here and surfaced via the failed list. *)
let is_space_path (p : string) : bool =
  let pre = "data.s." in
  String.length p >= String.length pre && String.sub p 0 (String.length pre) = pre

let commit ?(asserted_author : string option) (store : Store.t)
    ~(client_bodies : (string * Yojson.Safe.t) list)
    (plans : plan list) : commit_report =
  let epochs =
    server_updated_at store
      (List.filter_map
         (fun { path; outcome } ->
           match outcome with Conflict (p, _, _, _) -> Some p | _ -> None)
         plans)
  in
  (* space guard: reject every client-driven write outcome on a space
     path (Theirs_add/Theirs_mod/Theirs_del + LWW-apply on Conflict) —
     they land in [failed] so the client is told to drop the local copy
     and keep the server's. Ours_del passes through: a server-side
     space deletion is the authority speaking, and must mirror. *)
    List.fold_left
      (fun r { path; outcome } ->
        let reject p msg =
          (* every server REJECTION is surfaced WITH its reason: the client
             keeps its copy and re-pushes instead of converging away (the
             obituary rule), and the sync log/ntfy shows WHY. *)
          { r with
            failed = p :: r.failed;
            failed_reasons = (p, msg) :: r.failed_reasons }
        in
        match outcome with
        | Theirs_add | Theirs_mod when is_space_path path ->
            reject path "space path: server-authoritative (lens rows are pull-only)"
        | Theirs_del when is_space_path path ->
            reject path "space path: server-authoritative (lens rows are pull-only)"
        | Conflict (p, _, _, _) when is_space_path p ->
            reject p "space path: server-authoritative (lens rows are pull-only)"
        | Theirs_add | Theirs_mod ->
            (match List.assoc_opt path client_bodies with
             | Some env ->
                 (match apply_client_node ?asserted_author store ~env with
                  | Ok () -> { r with applied = r.applied + 1 }
                  | Error msg -> reject path msg)
             | None -> reject path "no client body for planned path")
        | Theirs_del ->
            (match Store.conn_of store with
             | Some conn ->
                 let n = Tree_store.delete_path conn ~path ~recursive:false in
                 if n > 0 then { r with applied = r.applied + 1 } else r
             | None -> r)
        | Conflict (p, _b, o, t) ->
            (* LWW v0 (sync-conflicts): arbitrate by updated_at, then SURFACE
               the resolution either way — the obituary rule applies to the
               losing side, never a silent drop. *)
            let r = { r with conflicts = (p, o, t) :: r.conflicts } in
            let client_won =
              match List.assoc_opt p epochs with
              | None -> false (* server node unreadable: keep the server *)
              | Some sv ->
                  let cl =
                    match List.assoc_opt p client_bodies with
                    | Some env -> envelope_updated_at env
                    | None -> None
                  in
                  lww_client_wins cl sv
            in
            if client_won then
              match List.assoc_opt p client_bodies with
              | Some env -> (
                  match apply_client_node ?asserted_author store ~env with
                  | Ok () ->
                      { r with
                        applied = r.applied + 1;
                        lww_client_won = p :: r.lww_client_won }
                  | Error msg ->
                      (* the client WON arbitration but the apply was rejected
                         (typed-boundary gate): a REJECTION, not a server win —
                         it lands in failed, NOT lww_server_kept, or the client
                         would drop its newer copy and converge to the stale
                         server row. *)
                      reject p msg)
              | None -> { r with lww_server_kept = p :: r.lww_server_kept }
            else { r with lww_server_kept = p :: r.lww_server_kept }
        | Ours_del -> { r with client_deletes = path :: r.client_deletes }
        | Unchanged | Ours_keep | Identical -> r)
      {
        applied = 0;
        conflicts = [];
        lww_client_won = [];
        lww_server_kept = [];
        client_deletes = [];
        failed = [];
        failed_reasons = [];
      }
      plans

(* ==================================================================
   SYNC-CONFLICTS ENGINE (borge/local-first.borg#local-first/sync-conflicts)

   1. Resolution policy menu:
      - LWW-per-node (updated_at arbitrates; ties keep server; obituary surfaced)
      - Semantic merge per type (per-field strategies: LWW, three-way-text-merge,
        CRDT PN-counter sum, CRDT add-wins set union)
      - Per-path file conflict policy: (mtime, sha256) push LWW + keep-both
        (<path>.ppconflict-<stamp>) on pull collision
   2. Offline identity:
      - Durable device signing key (HMAC-SHA256); client stamps credential,
        server validates in constant time and asserts identity onto merged nodes
   3. Semantics version skew gate:
      - Lens pins (branch, generation, semantics_version); mismatch gates code
        edits (rebase or re-eval source) and surfaces behavior skew on data
   4. Transactions under sync:
      - Cross-sync atomic transaction groups escalate ALL constituent paths
        to Conflict if any path in the group conflicts or was server-deleted,
        preventing silent partial merges.
   ================================================================== *)

type field_merge_policy =
  | Merge_lww
  | Merge_three_way_text
  | Merge_counter_sum
  | Merge_set_union

type type_merge_policy = {
  default_strategy : [ `Lww | `Keep_both | `Semantic ];
  field_policies : (string * field_merge_policy) list;
}

let default_lww_policy : type_merge_policy =
  { default_strategy = `Lww; field_policies = [] }

let parse_field_merge_policy = function
  | "lww" -> Merge_lww
  | "three-way-text" | "three_way_text" | "text3" -> Merge_three_way_text
  | "counter" | "counter-sum" | "sum" -> Merge_counter_sum
  | "set" | "set-union" | "union" -> Merge_set_union
  | _ -> Merge_lww

let parse_merge_policy (j : Yojson.Safe.t) : type_merge_policy =
  match j with
  | `Assoc kvs ->
      let default_strategy =
        match List.assoc_opt "strategy" kvs with
        | Some (`String "keep-both") | Some (`String "keep_both") -> `Keep_both
        | Some (`String "semantic") -> `Semantic
        | _ -> `Lww
      in
      let field_policies =
        match List.assoc_opt "fields" kvs with
        | Some (`Assoc fs) ->
            List.filter_map
              (function
                | k, `String v -> Some (k, parse_field_merge_policy v)
                | _ -> None)
              fs
        | _ -> []
      in
      { default_strategy; field_policies }
  | _ -> default_lww_policy

(** Line-level three-way text merge over (base, ours=server, theirs=client).
    Disjoint line edits compose cleanly; overlapping edits on the same line
    emit standard conflict markers and flag `Conflict so nothing is silently lost. *)
let three_way_text_merge ~(base : string) ~(ours : string) ~(theirs : string)
    : [ `Clean of string | `Conflict of string ] =
  if ours = theirs then `Clean ours
  else if ours = base then `Clean theirs
  else if theirs = base then `Clean ours
  else
    let split s =
      if s = "" then [||] else Array.of_list (String.split_on_char '\n' s)
    in
    let b = split base and o = split ours and t = split theirs in
    let n = max (Array.length b) (max (Array.length o) (Array.length t)) in
    let get a i = if i < Array.length a then Some a.(i) else None in
    let had_conflict = ref false in
    let out = ref [] in
    for i = 0 to n - 1 do
      match get b i, get o i, get t i with
      | _, Some x, Some y when x = y -> out := x :: !out
      | Some bv, Some x, Some y when x = bv -> out := y :: !out
      | Some bv, Some x, Some y when y = bv -> out := x :: !out
      | None, Some x, None -> out := x :: !out
      | None, None, Some y -> out := y :: !out
      | Some bv, None, Some y when y = bv -> ()
      | Some bv, Some x, None when x = bv -> ()
      | _, ox, ty ->
          had_conflict := true;
          let ol = Option.value ox ~default:"" in
          let tl = Option.value ty ~default:"" in
          out := ">>>>>>> client" :: tl :: "=======" :: ol :: "<<<<<<< server" :: !out
    done;
    let merged = String.concat "\n" (List.rev !out) in
    if !had_conflict then `Conflict merged else `Clean merged

(** CRDT PN-counter delta sum: merged = base + (ours - base) + (theirs - base). *)
let merge_counter_sum ~(base : Yojson.Safe.t) ~(ours : Yojson.Safe.t)
    ~(theirs : Yojson.Safe.t) : Yojson.Safe.t =
  let as_int = function `Int n -> Some n | _ -> None in
  let as_float = function `Float f -> Some f | `Int n -> Some (float_of_int n) | _ -> None in
  match as_int base, as_int ours, as_int theirs with
  | Some b, Some o, Some t -> `Int (b + (o - b) + (t - b))
  | _ -> (
      match as_float base, as_float ours, as_float theirs with
      | Some b, Some o, Some t -> `Float (b +. (o -. b) +. (t -. b))
      | _, Some o, _ -> `Float o
      | _ -> ours)

(** CRDT add-wins set union over JSON lists:
    keeps elements in base unless removed by either side, plus all additions
    from either side, deduplicated deterministically. *)
let merge_set_union ~(base : Yojson.Safe.t) ~(ours : Yojson.Safe.t)
    ~(theirs : Yojson.Safe.t) : Yojson.Safe.t =
  let items = function `List xs -> xs | _ -> [] in
  let key x = Yojson.Safe.to_string x in
  let mem xs x =
    let k = key x in
    List.exists (fun y -> key y = k) xs
  in
  let b = items base and o = items ours and t = items theirs in
  let added_o = List.filter (fun x -> not (mem b x)) o in
  let added_t = List.filter (fun x -> not (mem b x)) t in
  let kept_b = List.filter (fun x -> mem o x && mem t x) b in
  let dedup xs =
    let seen = Hashtbl.create 16 in
    List.filter
      (fun x ->
        let k = key x in
        if Hashtbl.mem seen k then false
        else (Hashtbl.add seen k (); true))
      xs
  in
  `List (dedup (kept_b @ added_o @ added_t))

(** File conflict copy path for keep-both pull collisions
    (borge/local-first.borg FILE-LENS reconcile). *)
let conflict_copy_path ~(path : string) ~(stamp : string) : string =
  Printf.sprintf "%s.ppconflict-%s" path stamp

(** Per-path file push LWW using (mtime, sha256) coordinate: higher mtime
    wins; on exact mtime tie, lexicographically higher sha256 breaks ties
    deterministically (never silent random loss). *)
let resolve_file_push_lww ~(ours_mtime : float) ~(ours_sha256 : string)
    ~(theirs_mtime : float) ~(theirs_sha256 : string) : [ `Client | `Server ] =
  if theirs_mtime > ours_mtime then `Client
  else if theirs_mtime < ours_mtime then `Server
  else if String.compare theirs_sha256 ours_sha256 > 0 then `Client
  else `Server

type conflict_resolution = {
  winner : [ `Server | `Client | `Merged | `Keep_both of string ];
  merged_body : Yojson.Safe.t;
  obituary : string;
  field_outcomes : (string * string) list;
  conflict_copy : (string * Yojson.Safe.t) option;
}

let policy_of_node_kind (kind : string) : type_merge_policy =
  match Security_high.Convergent.semantics_of_kind kind with
  | Security_high.Convergent.Union_and_order ->
      { default_strategy = `Semantic
      ; field_policies =
          [ ("body", Merge_three_way_text)
          ; ("text", Merge_three_way_text)
          ; ("tags", Merge_set_union)
          ; ("children", Merge_set_union)
          ; ("items", Merge_set_union)
          ]
      }
  | Security_high.Convergent.Lww_logical_clock -> default_lww_policy
  | Security_high.Convergent.Conflict_and_surface ->
      { default_strategy = `Keep_both; field_policies = [] }

(** Resolve a single node conflict according to [policy] (or the typed
    per-kind convergence policy when [?kind] is supplied with
    [default_lww_policy]). Every resolution produces a non-empty [obituary]
    string (the obituary rule applies to sync losses — nothing is ever
    silently dropped). When [ours_clock] and [theirs_clock] are provided,
    logical-clock ordering arbitrates instead of wall clock. Pure — no DB. *)
let resolve_conflict ~(policy : type_merge_policy) ?(kind : string option)
    ?(ours_clock : Security_high.Convergent.logical_clock option)
    ?(theirs_clock : Security_high.Convergent.logical_clock option)
    ~(path : string)
    ?(stamp : string = "conflict")
    ~(base_body : Yojson.Safe.t) ~(ours_body : Yojson.Safe.t)
    ~(theirs_body : Yojson.Safe.t) ~(ours_updated : float)
    ~(theirs_updated : float option) () : conflict_resolution =
  let policy =
    match kind with
    | Some k when policy = default_lww_policy -> policy_of_node_kind k
    | _ -> policy
  in
  let client_newer =
    match (ours_clock, theirs_clock) with
    | Some oc, Some tc -> Security_high.Convergent.compare_clock tc oc > 0
    | _ -> lww_client_wins theirs_updated ours_updated
  in
  match policy.default_strategy with
  | `Keep_both ->
      let copy_path = conflict_copy_path ~path ~stamp in
      { winner = `Keep_both copy_path
      ; merged_body = ours_body
      ; obituary =
          Printf.sprintf
            "CONFLICT %s: keep-both (server kept at %s; client copy preserved at %s)"
            path path copy_path
      ; field_outcomes = []
      ; conflict_copy = Some (copy_path, theirs_body)
      }
  | `Lww when policy.field_policies = [] ->
      if client_newer then
        { winner = `Client
        ; merged_body = theirs_body
        ; obituary =
            Printf.sprintf
              "CONFLICT %s: LWW client wins (server edit superseded)" path
        ; field_outcomes = []
        ; conflict_copy = None
        }
      else
        { winner = `Server
        ; merged_body = ours_body
        ; obituary =
            Printf.sprintf
              "CONFLICT %s: LWW server kept (client edit lost)" path
        ; field_outcomes = []
        ; conflict_copy = None
        }
  | `Semantic | `Lww -> (
      match base_body, ours_body, theirs_body with
      | `Assoc bk, `Assoc ok, `Assoc tk ->
          let keys =
            let seen = Hashtbl.create 16 in
            List.filter
              (fun k ->
                if Hashtbl.mem seen k then false
                else (Hashtbl.add seen k (); true))
              (List.map fst bk @ List.map fst ok @ List.map fst tk)
          in
          let merged_kvs = ref [] and outcomes = ref [] in
          List.iter
            (fun k ->
              let bv = Option.value (List.assoc_opt k bk) ~default:`Null in
              let ov = Option.value (List.assoc_opt k ok) ~default:`Null in
              let tv = Option.value (List.assoc_opt k tk) ~default:`Null in
              let fp =
                Option.value (List.assoc_opt k policy.field_policies)
                  ~default:Merge_lww
              in
              let v, tag =
                if ov = tv then (ov, "identical")
                else if ov = bv then (tv, "client-clean")
                else if tv = bv then (ov, "server-clean")
                else
                  match fp with
                  | Merge_counter_sum ->
                      (merge_counter_sum ~base:bv ~ours:ov ~theirs:tv, "counter-sum")
                  | Merge_set_union ->
                      (merge_set_union ~base:bv ~ours:ov ~theirs:tv, "set-union")
                  | Merge_three_way_text -> (
                      match bv, ov, tv with
                      | `String bs, `String os, `String ts -> (
                          match three_way_text_merge ~base:bs ~ours:os ~theirs:ts with
                          | `Clean s -> (`String s, "text3-clean")
                          | `Conflict s -> (`String s, "text3-conflict"))
                      | _ ->
                          if client_newer then (tv, "lww-client")
                          else (ov, "lww-server"))
                  | Merge_lww ->
                      if client_newer then (tv, "lww-client")
                      else (ov, "lww-server")
              in
              merged_kvs := (k, v) :: !merged_kvs;
              outcomes := (k, tag) :: !outcomes)
            keys;
          let field_outcomes = List.rev !outcomes in
          let summary =
            field_outcomes
            |> List.map (fun (k, tag) -> k ^ "=" ^ tag)
            |> String.concat ", "
          in
          { winner = `Merged
          ; merged_body = `Assoc (List.rev !merged_kvs)
          ; obituary =
              Printf.sprintf "CONFLICT %s: semantic merge (%s)" path summary
          ; field_outcomes
          ; conflict_copy = None
          }
      | _ ->
          if client_newer then
            { winner = `Client
            ; merged_body = theirs_body
            ; obituary =
                Printf.sprintf
                  "CONFLICT %s: LWW fallback client wins (non-object body)" path
            ; field_outcomes = []
            ; conflict_copy = None
            }
          else
            { winner = `Server
            ; merged_body = ours_body
            ; obituary =
                Printf.sprintf
                  "CONFLICT %s: LWW fallback server kept (non-object body)" path
            ; field_outcomes = []
            ; conflict_copy = None
            })

(* ---- Offline identity: device signing credential + server-asserted author ---- *)

type device_credential = {
  device_id : string;
  user : string;
  key_id : string;
  sig_hex : string;
}

let sync_envelope_signing_input ~(device_id : string) ~(user : string)
    ~(path : string) ~(updated_at : string) ~(body_json : string) : string =
  String.concat "\n" [ "pp-sync-v1"; device_id; user; path; updated_at; body_json ]

let sign_sync_envelope ~(secret : string) ~(device_id : string) ~(user : string)
    ~(path : string) ~(updated_at : string) ~(body_json : string) : string =
  let msg =
    sync_envelope_signing_input ~device_id ~user ~path ~updated_at ~body_json
  in
  Digestif.SHA256.(hmac_string ~key:secret msg |> to_hex)

(** Verify an offline device's signed sync credential and assert the
    server-authenticated [session_user] onto the merged node.
    - Rejects empty secret or invalid/forged HMAC (constant-time compare).
    - Rejects cross-user claims (cred.user <> session_user).
    - Ignores any spoofed [claimed_author] in the envelope body and returns
      [Ok session_user] as the authoritative server-asserted author. *)
let verify_and_assert_author ~(session_user : string) ~(secret : string)
    ~(cred : device_credential) ~(path : string) ~(updated_at : string)
    ~(body_json : string) ~(claimed_author : string) : (string, string) result =
  ignore claimed_author;
  if session_user = "" || session_user = "anonymous" then
    Error "offline identity: anonymous session cannot assert author"
  else if secret = "" then
    Error "offline identity: missing device signing secret"
  else if cred.user <> session_user then
    Error
      (Printf.sprintf
         "offline identity: credential user %S does not match authenticated session %S"
         cred.user session_user)
  else
    let expected =
      let msg =
        sync_envelope_signing_input ~device_id:cred.device_id ~user:cred.user
          ~path ~updated_at ~body_json
      in
      Digestif.SHA256.hmac_string ~key:secret msg
    in
    match Digestif.SHA256.of_hex_opt cred.sig_hex with
    | Some got when Digestif.SHA256.equal expected got -> Ok session_user
    | _ -> Error "offline identity: invalid device credential signature"

(* ---- Semantics version skew gate ---- *)

let current_semantics_version : int = 1

type skew_decision =
  | Skew_match
  | Skew_data_warn of { client_ver : int; server_ver : int; notice : string }
  | Skew_code_gate of {
      client_ver : int;
      server_ver : int;
      action : [ `Rebase_required | `Reeval_source ];
      notice : string;
    }

(** Check semantics version skew at sync time
    (borge/local-first.borg#local-first/sync-conflicts SEMANTICS VERSION SKEW):
    - Matching versions -> [Skew_match].
    - Client older than server with code edits -> [`Reeval_source] gate
      (defs are durable source; server re-evaluates under current semantics
      and surfaces behavior skew).
    - Client newer than server with code edits -> [`Rebase_required] gate.
    - Data-only edits across versions -> [Skew_data_warn] (surfaced notice). *)
let check_semantics_skew ~(server_ver : int) ~(client_ver : int)
    ~(has_code_edits : bool) : skew_decision =
  if client_ver = server_ver then Skew_match
  else if has_code_edits then
    let action =
      if client_ver < server_ver then `Reeval_source else `Rebase_required
    in
    let action_s =
      match action with
      | `Reeval_source -> "server re-eval of def source required"
      | `Rebase_required -> "client rebase to server semantics required"
    in
    Skew_code_gate
      { client_ver
      ; server_ver
      ; action
      ; notice =
          Printf.sprintf
            "semantics skew (client v%d != server v%d): %s; behavior skew surfaced"
            client_ver server_ver action_s
      }
  else
    Skew_data_warn
      { client_ver
      ; server_ver
      ; notice =
          Printf.sprintf
            "semantics skew (client v%d != server v%d) on data-only sync: behavior skew surfaced"
            client_ver server_ver
      }

(* ---- Transactions under sync (atomic conflict escalation) ---- *)

type tx_group = {
  tx_id : string;
  paths : string list;
}

(** Enforce cross-sync atomicity for explicit client transaction groups
    (borge/local-first.borg#local-first/sync-conflicts TRANSACTIONS UNDER SYNC):
    if ANY constituent path of a [tx_group] planned as [Conflict _] or
    [Ours_del], escalate EVERY constituent path of that group to [Conflict]
    carrying [tx:<tx_id>] so a cross-sync transaction is never silently
    partial-merged. Returns [(escalated_plans, escalated_tx_ids)]. Pure. *)
let enforce_tx_atomicity ~(tx_groups : tx_group list) (plans : plan list)
    : plan list * string list =
  let has_conflict_or_del path =
    List.exists
      (fun { path = p; outcome } ->
        p = path
        && match outcome with Conflict _ | Ours_del -> true | _ -> false)
      plans
  in
  let broken_groups =
    List.filter
      (fun g -> List.exists has_conflict_or_del g.paths)
      tx_groups
  in
  if broken_groups = [] then (plans, [])
  else
    let path_to_tx = Hashtbl.create 16 in
    List.iter
      (fun g ->
        List.iter
          (fun p ->
            if not (Hashtbl.mem path_to_tx p) then
              Hashtbl.add path_to_tx p g.tx_id)
          g.paths)
      broken_groups;
    let escalated =
      List.map
        (fun ({ path; outcome } as row) ->
          match Hashtbl.find_opt path_to_tx path with
          | None -> row
          | Some tx_id -> (
              match outcome with
              | Conflict _ -> row
              | _ ->
                  { path
                  ; outcome =
                      Conflict
                        ( path
                        , "tx:" ^ tx_id
                        , "atomic-tx-conflict"
                        , "atomic-tx-conflict" )
                  }))
        plans
    in
    (escalated, List.map (fun g -> g.tx_id) broken_groups)

(* ---- report rendering (for the sync/plan prim + UI) ---- *)

let json_of_report (r : classify_report) : string =
  Yojson.Safe.to_string
    (`Assoc
       [ ("same", `Int r.same_len)
       ; ("client_only", `Int (List.length r.client_only))
       ; ("server_only", `Int (List.length r.server_only))
       ; ("diverge", `Int (List.length r.diverge))
       ; ("client_only_paths", `List (List.map (fun (p, _) -> `String p) (normalize r.client_only)))
       ; ("server_only_paths", `List (List.map (fun (p, _) -> `String p) (normalize r.server_only)))
       ; ("diverge_paths", `List (List.map (fun (p, _) -> `String p) (normalize r.diverge)))
       ])

let json_of_plan (plans : plan list) : string =
  Yojson.Safe.to_string
    (`Assoc
       [ ( "rows"
         , `List
             (List.map
                (fun { path; outcome } ->
                  let tag, detail =
                    match outcome with
                    | Unchanged -> ("unchanged", `Null)
                    | Theirs_add -> ("theirs_add", `String path)
                    | Ours_keep -> ("ours_keep", `String path)
                    | Theirs_mod -> ("theirs_mod", `String path)
                    | Identical -> ("identical", `Null)
                    | Conflict (_, b, o, t) ->
                        ("conflict",
                         `Assoc [ ("base", `String b); ("ours", `String o); ("theirs", `String t) ])
                    | Theirs_del -> ("theirs_del", `String path)
                    | Ours_del -> ("ours_del", `String path)
                  in
                  `Assoc [ ("path", `String path); ("outcome", `String tag); ("detail", detail) ])
                plans)
         ) ])

(* ==================================================================
   HIGH-LEVEL SECURITY WIRING (signing, partition, convergent, exit,
   residences — pp/borge/security.borg#laws/high-level)
   ================================================================== *)

let compute_head_hash = Security_high.Signing.compute_head_hash
let sign_manifest = Security_high.Signing.sign_manifest
let verify_signed_manifest = Security_high.Signing.verify_signed_manifest
let signed_manifest_to_yojson = Security_high.Signing.signed_manifest_to_yojson
let signed_manifest_of_yojson = Security_high.Signing.signed_manifest_of_yojson
let sign_branch_root = Security_high.Signing.sign_branch_root
let verify_branch_root = Security_high.Signing.verify_branch_root

(** Partition trust-boundary admission: verify peer's Ed25519-signed
    manifest, migration-027 root hash, optional trusted peer keys, and
    monotonic generation BEFORE planning a three-way merge. *)
let admit_peer_manifest
    ?(trusted_pubs : Mirage_crypto_ec.Ed25519.pub list option)
    ?(last_seen_gen : int64 option)
    ?(expected_hashes : (string * string) list option)
    ~(base : manifest) ~(ours : manifest)
    (peer_sm : Security_high.Signing.signed_manifest) :
    (plan list * Security_high.Partition.peer_merge_verdict, string) result =
  match
    Security_high.Partition.verify_peer_merge_boundary ?trusted_pubs
      ?last_seen_gen ?expected_hashes peer_sm
  with
  | Error e -> Error e
  | Ok verdict ->
      let plans = plan_of base ours verdict.verified_manifest in
      Ok (plans, verdict)

(** Convergent replication admission: verify Ed25519 signature +
    migration-027 root_hash AND reject stale-generation replay via
    [tracker] before running [plan_of]. *)
let reconcile_signed_manifest
    ~(tracker : Security_high.Convergent.generation_tracker)
    ?(expected_pub : Mirage_crypto_ec.Ed25519.pub option)
    ~(base : manifest) ~(ours : manifest)
    (sm : Security_high.Signing.signed_manifest) :
    (plan list * Mirage_crypto_ec.Ed25519.pub, string) result =
  match
    Security_high.Convergent.verify_fresh_manifest ~tracker ?expected_pub sm
  with
  | Error e -> Error e
  | Ok pub ->
      let plans = plan_of base ours (normalize sm.manifest) in
      Ok (plans, pub)

(** Read nodes under [prefixes] from [store] as [Security_high.Exit.exported_node]
    values when a DB connection is live. *)
let read_exit_nodes (store : Store.t) ~(prefixes : string list) :
    Security_high.Exit.exported_node list =
  match Store.conn_of store with
  | None -> []
  | Some conn ->
      List.concat_map
        (fun prefix ->
          let rows =
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string prefix ]
              "SELECT path::text, kind, type_name, (payload->'body')::text, \
               hash, author, updated_at::text \
               FROM tree_nodes WHERE path <@ $1::ltree ORDER BY path::text ASC"
          in
          List.filter_map
            (function
              | [ p; k; ty; b; h; a; u ] -> (
                  match
                    ( Pgx.Value.to_string p,
                      Pgx.Value.to_string k,
                      Pgx.Value.to_string ty,
                      Pgx.Value.to_string h )
                  with
                  | Some path, Some kind, Some type_name, Some hash ->
                      let body =
                        match Pgx.Value.to_string b with
                        | Some s -> (
                            try Yojson.Safe.from_string s
                            with _ -> `String s)
                        | None -> `Assoc []
                      in
                      let author =
                        Pgx.Value.to_string a |> Option.value ~default:""
                      in
                      let updated_at =
                        Pgx.Value.to_string u |> Option.value ~default:""
                      in
                      Some
                        { Security_high.Exit.path;
                          kind;
                          type_name;
                          body;
                          hash;
                          author;
                          updated_at }
                  | _ -> None)
              | _ -> None)
            rows)
        prefixes

(** Create a signed single-file offline exit bundle (LAW 5) for [owner].
    Reads nodes from [store] when [?nodes] is omitted and a DB is live. *)
let export_exit_bundle (store : Store.t)
    ~(priv : Mirage_crypto_ec.Ed25519.priv) ~(owner : string)
    ~(branch : string) ?(generation : int64 option)
    ?(exported_at : string = "offline")
    ?(packages : Security_high.Exit.exported_package list = [])
    ?(nodes : Security_high.Exit.exported_node list option) () :
    Security_high.Exit.exit_bundle =
  let nodes =
    match nodes with
    | Some ns -> ns
    | None ->
        let prefix = "data.u." ^ Tree_store.enc_label owner in
        read_exit_nodes store ~prefixes:[ prefix ]
  in
  let gen =
    match generation with
    | Some g -> g
    | None -> (
        let bid = Store.current_branch_id store in
        match Store.current_generation store ~branch_id:bid with
        | Some n -> n
        | None -> 0L)
  in
  Security_high.Exit.create_bundle ~priv ~owner ~branch ~generation:gen
    ~exported_at ~packages ~nodes ()

(** Verify an exit bundle offline using ONLY public key. *)
let verify_exit_bundle ?(expected_pub : Mirage_crypto_ec.Ed25519.pub option)
    (b : Security_high.Exit.exit_bundle) :
    (Mirage_crypto_ec.Ed25519.pub, string) result =
  Security_high.Exit.verify_bundle ?expected_pub b

(** Ingest an encoded single-file exit bundle completely offline. Verifies
    the Ed25519 signature, package digests, and migration-027 tree_root_hash
    BEFORE touching [store]. Returns the verified bundle on success. *)
let ingest_exit_bundle (store : Store.t)
    ?(expected_pub : Mirage_crypto_ec.Ed25519.pub option)
    ?(apply_to_store : bool = false) (raw_bundle : string) :
    (Security_high.Exit.exit_bundle * int, string) result =
  match Security_high.Exit.decode_bundle raw_bundle with
  | Error e -> Error e
  | Ok bundle -> (
      match Security_high.Exit.verify_bundle ?expected_pub bundle with
      | Error e -> Error e
      | Ok _pub ->
          if not apply_to_store then Ok (bundle, 0)
          else
            match Store.conn_of store with
            | None -> Ok (bundle, 0)
            | Some conn ->
                let applied =
                  List.fold_left
                    (fun n (node : Security_high.Exit.exported_node) ->
                      let body_json = Yojson.Safe.to_string node.body in
                      if node.kind = "datum" then (
                        ignore
                          (Tree_store.upsert_datum conn ~path:node.path
                             ~type_name:node.type_name ~body_json
                             ~author:node.author ~rank:None);
                        n + 1)
                      else (
                        ignore
                          (Tree_store.upsert_hier conn ~path:node.path
                             ~kind:node.kind ~type_name:node.type_name
                             ~body_json ~author:node.author ~rank:None);
                        n + 1))
                    0 bundle.nodes
                in
                Ok (bundle, applied))

(** Admit a residence write fenced by the branch's monotonic [def_gen] and
    verified against [owner_pub] and [revocations]. *)
let admit_residence_write (store : Store.t)
    ~(owner_pub : Mirage_crypto_ec.Ed25519.pub)
    ~(revocations : Security_high.Residences.revocation_list)
    ~(registry : Security_high.Residences.residence_registry)
    ~(tok : Security_high.Residences.residence_token) ~(branch_id : string)
    ~(write_gen : int64) ?(default_def_gen : int64 = 0L)
    ~(is_code_write : bool) ~(now : float) () : (unit, string) result =
  let current_def_gen =
    match Store.current_generation store ~branch_id with
    | Some g -> g
    | None -> default_def_gen
  in
  Security_high.Residences.admit_write ~owner_pub ~revocations ~registry ~tok
    ~branch_id ~write_gen ~current_def_gen ~is_code_write ~now ()

(** Admit a snapshot-pinned effect against the store's current [def_gen]. *)
let admit_snapshot_pinned_effect (store : Store.t)
    ?(default_def_gen : int64 = 0L)
    (eff : Security_high.Residences.pinned_effect) : (unit, string) result =
  let current_def_gen =
    match Store.current_generation store ~branch_id:eff.branch_id with
    | Some g -> g
    | None -> default_def_gen
  in
  Security_high.Residences.admit_pinned_effect ~current_def_gen eff

