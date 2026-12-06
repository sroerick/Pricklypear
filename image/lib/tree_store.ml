(** Pricklypear Image — ONE TREE store (spec [one-tree]).

    The tree is the substrate that will replace the relational
    scaffolding (function_defs / type_defs / view_bindings / data_rows)
    behind the UNCHANGED Nopales prim ABI. This module owns:

      - the PATH GRAMMAR (ltree labels, dots not slashes),
      - the reversible label codec that MUST match migrations/009_tree.sql
        [tree_enc_label] / [tree_uuid_label] exactly,
      - the node ENVELOPE (jsonb) constructors/parsers,
      - content hashing (sha256 over the canonical body).

    P1: pure helpers + DB read/verify helpers. No behavior change yet —
    the tree is written by the SQL shadow-mirror triggers (migration 009)
    and read here for validation. P3 flips prim/store reads to this
    module; P4 makes the tree the write-truth.

    Branch inheritance is NOT baked into the path. The override-walk is
    realized by trying a name under each branch prefix from self up the
    parent chain (first hit wins). Datum paths are USER-OWNED (not branch
    lenses): data.u.<user>.<type>.<id> + data.shared.<type>.<id> per
    [one-tree.branching-interaction] /data DECISION. *)


(* ---- label codec (MUST match 009_tree.sql) ---- *)

(** ltree labels admit [A-Za-z0-9_] only. Encode arbitrary text as
    base64url-ish of the raw bytes: '+'->'_', '/'->'-', strip '=', append
    the pad count (0/1/2). Empty -> "x". Mirrors tree_enc_label in SQL. *)
let enc_label (s : string) : string =
  if s = "" then "x"
  else begin
    let b64 = Base64.encode_string ~pad:true s in
    let len = String.length b64 in
    let pad =
      if len >= 2 && String.sub b64 (len - 2) 2 = "==" then 2
      else if len >= 1 && b64.[len - 1] = '=' then 1
      else 0
    in
    let core = if pad > 0 then String.sub b64 0 (len - pad) else b64 in
    let buf = Bytes.of_string core in
    for i = 0 to Bytes.length buf - 1 do
      match Bytes.get buf i with
      | '+' -> Bytes.set buf i '_'
      | '/' -> Bytes.set buf i '-'
      | c -> ignore c
    done;
    Bytes.unsafe_to_string buf ^ string_of_int pad
  end

(** Inverse of [enc_label]. Returns None on malformed input. *)
let dec_label (s : string) : string option =
  if s = "x" then Some ""
  else begin
    let len = String.length s in
    if len < 1 then None
    else begin
      let pad_digit = s.[len - 1] in
      if pad_digit < '0' || pad_digit > '2' then None
      else begin
        let pad = Char.code pad_digit - Char.code '0' in
        let core = String.sub s 0 (len - 1) in
        let buf = Bytes.of_string core in
        for i = 0 to Bytes.length buf - 1 do
          match Bytes.get buf i with
          | '_' -> Bytes.set buf i '+'
          | '-' -> Bytes.set buf i '/'
          | c -> ignore c
        done;
        let b64 = Bytes.unsafe_to_string buf ^ String.make pad '=' in
        match Base64.decode ~pad:true b64 with
        | Ok raw -> Some raw
        | Error _ -> None
      end
    end
  end

(** UUID -> ltree-safe label (strip dashes). Mirrors tree_uuid_label. *)
let uuid_label (u : string) : string =
  String.concat "" (String.split_on_char '-' u)

(* ---- path constructors ---- *)

let fn_path ~branch_id ~name =
  Printf.sprintf "b.%s.fn.%s" (uuid_label branch_id) (enc_label name)

let type_path ~branch_id ~name =
  Printf.sprintf "b.%s.type.%s" (uuid_label branch_id) (enc_label name)

let route_path ~branch_id ~route =
  Printf.sprintf "b.%s.route.%s" (uuid_label branch_id) (enc_label route)

let pkg_path ~branch_id ~name =
  Printf.sprintf "b.%s.pkg.%s" (uuid_label branch_id) (enc_label name)

(** Seed corpus types — visible to every session under data.shared.*.
    The SERVER-side authority is the tree_is_seed_type / tree_seed_types
    SQL in migrations/016_seed_single_source.sql (the single place the
    list is defined on the DB). This OCaml array is the pure mirror needed
    by the DB-free `node-path` prim; verify_seed_types checks it against
    the SQL authority at boot so drift is caught automatically. *)
let seed_types = [ "bible-verse"; "bible-book"; "bible-interlinear"; "strongs-entry"; "guestbook_entry" ]

let is_seed_type (type_name : string) : bool =
  List.mem type_name seed_types

(** Read the authoritative seed list from SQL (tree_seed_types). *)
let db_seed_types (conn : Store_db.conn) : string list =
  try
    let rows =
      Store_db.exec conn "SELECT t FROM unnest(tree_seed_types()) AS u(t)"
    in
    List.filter_map
      (function [ c ] -> Pgx.Value.to_string c | _ -> None)
      rows
  with exn ->
    Printf.eprintf "[store] tree_seed_types() query failed: %s\n%!"
      (Printexc.to_string exn);
    []

(** Verify the OCaml mirror matches the SQL authority. Non-fatal: logs a
    warning so an out-of-date Tree_store.seed_types is surfaced without
    taking the image down. Call once at boot (Store.connect succeeded). *)
let verify_seed_types (conn : Store_db.conn) : unit =
  let sorted = List.sort String.compare in
  let db = sorted (db_seed_types conn) in
  let oml = sorted seed_types in
  if db <> oml then
    Printf.eprintf
      "[store] WARNING: OCaml seed_types [%s] != DB tree_seed_types [%s];\n\
       %s    update image/lib/tree_store.ml seed_types to match migrations/016.\n%!"
      (String.concat "," oml)
      (String.concat "," db)
      (if db = [] then "      (DB returned nothing — migrations not applied?)\n    " else "")

(** Datum path. Prefer [~user] for per-user rows; seed types always land
    under data.shared regardless of user. Without ~user, non-seed types
    use data.u.unknown — writers must pass ~user.

    [~lens] opts into the versioned data lens namespace: the path becomes
    data.l.<lens>.<user>.<type>.<id> instead of data.u.<user>.<type>.<id>.
    A data lens is a deliberate fork of the user's live data that can
    diverge and merge back (one-tree.borg branching-interaction, 2026-08-23
    make). Seed types are never lensed — data.shared is branch-free.

    [~space] constructs the shared data space path data.s.<space>.<type>.<id>
    (branching.shared-data-spaces; migrations/029_data_spaces.sql). The
    authoritative SPACE ROUTING lives in the SQL tree_datum_path, which
    consults data_space_types (type admission is dynamic — this pure mirror
    cannot see it); callers that need the true path of an admitted type
    must look the space up and pass [~space] themselves (see
    Crud.node_path). Lookup order matches SQL: seed -> lens -> space ->
    user. *)
let datum_path ?user ?(lens : string option = None)
    ?(space : string option = None) ~type_name ~id () =
  let id_lab = uuid_label id in
  let ty_lab = enc_label type_name in
  if is_seed_type type_name then
    Printf.sprintf "data.shared.%s.%s" ty_lab id_lab
  else
    let u =
      match user with
      | Some s when s <> "" -> s
      | _ -> "unknown"
    in
    match lens with
    | Some l when l <> "" ->
        Printf.sprintf "data.l.%s.%s.%s.%s" (enc_label l) (enc_label u) ty_lab id_lab
    | _ ->
        (match space with
         | Some sp when sp <> "" ->
             Printf.sprintf "data.s.%s.%s.%s" (enc_label sp) ty_lab id_lab
         | _ ->
             Printf.sprintf "data.u.%s.%s.%s" (enc_label u) ty_lab id_lab)

(* ---- content hashing ---- *)

(* HASH DOMAIN (unified 2026-09, one-tree.hash-domain): node hashes are
   sha256 over PG's CANONICAL jsonb text of the body —
   digest((payload->'body')::text) — computed DB-SIDE in every writer
   (below + the 009 mirror triggers), never OCaml-side. One
   canonicalization, one implementation, writer-independent: the 009
   mirror and tree-first writes now produce IDENTICAL hashes for
   identical bodies, so tree_versions.hash is comparable across write
   paths and branch_status reads stored hashes directly. The old
   OCaml-side hash_body (sha256 of compact Yojson text) is GONE — it
   produced a different domain for the same body and was the root of
   the 2026-08-28 cross-writer mismatch. *)

(* ---- node envelope ---- *)

type node = {
  id : string;
  path : string;
  kind : string;             (* fn | type | route | datum | folder | note | heading | link *)
  type_name : string option; (* datum: the Nopales type *)
  body : Yojson.Safe.t;      (* canonical body (AST / fields / route) *)
  author : string;
  doc : string option;       (* fn only *)
  hash : string;
  created_at : string;       (* row column; source of truth (not in payload) *)
  updated_at : string;       (* row column; advanced on every upsert *)
  rank : string option;      (* sibling-order: NULL = unordered (sorts last) *)
}

let node_of_row (row : Pgx.row) : node option =
  (* Expected column order: id, path, kind, type_name, payload, hash,
     author, created_at, updated_at, rank (see select_cols) *)
  match row with
  | [ id_c; path_c; kind_c; type_c; payload_c; hash_c; author_c;
      created_c; updated_c; rank_c ] ->
      (match Pgx.Value.to_string id_c,
             Pgx.Value.to_string path_c,
             Pgx.Value.to_string kind_c,
             Pgx.Value.to_string payload_c,
             Pgx.Value.to_string hash_c,
             Pgx.Value.to_string author_c,
             Pgx.Value.to_string created_c,
             Pgx.Value.to_string updated_c with
       | Some id, Some path, Some kind, Some payload_s, Some hash, Some author,
         Some created_at, Some updated_at ->
           (try
              let payload = Yojson.Safe.from_string payload_s in
              let body =
                match payload with
                | `Assoc kvs ->
                    (match List.assoc_opt "body" kvs with
                     | Some b -> b
                     | None -> `Null)
                | _ -> `Null
              in
              let doc =
                match payload with
                | `Assoc kvs ->
                    (match List.assoc_opt "doc" kvs with
                     | Some (`String d) -> Some d
                     | _ -> None)
                | _ -> None
              in
              Some { id; path; kind;
                     type_name = Pgx.Value.to_string type_c;
                     body; author; doc; hash;
                     created_at; updated_at;
                     rank = Pgx.Value.to_string rank_c }
            with Yojson.Json_error _ -> None)
       | _ -> None)
  | _ -> None

(* ---- PERF-9: in-image subtree read cache (docs/caching-strategy.md L2) ----

   One image, one writer: every datum/hier write goes through a write prim
   below, and every prim calls [write_bump] in the same tx, so a
   generation-stamped entry can never outlive the write that invalidates
   it. Entries are keyed (prefix, pp.user): the RLS floor (SET LOCAL
   pp.user per tx) differs per reader identity, so the cache never crosses
   users.

   Belt and braces: entries also expire after [cache_ttl_s] seconds. That
   bounds staleness from write paths that reach tree_nodes without a prim
   (scaffolding-mirror triggers on promote/merge, crud's lens-fork SQL). It
   costs one gettimeofday per hit; render scans re-hit within milliseconds.

   Only COMPLETE (untruncated) scans become entries: a read whose row
   count hit LIMIT is not a full snapshot and must never answer a larger
   later ask. A cached entry is therefore the full prefix snapshot for
   that user; a caller's smaller limit is applied by truncation, which
   preserves the SQL ordering. *)

let cache_ttl_s = 30.0

(* Entry: (stored_at, family generation, grant generation, nodes). The
   grant generation is the DB-side data_grants_generation counter (051):
   grants change outside the image's write prims, so a data.* entry must
   also match it or a revoke would be served until the TTL. *)
let cache_tbl : (string * string, float * int64 * int64 * node list) Hashtbl.t =
  Hashtbl.create 16

let cache_gen = ref 0L

let cache_mu = Eio.Mutex.create ()

(** Bump the generation and drop every stamped entry. Called by every
    write prim AFTER its row write, inside the same tx, so the cache never
    serves a row the next statement can no longer see. *)
(* debug write-churn + cache stats (roerick 10-22): in-memory only, never
   stored. Counters ride [write_bump] (every write prim calls it inside
   its tx) and [cached_list_subtree] (hit/miss). Summarized by the
   (debug/stats) prim and /debug/stats. *)
let stats_total = Atomic.make 0
let stats_by_prefix : (string, int) Hashtbl.t = Hashtbl.create 16
let stats_minute : (int * int) array = Array.init 60 (fun _ -> (0, 0))
let stats_hits = Atomic.make 0
let stats_misses = Atomic.make 0

let stats_prefix_of (p : string) : string =
  match String.index_opt p '.' with
  | Some i ->
      (match String.index_from_opt p (i + 1) '.' with
       | Some j -> String.sub p 0 j
       | None -> p)
  | None -> p

(* PERF-10 (2026-11-02): invalidation is scoped to a PATH FAMILY - the first
   two labels of a path, i.e. b.<branch>, data.u.<user>, data.s.<space>.
   (debug/stats) on prod showed 3513 of 3577 writes landing on ONE code
   branch while data reads lost their snapshots with every one of them (48
   hits / 137 misses, and a miss is a ~1s tree_nodes scan). A code write
   cannot change a datum subtree's snapshot, so the families are independent:
   a write bumps only its own family. A write with NO path (move, delete,
   mirror SQL) still clears the whole table, and the 30s TTL still bounds
   writes that reach tree_nodes without a prim. *)
let fam_gen : (string, int64) Hashtbl.t = Hashtbl.create 16

(* The generation a cache entry is stamped with: the write counter of its own
   path family. Read under cache_mu. *)
let family_gen_locked (prefix : string) : int64 =
  Option.value (Hashtbl.find_opt fam_gen (stats_prefix_of prefix)) ~default:0L

let write_bump ?(path : string option = None) () : unit =
  Eio.Mutex.lock cache_mu;
  cache_gen := Int64.succ !cache_gen;
  (match path with
   | None -> Hashtbl.reset cache_tbl (* unknown path: every snapshot dies *)
   | Some p ->
       let fam = stats_prefix_of p in
       let g = Option.value (Hashtbl.find_opt fam_gen fam) ~default:0L in
       Hashtbl.replace fam_gen fam (Int64.succ g);
        (* drop this family's snapshots, and any entry whose prefix is an
           ANCESTOR of the written path: that snapshot contains the row *)
        let is_ancestor a b =
          String.length a < String.length b
          && String.starts_with ~prefix:a b
          && b.[String.length a] = '.'
        in
        let dead =
          Hashtbl.fold
            (fun (pre, user) _ acc ->
              if String.equal (stats_prefix_of pre) fam || is_ancestor pre p
              then (pre, user) :: acc
              else acc)
            cache_tbl []
         in
       List.iter (fun k -> Hashtbl.remove cache_tbl k) dead);
  Atomic.incr stats_total;
  (match path with
   | Some p ->
       let pre = stats_prefix_of p in
       let n = Option.value (Hashtbl.find_opt stats_by_prefix pre) ~default:0 in
       Hashtbl.replace stats_by_prefix pre (n + 1)
   | None -> ());
  let minute = int_of_float (Unix.gettimeofday () /. 60.0) in
  let i = minute mod 60 in
  let (m0, c0) = stats_minute.(i) in
  stats_minute.(i) <- if m0 = minute then (m0, c0 + 1) else (minute, 1);
  Eio.Mutex.unlock cache_mu

let debug_stats_json () : string =
  Eio.Mutex.lock cache_mu;
  let gen = !cache_gen in
  let prefixes =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) stats_by_prefix []
    |> List.sort compare
    |> List.map (fun (k, v) -> Printf.sprintf "\"%s\":%d" k v)
    |> String.concat ","
  in
  let now_min = int_of_float (Unix.gettimeofday () /. 60.0) in
  let minutes =
    Array.fold_left
      (fun acc (m, c) ->
        if c > 0 && m >= now_min - 60 then (m, c) :: acc else acc)
      [] stats_minute
    |> List.sort compare
    |> List.map (fun (m, c) ->
           Printf.sprintf "{\"age_min\":%d,\"writes\":%d}" (now_min - m) c)
    |> String.concat ","
  in
  Eio.Mutex.unlock cache_mu;
    Printf.sprintf
      "{\"gen\":%Ld,\"writes_total\":%d,\"writes_by_prefix\":{%s},\"writes_per_min\":[%s],\"l2_hits\":%d,\"l2_misses\":%d,\"timing\":%s}"
      gen (Atomic.get stats_total) prefixes minutes (Atomic.get stats_hits)
      (Atomic.get stats_misses) (Timing.aggregates_json ())
(* ---- write helpers (upsert/delete tree_nodes; the reverse trigger mirrors
   to the legacy tables in the same tx) ----

   ONE write convention (i-1788670475): every write helper returns
   (string, string) result — Ok <path-or-id> | Error <message> — instead
   of the previous mix of unit-swallow / bool / string option / result.
   SQL exceptions PROPAGATE (callers' try/with and tx-abort semantics
   depend on them; catching here would turn a tx-abort into a silent
   partial commit). Row ABSENCE (delete_fn / update_datum /
   delete_datum) is an Error VALUE, not an exception — absence must stay
   non-raising where idempotency is relied on (pin-hygiene unpin);
   callers map it to their own no-row contract (Crud renders VNil). *)

let upsert_fn ?(package : string option) (conn : Store_db.conn)
    ~(branch_id : string) ~(name : string)
    ~(body_json : string) ~(author : string) ~(doc : string option)
    : (string, string) result =
        let path = fn_path ~branch_id ~name in
      let sql =
        "INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, updated_at) " ^
        "VALUES ($1::ltree, 'fn', NULL, " ^
        "  jsonb_build_object('v',1,'kind','fn','path',$1::text,'type','fn','body',$2::jsonb, " ^
        "    'author',$3::text,'doc',$4::text,'package',$5::text, " ^
        "    'hash',encode(digest($2::jsonb::text,'sha256'),'hex')), " ^
        "  encode(digest($2::jsonb::text,'sha256'),'hex'), $3::text, now()) " ^
        "ON CONFLICT (path) DO UPDATE SET " ^
        "  payload = CASE " ^
        "    WHEN $5::text IS NOT NULL THEN EXCLUDED.payload " ^
        "    WHEN tree_nodes.payload ? 'package' " ^
        "      THEN jsonb_set(EXCLUDED.payload, '{package}', tree_nodes.payload->'package') " ^
        "    ELSE EXCLUDED.payload END, " ^
        "  hash=EXCLUDED.hash, author=EXCLUDED.author, updated_at=now()" in
      let doc_param = match doc with Some d -> Pgx.Value.of_string d | None -> Pgx.Value.null in
      let pkg_param = match package with Some p -> Pgx.Value.of_string p | None -> Pgx.Value.null in
      let _ =
        Store_db.exec conn
          ~params:[ Pgx.Value.of_string path; Pgx.Value.of_string body_json;
                    Pgx.Value.of_string author; doc_param; pkg_param ]
          sql
      in
      (* tmp/eval-fast-path: incremental-rehydrate journal (def writes). *)
      Def_journal.record_upsert ~branch_id ~name;
          write_bump ~path:(Some path) ();
      Ok (fn_path ~branch_id ~name)

(** Phase 3 tree-truth package provenance stamp on tree_nodes.payload. *)
let tag_fn_package (conn : Store_db.conn) ~(branch_id : string)
    ~(name : string) ~(package : string) : unit =
  let path = fn_path ~branch_id ~name in
  let sql =
    "UPDATE tree_nodes SET payload = jsonb_set(payload, '{package}', to_jsonb($2::text)), " ^
    "  updated_at = now() WHERE path = $1::ltree AND kind = 'fn'"
  in
  ignore (Store_db.exec conn ~params:[ Pgx.Value.of_string path; Pgx.Value.of_string package ] sql);
  write_bump ~path:(Some path) ()

(** Stamp untagged fn tree_nodes on [branch_id] matching [package], [package/*],
    or [exports] with [package] directly on tree_nodes.payload (Phase 3 truth;
    reverse mirror updates function_defs.package). *)
let stamp_package_tree_nodes (conn : Store_db.conn) ~(branch_id : string)
    ~(package : string) ~(exports_json : string) : unit =
  let root = "b." ^ uuid_label branch_id ^ ".fn" in
  let sql =
    "UPDATE tree_nodes SET payload = jsonb_set(payload, '{package}', to_jsonb($2::text)), " ^
    "  updated_at = now() " ^
    "WHERE path <@ $1::ltree AND kind = 'fn' " ^
    "  AND (payload->>'package' IS NULL OR payload->>'package' = '') " ^
    "  AND (def_name = $2 OR def_name LIKE $2 || '/%' " ^
    "       OR def_name = ANY (SELECT jsonb_array_elements_text($3::jsonb)))"
  in
  ignore
    (Store_db.exec conn
       ~params:[ Pgx.Value.of_string root; Pgx.Value.of_string package;
                 Pgx.Value.of_string exports_json ]
       sql);
  write_bump ~path:(Some root) ()

let upsert_type ?(migrated : bool = false) ?(schema_vers : int = 1)
    (conn : Store_db.conn) ~(branch_id : string) ~(name : string)
    ~(fields_json : string) ~(author : string) : (string, string) result =
  (* conn: Store_db.conn (tx-aware) *)
        let path = type_path ~branch_id ~name in
      let sql =
        "INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, updated_at) " ^
        "VALUES ($1::ltree, 'type', $2::text, " ^
        "  jsonb_build_object('v',1,'kind','type','path',$1::text,'type',$2::text,'body',$3::jsonb, " ^
        "    'author',$4::text,'doc',NULL, " ^
        "    'migrated',$5::boolean,'schema_vers',$6::int, " ^
        "    'hash',encode(digest($3::jsonb::text,'sha256'),'hex')), " ^
        "  encode(digest($3::jsonb::text,'sha256'),'hex'), $4::text, now()) " ^
        "ON CONFLICT (path) DO UPDATE SET payload=EXCLUDED.payload, hash=EXCLUDED.hash, " ^
        "  author=EXCLUDED.author, updated_at=now()" in
      let _ =
        Store_db.exec conn
          ~params:[ Pgx.Value.of_string path; Pgx.Value.of_string name;
                    Pgx.Value.of_string fields_json; Pgx.Value.of_string author;
                    Pgx.Value.of_string (if migrated then "true" else "false");
                    Pgx.Value.of_string (string_of_int schema_vers) ]
          sql
      in
          write_bump ~path:(Some path) ();
      Ok (type_path ~branch_id ~name)

let upsert_route (conn : Store_db.conn) ~(branch_id : string) ~(route : string)
    ~(handler : string) ~(visibility : string) : (string, string) result =
  (* conn: Store_db.conn (tx-aware) *)
        let path = route_path ~branch_id ~route in
      let body_json =
        Yojson.Safe.to_string
          (`Assoc [ ("route", `String route); ("handler", `String handler);
                    ("visibility", `String visibility) ]) in
      let sql =
        "INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, updated_at) " ^
        "VALUES ($1::ltree, 'route', NULL, " ^
        "  jsonb_build_object('v',1,'kind','route','path',$1::text,'type','route','body',$2::jsonb, " ^
        "    'author','system','doc',NULL, " ^
        "    'hash',encode(digest($2::jsonb::text,'sha256'),'hex')), " ^
        "  encode(digest($2::jsonb::text,'sha256'),'hex'), 'system', now()) " ^
        "ON CONFLICT (path) DO UPDATE SET payload=EXCLUDED.payload, hash=EXCLUDED.hash, " ^
        "  updated_at=now()" in
      let _ =
        Store_db.exec conn
          ~params:[ Pgx.Value.of_string path; Pgx.Value.of_string body_json ]
          sql
      in
      (* tmp/eval-fast-path: route writes dirty the session route table. *)
      Def_journal.record_routes ~branch_id;
        write_bump ();
      Ok (route_path ~branch_id ~route)

let delete_fn (conn : Store_db.conn) ~(branch_id : string) ~(name : string)
    : (string, string) result =
  (* conn: Store_db.conn (tx-aware). No row at the path is an Error
     VALUE, not an exception: the pin-hygiene unpin path relies on
     delete_fn being idempotent (a spurious journal Remove is harmless —
     the name is simply not bound), so absence must stay non-raising. *)
        let path = fn_path ~branch_id ~name in
      let sql = "DELETE FROM tree_nodes WHERE path = $1::ltree RETURNING path::text" in
      let rows =
        Store_db.exec conn ~params:[ Pgx.Value.of_string path ] sql
      in
      (* tmp/eval-fast-path: journal removes even when the row was absent
         (the pin-hygiene unpin path relies on delete_fn being idempotent;
         a spurious journal Remove is harmless — the name is simply not
         bound). *)
      Def_journal.record_remove ~branch_id ~name;
        write_bump ();
      if rows <> [] then Ok path
      else Error ("delete_fn: no row at " ^ path)

let insert_datum_with_path ?(acted_by : string option = None)
    (conn : Store_db.conn) ~(type_name : string) ~(fields_json : string)
    ~(author : string) : (string * string, string) result =
  (* id generated by PG; path via tree_datum_path (013/029/034) so seed vs
     user vs space roots stay consistent with the SQL mirror. The optional
     ROW-LEVEL space (034) comes from the body's "space" field, so an open
     Board card routes to data.s.board.* without type-level admission. *)
  let sql =
    "WITH nid AS (SELECT gen_random_uuid() AS id) " ^
    "INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, updated_at) " ^
"SELECT tree_datum_path($1::text, nid.id, $3::text, '', " ^
"         COALESCE(NULLIF($2::jsonb->>'space',''),'')), 'datum', $1::text, " ^
    "  jsonb_build_object('v',1,'kind','datum', " ^
"    'path', tree_datum_path($1::text, nid.id, $3::text, '', " ^
"              COALESCE(NULLIF($2::jsonb->>'space',''),''))::text, " ^
      "    'type',$1::text,'body',$2::jsonb,'author',$3::text,'doc',NULL, " ^
      "    'acted_by',$4::text, " ^
      "    'hash',encode(digest($2::jsonb::text,'sha256'),'hex')), " ^
    "  encode(digest($2::jsonb::text,'sha256'),'hex'), $3::text, now() " ^
    "FROM nid RETURNING tree_datum_id(path)::text, path::text" in
  let rows =
    Store_db.exec conn
        ~params:[ Pgx.Value.of_string type_name; Pgx.Value.of_string fields_json;
                  Pgx.Value.of_string author;
                  (match acted_by with
                   | Some a -> Pgx.Value.of_string a
                   | None -> Pgx.Value.null) ]
        sql
  in
    write_bump ();
  (match rows with
   | [ [ id_c; path_c ] ] ->
       (match Pgx.Value.to_string id_c, Pgx.Value.to_string path_c with
        | Some id, Some path -> Ok (id, path)
        | _ -> Error "insert_datum: no id/path returned")
   | _ -> Error "insert_datum: failed")

let insert_datum ?(acted_by : string option = None)
    (conn : Store_db.conn) ~(type_name : string) ~(fields_json : string)
    ~(author : string) : (string, string) result =
  match insert_datum_with_path ~acted_by conn ~type_name ~fields_json ~author with
  | Ok (id, _path) -> Ok id
  | Error e -> Error e

let update_datum_with_path ?(acted_by : string option = None)
    (conn : Store_db.conn) ~(type_name : string) ~(id : string)
    ~(fields_json : string) : (string * string, string) result =
  (* Match by datum id (last path label) so old and new path shapes both work,
       but constrain to LIVE datum paths (exclude the data.l namespace). A data lens fork
     shadows the same (type,id) under data.l.<lens>.<user>; without this guard
     the UPDATE hits both live and lens nodes, RETURNING yields 2 rows, the
     single-row match returns None (prim reports failure), and the forward
     mirror trigger (tree_mirror_data_rows) purges the lens copy. With the
     guard the lens keeps its snapshot body and survives until merge/abandon.
     Take the first RETURNING row as a safety net against stale live paths. *)
  let sql =
      "UPDATE tree_nodes SET " ^
      "  payload = jsonb_set(jsonb_set(jsonb_set(payload,'{body}',$2::jsonb),'{hash}', " ^
        "    to_jsonb(encode(digest($2::jsonb::text,'sha256'),'hex'))),'{acted_by}', " ^
        "    COALESCE(to_jsonb($4::text), payload->'acted_by', 'null'::jsonb)), " ^
      "  hash = encode(digest($2::jsonb::text,'sha256'),'hex'), updated_at = now() " ^
    "WHERE kind='datum' AND tree_datum_id(path) = $1::uuid " ^
    "  AND (type_name = $3 OR type_name IS NULL) " ^
    "  AND NOT (path <@ 'data.l'::ltree) " ^
    "RETURNING tree_datum_id(path)::text, path::text" in
  let rows =
    Store_db.exec conn
        ~params:[ Pgx.Value.of_string id; Pgx.Value.of_string fields_json;
                  Pgx.Value.of_string type_name;
                  (match acted_by with
                   | Some a -> Pgx.Value.of_string a
                   | None -> Pgx.Value.null) ]
      sql
  in
    write_bump ();
  (match rows with
   | [ id_c; path_c ] :: _ ->
       (match Pgx.Value.to_string id_c, Pgx.Value.to_string path_c with
        | Some id, Some path -> Ok (id, path)
        | _ -> Error "update_datum: no id/path returned")
   | _ -> Error "update_datum: no row")

let update_datum ?(acted_by : string option = None) (conn : Store_db.conn)
    ~(type_name : string) ~(id : string) ~(fields_json : string)
    : (string, string) result =
  match update_datum_with_path ~acted_by conn ~type_name ~id ~fields_json with
  | Ok (id, _path) -> Ok id
  | Error e -> Error e

let delete_datum (conn : Store_db.conn) ~(type_name : string) ~(id : string) :
    (string, string) result =
  (* Constrain to LIVE datum paths (exclude the data.l namespace) for the same reason as
     update_datum: don't delete a lens copy that shadows the live row.
     Outgoing edges (one-tree.tree-edges: <source>.lnk.<id>) die with their owner. *)
  let sql =
    "DELETE FROM tree_nodes WHERE kind='datum' AND tree_datum_id(path) = $1::uuid " ^
    "  AND (type_name = $2 OR type_name IS NULL) " ^
    "  AND NOT (path <@ 'data.l'::ltree) " ^
    "RETURNING tree_datum_id(path)::text, path::text" in
  let rows =
    Store_db.exec conn
      ~params:[ Pgx.Value.of_string id; Pgx.Value.of_string type_name ]
      sql
  in
  List.iter
    (function
      | [ _; path_c ] -> (
          match Pgx.Value.to_string path_c with
          | Some p when p <> "" ->
              let lnk_prefix = p ^ ".lnk" in
              ignore
                (Store_db.exec conn
                   ~params:[ Pgx.Value.of_string lnk_prefix ]
                   "DELETE FROM tree_nodes WHERE kind = 'link' AND path <@ $1::ltree")
          | _ -> ())
      | _ -> ())
    rows;
    write_bump ();
  (match rows with
   | [ id_c; _ ] :: _ ->
       (match Pgx.Value.to_string id_c with
        | Some id -> Ok id
        | None -> Error "delete_datum: no id returned")
   | _ -> Error "delete_datum: no row")

(** Upsert a datum node at [path] (kind="datum"). When the path's id
    label is a placeholder (empty, "_", or "new"), generate a fresh uuid
    via gen_random_uuid() and build the path with tree_datum_path the
    way insert_datum does — so a caller can create a new datum node by
    path without pre-allocating an id. Otherwise the caller-supplied
    full path is used (data.u.<user>.<type>.<id> or data.shared.<type>.<id>).
    Typed-boundary validation runs in the caller (crud.ml check_type_fields);
    this function is the SQL write. ON CONFLICT (path) DO UPDATE the
    body/hash/author so the same prim upserts and updates. The reverse
    mirror (tree_from_nodes) syncs data_rows. Returns Ok path | Error msg. *)
let upsert_datum ?(acted_by : string option = None) (conn : Store_db.conn)
    ~(path : string) ~(type_name : string) ~(body_json : string)
    ~(author : string) ~(rank : string option) : (string, string) result =
  let last_label =
    let parts = String.split_on_char '.' path in
    match List.rev parts with [] -> "" | l :: _ -> l
  in
  let is_placeholder =
    last_label = "" || last_label = "_" || last_label = "new"
  in
  let run_sql ~params sql =
    try
      let rows = Store_db.exec conn ~params sql in
        write_bump ();
      (match rows with
       | [ [ p ] ] ->
           (match Pgx.Value.to_string p with
            | Some s -> Ok s
            | None -> Error "upsert_datum: no path returned")
       | _ -> Error "upsert_datum: failed")
    with exn -> Error ("upsert_datum: " ^ Printexc.to_string exn)
  in
  if is_placeholder then
    (* Generate uuid + path via tree_datum_path(type_name, id, author).
       The generated path is always ltree-safe; no valid_path check on
       the caller's placeholder path. *)
    if type_name = "" then Error "upsert_datum: empty type_name"
    else
      let sql =
        "WITH nid AS (SELECT gen_random_uuid() AS id) " ^
        "INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, rank, updated_at) " ^
"SELECT tree_datum_path($1::text, nid.id, $3::text, '', " ^
"         COALESCE(NULLIF($2::jsonb->>'space',''),'')), 'datum', $1::text, " ^
        "  jsonb_build_object('v',1,'kind','datum', " ^
"    'path', tree_datum_path($1::text, nid.id, $3::text, '', " ^
"              COALESCE(NULLIF($2::jsonb->>'space',''),''))::text, " ^
          "    'type',$1::text,'body',$2::jsonb,'author',$3::text,'doc',NULL, " ^
          "    'acted_by',$5::text, " ^
        "    'hash',encode(digest($2::jsonb::text,'sha256'),'hex')), " ^
        "  encode(digest($2::jsonb::text,'sha256'),'hex'), $3::text, $4::text, now() " ^
        "FROM nid ON CONFLICT (path) DO UPDATE SET " ^
        "  payload = EXCLUDED.payload, hash = EXCLUDED.hash, " ^
        "  author = EXCLUDED.author, " ^
        "  rank = COALESCE(EXCLUDED.rank, tree_nodes.rank), " ^
        "  updated_at = now() " ^
        "RETURNING path::text"
      in
      run_sql ~params:
        [ Pgx.Value.of_string type_name; Pgx.Value.of_string body_json;
          Pgx.Value.of_string author;
            (match rank with Some r -> Pgx.Value.of_string r | None -> Pgx.Value.null);
            (match acted_by with
             | Some a -> Pgx.Value.of_string a
             | None -> Pgx.Value.null) ]
        sql
  else if type_name = "" then Error "upsert_datum: empty type_name"
  else
    let sql =
      "INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, rank, updated_at) " ^
      "VALUES ($1::ltree, 'datum', $2::text, " ^
      "  jsonb_build_object('v',1,'kind','datum','path',$1::text,'type',$2::text, " ^
        "    'body',$3::jsonb,'author',$4::text,'doc',NULL, " ^
        "    'acted_by',$6::text, " ^
      "    'hash',encode(digest($3::jsonb::text,'sha256'),'hex')), " ^
      "  encode(digest($3::jsonb::text,'sha256'),'hex'), $4::text, $5::text, now()) " ^
      "ON CONFLICT (path) DO UPDATE SET " ^
      "  payload = EXCLUDED.payload, hash = EXCLUDED.hash, " ^
      "  author = EXCLUDED.author, " ^
      "  rank = COALESCE(EXCLUDED.rank, tree_nodes.rank), " ^
      "  updated_at = now() " ^
      "RETURNING path::text"
    in
    run_sql ~params:
      [ Pgx.Value.of_string path; Pgx.Value.of_string type_name;
        Pgx.Value.of_string body_json; Pgx.Value.of_string author;
          (match rank with Some r -> Pgx.Value.of_string r | None -> Pgx.Value.null);
          (match acted_by with
           | Some a -> Pgx.Value.of_string a
           | None -> Pgx.Value.null) ]
      sql

(* ---- Object-model field-type lattice (borge/object-model.borg#object-model/type-system) ----

   Field types:
     :string         text
     :int            int8
     :bool           bool
     :timestamptz    timestamptz (ISO-8601 / RFC-3339 with timezone)
     :ref <type>     tagged id {"__ref__": ["<type>", "<id>"]} of a row of <type>
     :array <type>   homogeneous array <type>[]
     :json           jsonb (schemaless escape hatch)
   Plus TAny for backward-compatible untyped fields declared by name only.
   No inheritance, no subtyping: types match strictly. Cycles in the type graph
   are allowed because :ref holds a tagged id, not a nested value. *)

type field_type =
  | TString
  | TInt
  | TBool
  | TTimestamptz
  | TRef of string
  | TArray of field_type
  | TJson
  | TAny

type field_spec = {
  field_name : string;
  field_type : field_type;
}

let is_ltree_path_text (path : string) : bool =
  path <> ""
  && List.for_all
       (fun lab ->
         lab <> ""
         && String.for_all
              (fun c ->
                (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
                || (c >= '0' && c <= '9') || c = '_' || c = '-')
              lab)
       (String.split_on_char '.' path)

(* ---- :ref edge materialization helpers (one-tree.tree-edges :ref UNIFICATION) ----

   Unified on the canonical [field_type] / [field_spec] lattice above:
   every [TRef target] and [TArray (TRef target)] field declared on a type
   materializes as deterministic edge node(s) at
     <source>.lnk.ref_<hex(field_name)>[_<idx>]
   with body {"to": "<target-path>", "kind": "<field_name>", "label": "<target>"}.
   Both tagged object-model ref values {"__ref__": ["<type>", "<id>"]} AND
   direct ltree path strings resolve cleanly to target paths. *)

let ref_fields_of_specs (specs : field_spec list) : (string * string * bool) list =
  List.filter_map
    (fun (sp : field_spec) ->
      match sp.field_type with
      | TRef target -> Some (sp.field_name, target, false)
      | TArray (TRef target) -> Some (sp.field_name, target, true)
      | _ -> None)
    specs

(** Hex-encode a field name into strictly [a-z0-9] for deterministic,
    collision-free, universally ltree-safe materialized :ref edge labels. *)
let hex_encode_label (s : string) : string =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let ref_edge_label ~(field_name : string) ?(index : int option = None) () : string =
  let base = "ref_" ^ hex_encode_label field_name in
  match index with
  | None -> base
  | Some i -> Printf.sprintf "%s_%d" base i

let ref_edge_path ~(source_path : string) ~(field_name : string)
    ?(index : int option = None) () : string =
  Printf.sprintf "%s.lnk.%s" source_path (ref_edge_label ~field_name ~index ())

let is_materialized_ref_edge_path (edge_path : string) : bool =
  let parts = String.split_on_char '.' edge_path in
  match List.rev parts with
  | leaf :: "lnk" :: _ -> String.starts_with ~prefix:"ref_" leaf
  | _ -> false

(** Infer the owning user from a datum [source_path] (data.u.<enc_user>.<...> or
    data.l.<lens>.<enc_user>.<...>) when no explicit [~user] is supplied. *)
let owner_of_datum_path (source_path : string) : string option =
  match String.split_on_char '.' source_path with
  | "data" :: "u" :: enc_u :: _ -> dec_label enc_u
  | "data" :: "l" :: _lens :: enc_u :: _ -> dec_label enc_u
  | _ -> None

(** Resolve one JSON :ref value to a well-formed ltree target path:
    - tagged {"__ref__": ["<type>", "<id>"]} -> if <id> is already a dotted
      ltree path keep it; else derive [datum_path ?user ~type_name ~id ()]
      (handling seed vs user roots uniformly).
    - direct ltree path string "<p>" -> keep if non-empty valid ltree path. *)
let resolve_ref_target_path ?(user : string option) ~(source_path : string)
    (v : Yojson.Safe.t) : string option =
  let eff_user =
    match user with
    | Some u when u <> "" -> Some u
    | _ -> owner_of_datum_path source_path
  in
  match v with
  | `Assoc [ ("__ref__", `List [ `String target_ty; `String raw_id ]) ] ->
      let id = String.trim raw_id in
      let ty = String.trim target_ty in
      if id = "" || ty = "" then None
      else if String.contains id '.' && is_ltree_path_text id then Some id
      else
        let p = datum_path ?user:eff_user ~type_name:ty ~id () in
        if is_ltree_path_text p then Some p else None
  | `String p when p <> "" && is_ltree_path_text p -> Some p
  | _ -> None

(** Pure planner for :ref edge materialization (one-tree.tree-edges :ref
    UNIFICATION). Given a datum's [source_path], its type's canonical
    [specs : field_spec list], and its [body_json], produces the deterministic
    (edge_path, edge_body_json) pairs that MUST exist under [source_path].
    Edge kind = field name; optional label = declared target type when
    non-empty; "from" is positional (never in the body). *)
let plan_ref_edges ?(user : string option) ~(source_path : string)
    ~(specs : field_spec list) ~(body_json : string) () : (string * string) list =
  let refs = ref_fields_of_specs specs in
  if refs = [] || not (is_ltree_path_text source_path) then []
  else
    match Yojson.Safe.from_string body_json with
    | `Assoc kvs ->
        let mk_body ~to_path ~field_name ~target_type =
          let base =
            [ ("to", `String to_path); ("kind", `String field_name) ]
          in
          let base =
            if target_type <> "" then base @ [ ("label", `String target_type) ]
            else base
          in
          Yojson.Safe.to_string (`Assoc base)
        in
        List.concat_map
          (fun (field_name, target_type, is_arr) ->
            match List.assoc_opt field_name kvs with
            | Some v when not is_arr -> (
                match resolve_ref_target_path ?user ~source_path v with
                | Some p ->
                    [ ( ref_edge_path ~source_path ~field_name ()
                      , mk_body ~to_path:p ~field_name ~target_type ) ]
                | None -> [])
            | Some (`List items) when is_arr ->
                List.mapi
                  (fun i item ->
                    match resolve_ref_target_path ?user ~source_path item with
                    | Some p ->
                        Some
                          ( ref_edge_path ~source_path ~field_name ~index:(Some i) ()
                          , mk_body ~to_path:p ~field_name ~target_type )
                    | None -> None)
                  items
                |> List.filter_map Fun.id
            | _ -> [])
          refs
    | _ -> []
    | exception Yojson.Json_error _ -> []

(** Pure diff between existing materialized ref edges under a datum and the
    newly planned ref edges. Only ref_* edges are touched — manual (link ...)
    edges (<source>.lnk.<uuid>) are never disturbed. Returns
    (edges_to_upsert, stale_edge_paths_to_delete). *)
let diff_ref_edges ~(existing_edge_paths : string list)
    ~(planned : (string * string) list) : (string * string) list * string list =
  let planned_paths = List.map fst planned in
  let stale =
    existing_edge_paths
    |> List.filter (fun p ->
           is_materialized_ref_edge_path p && not (List.mem p planned_paths))
  in
  (planned, stale)

let rec field_type_to_string = function
  | TString -> ":string"
  | TInt -> ":int"
  | TBool -> ":bool"
  | TTimestamptz -> ":timestamptz"
  | TRef t -> "(:ref " ^ t ^ ")"
  | TArray elem -> "(:array " ^ field_type_to_string elem ^ ")"
  | TJson -> ":json"
  | TAny -> ":any"

let rec field_type_to_json = function
  | TString -> `String ":string"
  | TInt -> `String ":int"
  | TBool -> `String ":bool"
  | TTimestamptz -> `String ":timestamptz"
  | TRef t -> `Assoc [ ("ref", `String t) ]
  | TArray elem -> `Assoc [ ("array", field_type_to_json elem) ]
  | TJson -> `String ":json"
  | TAny -> `String ":any"

let rec field_type_of_json (j : Yojson.Safe.t) : (field_type, string) result =
  match j with
  | `String ":string" -> Ok TString
  | `String ":int" -> Ok TInt
  | `String ":bool" -> Ok TBool
  | `String ":timestamptz" -> Ok TTimestamptz
  | `String ":json" -> Ok TJson
  | `String ":any" -> Ok TAny
  | `Assoc [ ("ref", `String t) ] when String.trim t <> "" -> Ok (TRef (String.trim t))
  | `Assoc [ ("array", elem_j) ] ->
      (match field_type_of_json elem_j with
       | Ok elem -> Ok (TArray elem)
       | Error e -> Error e)
  | other ->
      Error ("invalid field type JSON: " ^ Yojson.Safe.to_string other)

(** Serialize a field_spec list to JSON for type_defs.fields.
    Untyped (TAny) entries stay plain strings so legacy untyped deftype
    declarations serialize byte-for-byte identically to ["a","b"]. *)
let field_specs_to_json (specs : field_spec list) : Yojson.Safe.t =
  `List
    (List.map
       (fun s ->
         match s.field_type with
         | TAny -> `String s.field_name
         | ty ->
             `Assoc
               [ ("name", `String s.field_name)
               ; ("type", field_type_to_json ty) ])
       specs)

(** Parse type_defs.fields JSON into field_spec list.
    Accepts both legacy string entries ("a") and typed entries
    ({"name":"a","type":...}). *)
let field_specs_of_json (j : Yojson.Safe.t) : field_spec list =
  match j with
  | `List lst ->
      List.filter_map
        (function
          | `String s -> Some { field_name = s; field_type = TAny }
          | `Assoc kvs ->
              (match List.assoc_opt "name" kvs, List.assoc_opt "type" kvs with
               | Some (`String name), Some ty_j ->
                   (match field_type_of_json ty_j with
                    | Ok ty -> Some { field_name = name; field_type = ty }
                    | Error _ -> Some { field_name = name; field_type = TAny })
               | Some (`String name), None ->
                   Some { field_name = name; field_type = TAny }
               | _ -> None)
          | _ -> None)
        lst
  | _ -> []

(** Strict ISO-8601 / RFC-3339 timestamptz check (also accepts PG space
    separator and short +HH offset). Requires date, time, and timezone. *)
let is_valid_timestamptz (s : string) : bool =
  let len = String.length s in
  let is_digit c = c >= '0' && c <= '9' in
  let parse_digits off count =
    if off + count > len then None
    else
      let rec go i acc =
        if i = count then Some acc
        else
          let c = s.[off + i] in
          if is_digit c then go (i + 1) (acc * 10 + (Char.code c - Char.code '0'))
          else None
      in
      go 0 0
  in
  let is_leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 in
  let days_in_month y m =
    match m with
    | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
    | 4 | 6 | 9 | 11 -> 30
    | 2 -> if is_leap y then 29 else 28
    | _ -> 0
  in
  if len < 20 then false
  else if s.[4] <> '-' || s.[7] <> '-' || s.[13] <> ':' || s.[16] <> ':' then false
  else if s.[10] <> 'T' && s.[10] <> 't' && s.[10] <> ' ' then false
  else
    match
      parse_digits 0 4, parse_digits 5 2, parse_digits 8 2,
      parse_digits 11 2, parse_digits 14 2, parse_digits 17 2
    with
    | Some y, Some m, Some d, Some hh, Some mm, Some ss ->
        if m < 1 || m > 12 || d < 1 || d > days_in_month y m
           || hh > 23 || mm > 59 || ss > 60
        then false
        else
          let idx =
            if 19 < len && s.[19] = '.' then
              let rec skip_frac i =
                if i < len && is_digit s.[i] then skip_frac (i + 1) else i
              in
              let j = skip_frac 20 in
              if j = 20 then -1 else j
            else 19
          in
          if idx < 0 || idx >= len then false
          else
            (match s.[idx] with
             | 'Z' | 'z' -> idx + 1 = len
             | '+' | '-' ->
                 let rem = len - (idx + 1) in
                 (match rem with
                  | 2 ->
                      (match parse_digits (idx + 1) 2 with
                       | Some th -> th <= 23
                       | None -> false)
                  | 4 ->
                      (match parse_digits (idx + 1) 2, parse_digits (idx + 3) 2 with
                       | Some th, Some tm -> th <= 23 && tm <= 59
                       | _ -> false)
                  | 5 when s.[idx + 3] = ':' ->
                      (match parse_digits (idx + 1) 2, parse_digits (idx + 4) 2 with
                       | Some th, Some tm -> th <= 23 && tm <= 59
                       | _ -> false)
                  | _ -> false)
             | _ -> false)
    | _ -> false

let json_kind_name = function
  | `Null -> "null"
  | `Bool _ -> "bool"
  | `Int _ | `Intlit _ -> "int"
  | `Float _ -> "float"
  | `String _ -> "string"
  | `List _ -> "array"
  | `Assoc _ -> "object"

(** Validate a single JSON value against a [field_type]. Strict: no subtyping. *)
let rec validate_field_value (ty : field_type) (v : Yojson.Safe.t)
  : (unit, string) result =
  match ty, v with
  | TAny, _ -> Ok ()
  | TJson, _ -> Ok ()
  | TString, `String _ -> Ok ()
  | TString, other ->
      Error (Printf.sprintf "expected :string, got %s" (json_kind_name other))
  | TInt, `Int _ -> Ok ()
  | TInt, `Intlit s ->
      (match Int64.of_string_opt s with
       | Some _ -> Ok ()
       | None -> Error (Printf.sprintf "expected :int (int64), got %s" s))
  | TInt, other ->
      Error (Printf.sprintf "expected :int, got %s" (json_kind_name other))
  | TBool, `Bool _ -> Ok ()
  | TBool, other ->
      Error (Printf.sprintf "expected :bool, got %s" (json_kind_name other))
  | TTimestamptz, `String s ->
      if is_valid_timestamptz s then Ok ()
      else Error (Printf.sprintf "expected :timestamptz (ISO-8601 with tz), got %S" s)
  | TTimestamptz, other ->
      Error (Printf.sprintf "expected :timestamptz, got %s" (json_kind_name other))
  | TRef expected, `Assoc [ ("__ref__", `List [ `String got_ty; `String id ]) ] ->
      if String.trim id = "" then
        Error (Printf.sprintf "expected :ref %s with non-empty id" expected)
      else if String.equal got_ty expected then Ok ()
      else
        Error
          (Printf.sprintf "expected :ref %s, got :ref %s (no subtyping)"
             expected got_ty)
  | TRef expected, other ->
      Error
        (Printf.sprintf "expected :ref %s (tagged {\"__ref__\":[\"%s\",\"<id>\"]}), got %s"
           expected expected (json_kind_name other))
  | TArray elem_ty, `List xs ->
      let rec check idx = function
        | [] -> Ok ()
        | x :: rest ->
            (match validate_field_value elem_ty x with
             | Ok () -> check (idx + 1) rest
             | Error e ->
                 Error (Printf.sprintf "element %d: %s" idx e))
      in
      check 0 xs
  | TArray elem_ty, other ->
      Error
        (Printf.sprintf "expected :array %s, got %s"
           (field_type_to_string elem_ty) (json_kind_name other))

(** Validate [fields_json] against a declared type's typed field specs.
    Rules (one-tree.typed-nodes / object-model.type-system):
      - fields_json must be a JSON object
      - every declared field must be present as a key
      - every declared typed field's value must match its declared [field_type]
      - untyped (TAny) fields accept any JSON value (backward compatibility)
      - extra keys ARE allowed (additive tolerance; branching.schema-authority)
    Returns Ok () or Error message. Pure — no DB. *)
let validate_fields_typed ~(declared : field_spec list) (fields_json : string)
  : (unit, string) result =
  if declared = [] then Ok ()
  else
    try
      match Yojson.Safe.from_string fields_json with
      | `Assoc kvs ->
          let names = List.map (fun s -> s.field_name) declared in
          let missing =
            List.filter (fun f -> not (List.mem_assoc f kvs)) names
          in
          if missing <> [] then
            Error
              ("missing fields: " ^ String.concat ", " missing
               ^ " (declared: " ^ String.concat ", " names ^ ")")
          else
            let rec check_types = function
              | [] -> Ok ()
              | spec :: rest ->
                  let v = List.assoc spec.field_name kvs in
                  (match validate_field_value spec.field_type v with
                   | Ok () -> check_types rest
                   | Error msg ->
                       Error
                         (Printf.sprintf "field %S: %s" spec.field_name msg))
            in
            check_types declared
      | _ -> Error "fields must be a JSON object"
    with Yojson.Json_error msg -> Error ("invalid JSON: " ^ msg)

(** Validate one field write (for update-field) against typed field specs. *)
let validate_single_field_typed ~(declared : field_spec list) ~(field : string)
    (v : Yojson.Safe.t) : (unit, string) result =
  if declared = [] then Ok ()
  else
    match List.find_opt (fun s -> String.equal s.field_name field) declared with
    | None ->
        let names = List.map (fun s -> s.field_name) declared in
        Error
          (Printf.sprintf "unknown field %S (declared: %s)" field
             (String.concat ", " names))
    | Some spec ->
        (match validate_field_value spec.field_type v with
         | Ok () -> Ok ()
         | Error msg -> Error (Printf.sprintf "field %S: %s" field msg))

(** Validate [fields_json] against a declared type's untyped field names.
    Preserved for backward compatibility with existing callers/tests. *)
let validate_fields ~(declared : string list) (fields_json : string)
  : (unit, string) result =
  let specs =
    List.map (fun f -> { field_name = f; field_type = TAny }) declared
  in
  validate_fields_typed ~declared:specs fields_json

(** Schema metadata for a type declaration on a branch
    (borge/migrations.borg#migrations/branching-interaction).
    - [fields]: declared field entries in order (bare names or typed specs)
    - [schema_vers]: monotonically increasing per-type version (>= 1)
    - [migrated]: true once merged/applied on system/main; false for an
      unmerged branch proposal. *)
type type_schema = {
  fields : string list;
  schema_vers : int;
  migrated : bool;
}

(** Pure plan for migrating a branch's proposed [type_defs] onto system/main.
    Enforces [migrations.additive-only]: existing main fields may never be
    dropped; new fields are appended and bump [schema_vers]. *)
type schema_proposal_plan = {
  added_fields : string list;
  next_fields : string list;
  next_schema_vers : int;
}

let dedup_preserve (xs : string list) : string list =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun x ->
       if Hashtbl.mem seen x then false
       else (Hashtbl.add seen x (); true))
    xs

(** Plan an additive migration of [proposal] onto [main]'s current schema.
    Pure — no DB. *)
let plan_type_migration ~(main : type_schema option) ~(proposal : string list)
    : (schema_proposal_plan, string) result =
  let prop = dedup_preserve proposal in
  match main with
  | None ->
      Ok { added_fields = prop; next_fields = prop; next_schema_vers = 1 }
  | Some m ->
      let removed =
        List.filter (fun f -> not (List.mem f prop)) m.fields
      in
      if removed <> [] then
        Error
          (Printf.sprintf
             "non-additive schema change: cannot remove field(s) %s from main schema (schema_vers=%d)"
             (String.concat ", " removed) m.schema_vers)
      else
        let added =
          List.filter (fun f -> not (List.mem f m.fields)) prop
        in
        let next_fields = m.fields @ added in
        let next_schema_vers =
          if added = [] then m.schema_vers else m.schema_vers + 1
        in
        Ok { added_fields = added; next_fields; next_schema_vers }

let schema_vers_mismatch_msg ~(type_name : string) ~(field : string)
    ~(branch : type_schema) ~(main : type_schema option) : string =
  let vers_detail =
    match main with
    | Some m ->
        Printf.sprintf "(type %s: branch schema_vers=%d, main schema_vers=%d)"
          type_name branch.schema_vers m.schema_vers
    | None ->
        Printf.sprintf "(type %s: branch schema_vers=%d, main: unmigrated)"
          type_name branch.schema_vers
  in
  Printf.sprintf
    "field %s not in current main schema %s; merge your schema change or sync to main"
    field vers_detail

(** Validate a single-field reference/write [field] against the branch's
    declared schema and main's current migrated schema
    (borge/migrations.borg#migrations/branching-interaction).
    - A field present in main's current schema works even if the branch's
      schema is behind main (additive tolerance).
    - A field absent from main's current schema (whether from an unmerged
      branch proposal or a stale branch) fails with the clear spec message
      naming [field] and both [schema_vers] values. Pure — no DB. *)
let validate_field_against_schemas ~(type_name : string)
    ~(branch : type_schema) ~(main : type_schema option) ~(field : string)
    : (unit, string) result =
  match main with
  | Some m when m.fields <> [] ->
      if List.mem field m.fields then Ok ()
      else Error (schema_vers_mismatch_msg ~type_name ~field ~branch ~main)
  | Some _ ->
      (* main declared a schemaless zero-field type *)
      if branch.fields = [] || List.mem field branch.fields then Ok ()
      else Error (schema_vers_mismatch_msg ~type_name ~field ~branch ~main)
  | None ->
      (* brand-new type declared only on this branch (not yet migrated to main) *)
      if branch.fields = [] || List.mem field branch.fields then Ok ()
      else Error (schema_vers_mismatch_msg ~type_name ~field ~branch ~main)

(** Validate a full-row JSON payload against the branch's declared schema and
    main's current migrated schema
    (borge/migrations.borg#migrations/branching-interaction):
    - If [branch] is behind [main] (main added fields that branch does not yet
      declare), writing only [branch.fields] succeeds (branch ignores main's
      new column on write).
    - If [branch] carries an unmerged proposal field (present in
      [branch.fields] with [not branch.migrated], absent from [main.fields])
      and the payload writes it, reject with the clear main-schema +
      [schema_vers] message.
    - All fields declared on [branch] must be present in [fields_json].
    Pure — no DB. *)
let validate_fields_against_schemas ~(type_name : string)
    ~(branch : type_schema) ~(main : type_schema option) (fields_json : string)
    : (unit, string) result =
  if branch.fields = [] then Ok ()
  else
    try
      match Yojson.Safe.from_string fields_json with
      | `Assoc kvs -> (
          let unmigrated_proposed =
            match main with
            | Some m when m.fields <> [] && not branch.migrated ->
                List.filter
                  (fun f ->
                     List.mem_assoc f kvs && not (List.mem f m.fields))
                  branch.fields
            | _ -> []
          in
          match unmigrated_proposed with
          | f :: _ ->
              Error
                (schema_vers_mismatch_msg ~type_name ~field:f ~branch ~main)
          | [] -> (
              match validate_fields ~declared:branch.fields fields_json with
              | Ok () -> Ok ()
              | Error msg ->
                  let vers_suffix =
                    match main with
                    | Some m ->
                        Printf.sprintf
                          " [branch schema_vers=%d, main schema_vers=%d]"
                          branch.schema_vers m.schema_vers
                    | None ->
                        Printf.sprintf
                          " [branch schema_vers=%d, main=unmigrated]"
                          branch.schema_vers
                  in
                  Error (msg ^ vers_suffix)))
      | _ -> Error "fields must be a JSON object"
    with Yojson.Json_error msg -> Error ("invalid JSON: " ^ msg)

(* ---- one-tree migration-plan phases & tree-level transforms (pure) ----

   borge/one-tree.borg#one-tree/migration-plan:
     Phase 0  addressing scheme (tree_store.ml + 009_tree.sql)
     Phase 1  shadow tree (009 deferred mirror triggers + tree_verify())
     Phase 2  flip reads (tree_* views unconditional; PP_TREE_* retired)
     Phase 2b data user-scoping (013 data.u/data.shared + RLS floor)
     Phase 3  tree is truth, scaffolding tables inert compat projections
              (056_tree_phase3_truth.sql — additive-only, never DROP)
   Plus pure tree-level migration transforms over subtrees (no DDL). *)

type migration_phase =
  | Phase0_addressing
  | Phase1_shadow
  | Phase2_read_flip
  | Phase2b_user_scoping
  | Phase3_tree_truth

type phase_record = {
  phase : migration_phase;
  name : string;
  status : string;
  backing : string;
}

let migration_plan_phases : phase_record list =
  [ { phase = Phase0_addressing
    ; name = "phase-0-addressing"
    ; status = "implemented"
    ; backing = "image/lib/tree_store.ml + migrations/009_tree.sql"
    }
  ; { phase = Phase1_shadow
    ; name = "phase-1-shadow"
    ; status = "implemented"
    ; backing = "migrations/009_tree.sql deferred mirrors + tree_verify()"
    }
  ; { phase = Phase2_read_flip
    ; name = "phase-2-read-flip"
    ; status = "implemented"
    ; backing = "store_common.ml + crud.ml unconditional tree_* views"
    }
  ; { phase = Phase2b_user_scoping
    ; name = "phase-2b-user-scoping"
    ; status = "implemented"
    ; backing = "migrations/013_data_user_scoping.sql + RLS floor"
    }
  ; { phase = Phase3_tree_truth
    ; name = "phase-3-tree-truth"
    ; status = "implemented"
    ; backing = "migrations/056_tree_phase3_truth.sql (tree write-truth; inert projections)"
    }
  ]

type tree_transform = {
  transform_name : string;
  target_prefix : string;
  apply_node : path:string -> body:Yojson.Safe.t -> Yojson.Safe.t option;
}

(** Pure dry-run of a tree-level schema/data migration transform over a
    materialized subtree [(path, body) list]. Returns [(path, before, after)]
    only for nodes under [target_prefix] whose body changed. No DDL, no DB. *)
let dry_run_tree_transform (tx : tree_transform)
    (nodes : (string * Yojson.Safe.t) list)
    : (string * Yojson.Safe.t * Yojson.Safe.t) list =
  let matches_prefix p =
    tx.target_prefix = ""
    || p = tx.target_prefix
    || String.starts_with ~prefix:(tx.target_prefix ^ ".") p
  in
  List.filter_map
    (fun (path, body) ->
      if not (matches_prefix path) then None
      else
        match tx.apply_node ~path ~body with
        | Some next when next <> body -> Some (path, body, next)
        | _ -> None)
    nodes

(** Recompute tree_branches.head_hash for [branch_id] as the sha256 of the
    sorted concatenation of own-node hashes under b.<uuidhex>. Empty lens →
    empty string. Used after fork (empty) and after promote/merge batches. *)
let recompute_head_hash (conn : Store_db.conn) ~(branch_id : string) : unit =
  let root = "b." ^ uuid_label branch_id in
  let sql =
    "UPDATE tree_branches SET head_hash = COALESCE(( " ^
    "  SELECT encode(digest(string_agg(hash, '' ORDER BY path::text), 'sha256'), 'hex') " ^
    "  FROM tree_nodes WHERE path <@ $1::ltree AND nlevel(path) > 1 " ^
    "), '') WHERE branch_id = $2::uuid" in
  let _ =
    Store_db.exec conn
      ~params:[ Pgx.Value.of_string root; Pgx.Value.of_string branch_id ]
      sql
  in
    write_bump ();
  ()

(* ---- DB helpers (read/verify; mirror writes happen in SQL triggers) ---- *)

let select_cols =
  "id::text, path::text, kind, type_name, payload::text, hash, author, "
  ^ "created_at::text, updated_at::text, rank"

(** The PP_RLS_WRAPPERS knob (perf 1104) with a test override: an explicit
    [wrappers] argument wins, otherwise the env var is read per call so the
    A/B can flip on one build (Store_db.rls_wrappers_on). *)
let wrappers_enabled ?wrappers () : bool =
  match wrappers with Some b -> b | None -> Store_db.rls_wrappers_on ()

(** SQL for [get_by_path]: the index-seek wrapper when PP_RLS_WRAPPERS is on,
    the pre-1104 direct tree_nodes read when it is off (A/B measuring).
    The [wrappers] argument overrides the env knob so the choice is testable. *)
let get_by_path_sql ?wrappers () : string =
  if wrappers_enabled ?wrappers () then
    "SELECT " ^ select_cols ^ " FROM pp_node_get($1::ltree)"
  else "SELECT " ^ select_cols ^ " FROM tree_nodes WHERE path = $1::ltree"

(** Fetch one node by exact path. *)
let get_by_path (conn : Store_db.conn) ~(path : string) : node option =
  (* conn: Store_db.conn (tx-aware) *)
  if path = "" then None
  (* ''::ltree is a PG 42601 syntax error ("Unexpected end of input"), never
     a node — an unresolvable path resolves to None, not a crash. *)
  else
    let sql = get_by_path_sql () in
    let rows =
      Store_db.exec conn ~params:[ Pgx.Value.of_string path ] sql
    in
    (match rows with
     | row :: _ -> (node_of_row row)
     | [] -> None)

(** Fetch one node by exact path and lock it for the rest of the transaction.

    The compare side of an optimistic CAS must observe the row it is about to
    replace, or READ COMMITTED lets two writers read the same old body and
    both "win". The RLS read view (pp_node_get) is a plain SELECT and cannot
    take FOR UPDATE, so this reads tree_nodes directly: the lock is a write
    concern, not a visibility one, and the surrounding tx still runs as the
    same caller (tree/put-if has already passed the write gate). *)
let get_by_path_locked (conn : Store_db.conn) ~(path : string) : node option =
  if path = "" then None
  else
    let sql =
      "SELECT " ^ select_cols ^ " FROM tree_nodes WHERE path = $1::ltree FOR UPDATE"
    in
    let rows = Store_db.exec conn ~params:[ Pgx.Value.of_string path ] sql in
    (match rows with row :: _ -> node_of_row row | [] -> None)

(** A versioned-leaf row (tree-time: one version row per (path, gen) write).
    Field names are v_-prefixed to avoid clashing with the `node` record. *)
type version = {
  v_gen : int64 option;
  v_path : string;
  v_kind : string;
  v_type_name : string option;
  v_body : Yojson.Safe.t;
  v_hash : string option;
  v_author : string option;
  v_created_at : string option;
  v_tombstone : bool;
  v_rank : string option;      (* sibling-order: rank in force at that gen *)
}

let version_of_row (row : Pgx.row) : version option =
  match row with
  | [ gen_c; path_c; kind_c; type_c; body_c; hash_c; author_c;
      created_c; tomb_c; rank_c ] ->
      let body =
        match Pgx.Value.to_string body_c with
        | Some s -> (try Some (Yojson.Safe.from_string s) with _ -> None)
        | None -> None
      in
      let tomb =
        match Pgx.Value.to_string tomb_c with
        | Some t -> t = "true"
        | None -> false
      in
      (match body with
       | None -> None
       | Some body ->
           Some
             { v_gen = (match Pgx.Value.to_int64 gen_c with Some g -> Some g | None -> None);
               v_path = (match Pgx.Value.to_string path_c with Some p -> p | None -> "");
               v_kind = (match Pgx.Value.to_string kind_c with Some k -> k | None -> "");
               v_type_name = Pgx.Value.to_string type_c;
               v_body = body;
               v_hash = Pgx.Value.to_string hash_c;
               v_author = Pgx.Value.to_string author_c;
               v_created_at = Pgx.Value.to_string created_c;
               v_tombstone = tomb;
               v_rank = Pgx.Value.to_string rank_c })
  | _ -> None

(** Newest versioned row at head (or as-of [at_gen]) for [path], matching
    migration 018's tree_versions_head semantics. None = path never versioned.
    [path] encodes the branch for code paths (b + branch + suffix) and is
    globally unique, so a path-only lookup serves both code and data classes
    without a branch_id argument. This is the versioned read surface 5.1's
    shadow test compares against the live tree_nodes head, and 5.2
    reads-as-of-gen drives the gen filter through. *)
let versioned_head (conn : Store_db.conn) ~(path : string)
    ?(at_gen : int64 option) () : version option =
  let sql =
    "SELECT v.gen, v.path::text, v.kind, v.type_name, v.body::text, v.hash, "
    ^ "v.author, v.created_at::text, v.body->>'_tombstone'::text, v.rank "
    ^ "FROM tree_versions v WHERE v.path = $1::ltree "
    ^ "AND ($2::bigint IS NULL OR v.gen <= $2::bigint) "
    ^ "ORDER BY v.gen DESC LIMIT 1"
  in
  let rows =
    Store_db.exec conn
      ~params:[ Pgx.Value.of_string path
               ; (match at_gen with Some g -> Pgx.Value.of_int64 g | None -> Pgx.Value.null) ]
      sql
  in
  (match rows with
   | row :: _ -> (version_of_row row)
   | [] -> None)

(** All version rows for [path], oldest gen first (append chain). *)
let versioned_history (conn : Store_db.conn) ~(path : string) () : version list =
  let sql =
    "SELECT v.gen, v.path::text, v.kind, v.type_name, v.body::text, v.hash, "
    ^ "v.author, v.created_at::text, v.body->>'_tombstone'::text, v.rank "
    ^ "FROM tree_versions v WHERE v.path = $1::ltree ORDER BY v.gen ASC"
  in
  let rows =
    Store_db.exec conn ~params:[ Pgx.Value.of_string path ] sql
  in
  (List.filter_map version_of_row rows)

(** reads-as-of-gen feature flag (tree-time.reads-as-of-gen): the history
    TRAVERSAL prims — tree/log, tree/at, tree/diff — are gated behind
    PP_READS_AS_OF_GEN so the surface can be enabled per deployment while
    the versioned read foundation (versioned_head / versioned_history, and
    the gen-read / gen-diff / undo prims) stays unconditional. Unset, "0",
    "false", "no", "off" = OFF (safe default: the traversal prims refuse
    cleanly). Pure so the contract is testable without a DB. *)
let reads_as_of_gen_of_env (v : string option) : bool =
  match v with
  | None -> false
  | Some s ->
      (match String.lowercase_ascii (String.trim s) with
       | "0" | "false" | "no" | "off" -> false
       | _ -> true)

let reads_as_of_gen_enabled () : bool =
  reads_as_of_gen_of_env (Sys.getenv_opt "PP_READS_AS_OF_GEN")


(** SQL for [list_subtree]: the containment wrapper when PP_RLS_WRAPPERS is
    on, the pre-1104 direct read when it is off. Both order and cap the same
    way, so a caller cannot tell them apart. *)
let list_subtree_sql ?wrappers () : string =
  if wrappers_enabled ?wrappers () then
    "SELECT " ^ select_cols ^ " FROM pp_node_list($1::ltree, NULL, $2::int)"
  else
    "SELECT " ^ select_cols ^ " FROM tree_nodes "
    ^ "WHERE path <@ $1::ltree "
    (* sibling-order: ranked siblings first (byte-order rank), then
       unranked, path-ordered among themselves. NULL rank = unordered. *)
    ^ "ORDER BY rank COLLATE \"C\" NULLS LAST, path::text ASC LIMIT $2"

(** Subtree listing: all nodes under a path prefix (ltree descendant). *)
let list_subtree (conn : Store_db.conn) ~(prefix : string)
    ?(limit : int = 1000) () : node list =
  (* conn: Store_db.conn (tx-aware) *)
  let sql = list_subtree_sql () in
  let rows =
    Store_db.exec conn
      ~params:[ Pgx.Value.of_string prefix; Pgx.Value.of_int limit ] sql
  in
  (List.filter_map node_of_row rows)

(** PERF-9 cached variant of [list_subtree]: one PG scan per
    (prefix, user, generation) instead of one per call — the /kanban
    /workstreams render rescans the same todo subtree ~70x per page.
    Freshness = the generation stamp plus TTL in the cache block above.
    Truncated reads (rows = limit) return fresh and stay uncached;
    complete snapshots are truncated to the caller's ask in memory. *)
let grant_gen (conn : Store_db.conn) ~(prefix : string) : int64 =
  (* Only datum paths are subject to grants; code paths (b.<branch>) skip
     the read. No exception handler: inside a transaction a failed SELECT
     aborts the tx, and hiding that would surface as a confusing later
     error. The table ships with 051. *)
  if not (prefix = "data" || String.starts_with ~prefix:"data." prefix) then 0L
  else
    match Store_db.exec conn "SELECT gen::text FROM data_grants_generation" with
    | [ [ c ] ] ->
        (match Pgx.Value.to_string c with
         | Some s -> (try Int64.of_string s with _ -> 0L)
         | None -> 0L)
    | _ -> 0L

let cached_list_subtree (conn : Store_db.conn) ~(prefix : string)
    ?(limit : int = 1000) () : node list =
  let key = (prefix, Store_db.current_pp_user ()) in
  let grant_gen_now = grant_gen conn ~prefix in
  Eio.Mutex.lock cache_mu;
  let fam_gen_now = family_gen_locked prefix in
  let hit =
    match Hashtbl.find_opt cache_tbl key with
    | Some (t, gen, ggen, nodes) when gen = fam_gen_now
        && ggen = grant_gen_now
        && Unix.gettimeofday () -. t < cache_ttl_s -> Some nodes
    | _ -> None
  in
  Eio.Mutex.unlock cache_mu;
  let rec take n = function
    | [] -> []
    | x :: xs -> if n <= 0 then [] else x :: take (n - 1) xs
  in
  match hit with
    | Some nodes when List.length nodes <= limit ->
        Atomic.incr stats_hits;
        take limit nodes
    | _ ->
        Atomic.incr stats_misses;
      let nodes = list_subtree conn ~prefix ~limit () in
      (* Only untruncated scans become entries: rows < limit proves the
         snapshot complete for this prefix under this user's RLS floor. *)
      if List.length nodes < limit then begin
        Eio.Mutex.lock cache_mu;
        Hashtbl.replace cache_tbl key
            (Unix.gettimeofday (), fam_gen_now, grant_gen_now, nodes);
        Eio.Mutex.unlock cache_mu
      end;
      nodes

(** Branch-chain resolution: try [name] under self, then each ancestor.
    Returns the first hit (closest-ancestor-wins = the override rule).
    [branch_chain] is ordered self-first (depth ASC), as store.branch
    chain produces. *)
let rec resolve_in_chain (conn : Store_db.conn) ~(mk_path : string -> string)
    (chain : string list) : node option =
  match chain with
  | [] -> None
  | branch_id :: rest ->
      (* mk_path "" = this branch cannot carry the suffix (empty/malformed
         lens suffix); skip it — an empty path must never reach PG as
         ''::ltree (42601 ltree syntax error). *)
      let p = mk_path branch_id in
      if p = "" then resolve_in_chain conn ~mk_path rest
      else
        (match get_by_path conn ~path:p with
         | Some _ as n -> n
         | None -> resolve_in_chain conn ~mk_path rest)

(** Lens prefixing for a RELATIVE logical path. The store-tree path grammar
    uses b.<branch_id>.<rest> for branch-lensed code nodes (fn/type/route/
    pkg). A lens-aware read takes a logical suffix of the form
    <kind>.<name> (e.g. "fn.notes/doc/get", "route./issues", "pkg.todo")
    and materializes the full path under a given branch id by ENCODING the
    name segment with the label codec (same as fn_path/type_path/route_path/
    pkg_path) — the kind label itself is already ltree-safe. Returns None
    for an empty/malformed suffix (no kind). *)
let lens_suffix_path ~(branch_id : string) (suffix : string) : string option =
  if suffix = "" then None
  else
    let kind, nl =
      match String.index_opt suffix '.' with
      | Some i when i > 0 ->
          (String.sub suffix 0 i, String.sub suffix (i + 1) (String.length suffix - i - 1))
      | _ -> (suffix, "")
    in
    if nl = "" then None
    else Some ("b." ^ uuid_label branch_id ^ "." ^ kind ^ "." ^ enc_label nl)

(** Lens-aware read of one node by a RELATIVE logical path, resolved across
    [chain] (self-first / closest-wins — the override rule). Tries the
    suffix under each branch id in order; first hit wins. Backed by
    get_by_path so created_at/updated_at are present via node_to_json.
    Returns the closest node or None if no branch in the chain has it. *)
let lens_get_in_chain (conn : Store_db.conn) ~(suffix : string)
    (chain : string list) : node option =
  let mk_path branch_id =
    match lens_suffix_path ~branch_id suffix with
    | Some p -> p
      | None -> "" (* "" sentinel: resolve_in_chain skips it, never hits PG *)
  in
  resolve_in_chain conn ~mk_path chain

(** Reads-as-of-gen across the branch lens chain: like lens_get_in_chain, but
    returns the VERSIONED leaf (node body at head or as-of [at_gen]) for the
    EFFECTIVE path — the closest-ancestor-wins branch that carries the
    suffix. Spec tree-time.reads-as-of-gen: a gen-as-of read "crosses the
    same branch lens rules as head reads". None = no branch in the chain
    carries the suffix at all; the returned version may still be a TOMBSTONE
    (existed-then-deleted), which the caller distinguishes via v_tombstone. *)
let rec lens_versioned_in_chain (conn : Store_db.conn)
    ~(at_gen : int64 option) ~(mk_path : string -> string)
    (chain : string list) : version option =
  let read_opt path =
    match at_gen with
    | Some g -> versioned_head conn ~path ~at_gen:g ()
    | None -> versioned_head conn ~path ()
  in
  match chain with
  | [] -> None
  | branch_id :: rest ->
      let p = mk_path branch_id in
      if p = "" then lens_versioned_in_chain conn ~at_gen ~mk_path rest
      else
        (match read_opt p with
         | Some v -> Some v
         | None -> lens_versioned_in_chain conn ~at_gen ~mk_path rest)

(** Consistency check against the SQL tree_verify() function.
    Returns (kind, table_count, tree_count, in_sync) rows. *)
let verify (conn : Store_db.conn) : (string * int * int * bool) list =
  (* conn: Store_db.conn (tx-aware) *)
        let rows = Store_db.exec conn "SELECT * FROM tree_verify()" in
      (List.filter_map
           (fun row ->
             match row with
             | [ k; tc; xc; sy ] ->
                 (match Pgx.Value.to_string k,
                        Pgx.Value.to_int tc,
                        Pgx.Value.to_int xc,
                        Pgx.Value.to_bool sy with
                  | Some k, Some tc, Some xc, Some sy -> Some (k, tc, xc, sy)
                  | _ -> None)
             | _ -> None)
           rows)

(* ---- hierarchical notes helpers (notes.storage / notes.tree-cutover K0) ----

   folder | note | heading are first-class tree kinds. They are NOT kind=datum
   and must never use data.<type>.<uuid> paths — reverse-mirror only handles
   fn/type/route/datum. Path labels are ltree-safe: [A-Za-z0-9_] only.
   Readable slug policy: path_label lowercases and maps non [a-z0-9] to _.
   Original slug (with hyphens) lives in payload body when needed. *)

(** Sanitize one path segment for ltree. Empty -> "x". *)
let path_label (s : string) : string =
  let b = Buffer.create (String.length s) in
  let last_us = ref false in
  String.iter
    (fun c ->
      let c =
        if c >= 'A' && c <= 'Z' then Char.chr (Char.code c + 32) else c
      in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then begin
        Buffer.add_char b c;
        last_us := false
      end else if not !last_us then begin
        Buffer.add_char b '_';
        last_us := true
      end)
    s;
  let out = Buffer.contents b in
  let out =
    let len = String.length out in
    let start = if len > 0 && out.[0] = '_' then 1 else 0 in
    let stop =
      if len > start && out.[len - 1] = '_' then len - 1 else len
    in
    if stop <= start then "" else String.sub out start (stop - start)
  in
  if out = "" then "x" else out

let allowed_hier_kinds = [ "folder"; "note"; "heading" ]

let is_hier_kind (k : string) : bool =
  List.mem k allowed_hier_kinds

(** Validate a full dotted path: every label must be ltree-safe. This MUST
    agree with [enc_label] above (which is the ONLY thing that writes code
    labels): enc_label emits the base64url alphabet with '+'->'_' and
    '/'->'-' plus a trailing pad digit, so '-' is a legal label byte
    alongside [A-Za-z0-9_]. Rejecting '-' here made every store op guarded
    by valid_path blind to paths that really exist in the tree. *)
let valid_path (path : string) : bool =
  path <> ""
  &&
  List.for_all
    (fun lab ->
      lab <> ""
      && String.for_all
           (fun c ->
             (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
             || (c >= '0' && c <= '9') || c = '_' || c = '-')
           lab)
    (String.split_on_char '.' path)

let garden_root ~user =
  Printf.sprintf "data.note.u.%s" (path_label user)

(* note-vis-p1: which user's namespace does [path] live under, if any?
   Both per-user namespaces count: the note garden (data.note.u.<owner>,
   labels stored RAW via path_label) and the claims namespace
   (data.u.<owner>, labels stored ENCODED via enc_label) — the read floor
   honors the write-side flag in both, and an unflagged row reads private
   (050; notes.borg note-visibility). Paths
   outside those (fn/route/data.book paths) have no owner and stay outside
   the vis gate. *)
let note_garden_owner (path : string) : string option =
  match String.split_on_char '.' path with
  | "data" :: "note" :: "u" :: owner :: _ when owner <> "" -> Some owner
  | "data" :: "u" :: owner :: _ when owner <> "" -> (
      match dec_label owner with Some d when d <> "" -> Some d | _ -> None)
  | _ -> None
(* ---- path algebra (one-tree.tree-path-prims; pure, no DB) ----

   Kernel path constructors/accessors over the ltree textual form — the
   ONE canonical set, replacing per-package string hacks (notes/tree/*,
   todo/tree/*, tree/breadcrumb-parts). Label semantics for APPEND are
   identical to [path_label] for labels that need sanitizing; labels that
   are ALREADY valid ltree labels pass through untouched, so
   (tree/child (tree/parent p) (tree/leaf p)) = p for every stored path
   (including uppercase base64url-encoded fn/type/route labels, which
   [path_label] alone would lowercase-mangle). Invalid paths raise
   Invalid_argument — the prim layer converts that to a Prim_error;
   nothing here guesses. *)

(** True when [s] is already an ltree-safe label ([A-Za-z0-9_]+). *)
let is_ltree_label (s : string) : bool =
  s <> ""
  && String.for_all
       (fun c ->
         (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
         || (c >= '0' && c <= '9') || c = '_')
       s

(** Labels of a path; raises Invalid_argument on an invalid path. *)
let path_labels_exn (path : string) : string list =
  if not (valid_path path) then invalid_arg ("invalid path: " ^ path)
  else String.split_on_char '.' path

(** Strict parent path; None at a root (single-label) path. *)
let path_parent (path : string) : string option =
  match path_labels_exn path with
  | [ _ ] -> None
  | labels ->
      Some (String.concat "." (List.rev (List.tl (List.rev labels))))

(** Final label. *)
let path_leaf (path : string) : string =
  match List.rev (path_labels_exn path) with
  | last :: _ -> last
  | [] -> invalid_arg "invalid path: empty" (* unreachable *)

(** Every label, root-first. *)
let path_segments (path : string) : string list = path_labels_exn path

(** Append [label] to a valid path. A label that is already an ltree
    label is used verbatim; anything else is sanitized via [path_label]
    (identical encoding to tree/path-label). *)
let path_child (path : string) (label : string) : string =
  let labels = path_labels_exn path in
  let lab = if is_ltree_label label then label else path_label label in
  String.concat "." (labels @ [ lab ])

(** Every STRICT prefix, root-first: "a.b.c" -> ["a"; "a.b"]. A root
    path has no strict prefixes ([]). *)
let path_ancestors (path : string) : string list =
  let labels = path_labels_exn path in
  let rec go acc prefix = function
    | [] -> List.rev acc
    | [ _ ] -> List.rev acc (* full path excluded: strict prefixes only *)
    | x :: rest ->
        let prefix = if prefix = "" then x else prefix ^ "." ^ x in
        go (prefix :: acc) prefix rest
  in
  go [] "" labels

(* ---- sibling-order rank (one-tree.sibling-order) ----

   Fractional indexing over base-36 [0-9a-z], compared as raw bytes
   (ORDER BY rank COLLATE "C") — the same alphabet byte order in every
   locale. A rank is any nonempty [0-9a-z]+ string (the spec's examples
   "a0", "a1", "a1V" included); allocated ranks additionally never end
   in '0', which keeps byte order == the fractional-value order for
   everything the allocator produces. Allocation is midpoint-between-
   neighbours; when a generated rank would exceed [max_rank_len] — or a
   degenerate value-aliased pair leaves no room (b = a ^ "0"*k) — the
   whole sibling set is rebalanced onto fresh fixed-width ranks.
   Write-path detail — not visible in the prim ABI. *)

let max_rank_len = 12

let rank_alphabet = "0123456789abcdefghijklmnopqrstuvwxyz"

(** Rank check: nonempty [0-9a-z]+. *)
let rank_valid (s : string) : bool =
  let n = String.length s in
  n > 0
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z'))
       s

let rank_digit_of (c : char) : int =
  if c >= '0' && c <= '9' then Char.code c - Char.code '0'
  else if c >= 'a' && c <= 'z' then Char.code c - Char.code 'a' + 10
  else invalid_arg ("rank: digit out of alphabet: " ^ String.make 1 c)

let rank_char_of (d : int) : char = rank_alphabet.[d]

(** Strict midpoint between distinct ranks a < b (byte order). The result
   is strictly between them (and canonical). Returns "" only for the
   degenerate value-aliased pair (b = a ^ "0"*k): no rank exists between,
   the caller must rebalance the sibling set. *)
let rank_midpoint (a : string) (b : string) : string =
  if not (rank_valid a && rank_valid b) then
    invalid_arg "rank_midpoint: non-canonical rank";
  if String.compare a b >= 0 then invalid_arg "rank_midpoint: need a < b";
  let len_a = String.length a and len_b = String.length b in
  let exception Degenerate in
  let buf = Buffer.create (max len_a len_b + 3) in
  let rec go i =
    if i >= len_a then begin
      (* a is a byte-prefix of b: emit a canonical Y strictly below b's
         remainder R. R = leading '0's then a digit d > '0', so: Y = those
         '0's followed by pred(d) — or "01" when d = 1 (pred '0' may not
         terminate a rank; "0"+anything is still < "1..."). When R is ALL
         zeros (b = a ^ "0"*k, value-aliased with a) no rank exists
         between the two: signal the caller to rebalance. *)
      let rec zeros j = if j < len_b && b.[j] = '0' then zeros (j + 1) else j in
      let j = zeros i in
      if j >= len_b then raise Degenerate;
      let d = rank_digit_of b.[j] in
      for _k = i to j - 1 do Buffer.add_char buf '0' done;
      if d = 1 then Buffer.add_string buf "01"
      else Buffer.add_char buf (rank_char_of (d - 1))
    end
    else if i >= len_b then
      (* b is a byte-prefix of a -> byte order a > b: excluded above. *)
      invalid_arg "rank_midpoint: b prefix of a"
    else begin
      let ca = a.[i] and cb = b.[i] in
      if ca = cb then begin
        Buffer.add_char buf ca;
        go (i + 1)
      end
      else if rank_digit_of cb - rank_digit_of ca >= 2 then
        (* room at the first differing position: one midpoint digit *)
        Buffer.add_char buf
          (rank_char_of
             (rank_digit_of ca + (rank_digit_of cb - rank_digit_of ca) / 2))
      else begin
        (* adjacent digits: take ca, then any suffix past a's remainder
           ('h' terminates the result canonically) *)
        Buffer.add_char buf ca;
        Buffer.add_string buf (String.sub a (i + 1) (len_a - i - 1));
        Buffer.add_char buf 'h'
      end
    end
  in
  match go 0 with
  | exception Degenerate -> ""
  | () -> Buffer.contents buf

(** Rank strictly below every existing rank (before-first). [first] is
   the smallest ranked sibling's rank ("" = none ranked yet). None means
   the caller must rebalance the sibling set first. *)
let rank_before (first : string) : string option =
  if first = "" then Some "a"
  else if String.compare first "0" <= 0 then None (* "0" is the floor *)
  else Some (rank_midpoint "0" first)

(** Rank strictly above every existing rank (append / after-last).
   [last] is the largest ranked sibling's rank ("" = none ranked yet). *)
let rank_after (last : string) : string =
  if last = "" then "a"
  else
    (try rank_midpoint last "zzzzzzzzzzzz"
     with Invalid_argument _ -> last ^ "h")

(** Fresh fixed-width ranks for a sibling set of [n]: base-36 (i+1)
   zero-filled to a common width (fixed width orders correctly as plain
   text). Starts at 1 so the "0" floor sentinel is never allocated. *)
let rank_rebalance (n : int) : string list =
  let rec base36 x acc =
    if x = 0 then acc
    else base36 (x / 36) (rank_char_of (x mod 36) :: acc)
  in
  let digits_of x =
    match base36 x [] with [] -> "0" | l -> String.concat "" (List.map (String.make 1) l)
  in
  let width = max 1 (String.length (digits_of (max 1 n))) in
  let zfill i =
    let ds = digits_of i in
    let pad = String.make (width - String.length ds) '0' in
    pad ^ ds
  in
  List.init (max 0 n) (fun i -> zfill (i + 1))


let node_to_json (n : node) : string =
  let body = n.body in
  Yojson.Safe.to_string
    (`Assoc
       [ ("id", `String n.id)
       ; ("path", `String n.path)
       ; ("kind", `String n.kind)
       ; ( "type"
         , match n.type_name with Some t -> `String t | None -> `String n.kind )
       ; ("body", body)
       ; ("author", `String n.author)
       ; ("hash", `String n.hash)
       ; ("created_at", `String n.created_at)
       ; ("updated_at", `String n.updated_at)
       ; ("rank", match n.rank with Some r -> `String r | None -> `Null)
       ])

(* The node's effective "type" exactly as node_to_json renders it: the
   Nopales type_name when present, else the kind column. Exposed for
   Crud-level filtering (tree/list's optional 4th arg, 2026-10-28 prod
   /todos budget fix) without reaching into node record fields from
   outside this module. *)
let node_type_name (n : node) : string =
  match n.type_name with Some t -> t | None -> n.kind

(* body.item_id as a string, when the datum carries one. Exposed for
   Crud-level filtering (tree/list's optional 5th arg, 2026-11-03): a
   per-item datum read must not depend on how many rows of the whole type
   subtree happen to fit in the caller's window. *)
let node_item_id (n : node) : string option =
  match n.body with
  | `Assoc fields -> (
      match List.assoc_opt "item_id" fields with
      | Some (`String s) -> Some s
      | _ -> None)
  | _ -> None

(** Render a [version] row as the JSON the reads-as-of-gen prims return.
    Mirrors node_to_json's field vocabulary (id/path/kind/type/body/author/
    hash/created_at) so a gen-as-of read has the SAME surface as a head
    tree/get, plus the [gen] coordinate the read resolved at and a
    [tombstone] flag. id/path/kind/type/author/hash are pulled from the
    version envelope body when present (it is the 019 trigger's
    {v,kind,path,type,body,author,doc,hash} node envelope); created_at.
    None values become JSON null. A tombstone row is still returned (its
    body is the reserved marker) so callers can distinguish
    "never existed" (None, prim returns nil) from "existed but deleted by
    gen G" (present row, tombstone=true). *)
let version_to_json (v : version) : string =
  let assoc = match v.v_body with `Assoc a -> a | _ -> [] in
  let get k (d : Yojson.Safe.t) =
    match List.assoc_opt k assoc with Some x -> x | None -> d
  in
  let os k d =
    match List.assoc_opt k assoc with
    | Some (`String s) -> `String s | Some x -> x | None -> d
  in
  let gen =
    match v.v_gen with Some g -> `String (Int64.to_string g) | None -> `Null
  in
  Yojson.Safe.to_string
    (`Assoc
       [ ("id", os "id" gen)
       ; ("path", os "path" (`String v.v_path))
       ; ("kind", os "kind" (`String v.v_kind))
       ; ("type", os "type" (`Null))
       ; ("body", get "body" (`Null))
       ; ("author", os "author" (`Null))
       ; ("hash", os "hash" (`Null))
       ; ("created_at",
          match v.v_created_at with Some c -> `String c | None -> `Null)
       ; ("gen", gen)
       ; ("tombstone", `Bool v.v_tombstone)
       ; ("rank",
          match v.v_rank with Some r -> `String r | None -> `Null)
       ])

(** Convert a versioned-leaf row into a [node] so the gen-as-of surface can
    reuse tree/get's node JSON shape when the caller passes an explicit :gen.
    The envelope body carries {v,kind,path,type,body,author,doc,hash}; rows
    that predate the version-era or are TOMBSTONEs have no live body and map
    to None (so the read surfaces as „missing at that gen“ the same way a
    head get of an absent path does). *) 
let version_of_leaf (v : version) : node option =
  let assoc = match v.v_body with `Assoc a -> a | _ -> [] in
  let os k d =
    match List.assoc_opt k assoc with
    | Some (`String s) -> s | Some _ -> d | None -> d
  in
  let body =
    match List.assoc_opt "body" assoc with
    | Some (`Assoc _ as b) -> b
    | Some b -> b
    | None -> `Assoc []
  in
  if v.v_tombstone then None
  else if body = `Assoc [] then None
  else
    Some
      { id = os "id" v.v_path
      ; path = os "path" v.v_path
      ; kind = os "kind" v.v_kind
      ; type_name = v.v_type_name
      ; body
      ; author = os "author" ""
      ; doc = None
      ; hash = os "hash" (match v.v_hash with Some h -> h | None -> "")
      ; created_at =
          (match v.v_created_at with Some c -> c | None -> os "created_at" "")
      ; updated_at =
          (match v.v_created_at with Some c -> c | None -> os "created_at" "")
      ; rank = v.v_rank
      }

let parse_body_json (fields_json : string) : (Yojson.Safe.t, string) result =
  try Ok (Yojson.Safe.from_string fields_json)
  with Yojson.Json_error e -> Error ("bad body json: " ^ e)

let body_string_field (body : Yojson.Safe.t) (field : string) : string option =
  match body with
  | `Assoc kvs ->
      (match List.assoc_opt field kvs with
       | Some (`String s) when s <> "" -> Some s
       | Some (`Int i) -> Some (string_of_int i)
       | _ -> None)
  | _ -> None

let string_contains hay needle =
  let hlen = String.length hay and nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub hay i nlen = needle then true
    else loop (i + 1)
  in
  nlen = 0 || loop 0

(** Lookup by payload body.uuid (notes identity). *)
let get_by_uuid (conn : Store_db.conn) ~(uuid : string) : node option =
  let sql =
    "SELECT " ^ select_cols ^ " FROM tree_nodes "
    ^ "WHERE payload #>> '{body,uuid}' = $1 LIMIT 1"
  in
  let rows =
    Store_db.exec conn ~params:[ Pgx.Value.of_string uuid ] sql
  in
  match rows with
  | row :: _ -> (node_of_row row)
  | [] -> None

(** Find hierarchical nodes where body->>field = value (e.g. slug).
    [prefix] restricts hits to an ltree subtree ("" = whole store).
    The tree/find-by prim passes the caller's garden root by default
    (i-1788348645); internal callers (slug uniqueness) keep "".

    [viewer] turns on the per-note vis floor (note-vis-p1): rows OUTSIDE
    the caller's own note garden must carry body vis users (any
    signed-in caller) or public, or be private (the DEFAULT for an
    unflagged write, notes.borg note-visibility) with the viewer granted
    a membership in the containing space. Rows inside the
    caller's garden pass unconditionally — vis only ever widens.
    Internal callers pass None and see the store unfiltered.

    The body FIELD is inlined into the path literal ('{body,<field>}')
    after validation, never passed as a parameter: a parameterized
    payload #>> ARRAY['body',$n] key defeats the migration-010 partial
    expression indexes and forces a seq scan + detoast of tree_nodes on
    every call (card 872d8066, i-1788348654). Only identifier-shaped
    fields [A-Za-z0-9_]+ are supported; anything else returns [] —
    in-tree callers (slug, uuid) and the find-by prim's documented use
    are identifier-shaped. The VALUE stays a bound parameter.

    Perf 1104: with PP_RLS_WRAPPERS on (the default) the read goes through
    pp_node_find_by with the same field/kind/prefix/viewer/garden/cap
    arguments; PP_RLS_WRAPPERS=0 restores the statement built below on the
    same build. *)
let valid_body_field (field : string) : bool =
  let ok c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c = '_'
  in
  String.length field > 0 && String.for_all ok field

(** Wrapped statement for [find_by_body_field] (migrations/049). The body
    FIELD is a bound parameter here: pp_node_find_by validates it and splices
    it into the payload path literal itself, so the migration-010 partial
    expression indexes still apply. Prefix NULL = whole store; kind NULL =
    any kind; viewer NULL = no note-vis floor (internal callers). *)
let find_by_body_field_wrapped_sql : string =
  "SELECT " ^ select_cols
  ^ " FROM pp_node_find_by($1::ltree, $2::text, $3::text, $4::text, $5::text, $6::ltree, $7::int)"
let find_by_body_field (conn : Store_db.conn) ~(kind : string option)
    ~(field : string) ~(value : string) ?(prefix : string = "")
    ?(viewer : string option = None)
    ?(limit : int = 50) ?wrappers () : node list =
  if prefix <> "" && not (valid_path prefix) then []
  else if not (valid_body_field field) then []
  else if wrappers_enabled ?wrappers () then
    (* pp_node_find_by carries the same predicate the pre-1104 statement
       built: body field = value, kind, prefix scope, and the note-vis floor
       from the caller's (viewer, garden) pair; then it applies
       pp_node_visible per row and caps in SQL. *)
    let params =
      [ (if prefix = "" then Pgx.Value.null else Pgx.Value.of_string prefix)
      ; Pgx.Value.of_string field
      ; Pgx.Value.of_string value
      ; (match kind with Some k -> Pgx.Value.of_string k | None -> Pgx.Value.null)
      ; (match viewer with Some v -> Pgx.Value.of_string v | None -> Pgx.Value.null)
      ; (match viewer with
         | Some v -> Pgx.Value.of_string (garden_root ~user:v)
         | None -> Pgx.Value.null)
      ; Pgx.Value.of_int limit ]
    in
    List.filter_map node_of_row
      (Store_db.exec conn ~params find_by_body_field_wrapped_sql)
  else
    let scoped = prefix <> "" in
    let vis_on = match viewer with Some _ -> true | None -> false in
    (* Placeholders: the kind match consumes $1..$base; the remaining
       clauses are numbered contiguously in emission order: scope
       filter, vis floor (garden floor + viewer), LIMIT last. Skipped
       clauses must not reserve numbers: Postgres rejects a statement
       whose declared parameters are never referenced (42P18), which
       killed every internal find-by (viewer=None) on PG 18. The body
       field is inlined into the path literal below (card 872d8066),
       so kind/value alone consume $1..$base: 2 when kind is bound,
       1 otherwise. *)
    let base = match kind with Some _ -> 2 | None -> 1 in
    let scope_i = if scoped then base + 1 else 0 in
    let floor_i = if vis_on then (if scoped then scope_i else base) + 1 else 0 in
    let viewer_i = floor_i + 1 in
    let limit_i =
      if vis_on then viewer_i + 1
      else (if scoped then scope_i else base) + 1
    in
    let vis_clause =
      if not vis_on then ""
      else
        Printf.sprintf
          (* An absent vis is private (notes.borg note-visibility; owner
             decision 2026-11-23). Public is an explicit flag; private honors
             the space-membership grant; a live read grant (051) widens
             any row. Mirrors Crud.note_vis_allows / path_granted and
             pp_vis_readable. *)
          "AND (path <@ $%d::ltree OR COALESCE(payload #>> '{body,vis}','private') = 'public' OR (COALESCE(payload #>> '{body,vis}','private') = 'users' AND $%d <> 'anonymous') OR (COALESCE(payload #>> '{body,vis}','private') NOT IN ('public','users') AND tree_path_in_member_space(path, $%d)) OR tree_path_granted(path, $%d)) "
          floor_i viewer_i viewer_i viewer_i
    in
    let body_path = Printf.sprintf "{body,%s}" field in
    let sql =
      (match kind with
       | Some _ ->
           "SELECT " ^ select_cols ^ " FROM tree_nodes "
           ^ "WHERE kind = $1 AND payload #>> '" ^ body_path ^ "' = $2 "
       | None ->
           "SELECT " ^ select_cols ^ " FROM tree_nodes "
           ^ "WHERE payload #>> '" ^ body_path ^ "' = $1 ")
      ^ (if scoped then Printf.sprintf "AND path <@ $%d::ltree " scope_i else "")
      ^ (if vis_on then vis_clause else "")
      ^ Printf.sprintf "ORDER BY path::text ASC LIMIT $%d" limit_i
    in
    let head =
      match kind with
      | Some k -> [ Pgx.Value.of_string k; Pgx.Value.of_string value ]
      | None -> [ Pgx.Value.of_string value ]
    in
    let tail =
      (if scoped then [ Pgx.Value.of_string prefix ] else [])
      @ (if vis_on then
           let v = (match viewer with Some v -> v | None -> assert false) in
           [ Pgx.Value.of_string (garden_root ~user:v)
           ; Pgx.Value.of_string v ]
         else [])
      @ [ Pgx.Value.of_int limit ]
    in
    (List.filter_map node_of_row
       (Store_db.exec conn ~params:(head @ tail) sql))

(** Upsert a hierarchical node at [path]. [body_json] is the payload body
    object (fields). [kind] must be folder|note|heading.
    K1: notes enforce unique (author, slug); folder+note unique body.uuid. *)
let upsert_hier (conn : Store_db.conn) ~(path : string) ~(kind : string)
    ~(type_name : string) ~(body_json : string) ~(author : string)
    ~(rank : string option)
    : (string, string) result =
  if not (is_hier_kind kind) then
    (Error ("upsert_hier: kind must be folder|note|heading, got " ^ kind))
  else if not (valid_path path) then
    (Error ("upsert_hier: invalid path labels: " ^ path))
  else
    match Document_subtype.refuse_note_write_on_body ~path ~kind ~type_name ~body_json with
    | Error msg -> Error ("upsert_hier: " ^ msg)
    | Ok () ->
    match parse_body_json body_json with
    | Error e -> (Error e)
    | Ok body ->
        let slug_clash =
          if kind <> "note" then None
          else
            match body_string_field body "slug" with
            | None -> None
            | Some slug ->
                let hits =
                  find_by_body_field conn ~kind:(Some "note") ~field:"slug"
                    ~value:slug ~limit:5 ()
                in
                let other =
                  List.find_opt
                    (fun n -> n.path <> path && n.author = author)
                    hits
                in
                (match other with
                   | Some n ->
                       Some
                         (Printf.sprintf
                            "upsert_hier: slug %S already used at %s" slug n.path)
                   | None -> None)
        in
        (match slug_clash with
         | Some err -> (Error err)
         | None ->
             let uuid_clash =
               if kind <> "folder" && kind <> "note" then None
               else
                 match body_string_field body "uuid" with
                 | None -> None
                 | Some uuid ->
                     let existing = get_by_uuid conn ~uuid in
                     (match existing with
                        | Some n when n.path <> path ->
                            Some
                              (Printf.sprintf
                                 "upsert_hier: uuid %s already at %s" uuid n.path)
                        | _ -> None)
             in
             (match uuid_clash with
              | Some err -> (Error err)
              | None ->
                  (* sibling-order: an explicit rank lands on INSERT and on
                     CONFLICT UPDATE (COALESCE keeps the existing rank when
                     the caller passes none — tree/upsert never clobbers
                     order that tree/reorder established). *)
                  let sql =
                    "INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, rank, updated_at) "
                    ^ "VALUES ($1::ltree, $2::text, $3::text, "
                    ^ "  jsonb_build_object('v',1,'kind',$2::text,'path',$1::text,'type',$3::text, "
                    ^ "    'body',$4::jsonb,'author',$5::text,'doc',NULL, "
                    ^ "    'hash',encode(digest($4::jsonb::text,'sha256'),'hex')), "
                    ^ "  encode(digest($4::jsonb::text,'sha256'),'hex'), $5::text, $6::text, now()) "
                    ^ "ON CONFLICT (path) DO UPDATE SET "
                    ^ "  kind = EXCLUDED.kind, type_name = EXCLUDED.type_name, "
                    ^ "  payload = EXCLUDED.payload, hash = EXCLUDED.hash, "
                    ^ "  author = EXCLUDED.author, "
                    ^ "  rank = COALESCE(EXCLUDED.rank, tree_nodes.rank), "
                    ^ "  updated_at = now() "
                    ^ "RETURNING path::text"
                  in
                  (try
      let rows =
                        Store_db.exec conn
                          ~params:
                            [ Pgx.Value.of_string path
                            ; Pgx.Value.of_string kind
                            ; Pgx.Value.of_string type_name
                            ; Pgx.Value.of_string body_json
                            ; Pgx.Value.of_string author
                            ; (match rank with
                               | Some r -> Pgx.Value.of_string r
                               | None -> Pgx.Value.null)
                            ]
                          sql
                      in
                        write_bump ();
                      match rows with
                      | [ [ p ] ] ->
                          (match Pgx.Value.to_string p with
                           | Some s -> (Ok s)
                           | None ->
                               (Error "upsert_hier: no path returned"))
                      | _ -> (Error "upsert_hier: failed")
    with exn ->
      let msg = Printexc.to_string exn in
                      if
                        string_contains msg "tree_nodes_note_slug"
                        || string_contains msg "tree_nodes_hier_uuid"
                        || string_contains msg "unique"
                      then
                        (Error ("upsert_hier: unique constraint: " ^ msg))
                      else raise exn)))

(** Delete one node, or the whole subtree when [recursive] is true.
    When [recursive] is false and a non-link node is deleted, also removes its
    owned outgoing edges (<path>.lnk.*, kind='link') per one-tree.tree-edges
    ("outgoing references die with their owner"), returning the deleted node
    count (1) so callers preserve exact delete-count semantics. *)
let delete_path (conn : Store_db.conn) ~(path : string) ~(recursive : bool)
    : int =
  if not (valid_path path) then 0
  else
    let sql =
      if recursive then
        "DELETE FROM tree_nodes WHERE path <@ $1::ltree RETURNING path::text, kind"
      else
        "DELETE FROM tree_nodes WHERE path = $1::ltree RETURNING path::text, kind"
    in
    let rows =
      Store_db.exec conn ~params:[ Pgx.Value.of_string path ] sql
    in
    if not recursive then
      List.iter
        (function
          | [ _; kind_c ] -> (
              match Pgx.Value.to_string kind_c with
              | Some k when k <> "link" ->
                  let lnk_prefix = path ^ ".lnk" in
                  ignore
                    (Store_db.exec conn
                       ~params:[ Pgx.Value.of_string lnk_prefix ]
                       "DELETE FROM tree_nodes WHERE kind = 'link' AND path <@ $1::ltree")
              | _ -> ())
          | _ -> ())
        rows;
        write_bump ~path:(Some path) ();
    (List.length rows)

(** Move subtree rooted at [old_path] to [new_path]. Rewrites every descendant
    path and payload.path. Fails if new_path already exists or labels invalid. *)
let move_subtree (conn : Store_db.conn) ~(old_path : string) ~(new_path : string)
    : (int, string) result =
  if not (valid_path old_path && valid_path new_path) then
    (Error "move_subtree: invalid path labels")
  else if old_path = new_path then (Ok 0)
  else
    (* Refuse moving under itself. *)
    let prefix = old_path ^ "." in
    if
      String.length new_path > String.length old_path
      && String.sub new_path 0 (String.length prefix) = prefix
    then (Error "move_subtree: cannot move under self")
    else
      let existing = get_by_path conn ~path:new_path in
      match existing with
      | Some _ -> (Error ("move_subtree: target exists: " ^ new_path))
      | None ->
          let sql =
            "WITH moved AS ( "
            ^ "  UPDATE tree_nodes SET "
            ^ "    path = CASE WHEN path = $1::ltree THEN $2::ltree "
            ^ "                ELSE ($2::ltree || subpath(path, nlevel($1::ltree))) END, "
            ^ "    payload = jsonb_set(payload, '{path}', to_jsonb( "
            ^ "      (CASE WHEN path = $1::ltree THEN $2::ltree "
            ^ "            ELSE ($2::ltree || subpath(path, nlevel($1::ltree))) END)::text)), "
            ^ "    updated_at = now() "
            ^ "  WHERE path <@ $1::ltree "
            ^ "  RETURNING path::text "
            ^ ") SELECT count(*)::int FROM moved"
          in
          let rows =
            Store_db.exec conn
              ~params:
                [ Pgx.Value.of_string old_path; Pgx.Value.of_string new_path ]
              sql
          in
              write_bump ~path:(Some old_path) ();
          (match rows with
           | [ [ c ] ] ->
               (match Pgx.Value.to_int c with
                | Some n -> (Ok n)
                | None -> (Error "move_subtree: bad count"))
           | _ -> (Error "move_subtree: failed"))

(** Lightweight note index rows: (uuid, fields_json) for kind=note under prefix.
    fields_json has slug/title/tags/kind/day/folder/_path — outline is
    "[]" by default (the /notes UI folds these rows on the request path;
    outlines are the fat field).
    [~with_outline:true] (tree/note-index-full) carries the REAL outline,
    reconstructed from the note's heading nodes (data.note.<user>.<slug>
    .h.<id> tree, kind='heading', body id/title/body/todo) — the same
    reconstruction notes/tree/load-outline does per note in Nopales, but
    ONE query for the whole subtree instead of per-note walks.
    log/issues "note-index omits outline → From-notes scrape silently
    dead": the todo scrape folds index rows and outline/decode
    (dict-get f "outline"), so every note decoded to an empty tree and
    the scrape found zero todos. Scrapes use the full variant; the flat
    UI keeps the light rows. The emitted outline JSON is exactly
    outline/encode's format (5-field node lists), so outline/decode and
    outline/todos consume it unchanged. *)
let list_note_index (conn : Store_db.conn) ~(prefix : string) ?(limit : int = 2000)
    ?(with_outline : bool = false)
    () : (string * string) list =
  if not (valid_path prefix) then []
  else
    let sql =
      "SELECT path::text, "
      ^ "coalesce(payload #>> '{body,uuid}', ''), "
      ^ "coalesce(payload #>> '{body,slug}', ''), "
      ^ "coalesce(payload #>> '{body,title}', ''), "
      ^ "coalesce(payload #>> '{body,tags}', ''), "
      ^ "coalesce(payload #>> '{body,kind}', 'note'), "
      ^ "coalesce(payload #>> '{body,day}', ''), "
      ^ "coalesce(payload #>> '{body,body}', '') "
      ^ "FROM tree_nodes WHERE path <@ $1::ltree AND kind = 'note' "
      ^ "ORDER BY path::text ASC LIMIT $2"
    in
    (* Full variant only: one snapshot of ALL heading nodes under the
       prefix (path-ASC), linked bottom-up by parent path. A heading
       path is <note-path>.h.<id>[.h.<id>…]; its parent is the path
       minus the last two labels. *)
    let headings : (string * (string * string * string * string)) list =
      if not with_outline then []
      else
        let hsql =
          "SELECT path::text, "
          ^ "coalesce(payload #>> '{body,id}', ''), "
          ^ "coalesce(payload #>> '{body,title}', ''), "
          ^ "coalesce(payload #>> '{body,body}', ''), "
          ^ "coalesce(payload #>> '{body,todo}', '') "
          ^ "FROM tree_nodes WHERE path <@ $1::ltree AND kind = 'heading' "
          ^ "ORDER BY path::text ASC LIMIT 200000"
        in
        let hrows =
          Store_db.exec conn ~params:[ Pgx.Value.of_string prefix ] hsql
        in
        List.filter_map
          (fun row ->
            match row with
            | [ hp; id_c; t_c; b_c; td_c ] ->
                (match Pgx.Value.to_string hp, Pgx.Value.to_string id_c,
                        Pgx.Value.to_string t_c, Pgx.Value.to_string b_c,
                        Pgx.Value.to_string td_c
                with
                 | Some hp, Some id, Some t, Some b, Some td ->
                     Some (hp, (id, t, b, td))
                 | _ -> None)
            | _ -> None)
          hrows
    in
    (* children map: parent path -> child heading paths (path-ASC order
       preserved by the single ordered pass). *)
    let kids_of : (string, string list) Hashtbl.t =
      Hashtbl.create (max 64 (List.length headings))
    in
    let node_of : (string, string * string * string * string) Hashtbl.t =
      Hashtbl.create (max 64 (List.length headings))
    in
    List.iter
      (fun (hp, fields) ->
        Hashtbl.replace node_of hp fields;
        let labels = String.split_on_char '.' hp in
        let parent =
          match List.rev labels with
          | _ :: _ :: rev_up -> String.concat "." (List.rev rev_up)
          | _ -> hp
        in
        let prev = Option.value (Hashtbl.find_opt kids_of parent) ~default:[] in
        Hashtbl.replace kids_of parent (prev @ [ hp ]))
      headings;
    let rec encode_outline (root_path : string) (title : string)
        (root_body : string) : Yojson.Safe.t =
      let kids =
        match Hashtbl.find_opt kids_of root_path with
        | None -> []
        | Some paths -> List.map encode_heading paths
      in
      `List [ `String "root"; `String title; `String root_body; `String "";
              `List kids ]
    and encode_heading (hp : string) : Yojson.Safe.t =
      let id, t, b, td = Hashtbl.find node_of hp in
      let kids =
        match Hashtbl.find_opt kids_of hp with
        | None -> []
        | Some paths -> List.map encode_heading paths
      in
      `List [ `String id; `String t; `String b; `String td; `List kids ]
    in
    let outline_root_of (note_path : string) (title : string) (nbody : string)
        : Yojson.Safe.t =
      (* only headings directly under THIS note path belong to it; a
         heading whose parent chain climbs through another note is not
         possible (notes are not nested), but the prefix check keeps
         foreign headings out regardless. *)
      encode_outline note_path title nbody
    in
    let rows =
      Store_db.exec conn
        ~params:[ Pgx.Value.of_string prefix; Pgx.Value.of_int limit ]
        sql
    in
    let root = prefix ^ "." in
    let folder_of path =
      if not (String.length path > String.length root && String.sub path 0 (String.length root) = root)
      then ""
      else
        let rest =
          String.sub path (String.length root)
            (String.length path - String.length root)
        in
        let parts = String.split_on_char '.' rest in
        (match List.rev parts with
         | _slug :: rev_dirs -> String.concat "/" (List.rev rev_dirs)
         | [] -> "")
    in
    (List.filter_map
         (function
           | [ path_c; uuid_c; slug_c; title_c; tags_c; kind_c; day_c; outline_c ] ->
               (match
                  Pgx.Value.to_string path_c,
                  Pgx.Value.to_string uuid_c,
                  Pgx.Value.to_string slug_c,
                  Pgx.Value.to_string title_c,
                  Pgx.Value.to_string tags_c,
                  Pgx.Value.to_string kind_c,
                  Pgx.Value.to_string day_c,
                  Pgx.Value.to_string outline_c
                with
                | Some path, Some uuid, Some slug, Some title, Some tags, Some kind, Some day,
                  Some nbody
                  ->
                    let folder = folder_of path in
                    let id = if uuid = "" then path else uuid in
                    let outline =
                      if with_outline then
                        Yojson.Safe.to_string
                          (outline_root_of path title nbody)
                      else "[]"
                    in
                    let fields =
                      Yojson.Safe.to_string
                        (`Assoc
                           [ ("slug", `String slug)
                           ; ("title", `String title)
                           ; ("tags", `String tags)
                           ; ("kind", `String kind)
                           ; ("day", `String day)
                           ; ("folder", `String folder)
                           ; ("outline", `String outline)
                           ; ("_path", `String path)
                           ])
                    in
                    Some (id, fields)
                | _ -> None)
           | _ -> None)
         rows)

(** Distinct folder paths under [prefix], computed in SQL.
    Derives folder from path structure: strip prefix, drop last segment,
    rejoin remaining with '/'. Returns sorted list of folder strings. *)
let list_folder_index (conn : Store_db.conn) ~(prefix : string) () : string list =
  if not (valid_path prefix) then []
  else
    (* Mirror list_note_index.folder_of: strip "prefix.", drop last label,
       rejoin remaining labels with '/'. Pure SQL so notes/doc/folder-names
       does not materialize thousands of rows in Nopales. *)
    let root = prefix ^ "." in
    let from_pos = string_of_int (String.length root + 1) in
    let sql =
      "SELECT DISTINCT "
      ^ "CASE "
      ^ "  WHEN position('.' in substring(path::text from " ^ from_pos ^ ")) = 0 "
      ^ "    THEN '' "
      ^ "  ELSE "
      ^ "    replace( "
      ^ "      left( "
      ^ "        substring(path::text from " ^ from_pos ^ "), "
      ^ "        length(substring(path::text from " ^ from_pos ^ ")) "
      ^ "          - position('.' in reverse(substring(path::text from " ^ from_pos ^ "))) "
      ^ "      ), "
      ^ "      '.', '/' "
      ^ "    ) "
      ^ "END AS folder "
      ^ "FROM tree_nodes "
      ^ "WHERE path <@ $1::ltree AND kind = 'note' "
      ^ "ORDER BY 1"
    in
    let rows =
      Store_db.exec conn ~params:[ Pgx.Value.of_string prefix ] sql
    in
    List.filter_map (function [ c ] -> Pgx.Value.to_string c | _ -> None) rows

(** Substring search over note + heading bodies under [prefix].
    Returns lightweight hit dicts as JSON strings for Nopales dict-get:
      slug, title, node_id, header_path, matched, rank, kind, tags
    Doc-level hits have empty node_id; heading hits include breadcrumb. *)
let search_text (conn : Store_db.conn) ~(prefix : string) ~(needle : string)
    ?(limit : int = 20) () : string list =
  if not (valid_path prefix) then []
  else
    let needle = String.trim needle in
    if needle = "" then []
    else
      let pat = "%" ^ needle ^ "%" in
      let needle_l = String.lowercase_ascii needle in
      let note_sql =
        "SELECT "
        ^ "coalesce(payload #>> '{body,slug}', ''), "
        ^ "coalesce(payload #>> '{body,title}', ''), "
        ^ "coalesce(payload #>> '{body,tags}', ''), "
        ^ "coalesce(payload #>> '{body,kind}', 'note') "
        ^ "FROM tree_nodes WHERE path <@ $1::ltree AND kind = 'note' "
        ^ "AND (payload #>> '{body,title}' ILIKE $2 "
        ^ "  OR payload #>> '{body,tags}' ILIKE $2 "
        ^ "  OR payload #>> '{body,slug}' ILIKE $2) "
        ^ "ORDER BY 2 ASC LIMIT $3"
      in
      let heading_sql =
        "SELECT "
        ^ "coalesce(n.payload #>> '{body,slug}', ''), "
        ^ "coalesce(n.payload #>> '{body,title}', ''), "
        ^ "coalesce(n.payload #>> '{body,tags}', ''), "
        ^ "coalesce(n.payload #>> '{body,kind}', 'note'), "
        ^ "coalesce(h.payload #>> '{body,id}', ''), "
        ^ "coalesce(h.payload #>> '{body,title}', ''), "
        ^ "coalesce(h.payload #>> '{body,body}', ''), "
        ^ "(SELECT string_agg(coalesce(a.payload #>> '{body,title}', ''), ' › ' "
        ^ "ORDER BY nlevel(a.path)) "
        ^ "FROM tree_nodes a "
        ^ "WHERE a.kind = 'heading' AND a.path <@ n.path AND h.path <@ a.path) AS header_path "
        ^ "FROM tree_nodes h "
        ^ "JOIN LATERAL ( "
        ^ "  SELECT path, payload FROM tree_nodes nn "
        ^ "  WHERE nn.kind = 'note' AND h.path <@ nn.path AND nn.path <@ $1::ltree "
        ^ "  ORDER BY nlevel(nn.path) DESC LIMIT 1 "
        ^ ") n ON true "
        ^ "WHERE h.kind = 'heading' AND h.path <@ $1::ltree "
        ^ "AND (h.payload #>> '{body,title}' ILIKE $2 "
        ^ "  OR h.payload #>> '{body,body}' ILIKE $2) "
        ^ "ORDER BY 6 ASC LIMIT $3"
      in
      let params =
        [ Pgx.Value.of_string prefix
        ; Pgx.Value.of_string pat
        ; Pgx.Value.of_int limit
        ]
      in
      let note_rows = Store_db.exec conn ~params note_sql in
      let heading_rows = Store_db.exec conn ~params heading_sql in
      let hit ~slug ~title ~tags ~kind ~node_id ~header_path ~matched ~rank =
        Yojson.Safe.to_string
          (`Assoc
             [ ("slug", `String slug)
             ; ("title", `String title)
             ; ("tags", `String tags)
             ; ("kind", `String kind)
             ; ("node_id", `String node_id)
             ; ("header_path", `String header_path)
             ; ("matched", `String matched)
             ; ("rank", `Int rank)
             ])
      in
      let contains_ci hay =
        string_contains (String.lowercase_ascii hay) needle_l
      in
      let parse_note = function
        | [ slug_c; title_c; tags_c; kind_c ] ->
            (match
               Pgx.Value.to_string slug_c,
               Pgx.Value.to_string title_c,
               Pgx.Value.to_string tags_c,
               Pgx.Value.to_string kind_c
             with
             | Some slug, Some title, Some tags, Some kind ->
                 let matched, rank =
                   if String.lowercase_ascii slug = needle_l then ("slug", 0)
                   else if contains_ci title then ("title", 1)
                   else if contains_ci tags then ("tags", 3)
                   else if contains_ci slug then ("slug", 1)
                   else ("title", 4)
                 in
                 Some (rank, slug, "", hit ~slug ~title ~tags ~kind ~node_id:""
                         ~header_path:"" ~matched ~rank)
             | _ -> None)
        | _ -> None
      in
      let parse_heading = function
        | [ slug_c; title_c; tags_c; kind_c; nid_c; htitle_c; hbody_c; path_c ]
          ->
            (match
               Pgx.Value.to_string slug_c,
               Pgx.Value.to_string title_c,
               Pgx.Value.to_string tags_c,
               Pgx.Value.to_string kind_c,
               Pgx.Value.to_string nid_c,
               Pgx.Value.to_string htitle_c,
               Pgx.Value.to_string hbody_c,
               Pgx.Value.to_string path_c
             with
             | Some slug, Some title, Some tags, Some kind, Some nid,
               Some htitle, Some hbody, Some header_path ->
                 let matched, rank =
                   if contains_ci htitle then ("header", 2)
                   else if contains_ci hbody then ("body", 4)
                   else ("header", 4)
                 in
                 Some
                   ( rank
                   , slug
                   , nid
                   , hit ~slug ~title ~tags ~kind ~node_id:nid ~header_path
                       ~matched ~rank )
             | _ -> None)
        | _ -> None
      in
      let notes = List.filter_map parse_note note_rows in
      let heads = List.filter_map parse_heading heading_rows in
      let merged =
        List.sort
          (fun (r1, s1, n1, _) (r2, s2, n2, _) ->
            let c = compare r1 r2 in
            if c <> 0 then c
            else
              let c2 = String.compare s1 s2 in
              if c2 <> 0 then c2 else String.compare n1 n2)
          (notes @ heads)
      in
      (* Dedupe (slug, node_id); keep best rank. *)
      let seen = Hashtbl.create 32 in
      let acc = ref [] in
      List.iter
        (fun (_r, slug, nid, json) ->
          let key = slug ^ "\x00" ^ nid in
          if not (Hashtbl.mem seen key) then begin
            Hashtbl.add seen key ();
            acc := json :: !acc
          end)
        merged;
      let out = List.rev !acc in
      if List.length out <= limit then out else
        let rec take n xs =
          if n <= 0 then []
          else match xs with [] -> [] | x :: rest -> x :: take (n - 1) rest
        in
        take limit out

(** List nodes of a given kind under path prefix (e.g. all notes in a garden). *)
let list_by_kind (conn : Store_db.conn) ~(prefix : string) ~(kind : string)
    ?(limit : int = 2000) () : node list =
  if not (valid_path prefix) then []
  else
    let sql =
      "SELECT " ^ select_cols ^ " FROM tree_nodes "
      ^ "WHERE path <@ $1::ltree AND kind = $2 "
      ^ "ORDER BY path::text ASC LIMIT $3"
    in
    let rows =
      Store_db.exec conn
        ~params:
          [ Pgx.Value.of_string prefix
          ; Pgx.Value.of_string kind
          ; Pgx.Value.of_int limit
          ]
        sql
    in
    (List.filter_map node_of_row rows)

(** SQL for [list_children]: the depth-1 [pp_node_list] wrapper (perf 1104)
    when PP_RLS_WRAPPERS is on, the pre-1104 direct read when it is off. Same
    level predicate, same sibling order, same cap, so a caller cannot tell
    them apart. *)
let list_children_sql ?wrappers () : string =
  if wrappers_enabled ?wrappers () then
    "SELECT " ^ select_cols ^ " FROM pp_node_list($1::ltree, NULL, $2::int, 1)"
  else
    "SELECT " ^ select_cols ^ " FROM tree_nodes n "
    ^ "WHERE n.path <@ $1::ltree AND n.path <> $1::ltree "
    ^ "AND ( "
    ^ "  nlevel(n.path) = nlevel($1::ltree) + 1 "
    ^ "  OR ( "
    ^ "    nlevel(n.path) = nlevel($1::ltree) + 2 "
    ^ "    AND subpath(n.path, nlevel($1::ltree), 1)::text = 'h' "
    ^ "  ) "
    ^ ") "
    ^ "ORDER BY n.rank COLLATE \"C\" NULLS LAST, n.path::text ASC LIMIT $2"
(** Direct children under [prefix], index-friendly (one-tree.projections
    CHILDREN-BY-LEVEL). Expressed as an nlevel predicate the ltree GiST
    path index can drive — never a correlated NOT EXISTS anti-join over
    the whole subtree (that form is O(subtree^2) and blocked /notes at
    ~3000 notes).

    - one-label children: nlevel = nlevel(prefix) + 1 (folders, notes)
    - outline covering: nlevel = nlevel(prefix) + 2 under the literal
      label [h] (note outline roots at prefix.h.<nid>, path grammar in
      one-tree.tree-model). No intermediate node is required at
      prefix.h. *)
let list_children (conn : Store_db.conn) ~(prefix : string) ?(limit : int = 50000)
    () : node list =
  if not (valid_path prefix) then []
  else
      let sql = list_children_sql () in
    let rows =
      Store_db.exec conn
        ~params:[ Pgx.Value.of_string prefix; Pgx.Value.of_int limit ]
        sql
    in
    (List.filter_map node_of_row rows)

(** Lens-aware children-of: DIRECT-child nodes of the RELATIVE logical path,
    resolved against [chain] (self-first / closest-wins). Uses the effective
    branch where the logical path first resolves, then list_children on that
    materialized path — so direct children are read under the branch that
    actually owns/overtides the node. Returns [] when the path resolves
    nowhere. Shared with lens_get_in_chain so the override rule is single. *)
let lens_children_in_chain (conn : Store_db.conn) ~(suffix : string)
    ?(limit : int = 50000) (chain : string list) : node list =
  let mk_path branch_id =
    match lens_suffix_path ~branch_id suffix with
    | Some p -> p
    | None -> ""
  in
  match resolve_in_chain conn ~mk_path chain with
  | None -> []
  | Some n -> list_children conn ~prefix:n.path ~limit ()

(** Lens-aware subtree: all descendants of the RELATIVE logical path,
    resolved against [chain] (closest-wins), read under the effective
    branch, capped at limit. Backed by list_subtree. Returns [] when the
    path resolves nowhere. *)
let lens_subtree_in_chain (conn : Store_db.conn) ~(suffix : string)
    ?(limit : int = 50000) (chain : string list) : node list =
  let mk_path branch_id =
    match lens_suffix_path ~branch_id suffix with
    | Some p -> p
    | None -> ""
  in
  match resolve_in_chain conn ~mk_path chain with
  | None -> []
  | Some n -> list_subtree conn ~prefix:n.path ~limit ()

(** Children of [prefix] AS OF [gen] (tree-time reads-as-of-gen): the
    newest version row at-or-below [gen] per child path, LEVEL predicate
    on the version paths (same shape as list_children, + the +2 'h'
    covering), tombstones skipped. One index-driven query — the
    /tree?gen= browser surface. Result re-ordered by sibling-order
    (rank COLLATE "C" NULLS LAST, path ASC).

    NOTE: a version's gen comes from the writer's counter class
    (branch_generations for b.* paths, the tree_generations_seq
    sequence for data.* paths — migration 038, BORGE-1790987438) —
    a ?gen= read is meaningful within one path class, never across
    both. *)
let list_children_as_of (conn : Store_db.conn) ~(prefix : string)
    ~(gen : int64) ?(limit : int = 1000) () : node list =
  if not (valid_path prefix) then []
  else
    let sql =
      "SELECT DISTINCT ON (v.path) v.gen, v.path::text, v.kind, "
      ^ "v.type_name, v.body::text, v.hash, v.author, "
      ^ "v.created_at::text, v.body->>'_tombstone'::text, v.rank "
      ^ "FROM tree_versions v "
      ^ "WHERE v.path <@ $1::ltree AND v.path <> $1::ltree "
      ^ "AND ( nlevel(v.path) = nlevel($1::ltree) + 1 "
      ^ "      OR ( nlevel(v.path) = nlevel($1::ltree) + 2 "
      ^ "           AND subpath(v.path, nlevel($1::ltree), 1)::text = 'h' ) ) "
      ^ "AND v.gen <= $2::bigint "
      ^ "ORDER BY v.path, v.gen DESC LIMIT $3"
    in
    let rows =
      Store_db.exec conn
        ~params:
          [ Pgx.Value.of_string prefix
          ; Pgx.Value.of_int64 gen
          ; Pgx.Value.of_int limit
          ]
        sql
    in
    let nodes =
      List.filter_map
        (fun row ->
          match version_of_row row with
          | Some v -> version_of_leaf v
          | None -> None)
        rows
    in
    (* sibling-order: ranked first (byte order), then unranked by path *)
    let rank_key (n : node) =
      (match n.rank with Some r -> (0, r) | None -> (1, ""))
    in
    List.sort
      (fun a b ->
        let (ka, ra) = rank_key a and (kb, rb) = rank_key b in
        if ka <> kb then ka - kb
        else if ka = 0 && String.compare ra rb <> 0 then String.compare ra rb
        else String.compare a.path b.path)
      nodes

(** Set the rank of one node (None clears it — back to unordered).
   Returns the number of rows updated (0 = no such node). A rank change
   is an ordinary versioned write (migration 025's trigger echoes the
   rank column; a same-rank UPDATE is a suppressed mirror echo). *)
let set_rank (conn : Store_db.conn) ~(path : string)
    ~(rank : string option) : int =
  if not (valid_path path) then 0
  else
    let sql =
      "UPDATE tree_nodes SET rank = $2::text, updated_at = now() "
      ^ "WHERE path = $1::ltree RETURNING path::text"
    in
    let rows =
      Store_db.exec conn
        ~params:
          [ Pgx.Value.of_string path
          ; (match rank with Some r -> Pgx.Value.of_string r | None -> Pgx.Value.null)
          ]
        sql
    in
      write_bump ();
    List.length rows

(** Re-assign fresh fixed-width ranks to every RANKED sibling under
   [parent] (rank-ordered), keeping their relative order. Unranked
   siblings stay NULL (they sort after the ranked block). Returns the
   number reassigned. Caller wraps in a transaction if atomicity matters. *)
let rebalance_siblings (conn : Store_db.conn) ~(parent : string) : int =
  let ranked =
    list_children conn ~prefix:parent ()
    |> List.filter_map (fun (n : node) ->
           match n.rank with Some r -> Some (n.path, r) | None -> None)
  in
  let fresh = rank_rebalance (List.length ranked) in
  List.fold_left2
    (fun acc (path, _old) new_rank ->
      acc + set_rank conn ~path ~rank:(Some new_rank))
    0 ranked fresh

(* ---- tree-edges (one-tree.tree-edges) ----

   An edge IS a node: kind=link at <source-path>.lnk.<uuid>, body
   {to, kind, label?}. "from" is positional (the parent path), never
   duplicated in the body. to is branch-qualified path TEXT stored
   verbatim — it may dangle; resolution is a READ-TIME act against the
   reader's lens (get_by_path on the absolute path). An unresolved edge
   is dangling data — rendered as such, repairable, never an error
   state and never a write blocker. *)

let is_link_kind (k : string) : bool = k = "link"

(** Validate an edge body: JSON object; required non-empty string "to"
    that is a well-formed absolute ltree path (it may DANGLE — no node
    needs to exist there); required non-empty string "kind" (the edge
    kind, e.g. "mentions"); optional string "label". "from" is
    positional and must NOT appear in the body. Returns the validated
    body JSON text or an error message. *)
let validate_link_body (body_json : string) : (string, string) result =
  match parse_body_json body_json with
  | Error e -> Error e
  | Ok body -> (
      match body with
      | `Assoc kvs ->
          let field k =
            match List.assoc_opt k kvs with
            | Some (`String s) -> Some s
            | Some _ when k <> "label" -> Some "" (* present but not a string *)
            | _ -> None
          in
          if List.mem_assoc "from" kvs then
            Error "link body: \"from\" is positional (the parent path); never put it in the body"
          else
            (match field "to" with
             | Some to_p when to_p <> "" && valid_path to_p ->
                 (match field "kind" with
                  | Some k when k <> "" ->
                      (match List.assoc_opt "label" kvs with
                       | Some (`String _) | None -> Ok body_json
                       | Some _ -> Error "link body: label must be a string")
                  | _ -> Error "link body: need non-empty string kind")
             | Some _ ->
                 Error "link body: to must be a non-empty well-formed absolute path"
             | None -> Error "link body: need to")
      | _ -> Error "link body must be a JSON object")

(** Upsert an edge node at [path] (kind=link). [path] must be an edge
    path: <source>.lnk.<label>. The body is validated via
    [validate_link_body]. ON CONFLICT (path) DO UPDATE, same as nodes. *)
let upsert_link (conn : Store_db.conn) ~(path : string)
    ~(body_json : string) ~(author : string) : (string, string) result =
  if not (valid_path path) then Error "upsert_link: invalid path labels"
  else
    let labels = String.split_on_char '.' path in
    let n = List.length labels in
    let mid_ok =
      n >= 3
      && (match List.nth_opt labels (n - 2) with Some "lnk" -> true | _ -> false)
    in
    if not mid_ok then
      Error "upsert_link: edge paths live at <source>.lnk.<id>"
    else
      match validate_link_body body_json with
      | Error e -> Error e
      | Ok _ ->
          let body =
            match Yojson.Safe.from_string body_json with
            | b -> b
            | exception _ -> `Null
          in
          let sql =
            "INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, updated_at) "
            ^ "VALUES ($1::ltree, 'link', NULL, "
            ^ "  jsonb_build_object('v',1,'kind','link','path',$1::text,'type','link', "
            ^ "    'body',$2::jsonb,'author',$3::text,'doc',NULL, "
            ^ "    'hash',encode(digest($2::jsonb::text,'sha256'),'hex')), "
            ^ "  encode(digest($2::jsonb::text,'sha256'),'hex'), $3::text, now()) "
            ^ "ON CONFLICT (path) DO UPDATE SET "
            ^ "  payload = EXCLUDED.payload, hash = EXCLUDED.hash, "
            ^ "  author = EXCLUDED.author, updated_at = now() "
            ^ "RETURNING path::text"
          in
          (try
             let rows =
               Store_db.exec conn
                 ~params:
                   [ Pgx.Value.of_string path
                   ; Pgx.Value.of_string (Yojson.Safe.to_string body)
                   ; Pgx.Value.of_string author
                   ]
                 sql
             in
               write_bump ();
             (match rows with
              | [ [ p ] ] ->
                  (match Pgx.Value.to_string p with
                   | Some s -> Ok s
                   | None -> Error "upsert_link: no path returned")
              | _ -> Error "upsert_link: failed")
           with exn -> Error ("upsert_link: " ^ Printexc.to_string exn))

(** Outgoing edges of [path]: edge nodes with kind=link at
    <path>.lnk.<id> — a children-by-level index read (CHILDREN-BY-LEVEL
    invariant; the edge grammar is TWO labels under the source, the
    literal mid-label lnk), never a scan. Ordered by path. *)
let list_out_links (conn : Store_db.conn) ~(path : string)
    ?(limit : int = 1000) () : node list =
  if not (valid_path path) then []
  else
    let sql =
      "SELECT " ^ select_cols ^ " FROM tree_nodes n "
      ^ "WHERE n.path <@ $1::ltree AND n.path <> $1::ltree "
      ^ "AND nlevel(n.path) = nlevel($1::ltree) + 2 "
      ^ "AND subpath(n.path, nlevel($1::ltree), 1)::text = 'lnk' "
      ^ "AND n.kind = 'link' "
      ^ "ORDER BY n.path::text ASC LIMIT $2"
    in
    let rows =
      Store_db.exec conn
        ~params:[ Pgx.Value.of_string path; Pgx.Value.of_int limit ]
        sql
    in
    List.filter_map node_of_row rows

(** Synchronize materialized :ref edges for a datum node at [source_path]
    against its type's canonical [specs : field_spec list] and [body_json]
    (one-tree.tree-edges :ref UNIFICATION). Upserts every planned :ref edge
    and deletes any stale materialized ref_* edge (including when [specs]
    has no :ref fields, e.g. after moving to a non-ref type) while
    preserving manual (link ...) edges. *)
let sync_ref_edges (conn : Store_db.conn) ~(source_path : string)
    ~(specs : field_spec list) ~(body_json : string) ~(author : string) : unit =
  if not (valid_path source_path) then ()
  else
    let existing =
      list_out_links conn ~path:source_path ~limit:1000 ()
      |> List.map (fun (n : node) -> n.path)
    in
    let planned =
      plan_ref_edges ~user:author ~source_path ~specs ~body_json ()
    in
    let to_upsert, to_delete =
      diff_ref_edges ~existing_edge_paths:existing ~planned
    in
    List.iter
      (fun (edge_path, edge_body) ->
        ignore (upsert_link conn ~path:edge_path ~body_json:edge_body ~author))
      to_upsert;
    List.iter
      (fun stale_path ->
        ignore (delete_path conn ~path:stale_path ~recursive:false))
      to_delete

(** Readability of a node row [alias] for [viewer], role-independent: what
    [tree/get] of that path would allow (branching.borg sharing-grants,
    KNOWN LEAK SURFACES: backlinks/search/edges must not reveal that an
    unreadable row exists).
      - the datum floor the read wrappers apply (pp_node_visible OR
        pp_vis_readable, both on pp.user), so it holds even on a
        BYPASSRLS/superuser connection;
      - the note gate (Crud.gate_note_vis) for a path in someone else's
        garden (data.note.u.<label> or data.u.<enc>): body vis public ->
        anyone, users -> signed-in, anything else (absent included) ->
        space member or live read grant.
    Parameters: [$viewer_param] the viewer's username, [$label_param] its
    garden label ([path_label viewer]). *)
let readable_by_sql ~(alias : string) ~(viewer_param : int)
    ~(label_param : int) : string =
  let a = alias and v = viewer_param and l = label_param in
  let vis_ok =
    Printf.sprintf
      "(CASE btrim(COALESCE(%s.payload #>> '{body,vis}', 'private')) \
         WHEN 'public' THEN true \
         WHEN 'users' THEN $%d <> 'anonymous' \
         ELSE tree_path_in_member_space(%s.path, $%d) \
              OR tree_path_granted(%s.path, $%d) END)"
      a v a v a v
  in
  Printf.sprintf
    "((%s.kind <> 'datum' OR pp_node_visible(%s.path, %s.kind) \
        OR pp_vis_readable(%s.path, %s.payload)) \
      AND (CASE \
        WHEN %s.path <@ 'data.note.u'::ltree AND nlevel(%s.path) > 3 \
          THEN subpath(%s.path, 3, 1)::text = $%d OR %s \
        WHEN %s.path <@ 'data.u'::ltree AND nlevel(%s.path) > 2 \
          THEN subpath(%s.path, 2, 1)::text = tree_enc_label($%d) OR %s \
        ELSE true END))"
    a a a a a a a a l vis_ok a a a v vis_ok

(** Backlinks: datum nodes whose fields JSON has any value equal to [needle]
    (typically a uuid id or a tree path). Uses jsonb_each_text over body.
    Caps at [limit] (default 200). With [viewer], only rows that viewer
    may read ([readable_by_sql]); [None] is the kernel-internal, ungated
    read. *)
let backlinks (conn : Store_db.conn) ~(needle : string) ?(limit : int = 200)
    ?(viewer : string option) () : string list =
  let gate, extra =
    match viewer with
    | None -> ("", [])
    | Some v ->
        ( " AND " ^ readable_by_sql ~alias:"n" ~viewer_param:3 ~label_param:4,
          [ Pgx.Value.of_string v; Pgx.Value.of_string (path_label v) ] )
  in
  let sql =
    "SELECT n.path::text FROM tree_nodes n, " ^
    "LATERAL jsonb_each_text(COALESCE(n.payload->'body', '{}'::jsonb)) e " ^
    "WHERE n.kind = 'datum' AND e.value = $1::text" ^ gate ^ " " ^
    "ORDER BY n.path::text ASC LIMIT $2" in
  let rows =
    Store_db.exec conn
      ~params:([ Pgx.Value.of_string needle; Pgx.Value.of_int limit ] @ extra)
      sql
  in
  (List.filter_map
       (function
         | [ c ] -> Pgx.Value.to_string c
         | _ -> None)
       rows)

(** Edges pointing AT [needle] (to = needle exactly) — backed by the
    migration-026 partial expression index on
    (payload->'body'->>'to') WHERE kind='link'. With [viewer], only edges
    whose SOURCE (the path above <source>.lnk.<id>) that viewer may read
    ([readable_by_sql]): a link out of an unreadable row reveals nothing.
    [None] is the kernel-internal, ungated read. *)
let edges_to (conn : Store_db.conn) ~(needle : string)
    ?(limit : int = 200) ?(viewer : string option) () : node list =
  let gate, extra =
    match viewer with
    | None -> ("", [])
    | Some v ->
        ( " AND EXISTS (SELECT 1 FROM tree_nodes s \
             WHERE s.path = subpath(n.path, 0, nlevel(n.path) - 2) AND "
          ^ readable_by_sql ~alias:"s" ~viewer_param:3 ~label_param:4 ^ ")",
          [ Pgx.Value.of_string v; Pgx.Value.of_string (path_label v) ] )
  in
  let sql =
    "SELECT " ^ select_cols ^ " FROM tree_nodes n "
    ^ "WHERE n.kind = 'link' AND n.payload->'body'->>'to' = $1::text" ^ gate ^ " "
    ^ "ORDER BY n.path::text ASC LIMIT $2"
  in
  let rows =
    Store_db.exec conn
      ~params:([ Pgx.Value.of_string needle; Pgx.Value.of_int limit ] @ extra)
      sql
  in
  List.filter_map node_of_row rows

(** Incoming-edge count for [path]: edges whose to = path exactly (the
    warn-not-forbid report surface for tree/delete and tree/move). *)
let incoming_edge_count (conn : Store_db.conn) ~(path : string) : int =
  if not (valid_path path) then 0
  else
    let sql =
      "SELECT count(*)::int FROM tree_nodes "
      ^ "WHERE kind = 'link' AND payload->'body'->>'to' = $1::text"
    in
    let rows =
      Store_db.exec conn ~params:[ Pgx.Value.of_string path ] sql
    in
    (match rows with
     | [ [ c ] ] -> (match Pgx.Value.to_int c with Some n -> n | None -> 0)
     | _ -> 0)

let path_label_of (path : string) : string =
  match List.rev (String.split_on_char '.' path) with
  | [] -> path
  | last :: _ -> last

let node_display_title (n : node) : string =
  match body_string_field n.body "title" with
  | Some t when String.trim t <> "" -> t
  | _ ->
      (match body_string_field n.body "slug" with
       | Some s when String.trim s <> "" -> s
       | _ -> path_label_of n.path)

let node_display_slug (n : node) : string =
  match body_string_field n.body "slug" with
  | Some s when String.trim s <> "" -> s
  | _ -> path_label_of n.path

(** Direct children of [prefix] that themselves own a folder/note child.
    One query: depth+2 folder/note nodes → their parent path at depth+1.
    Lets notes like garden.bible expand to show characters/bsb. *)
let parents_with_hier_children (conn : Store_db.conn) ~(prefix : string)
    : string list =
  if not (valid_path prefix) then []
  else
    let sql =
      "SELECT DISTINCT subpath(path, 0, nlevel($1::ltree) + 1)::text "
      ^ "FROM tree_nodes "
      ^ "WHERE path <@ $1::ltree "
      ^ "AND nlevel(path) = nlevel($1::ltree) + 2 "
      ^ "AND kind IN ('folder', 'note')"
    in
    let rows =
      Store_db.exec conn ~params:[ Pgx.Value.of_string prefix ] sql
    in
    List.filter_map (function [ c ] -> Pgx.Value.to_string c | _ -> None) rows
