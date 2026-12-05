(** Pricklypear Image — Habitat workflow gen-drift & temporal-log algebra
    (borge/habitat-workflow.borg#habitat-workflow/gen-drift,
     borge/habitat-workflow.borg#habitat-workflow/temporal-log).

    CLOCK MODEL (migrations/018_tree_versions.sql, 038_tree_gen_sequence.sql):
      Code paths ([b.<branch>.fn.*]) allocate gens from per-branch
      [branch_generations(branch_id)], while note/heading paths
      ([data.note.*]) allocate gens from tree-wide [tree_generations_seq].
      Those two gen counters are disjoint clocks and MUST NOT be compared
      as raw integers. Cross-clock temporal ordering therefore compares
      [tree_versions.created_at] (shared Postgres timestamptz epoch), while
      preserving each side's own [gen] coordinate as reported metadata:

      - Direction A (unreviewed-code): [binding_at > section_at] — code moved
        after the spec section's last acknowledged edit (even if branch gen
        is numerically smaller than tree gen).
      - Direction B (unimplemented-intent): [section_at > every owned-binding
        at] (or an owned binding is unbuilt) — spec intent is newer than code.
      - Synced: neither direction fires.

    RLS & SCOPING:
      Every DB query runs inside [Store.with_transaction_low] so [SET LOCAL
      pp.user] arms Postgres RLS on [tree_nodes] / [tree_versions], filters
      headings with [n.kind = 'heading'], and excludes [log/] headings AND
      all of their nested ltree descendants from declarative drift/coverage. *)

open Pricklypear_lisp.Ast

(* ---- Gen-drift pure algebra -------------------------------------------- *)

type binding_gen = {
  b_name : string;
  b_gen : int64 option;
      (** Per-branch gen coordinate ([branch_generations]), for metadata. *)
  b_at : float option;
      (** Write timestamp (epoch seconds from [tree_versions.created_at]),
          used for cross-clock comparison against [section_ref.s_at]. *)
}

type section_ref = {
  s_id : string;
  s_title : string;
  s_gen : int64;
      (** Tree-wide gen coordinate ([tree_generations_seq]), for metadata. *)
  s_at : float;
      (** Section write timestamp (epoch seconds from [tree_versions.created_at]). *)
  s_bindings : binding_gen list;
}

type drift_direction =
  | Unreviewed_code of (string * int64) list
      (** Bindings written after the section: [(binding_name, binding_branch_gen)]. *)
  | Unimplemented_intent of int64
      (** Spec section written after every owned binding: [section_tree_gen]. *)
  | Synced

type section_drift = {
  sd_id : string;
  sd_title : string;
  sd_gen : int64;
  sd_direction : drift_direction;
}

type pkg_drift = {
  pkg : string;
  sections : section_drift list;
  unreviewed_count : int;
  unimplemented_count : int;
}

(** Classify one spec section against the write timestamps of the bindings it
    owns (using the shared [created_at] epoch clock, never comparing disjoint
    branch-gen vs tree-gen integers). *)
let classify_section (sec : section_ref) : section_drift =
  let ahead =
    List.filter_map
      (fun b ->
        match (b.b_at, b.b_gen) with
        | Some bt, Some bg when bt > sec.s_at -> Some (b.b_name, bg)
        | Some bt, None when bt > sec.s_at -> Some (b.b_name, 0L)
        | _ -> None)
      sec.s_bindings
  in
  let dir =
    if ahead <> [] then Unreviewed_code ahead
    else if sec.s_bindings <> [] then
      let all_older =
        List.for_all
          (fun b ->
            match b.b_at with
            | None -> true
            | Some bt -> sec.s_at > bt)
          sec.s_bindings
      in
      if all_older && (sec.s_at > 0.0 || Int64.compare sec.s_gen 0L > 0) then
        Unimplemented_intent sec.s_gen
      else Synced
    else Synced
  in
  {
    sd_id = sec.s_id;
    sd_title = sec.s_title;
    sd_gen = sec.s_gen;
    sd_direction = dir;
  }

let classify_package ~(pkg : string) (secs : section_ref list) : pkg_drift =
  let sections = List.map classify_section secs in
  let unreviewed_count, unimplemented_count =
    List.fold_left
      (fun (u_code, u_intent) sd ->
        match sd.sd_direction with
        | Unreviewed_code _ -> (u_code + 1, u_intent)
        | Unimplemented_intent _ -> (u_code, u_intent + 1)
        | Synced -> (u_code, u_intent))
      (0, 0) sections
  in
  { pkg; sections; unreviewed_count; unimplemented_count }

(** Pure bumpers Direction-A staleness notice producer: when a defined
    binding's write timestamp exceeds its owning spec section's write
    timestamp, emit a ["warn"] notice on the eval envelope (out of band;
    define's return value never changes), citing each side's own gen clock. *)
let staleness_notice ~(binding : string) ~(binding_gen : int64)
    ~(binding_at : float) ~(section_title : string) ~(section_gen : int64)
    ~(section_at : float) : Pricklypear_lisp.Effect.define_notice option =
  if binding_at > section_at then
    Some
      {
        Pricklypear_lisp.Effect.kind = "warn";
        name = binding;
        effects = None;
        text =
          Printf.sprintf
            "spec drift (unreviewed-code): %s (branch gen %Ld) was updated \
             after spec section %S (tree gen %Ld)"
            binding binding_gen section_title section_gen;
      }
  else None

(* ---- Temporal-log pure algebra ----------------------------------------- *)

type outline_node = {
  id : string;
  title : string;
  body : string;
  todo : string;
  gen : int64;
  kids : outline_node list;
}

type log_entry = {
  le_section : string;
  le_id : string;
  le_title : string;
  le_body : string;
  le_gen : int64;
}

(** Convention (habitat-workflow.temporal-log): a temporal note about a
    section is a child outline node named [log-*] or [log/] or tagged
    [kind]/[todo] = ["log"] (case-insensitive). *)
let is_log_node ~(id : string) ~(title : string) ~(kind : string) : bool =
  let lc s = String.lowercase_ascii (String.trim s) in
  let has_log_prefix s =
    let s = lc s in
    String.starts_with ~prefix:"log-" s
    || String.starts_with ~prefix:"log/" s
    || s = "log"
  in
  lc kind = "log" || has_log_prefix id || has_log_prefix title

let is_log_outline_node (n : outline_node) : bool =
  is_log_node ~id:n.id ~title:n.title ~kind:n.todo

(** Declarative chapter projection: recursively omit all [log/] children
    (and their entire subtrees). *)
let rec filter_declarative_outline (n : outline_node) : outline_node =
  let kids =
    n.kids
    |> List.filter (fun k -> not (is_log_outline_node k))
    |> List.map filter_declarative_outline
  in
  { n with kids }

(** Temporal log projection: collect all [log/] children with their parent
    section title, ordered in ascending gen order (stable on ties). *)
let collect_log_entries_ascending (root : outline_node) : log_entry list =
  let idx = ref 0 in
  let rec walk ~section (n : outline_node) acc =
    List.fold_left
      (fun acc k ->
        if is_log_outline_node k then begin
          let ord = !idx in
          incr idx;
          let entry =
            {
              le_section = section;
              le_id = k.id;
              le_title = k.title;
              le_body = k.body;
              le_gen = k.gen;
            }
          in
          (k.gen, ord, entry) :: acc
        end
        else walk ~section:k.title k acc)
      acc n.kids
  in
  walk ~section:root.title root []
  |> List.sort (fun (g1, o1, _) (g2, o2, _) ->
         let c = Int64.compare g1 g2 in
         if c <> 0 then c else Int.compare o1 o2)
  |> List.map (fun (_, _, e) -> e)

(** Flatten outline titles + bodies EXCLUDING [log/] children and all of their
    descendants so spec-health binding counts and coverage never include
    temporal log annotations. *)
let rec outline_text_excluding_logs (n : outline_node) : string =
  if is_log_outline_node n then ""
  else
    let here = n.title ^ " " ^ n.body ^ " " in
    let kids_text =
      n.kids
      |> List.filter (fun k -> not (is_log_outline_node k))
      |> List.map outline_text_excluding_logs
      |> String.concat ""
    in
    here ^ kids_text

(* ---- Flat heading-row log-subtree exclusion (DB path order) ------------ *)

type heading_row = {
  h_path : string;
  h_id : string;
  h_title : string;
  h_body : string;
  h_todo : string;
  h_gen : int64;
  h_at : float;
}

let is_under_prefix ~(path : string) (prefix : string) : bool =
  String.equal path prefix || String.starts_with ~prefix:(prefix ^ ".") path

(** Partition [ORDER BY path] heading rows into [(declarative_rows, log_rows)].
    Any heading matching [is_log_node] AND every descendant whose ltree path
    is under that heading's path prefix is excluded from [declarative_rows].
    Top-level [log/] headings are returned in [log_rows] for [spec/log-gens]. *)
let partition_heading_rows (rows : heading_row list) :
    heading_row list * heading_row list =
  let sorted =
    List.sort (fun a b -> String.compare a.h_path b.h_path) rows
  in
  let excluded_prefixes = ref [] in
  let decl_rev = ref [] in
  let logs_rev = ref [] in
  List.iter
    (fun r ->
      let under_log =
        List.exists (is_under_prefix ~path:r.h_path) !excluded_prefixes
      in
      if under_log then ()
      else if is_log_node ~id:r.h_id ~title:r.h_title ~kind:r.h_todo then begin
        excluded_prefixes := r.h_path :: !excluded_prefixes;
        logs_rev := r :: !logs_rev
      end
      else decl_rev := r :: !decl_rev)
    sorted;
  (List.rev !decl_rev, List.rev !logs_rev)

(* ---- Token extraction (matches libs/spec/lib.pp heuristic) ------------- *)

let strip_punct (tok : string) : string =
  let s = String.trim tok in
  let trim_left s =
    if String.length s > 0
       && (s.[0] = '(' || s.[0] = '[' || s.[0] = '\'' || s.[0] = ',' || s.[0] = '`')
    then String.sub s 1 (String.length s - 1)
    else s
  in
  let trim_right s =
    let n = String.length s in
    if n > 0
       && (s.[n - 1] = ')' || s.[n - 1] = ']' || s.[n - 1] = ','
           || s.[n - 1] = '.' || s.[n - 1] = ';' || s.[n - 1] = ':'
           || s.[n - 1] = '`')
    then String.sub s 0 (n - 1)
    else s
  in
  trim_right (trim_left s)

let token_is_binding (tok : string) : bool =
  let n = String.length tok in
  n > 2
  && String.contains tok '/'
  && tok <> "->"
  && tok <> "/"
  && not (String.contains tok ' ')
  && tok.[0] <> '/'

let tokens_from_text (text : string) : string list =
  let seen = Hashtbl.create 16 in
  let out = ref [] in
  String.split_on_char '\n' text
  |> List.concat_map (String.split_on_char ' ')
  |> List.concat_map (String.split_on_char '\t')
  |> List.iter (fun raw ->
         let tok = strip_punct raw in
         if token_is_binding tok && not (Hashtbl.mem seen tok) then begin
           Hashtbl.replace seen tok ();
           out := tok :: !out
         end);
  List.rev !out

(* ---- DB-backed tree_versions joins (RLS-guarded, zero new tables) ------ *)

let float_of_cell cell : float =
  match Pgx.Value.to_string cell with
  | Some s -> (match float_of_string_opt (String.trim s) with Some f -> f | None -> 0.0)
  | None -> 0.0

(** Latest non-tombstone [(branch_gen, created_at_epoch)] of function binding
    [name] over [chain] (closest branch wins), running on an already-open
    RLS-armed connection. *)
let binding_head_meta_conn (conn : Store_db.conn) ~(chain : string list)
    (name : string) : (int64 * float) option =
  let rec find_in_chain = function
    | [] -> None
    | bid :: rest ->
        let sql =
          "SELECT gen::text, EXTRACT(EPOCH FROM created_at)::text, \
           (body->>'_tombstone') " ^
          "FROM tree_versions " ^
          "WHERE branch_id = $1::uuid AND kind = 'fn' " ^
          "  AND tree_dec_label((string_to_array(path::text,'.'))[4]) = $2 " ^
          "ORDER BY gen DESC LIMIT 1"
        in
        let rows =
          Store_db.exec conn
            ~params:[ Pgx.Value.of_string bid; Pgx.Value.of_string name ]
            sql
        in
        (match rows with
         | [ [ gen_c; at_c; tomb_c ] ] -> (
             match Pgx.Value.to_string tomb_c with
             | Some _ -> find_in_chain rest
             | None -> (
                 match Pgx.Value.to_int64 gen_c with
                 | Some g -> Some (g, float_of_cell at_c)
                 | None -> find_in_chain rest))
         | _ -> find_in_chain rest)
  in
  find_in_chain chain

(** Latest non-tombstone [(branch_gen, created_at_epoch)] of [name] on
    [branch_id]'s visible chain inside an RLS-guarded read transaction. *)
let binding_head_meta (store : Store.t) ~(branch_id : string) (name : string) :
    (int64 * float) option =
  Store.with_transaction_low store (function
    | None -> None
    | Some conn -> (
        try
          let chain = Store.branch_chain store ~branch_id in
          binding_head_meta_conn conn ~chain name
        with exn ->
          Printf.eprintf "[habitat_drift] binding_head_meta %s: %s\n%!" name
            (Printexc.to_string exn);
          None))

let binding_head_gen (store : Store.t) ~(branch_id : string) (name : string) :
    int64 option =
  Option.map fst (binding_head_meta store ~branch_id name)

(** Fetch all [kind = 'heading'] rows under the RLS-visible [spec/<pkg>] note
    on an already-open [with_transaction_low] connection, partitioned into
    [(declarative_headings, log_headings)] with [log/] subtrees excluded.
    Deterministically prefers the caller's own [spec/<pkg>] note when multiple
    visible notes share the slug. *)
let spec_headings_conn (conn : Store_db.conn) ~(pkg : string) :
    heading_row list * heading_row list =
  let slug = "spec/" ^ pkg in
  let root_rows =
    Store_db.exec conn
      ~params:[ Pgx.Value.of_string slug ]
      "SELECT path::text FROM tree_nodes \
       WHERE kind = 'note' AND payload->'body'->>'slug' = $1 \
       ORDER BY (author = current_setting('pp.user', true)) DESC, \
                updated_at DESC \
       LIMIT 1"
  in
  match root_rows with
  | [ root_path_c ] :: _ -> (
      match Pgx.Value.to_string root_path_c with
      | None -> ([], [])
      | Some root_path ->
          let sec_sql =
            "SELECT n.path::text, " ^
            "  COALESCE(n.payload->'body'->>'id', ''), " ^
            "  COALESCE(n.payload->'body'->>'title', ''), " ^
            "  COALESCE(n.payload->'body'->>'body', ''), " ^
            "  COALESCE(n.payload->'body'->>'todo', ''), " ^
            "  COALESCE(v.gen, 0)::text, " ^
            "  COALESCE(EXTRACT(EPOCH FROM v.created_at), \
                        EXTRACT(EPOCH FROM n.updated_at), 0)::text " ^
            "FROM tree_nodes n " ^
            "LEFT JOIN LATERAL ( " ^
            "  SELECT gen, created_at FROM tree_versions " ^
            "  WHERE path = n.path ORDER BY gen DESC LIMIT 1 " ^
            ") v ON true " ^
            "WHERE n.kind = 'heading' " ^
            "  AND n.path <@ $1::ltree AND n.path <> $1::ltree " ^
            "ORDER BY n.path"
          in
          let rows =
            Store_db.exec conn
              ~params:[ Pgx.Value.of_string root_path ]
              sec_sql
          in
          let parsed =
            List.filter_map
              (fun row ->
                match row with
                | [ path_c; id_c; title_c; body_c; todo_c; gen_c; at_c ] ->
                    Some
                      {
                        h_path =
                          Option.value (Pgx.Value.to_string path_c) ~default:"";
                        h_id =
                          Option.value (Pgx.Value.to_string id_c) ~default:"";
                        h_title =
                          Option.value (Pgx.Value.to_string title_c) ~default:"";
                        h_body =
                          Option.value (Pgx.Value.to_string body_c) ~default:"";
                        h_todo =
                          Option.value (Pgx.Value.to_string todo_c) ~default:"";
                        h_gen =
                          Option.value (Pgx.Value.to_int64 gen_c) ~default:0L;
                        h_at = float_of_cell at_c;
                      }
                | _ -> None)
              rows
          in
          partition_heading_rows parsed)
  | _ -> ([], [])

(** Collect non-log spec sections and their owned-binding metadata for
    [spec/<pkg>] inside one RLS-guarded read transaction. *)
let spec_sections_from_store (store : Store.t) ~(pkg : string) :
    section_ref list =
  let branch_id = Store.current_branch_id store in
  Store.with_transaction_low store (function
    | None -> []
    | Some conn -> (
        try
          let decl_headings, _ = spec_headings_conn conn ~pkg in
          let chain = Store.branch_chain store ~branch_id in
          let cache : (string, (int64 * float) option) Hashtbl.t =
            Hashtbl.create 16
          in
          let lookup_binding b_name =
            match Hashtbl.find_opt cache b_name with
            | Some v -> v
            | None ->
                let v = binding_head_meta_conn conn ~chain b_name in
                Hashtbl.replace cache b_name v;
                v
          in
          List.map
            (fun h ->
              let toks = tokens_from_text (h.h_title ^ " " ^ h.h_body) in
              let s_bindings =
                List.map
                  (fun b_name ->
                    match lookup_binding b_name with
                    | Some (bg, bt) -> { b_name; b_gen = Some bg; b_at = Some bt }
                    | None -> { b_name; b_gen = None; b_at = None })
                  toks
              in
              {
                s_id = h.h_id;
                s_title = h.h_title;
                s_gen = h.h_gen;
                s_at = h.h_at;
                s_bindings;
              })
            decl_headings
        with exn ->
          Printf.eprintf "[habitat_drift] spec_sections_from_store %s: %s\n%!"
            pkg (Printexc.to_string exn);
          []))

let pkg_drift_from_store (store : Store.t) ~(pkg : string) : pkg_drift =
  let secs = spec_sections_from_store store ~pkg in
  classify_package ~pkg secs

(** Real [tree_versions] gen map [(heading_id, gen)] for all [log/] headings
    under [spec/<pkg>] (used by [(spec/log-gens pkg)] and [?view=log] so
    5-slot outline nodes from [notes/doc/get] sort by true tree-time gens). *)
let spec_log_gens_from_store (store : Store.t) ~(pkg : string) :
    (string * int64) list =
  Store.with_transaction_low store (function
    | None -> []
    | Some conn -> (
        try
          let _, log_headings = spec_headings_conn conn ~pkg in
          List.map (fun h -> (h.h_id, h.h_gen)) log_headings
        with exn ->
          Printf.eprintf "[habitat_drift] spec_log_gens_from_store %s: %s\n%!"
            pkg (Printexc.to_string exn);
          []))

(** Bumpers Direction-A hook for interactive [define]: checks ONLY [name]
    against declarative headings of [spec/<pkg>] that mention [name] inside a
    single RLS-guarded read transaction (NO N+1 queries for unrelated
    bindings in [spec/<pkg>]). Zero cost when DB is absent or [name] has no
    [pkg/] prefix. *)
let check_define_staleness (store : Store.t) ~(name : string) :
    Pricklypear_lisp.Effect.define_notice option =
  match (Store.conn_of store, String.index_opt name '/') with
  | None, _ | _, None -> None
  | Some _, Some slash when slash = 0 -> None
  | Some _, Some slash -> (
      try
        let pkg = String.sub name 0 slash in
        let branch_id = Store.current_branch_id store in
        Store.with_transaction_low store (function
          | None -> None
          | Some conn ->
              let decl_headings, _ = spec_headings_conn conn ~pkg in
              let owning =
                List.filter
                  (fun h ->
                    List.mem name
                      (tokens_from_text (h.h_title ^ " " ^ h.h_body)))
                  decl_headings
              in
              if owning = [] then None
              else
                let chain = Store.branch_chain store ~branch_id in
                match binding_head_meta_conn conn ~chain name with
                | None -> None
                | Some (b_gen, b_at) ->
                    let rec find_drift = function
                      | [] -> None
                      | h :: rest -> (
                          match
                            staleness_notice ~binding:name ~binding_gen:b_gen
                              ~binding_at:b_at ~section_title:h.h_title
                              ~section_gen:h.h_gen ~section_at:h.h_at
                          with
                          | Some _ as hit -> hit
                          | None -> find_drift rest)
                    in
                    find_drift owning)
      with _ -> None)

(* ---- Lisp value representations ---------------------------------------- *)

let drift_to_lisp_value (d : pkg_drift) : value =
  let unreviewed_items =
    List.filter_map
      (fun sd ->
        match sd.sd_direction with
        | Unreviewed_code bindings ->
            let bs =
              List.map
                (fun (bname, bgen) -> VList [ VStr bname; VInt bgen ])
                bindings
            in
            Some (VList [ VStr sd.sd_title; VInt sd.sd_gen; VList bs ])
        | _ -> None)
      d.sections
  in
  let unimplemented_items =
    List.filter_map
      (fun sd ->
        match sd.sd_direction with
        | Unimplemented_intent sgen ->
            Some (VList [ VStr sd.sd_title; VInt sd.sd_gen; VInt sgen ])
        | _ -> None)
      d.sections
  in
  VList
    [
      VList [ VStr "pkg"; VStr d.pkg ];
      VList [ VStr "unreviewed-code"; VList unreviewed_items ];
      VList [ VStr "unimplemented-intent"; VList unimplemented_items ];
      VList [ VStr "unreviewed-count"; VInt (Int64.of_int d.unreviewed_count) ];
      VList
        [ VStr "unimplemented-count"; VInt (Int64.of_int d.unimplemented_count) ];
    ]

let log_gens_to_lisp_value (pairs : (string * int64) list) : value =
  VList (List.map (fun (id, gen) -> VList [ VStr id; VInt gen ]) pairs)
