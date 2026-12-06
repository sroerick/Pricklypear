(** Pricklypear Image — Tree-time Phase 2 projections & 012 equivalence verifier.
    Spec: pp/borge/tree-time.borg#tree-time/projections & #coexistence-plan.

    Provides:
      - [code_entry], [mismatch], [equivalence_report] types and JSON/text formatters
      - Pure path/body/transition helpers matching migrations/012_code_history.sql
        and migrations/018_tree_versions.sql
      - [verify_code_history_equivalence]: compares live Postgres `code_history`
        rows against `tree_versions` code paths for `function_defs`,
        `type_defs`, and `view_bindings`, returning structured mismatches. *)

type code_entry = {
  ce_op : string;
  ce_body : Yojson.Safe.t;
}

type mismatch = {
  mm_branch_id : string;
  mm_rel : string;
  mm_name : string;
  mm_reason : string;
  mm_code_history_count : int;
  mm_tree_versions_count : int;
  mm_detail : string;
}

type equivalence_report = {
  checked_keys : int;
  code_history_rows : int;
  tree_versions_entries : int;
  mismatches : mismatch list;
}

let rel_of_kind = function
  | "fn" -> Some "function_defs"
  | "type" -> Some "type_defs"
  | "route" -> Some "view_bindings"
  | _ -> None

let kind_of_rel = function
  | "function_defs" -> Some "fn"
  | "type_defs" -> Some "type"
  | "view_bindings" -> Some "route"
  | _ -> None

(** Canonicalize JSON recursively by sorting object keys so jsonb/Yojson key
    ordering differences never cause false positives. *)
let rec canonicalize_json (j : Yojson.Safe.t) : Yojson.Safe.t =
  match j with
  | `Assoc kvs ->
      let sorted =
        List.map (fun (k, v) -> (k, canonicalize_json v)) kvs
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
      in
      `Assoc sorted
  | `List xs -> `List (List.map canonicalize_json xs)
  | other -> other

let parse_json_or_string (s : string) : Yojson.Safe.t =
  try Yojson.Safe.from_string s with _ -> `String s

(** Decode (branch_id, rel, name) from a code version row's path
    `b.<uuid>.<kind>.<enc_label>`. *)
let code_key_of_path ~(branch_id : string) ~(kind : string) ~(path : string)
    : (string * string * string) option =
  match rel_of_kind kind with
  | None -> None
  | Some rel -> (
      match String.split_on_char '.' path with
      | [ "b"; _; _; enc_name ] -> (
          match Tree_store.dec_label enc_name with
          | Some name -> Some (branch_id, rel, name)
          | None -> None)
      | _ -> None)

(** Extract the 012-equivalent `code_history.body` from a `tree_versions.body`
    node envelope `{v, kind, path, type, body, ...}`.
    For `view_bindings`, 012 stores `{handler, visibility}` (without `route`),
    whereas `tree_versions` stores `{route, handler, visibility}` inside
    `body->'body'`. *)
let normalized_code_body_of_version ~(rel : string) (envelope : Yojson.Safe.t)
    : Yojson.Safe.t option =
  match envelope with
  | `Assoc kv -> (
      match List.assoc_opt "body" kv with
      | None -> None
      | Some inner -> (
          match rel with
          | "view_bindings" -> (
              match inner with
              | `Assoc bkv ->
                  let handler =
                    Option.value (List.assoc_opt "handler" bkv) ~default:`Null
                  in
                  let visibility =
                    match List.assoc_opt "visibility" bkv with
                    | Some (`String v) -> `String v
                    | _ -> `String "private"
                  in
                  Some
                    (canonicalize_json
                       (`Assoc
                         [ ("handler", handler); ("visibility", visibility) ]))
              | other -> Some (canonicalize_json other))
          | _ -> Some (canonicalize_json inner)))
  | _ -> None

(** Derive the 012-equivalent `(op, body)` before-image sequence from an
    ascending-gen list of `(is_tombstone, envelope)` rows for one code path.
    012 fires `BEFORE UPDATE OR DELETE`, never on INSERT:
      - live -> live      => UPDATE with previous live body
      - live -> tombstone => DELETE with previous live body
      - tombstone -> live => re-INSERT (no 012 row) *)
let derive_012_entries_from_versions ~(rel : string)
    (rows : (bool * Yojson.Safe.t) list) : code_entry list =
  let rec walk acc = function
    | [] | [ _ ] -> List.rev acc
    | (tomb_cur, env_cur) :: ((tomb_next, _) :: _ as rest) ->
        if tomb_cur then walk acc rest
        else
          let ce_op = if tomb_next then "DELETE" else "UPDATE" in
          let acc' =
            match normalized_code_body_of_version ~rel env_cur with
            | Some ce_body -> { ce_op; ce_body } :: acc
            | None -> acc
          in
          walk acc' rest
  in
  walk [] rows

(** Compare oldest-first `code_history` entries against derived `tree_versions`
    entries for one `(branch_id, rel, name)` key. *)
let compare_key_histories ~(branch_id : string) ~(rel : string) ~(name : string)
    ~(code_history : code_entry list) ~(tree_versions : code_entry list)
    : mismatch option =
  let ch_n = List.length code_history in
  let tv_n = List.length tree_versions in
  if ch_n <> tv_n then
    Some
      {
        mm_branch_id = branch_id;
        mm_rel = rel;
        mm_name = name;
        mm_reason = "count_mismatch";
        mm_code_history_count = ch_n;
        mm_tree_versions_count = tv_n;
        mm_detail =
          Printf.sprintf "code_history has %d rows, tree_versions derived %d"
            ch_n tv_n;
      }
  else
    let rec check i = function
      | [], [] -> None
      | ch :: chs, tv :: tvs ->
          if not (String.equal ch.ce_op tv.ce_op) then
            Some
              {
                mm_branch_id = branch_id;
                mm_rel = rel;
                mm_name = name;
                mm_reason = "op_mismatch";
                mm_code_history_count = ch_n;
                mm_tree_versions_count = tv_n;
                mm_detail =
                  Printf.sprintf "index %d op mismatch: 012=%s tree_versions=%s"
                    i ch.ce_op tv.ce_op;
              }
          else if not (Yojson.Safe.equal ch.ce_body tv.ce_body) then
            Some
              {
                mm_branch_id = branch_id;
                mm_rel = rel;
                mm_name = name;
                mm_reason = "body_mismatch";
                mm_code_history_count = ch_n;
                mm_tree_versions_count = tv_n;
                mm_detail =
                  Printf.sprintf
                    "index %d body mismatch: 012=%s tree_versions=%s" i
                    (Yojson.Safe.to_string ch.ce_body)
                    (Yojson.Safe.to_string tv.ce_body);
              }
          else check (i + 1) (chs, tvs)
      | _ -> None
    in
    check 0 (code_history, tree_versions)

let add_grouped tbl key item =
  let cur = match Hashtbl.find_opt tbl key with Some xs -> xs | None -> [] in
  Hashtbl.replace tbl key (item :: cur)

let verify_code_history_equivalence ?(shadowed_only : bool = false)
    ?(sample_limit : int option) (conn : Store_db.conn)
    : (equivalence_report, string) result =
  try
    let ch_sql =
      "SELECT branch_id::text, rel, name, op, COALESCE(body::text, 'null') "
      ^ "FROM code_history "
      ^ "WHERE rel IN ('function_defs', 'type_defs', 'view_bindings') "
      ^ "ORDER BY branch_id, rel, name, changed_at ASC, id ASC"
    in
    let tv_sql =
      "SELECT branch_id::text, kind, path::text, body::text, "
      ^ "COALESCE(body->>'_tombstone', 'false') "
      ^ "FROM tree_versions "
      ^ "WHERE branch_id IS NOT NULL AND kind IN ('fn', 'type', 'route') "
      ^ "ORDER BY branch_id, path, gen ASC"
    in
    let ch_rows = Store_db.exec conn ch_sql in
    let tv_rows = Store_db.exec conn tv_sql in
    let ch_tbl : (string * string * string, code_entry list) Hashtbl.t =
      Hashtbl.create 64
    in
    let tv_tbl : (string * string * string, (bool * Yojson.Safe.t) list) Hashtbl.t =
      Hashtbl.create 64
    in
    let keys_tbl : (string * string * string, unit) Hashtbl.t =
      Hashtbl.create 64
    in
    let ch_total = ref 0 in
    List.iter
      (function
        | [ bid_c; rel_c; name_c; op_c; body_c ] -> (
            match
              ( Pgx.Value.to_string bid_c,
                Pgx.Value.to_string rel_c,
                Pgx.Value.to_string name_c,
                Pgx.Value.to_string op_c,
                Pgx.Value.to_string body_c )
            with
            | Some bid, Some rel, Some name, Some op, Some body_s ->
                incr ch_total;
                let key = (bid, rel, name) in
                let entry =
                  { ce_op = op; ce_body = canonicalize_json (parse_json_or_string body_s) }
                in
                add_grouped ch_tbl key entry;
                if not shadowed_only then Hashtbl.replace keys_tbl key ()
            | _ -> ())
        | _ -> ())
      ch_rows;
    List.iter
      (function
        | [ bid_c; kind_c; path_c; body_c; tomb_c ] -> (
            match
              ( Pgx.Value.to_string bid_c,
                Pgx.Value.to_string kind_c,
                Pgx.Value.to_string path_c,
                Pgx.Value.to_string body_c,
                Pgx.Value.to_string tomb_c )
            with
            | Some bid, Some kind, Some path, Some body_s, Some tomb_s -> (
                match code_key_of_path ~branch_id:bid ~kind ~path with
                | Some key ->
                    let tomb = String.equal tomb_s "true" in
                    let env = parse_json_or_string body_s in
                    add_grouped tv_tbl key (tomb, env);
                    Hashtbl.replace keys_tbl key ()
                | None -> ())
            | _ -> ())
        | _ -> ())
      tv_rows;
    let all_keys =
      Hashtbl.fold (fun k () acc -> k :: acc) keys_tbl []
      |> List.sort compare
    in
    let keys =
      match sample_limit with
      | None -> all_keys
      | Some n when n >= 0 ->
          let rec take k = function
            | [] -> []
            | x :: xs -> if k <= 0 then [] else x :: take (k - 1) xs
          in
          take n all_keys
      | Some _ -> all_keys
    in
    let tv_entries_total = ref 0 in
    let mismatches =
      List.filter_map
        (fun ((branch_id, rel, name) as key) ->
          let ch_entries =
            match Hashtbl.find_opt ch_tbl key with
            | Some xs -> List.rev xs
            | None -> []
          in
          let tv_raw =
            match Hashtbl.find_opt tv_tbl key with
            | Some xs -> List.rev xs
            | None -> []
          in
          let tv_entries = derive_012_entries_from_versions ~rel tv_raw in
          tv_entries_total := !tv_entries_total + List.length tv_entries;
          compare_key_histories ~branch_id ~rel ~name ~code_history:ch_entries
            ~tree_versions:tv_entries)
        keys
    in
    Ok
      {
        checked_keys = List.length keys;
        code_history_rows = !ch_total;
        tree_versions_entries = !tv_entries_total;
        mismatches;
      }
  with exn -> Error (Printexc.to_string exn)

let mismatch_to_yojson (m : mismatch) : Yojson.Safe.t =
  `Assoc
    [
      ("branch_id", `String m.mm_branch_id);
      ("rel", `String m.mm_rel);
      ("name", `String m.mm_name);
      ("reason", `String m.mm_reason);
      ("code_history_count", `Int m.mm_code_history_count);
      ("tree_versions_count", `Int m.mm_tree_versions_count);
      ("detail", `String m.mm_detail);
    ]

let report_to_yojson (r : equivalence_report) : Yojson.Safe.t =
  `Assoc
    [
      ("checked_keys", `Int r.checked_keys);
      ("code_history_rows", `Int r.code_history_rows);
      ("tree_versions_entries", `Int r.tree_versions_entries);
      ("mismatch_count", `Int (List.length r.mismatches));
      ("mismatches", `List (List.map mismatch_to_yojson r.mismatches));
    ]

let format_report (r : equivalence_report) : string =
  let header =
    Printf.sprintf
      "checked_keys=%d code_history_rows=%d tree_versions_entries=%d mismatches=%d"
      r.checked_keys r.code_history_rows r.tree_versions_entries
      (List.length r.mismatches)
  in
  if r.mismatches = [] then "OK: " ^ header
  else
    let lines =
      List.map
        (fun m ->
          Printf.sprintf "  MISMATCH (%s, %s, %s) [%s]: %s" m.mm_branch_id
            m.mm_rel m.mm_name m.mm_reason m.mm_detail)
        r.mismatches
    in
    String.concat "\n" (("FAIL: " ^ header) :: lines)
