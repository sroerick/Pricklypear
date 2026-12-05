(** Pricklypear Image — Habitat workflow gen-drift & temporal-log algebra
    (borge/habitat-workflow.borg#habitat-workflow/gen-drift,
     borge/habitat-workflow.borg#habitat-workflow/temporal-log).

    Gen-drift compares the (branch, path, gen) of a spec/<pkg> section against
    the bindings it owns, using tree-time's append-only [tree_versions] as the
    record layer (no special tables):

      - Direction A (unreviewed-code): [binding_gen > section_gen] — code moved
        after the spec section last acknowledged it.
      - Direction B (unimplemented-intent): [section_gen > every owned-binding
        gen] (or no owned binding built yet) — spec intent is newer than code.
      - Synced: neither direction fires.

    Temporal-log separates declarative chapter prose from in-place temporal
    annotations: child nodes named [log-*] / [log/] (or kind/todo ["log"]) are
    omitted from declarative book rendering and excluded from spec-health
    binding counts/coverage, while the temporal log rendering projects them in
    ascending gen order. *)

open Pricklypear_lisp.Ast

(* ---- Gen-drift pure algebra -------------------------------------------- *)

type binding_gen = {
  b_name : string;
  b_gen : int64 option;
}

type section_ref = {
  s_id : string;
  s_title : string;
  s_gen : int64;
  s_bindings : binding_gen list;
}

type drift_direction =
  | Unreviewed_code of (string * int64) list
      (** Bindings newer than the section: [(binding_name, binding_gen - section_gen)]. *)
  | Unimplemented_intent of int64
      (** Spec section newer than every owned binding: [section_gen - max_binding_gen]. *)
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

(** Classify one spec section against the gens of the bindings it owns. *)
let classify_section (sec : section_ref) : section_drift =
  let ahead =
    List.filter_map
      (fun b ->
        match b.b_gen with
        | Some bg when Int64.compare bg sec.s_gen > 0 ->
            Some (b.b_name, Int64.sub bg sec.s_gen)
        | _ -> None)
      sec.s_bindings
  in
  let dir =
    if ahead <> [] then Unreviewed_code ahead
    else if sec.s_bindings <> [] then
      let all_older =
        List.for_all
          (fun b ->
            match b.b_gen with
            | None -> true
            | Some bg -> Int64.compare sec.s_gen bg > 0)
          sec.s_bindings
      in
      if all_older && Int64.compare sec.s_gen 0L > 0 then
        let max_bg =
          List.fold_left
            (fun acc b ->
              match b.b_gen with
              | Some bg when Int64.compare bg acc > 0 -> bg
              | _ -> acc)
            0L sec.s_bindings
        in
        Unimplemented_intent (Int64.sub sec.s_gen max_bg)
      else Synced
    else Synced
  in
  { sd_id = sec.s_id; sd_title = sec.s_title; sd_gen = sec.s_gen; sd_direction = dir }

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
    binding's gen exceeds its owning spec section's gen, emit a ["warn"]
    notice on the eval envelope (out of band; define's return value never
    changes). *)
let staleness_notice ~(binding : string) ~(binding_gen : int64)
    ~(section_title : string) ~(section_gen : int64) :
    Pricklypear_lisp.Effect.define_notice option =
  if Int64.compare binding_gen section_gen > 0 then
    let delta = Int64.sub binding_gen section_gen in
    Some
      {
        Pricklypear_lisp.Effect.kind = "warn";
        name = binding;
        effects = None;
        text =
          Printf.sprintf
            "spec drift (unreviewed-code): %s (gen %Ld) is %Ld gen(s) newer \
             than spec section %S (gen %Ld)"
            binding binding_gen delta section_title section_gen;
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

(** Declarative chapter projection: recursively omit all [log/] children. *)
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

(** Flatten outline titles + bodies EXCLUDING [log/] children so spec-health
    binding counts and coverage never include temporal log annotations. *)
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

(* ---- DB-backed tree_versions joins (zero new tables) ------------------- *)

(** Latest non-tombstone gen of function binding [name] on [branch_id]'s
    visible branch chain (closest branch wins via [Store.branch_chain]). *)
let binding_head_gen (store : Store.t) ~(branch_id : string) (name : string) :
    int64 option =
  match Store.conn_of store with
  | None -> None
  | Some conn -> (
      try
        let chain = Store.branch_chain store ~branch_id in
        let rec find_in_chain = function
          | [] -> None
          | bid :: rest ->
              let sql =
                "SELECT gen::text, (body->>'_tombstone') " ^
                "FROM tree_versions " ^
                "WHERE branch_id = $1::uuid AND kind = 'fn' " ^
                "  AND tree_dec_label((string_to_array(path::text,'.'))[4]) = $2 " ^
                "ORDER BY gen DESC LIMIT 1"
              in
              let rows =
                Store_db.exec conn
                  ~params:
                    [ Pgx.Value.of_string bid; Pgx.Value.of_string name ]
                  sql
              in
              (match rows with
               | [ [ gen_c; tomb_c ] ] -> (
                   match Pgx.Value.to_string tomb_c with
                   | Some _ -> find_in_chain rest
                   | None -> (
                       match Pgx.Value.to_int64 gen_c with
                       | Some g -> Some g
                       | None -> find_in_chain rest))
               | _ -> find_in_chain rest)
        in
        find_in_chain chain
      with exn ->
        Printf.eprintf "[habitat_drift] binding_head_gen %s: %s\n%!" name
          (Printexc.to_string exn);
        None)

(** Collect non-log spec sections and their gens for [spec/<pkg>] from
    [tree_nodes] + [tree_versions]. Log children ([log-*], [log/], kind [log])
    are excluded per temporal-log. *)
let spec_sections_from_store (store : Store.t) ~(pkg : string) :
    section_ref list =
  let branch_id = Store.current_branch_id store in
  match Store.conn_of store with
  | None -> []
  | Some conn -> (
      try
        let slug = "spec/" ^ pkg in
        let root_rows =
          Store_db.exec conn
            ~params:[ Pgx.Value.of_string slug ]
            "SELECT path::text FROM tree_nodes \
             WHERE kind = 'note' AND payload->'body'->>'slug' = $1 \
             LIMIT 1"
        in
        match root_rows with
        | [] -> []
        | [ root_path_c ] :: _ -> (
            match Pgx.Value.to_string root_path_c with
            | None -> []
            | Some root_path ->
                let sec_sql =
                  "SELECT n.path::text, " ^
                  "  COALESCE(n.payload->'body'->>'id', ''), " ^
                  "  COALESCE(n.payload->'body'->>'title', ''), " ^
                  "  COALESCE(n.payload->'body'->>'body', ''), " ^
                  "  COALESCE(n.payload->'body'->>'todo', ''), " ^
                  "  COALESCE((SELECT MAX(v.gen) FROM tree_versions v " ^
                  "            WHERE v.path = n.path), 0)::text " ^
                  "FROM tree_nodes n " ^
                  "WHERE n.path <@ $1::ltree AND n.path <> $1::ltree " ^
                  "ORDER BY n.path"
                in
                let rows =
                  Store_db.exec conn
                    ~params:[ Pgx.Value.of_string root_path ]
                    sec_sql
                in
                List.filter_map
                  (fun row ->
                    match row with
                    | [ _path_c; id_c; title_c; body_c; todo_c; gen_c ] ->
                        let id =
                          Option.value (Pgx.Value.to_string id_c) ~default:""
                        in
                        let title =
                          Option.value (Pgx.Value.to_string title_c) ~default:""
                        in
                        let body =
                          Option.value (Pgx.Value.to_string body_c) ~default:""
                        in
                        let todo =
                          Option.value (Pgx.Value.to_string todo_c) ~default:""
                        in
                        let s_gen =
                          Option.value (Pgx.Value.to_int64 gen_c) ~default:0L
                        in
                        if is_log_node ~id ~title ~kind:todo then None
                        else
                          let toks = tokens_from_text (title ^ " " ^ body) in
                          let s_bindings =
                            List.map
                              (fun b_name ->
                                {
                                  b_name;
                                  b_gen = binding_head_gen store ~branch_id b_name;
                                })
                              toks
                          in
                          Some { s_id = id; s_title = title; s_gen; s_bindings }
                    | _ -> None)
                  rows)
        | _ -> []
      with exn ->
        Printf.eprintf "[habitat_drift] spec_sections_from_store %s: %s\n%!"
          pkg (Printexc.to_string exn);
        [])

let pkg_drift_from_store (store : Store.t) ~(pkg : string) : pkg_drift =
  let secs = spec_sections_from_store store ~pkg in
  classify_package ~pkg secs

(** Bumpers Direction-A hook for interactive [define]: check if [name]
    (form ["pkg/fn"]) is owned by a [spec/<pkg>] section whose gen is older
    than the binding's gen. Best-effort and zero-cost when DB is absent or
    [name] is unscoped. *)
let check_define_staleness (store : Store.t) ~(name : string) :
    Pricklypear_lisp.Effect.define_notice option =
  match (Store.conn_of store, String.index_opt name '/') with
  | None, _ | _, None -> None
  | Some _, Some slash when slash = 0 -> None
  | Some _, Some slash -> (
      try
        let pkg = String.sub name 0 slash in
        let branch_id = Store.current_branch_id store in
        match binding_head_gen store ~branch_id name with
        | None -> None
        | Some b_gen ->
            let secs = spec_sections_from_store store ~pkg in
            let rec find_owner = function
              | [] -> None
              | sec :: rest ->
                  let owns =
                    List.exists
                      (fun b -> String.equal b.b_name name)
                      sec.s_bindings
                  in
                  if owns then
                    match
                      staleness_notice ~binding:name ~binding_gen:b_gen
                        ~section_title:sec.s_title ~section_gen:sec.s_gen
                    with
                    | Some _ as hit -> hit
                    | None -> find_owner rest
                  else find_owner rest
            in
            find_owner secs
      with _ -> None)

(* ---- Lisp value representation for (spec/drift pkg) -------------------- *)

let drift_to_lisp_value (d : pkg_drift) : value =
  let unreviewed_items =
    List.filter_map
      (fun sd ->
        match sd.sd_direction with
        | Unreviewed_code bindings ->
            let bs =
              List.map
                (fun (bname, delta) -> VList [ VStr bname; VInt delta ])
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
        | Unimplemented_intent delta ->
            Some (VList [ VStr sd.sd_title; VInt sd.sd_gen; VInt delta ])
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
