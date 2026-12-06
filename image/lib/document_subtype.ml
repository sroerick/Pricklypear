(** The document family: notes and Borge as typed subtypes of one read model.
    Spec: borge/habitat-book.borg#habitat-book/document-subtypes.

    Unified READING does not require a unified storage format, and shared
    s-expression syntax does not make notes and .borg interchangeable.
    [t] is a true tagged union:
      - [Note of note_doc] can NEVER carry Borge authority metadata.
      - [Borge of borge_doc] ALWAYS carries claim, spec_version, project,
        status, provenance, section_ids, implements, verify, and convention.

    Both subtypes project through [view] (id, revision, subtype, title,
    prose, source, capabilities, nested children, and Borge status +
    Git provenance when present) while their write surfaces stay disjoint:

      - [save_note] applies only to [Note]. A [Borge] value is refused
        before any write (zero note rows, claims, projection versions,
        git writes, or card pin moves).
      - [refuse_non_note_path] / [refuse_note_write_on_body] enforce the
        same boundary at the runtime tree/CRUD/notes write seam for
        [data.book.*], [spec.*], [spec_origin.*], [spec_work.*],
        [borge.*], [*.borg], and Borge kinds.
      - [edit_borge] implements the v2 Borge edit protocol order: check
        [expected_claim] AND [expected_spec_version] first (obituary-style
        refusal before parsing), then validate the full revised [.borg]
        text via the [~parse] callback ([borge_cli_parse] invokes the
        real [borge] binary — never a second parser), bump [spec_version]
        by +1 on acceptance, and move zero card pins. *)

type subtype = Note_subtype | Borge_subtype

let subtype_name = function
  | Note_subtype -> "NoteDocument"
  | Borge_subtype -> "BorgeDocument"

(** Git provenance: a Borge document always says where it came from. *)
type provenance = { path : string; commit : string }

(** A Borge requirement reference names claim + section (+ optional explicit
    spec_version for execution), never a copied todo card. *)
type requirement_ref = {
  claim : string;
  section : string;
  spec_version : int option;
}

(** Outline node owned by a NoteDocument. *)
type outline_node = {
  node_id : string;
  heading : string;
  body : string;
  todo : string;
  kids : outline_node list;
}

(** Shared document-family read fields (habitat-book.borg:219-223). *)
type common = {
  id : string;
  revision : int;
  title : string;
  prose : string;
  source : string;
  capabilities : string list;
}

(** NoteDocument subtype (habitat-book.borg:225-226): slug, garden, outline
    nodes, note children, and note-owned write semantics. Cannot carry
    Borge authority metadata. *)
type note_doc = {
  common : common;
  slug : string;
  garden : string;
  outline : outline_node list;
  children : note_doc list;
}

(** BorgeDocument subtype (habitat-book.borg:228-231): always carries claim,
    spec_version, project, status, Git provenance, section identities,
    implements/verify blocks, convention, optional Borge AST + raw text,
    and nested Borge children. *)
type borge_doc = {
  common : common;
  claim : string;
  spec_version : int;
  project : string;
  status : string;
  provenance : provenance;
  section_ids : string list;
  implements : string list;
  verify : string list;
  convention : string option;
  borge_ast : Yojson.Safe.t option;
  raw_borge : string option;
  children : borge_doc list;
}

(** The tagged union: invalid Note+Borge hybrids are unrepresentable. *)
type t =
  | Note of note_doc
  | Borge of borge_doc

let default_note_capabilities =
  [ "read"; "navigate"; "outline-compose"; "render-provenance"; "write-note" ]

let default_borge_capabilities =
  [ "read"; "navigate"; "outline-compose"; "render-provenance" ]

let subtype_of = function
  | Note _ -> Note_subtype
  | Borge _ -> Borge_subtype

let common_of = function
  | Note n -> n.common
  | Borge b -> b.common

(** The shared read model: one recursive title/prose/children projection for
    both subtypes, preserving capabilities, Borge status, and Git provenance
    at every nesting level. *)
type view = {
  id : string;
  revision : int;
  subtype : subtype;
  title : string;
  prose : string;
  source : string;
  capabilities : string list;
  children : view list;
  status : string option;
  provenance : provenance option;
}

let rec view_note (n : note_doc) : view =
  {
    id = n.common.id;
    revision = n.common.revision;
    subtype = Note_subtype;
    title = n.common.title;
    prose = n.common.prose;
    source = n.common.source;
    capabilities = n.common.capabilities;
    children = List.map view_note n.children;
    status = None;
    provenance = None;
  }

let rec view_borge (b : borge_doc) : view =
  {
    id = b.common.id;
    revision = b.common.revision;
    subtype = Borge_subtype;
    title = b.common.title;
    prose = b.common.prose;
    source = b.common.source;
    capabilities = b.common.capabilities;
    children = List.map view_borge b.children;
    status = Some b.status;
    provenance = Some b.provenance;
  }

let view : t -> view = function
  | Note n -> view_note n
  | Borge b -> view_borge b

let provenance_to_json (p : provenance) : Yojson.Safe.t =
  `Assoc [ ("path", `String p.path); ("commit", `String p.commit) ]

let rec view_to_json (v : view) : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String v.id);
      ("revision", `Int v.revision);
      ("subtype", `String (subtype_name v.subtype));
      ("title", `String v.title);
      ("prose", `String v.prose);
      ("source", `String v.source);
      ("capabilities", `List (List.map (fun c -> `String c) v.capabilities));
      ( "status",
        match v.status with Some s -> `String s | None -> `Null );
      ( "provenance",
        match v.provenance with
        | Some p -> provenance_to_json p
        | None -> `Null );
      ("children", `List (List.map view_to_json v.children));
    ]

(* ---- path & kind classification (runtime refusal boundary) ---- *)

let has_prefix_or_eq ~prefix s =
  String.equal s prefix || String.starts_with ~prefix:(prefix ^ ".") s

let is_borge_path (raw : string) : bool =
  let p = String.trim raw |> String.lowercase_ascii in
  p <> ""
  && (has_prefix_or_eq ~prefix:"data.book" p
     || has_prefix_or_eq ~prefix:"spec" p
     || has_prefix_or_eq ~prefix:"spec_work" p
     || has_prefix_or_eq ~prefix:"spec_origin" p
     || has_prefix_or_eq ~prefix:"borge" p
     || String.ends_with ~suffix:".borg" p)

let is_borge_slug (raw : string) : bool =
  let s = String.trim raw |> String.lowercase_ascii in
  s <> ""
  && (has_prefix_or_eq ~prefix:"data.book" s
     || String.starts_with ~prefix:"spec." s
     || String.starts_with ~prefix:"spec_work." s
     || String.starts_with ~prefix:"spec_origin." s
     || String.starts_with ~prefix:"borge." s
     || String.ends_with ~suffix:".borg" s)

let is_note_path (raw : string) : bool =
  let p = String.trim raw |> String.lowercase_ascii in
  p <> "" && has_prefix_or_eq ~prefix:"data.note" p

let classify_path (path : string) : subtype option =
  if is_borge_path path then Some Borge_subtype
  else if is_note_path path then Some Note_subtype
  else None

let is_borge_kind (raw : string) : bool =
  match String.trim raw |> String.lowercase_ascii with
  | "borge" | "borgedocument" | "borge-document" | "borge_document"
  | "book" | "book-chapter" | "book-section" | "spec_work" | "spec-work" ->
      true
  | _ -> false

(** Runtime refusal check for the generic notes save path.
    Refuses any target whose tree path belongs to Borge, [data.book.*],
    [spec.*], [spec_origin.*], [spec_work.*], or [*.borg]; or whose slug/folder
    uses a dotted Borge prefix ([data.book.*], [spec.*], [spec_origin.*],
    [spec_work.*], [borge.*]), exact "data.book", or [*.borg]; or whose kind
    is a Borge kind. Plain personal slugs or garden folders like "borge" or
    "spec" are allowed. *)
let refuse_non_note_path ?(slug = "") ?(folder = "") ?(kind = "") (path : string) :
    (unit, string) result =
  if is_borge_path path then
    Error
      (Printf.sprintf
         "refused: generic notes save path cannot write BorgeDocument target %S"
         path)
  else if is_borge_slug slug then
    Error
      (Printf.sprintf
         "refused: generic notes save path cannot write BorgeDocument slug %S"
         slug)
  else if is_borge_slug folder then
    Error
      (Printf.sprintf
         "refused: generic notes save path cannot write BorgeDocument folder %S"
         folder)
  else if is_borge_kind kind then
    Error
      (Printf.sprintf
         "refused: generic notes save path cannot write BorgeDocument kind %S"
         kind)
  else Ok ()

let assoc_string kvs key =
  match List.assoc_opt key kvs with
  | Some (`String s) -> Some s
  | _ -> None

let assoc_int kvs key =
  match List.assoc_opt key kvs with
  | Some (`Int n) -> Some n
  | Some (`String s) -> int_of_string_opt (String.trim s)
  | _ -> None

let assoc_string_list kvs key =
  match List.assoc_opt key kvs with
  | Some (`List xs) ->
      List.filter_map
        (function `String s -> Some s | _ -> None)
        xs
  | _ -> []

(** Runtime guard for OCaml note/tree write boundaries ([Tree_store.upsert_hier],
    [Crud.tree_upsert_outcome], [Crud.create]/[Crud.update] on type "note").
    Refuses before any DB write when a note write targets a Borge/book/spec
    path, slug, kind, or payload carrying Borge authority markers. *)
let refuse_note_write_on_body ~(path : string) ~(kind : string)
    ~(type_name : string) ~(body_json : string) : (unit, string) result =
  let is_note_writer =
    let k = String.lowercase_ascii (String.trim kind) in
    let t = String.lowercase_ascii (String.trim type_name) in
    (* Tree_store.is_hier_kind restricts kind to folder|note|heading, so book
       loaders and book/precompute1 legitimately write data.book.* rows with
       kind="note" and an explicit non-note type_name (e.g. "book-chapter",
       "book-loader-canary"). Only treat the write as a generic note write when
       type_name is "note" or when kind="note" with an empty type_name. *)
    t = "note" || (k = "note" && t = "")
  in
  if not is_note_writer then Ok ()
  else
    let body_kvs =
      try
        match Yojson.Safe.from_string body_json with
        | `Assoc kvs -> kvs
        | _ -> []
      with Yojson.Json_error _ -> []
    in
    let slug = Option.value (assoc_string body_kvs "slug") ~default:"" in
    let folder = Option.value (assoc_string body_kvs "folder") ~default:"" in
    let body_kind = Option.value (assoc_string body_kvs "kind") ~default:"" in
    let body_subtype =
      Option.value (assoc_string body_kvs "subtype") ~default:""
    in
    match refuse_non_note_path ~slug ~folder ~kind:body_kind path with
    | Error _ as err -> err
    | Ok () ->
        if is_borge_kind body_subtype then
          Error
            (Printf.sprintf
               "refused: generic notes save path cannot write subtype %S"
               body_subtype)
        else if
          Option.is_some (assoc_string body_kvs "claim")
          && Option.is_some (assoc_int body_kvs "spec_version")
        then
          Error
            "refused: generic notes save path cannot write payload with Borge claim/spec_version"
        else Ok ()

(* ---- JSON row decoding into the tagged union (shared read projection) ---- *)

let rec outline_node_of_json (j : Yojson.Safe.t) : outline_node option =
  match j with
  | `List [ `String node_id; `String heading; `String body; `String todo; `List kids ] ->
      Some
        {
          node_id;
          heading;
          body;
          todo;
          kids = List.filter_map outline_node_of_json kids;
        }
  | `Assoc kvs ->
      let node_id = Option.value (assoc_string kvs "id") ~default:"" in
      let heading = Option.value (assoc_string kvs "title") ~default:"" in
      let body = Option.value (assoc_string kvs "body") ~default:"" in
      let todo = Option.value (assoc_string kvs "todo") ~default:"" in
      let kids =
        match List.assoc_opt "kids" kvs with
        | Some (`List xs) -> List.filter_map outline_node_of_json xs
        | _ -> []
      in
      Some { node_id; heading; body; todo; kids }
  | _ -> None

let unwrap_row_body (j : Yojson.Safe.t) : string * string * (string * Yojson.Safe.t) list =
  match j with
  | `Assoc kvs -> (
      let outer_path = Option.value (assoc_string kvs "path") ~default:"" in
      let outer_kind = Option.value (assoc_string kvs "kind") ~default:"" in
      match List.assoc_opt "body" kvs with
      | Some (`Assoc body_kvs) -> (outer_path, outer_kind, body_kvs)
      | Some (`String s) -> (
          try
            match Yojson.Safe.from_string s with
            | `Assoc body_kvs -> (outer_path, outer_kind, body_kvs)
            | _ -> (outer_path, outer_kind, kvs)
          with Yojson.Json_error _ -> (outer_path, outer_kind, kvs))
      | _ -> (outer_path, outer_kind, kvs))
  | _ -> ("", "", [])

let provenance_of_kvs (kvs : (string * Yojson.Safe.t) list) ~(fallback_path : string) :
    provenance =
  match List.assoc_opt "provenance" kvs with
  | Some (`Assoc pkvs) ->
      {
        path = Option.value (assoc_string pkvs "path") ~default:fallback_path;
        commit = Option.value (assoc_string pkvs "commit") ~default:"";
      }
  | _ ->
      {
        path = Option.value (assoc_string kvs "source") ~default:fallback_path;
        commit = Option.value (assoc_string kvs "commit") ~default:"";
      }

let rec borge_doc_of_json ?(path = "") (j : Yojson.Safe.t) :
    (borge_doc, string) result =
  let outer_path, _, kvs = unwrap_row_body j in
  let eff_path = if path <> "" then path else outer_path in
  let id =
    Option.value (assoc_string kvs "id")
      ~default:(if eff_path <> "" then eff_path else "borge")
  in
  let revision = Option.value (assoc_int kvs "revision") ~default:0 in
  let title = Option.value (assoc_string kvs "title") ~default:"" in
  let prose =
    match assoc_string kvs "prose" with
    | Some p -> p
    | None -> Option.value (assoc_string kvs "doc") ~default:""
  in
  let source =
    Option.value (assoc_string kvs "source") ~default:eff_path
  in
  let capabilities =
    match assoc_string_list kvs "capabilities" with
    | [] -> default_borge_capabilities
    | cs -> cs
  in
  let claim =
    Option.value (assoc_string kvs "claim")
      ~default:(if eff_path <> "" then eff_path else id)
  in
  let spec_version = Option.value (assoc_int kvs "spec_version") ~default:1 in
  let project =
    Option.value (assoc_string kvs "project")
      ~default:(Option.value (assoc_string kvs "chapter") ~default:"")
  in
  let status = Option.value (assoc_string kvs "status") ~default:"unknown" in
  let provenance = provenance_of_kvs kvs ~fallback_path:source in
  let section_ids = assoc_string_list kvs "section_ids" in
  let implements = assoc_string_list kvs "implements" in
  let verify = assoc_string_list kvs "verify" in
  let convention = assoc_string kvs "convention" in
  let raw_borge = assoc_string kvs "raw" in
  let borge_ast = List.assoc_opt "borge_ast" kvs in
  let raw_children =
    match List.assoc_opt "children" kvs with
    | Some (`List xs) -> xs
    | _ -> []
  in
  let rec decode_kids acc = function
    | [] -> Ok (List.rev acc)
    | x :: rest -> (
        match borge_doc_of_json x with
        | Ok child -> decode_kids (child :: acc) rest
        | Error _ as err -> err)
  in
  match decode_kids [] raw_children with
  | Error _ as err -> err
  | Ok children ->
      Ok
        {
          common = { id; revision; title; prose; source; capabilities };
          claim;
          spec_version;
          project;
          status;
          provenance;
          section_ids;
          implements;
          verify;
          convention;
          borge_ast;
          raw_borge;
          children;
        }

let rec note_doc_of_json ?(path = "") (j : Yojson.Safe.t) :
    (note_doc, string) result =
  let outer_path, _, kvs = unwrap_row_body j in
  let eff_path = if path <> "" then path else outer_path in
  let slug = Option.value (assoc_string kvs "slug") ~default:"" in
  let id =
    match assoc_string kvs "id" with
    | Some s -> s
    | None -> (
        match assoc_string kvs "uuid" with
        | Some u -> u
        | None -> if slug <> "" then slug else eff_path)
  in
  let revision = Option.value (assoc_int kvs "revision") ~default:0 in
  let title = Option.value (assoc_string kvs "title") ~default:slug in
  let prose = Option.value (assoc_string kvs "prose") ~default:"" in
  let garden = Option.value (assoc_string kvs "garden") ~default:"" in
  let source =
    match assoc_string kvs "source" with
    | Some s -> s
    | None -> if eff_path <> "" then eff_path else slug
  in
  let capabilities =
    match assoc_string_list kvs "capabilities" with
    | [] -> default_note_capabilities
    | cs -> cs
  in
  let outline =
    match List.assoc_opt "outline" kvs with
    | Some (`List xs) -> List.filter_map outline_node_of_json xs
    | Some (`Assoc _ as o) -> (
        match outline_node_of_json o with Some n -> [ n ] | None -> [])
    | _ -> []
  in
  let raw_children =
    match List.assoc_opt "children" kvs with
    | Some (`List xs) -> xs
    | _ -> []
  in
  let rec decode_kids acc = function
    | [] -> Ok (List.rev acc)
    | x :: rest -> (
        match note_doc_of_json x with
        | Ok child -> decode_kids (child :: acc) rest
        | Error _ as err -> err)
  in
  match decode_kids [] raw_children with
  | Error _ as err -> err
  | Ok children ->
      Ok
        {
          common = { id; revision; title; prose; source; capabilities };
          slug;
          garden;
          outline;
          children;
        }

(** Decode a JSON tree/note/book row into the typed [t] union. *)
let document_of_row_json ?(path = "") ?(kind = "") (j : Yojson.Safe.t) :
    (t, string) result =
  let outer_path, outer_kind, kvs = unwrap_row_body j in
  let eff_path = if path <> "" then path else outer_path in
  let eff_kind =
    if kind <> "" then kind
    else
      match assoc_string kvs "subtype" with
      | Some s -> s
      | None -> (
          match assoc_string kvs "kind" with
          | Some k -> k
          | None -> outer_kind)
  in
  let has_borge_markers =
    is_borge_path eff_path || is_borge_kind eff_kind
    || Option.is_some (assoc_string kvs "claim")
    || Option.is_some (assoc_int kvs "spec_version")
    || Option.is_some (List.assoc_opt "provenance" kvs)
  in
  if has_borge_markers then
    Result.map (fun b -> Borge b) (borge_doc_of_json ~path:eff_path j)
  else
    Result.map (fun n -> Note n) (note_doc_of_json ~path:eff_path j)

(** Project any JSON row string (NoteDocument or BorgeDocument) through the
    single shared [view] read model. *)
let project_row_json ?(path = "") ?(kind = "") (raw_json : string) :
    (view, string) result =
  try
    let j = Yojson.Safe.from_string raw_json in
    Result.map view (document_of_row_json ~path ~kind j)
  with Yojson.Json_error msg -> Error ("invalid row json: " ^ msg)

(* ---- write accounting & protocol ---- *)

(** Write accounting. Every refusal must leave every field at zero. *)
type effects = {
  note_rows : int;
  claims : int;
  projection_versions : int;
  git_writes : int;
  card_pins : int;
}

let no_effects =
  { note_rows = 0; claims = 0; projection_versions = 0; git_writes = 0; card_pins = 0 }

let effects_are_zero e =
  e.note_rows = 0 && e.claims = 0 && e.projection_versions = 0 && e.git_writes = 0
  && e.card_pins = 0

type write_error =
  | Wrong_subtype of subtype
  | Claim_mismatch of { expected : string; actual : string }
  | Stale_revision of { expected : int; actual : int }
  | Stale_version of { expected : int; actual : int }
  | Parse_failed of string

let error_text = function
  | Wrong_subtype Borge_subtype -> "BorgeDocument is not writable via notes save path"
  | Wrong_subtype Note_subtype -> "NoteDocument is not writable via Borge edit path"
  | Claim_mismatch { expected; actual } ->
      Printf.sprintf "claim mismatch: expected %S, document is %S" expected actual
  | Stale_revision { expected; actual } ->
      Printf.sprintf "stale note revision: expected %d, document is %d" expected actual
  | Stale_version { expected; actual } ->
      Printf.sprintf "stale spec_version: expected %d, document is %d" expected actual
  | Parse_failed msg -> "borge parse failed: " ^ msg

(** Generic notes save path: [Note] only, never [Borge].
    Subtype check comes first; stale [expected_revision] is also refused
    with zero effects. *)
let save_note ~expected_revision (t : t) :
    (t * effects, write_error * effects) result =
  match t with
  | Borge _ -> Error (Wrong_subtype Borge_subtype, no_effects)
  | Note n ->
      if n.common.revision <> expected_revision then
        Error
          ( Stale_revision { expected = expected_revision; actual = n.common.revision },
            no_effects )
      else
        let updated =
          Note { n with common = { n.common with revision = n.common.revision + 1 } }
        in
        Ok (updated, { no_effects with note_rows = 1 })

let read_all_channel ic =
  let buf = Buffer.create 256 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    let n = input ic chunk 0 (Bytes.length chunk) in
    if n > 0 then begin
      Buffer.add_subbytes buf chunk 0 n;
      loop ()
    end
  in
  loop ();
  Buffer.contents buf

(** Real Borge parser callback: invokes [borge parse --json <tmpfile>] via
    [Unix.open_process_args_full] (no shell interpolation, never a second
    parser). Rejects non-zero exits, [valid = false], and empty/non-borge
    files without a project or section. *)
let borge_cli_parse ?borge_bin (revised_text : string) :
    (Yojson.Safe.t, string) result =
  let bin =
    match borge_bin with
    | Some b when String.trim b <> "" -> b
    | _ -> (
        match Sys.getenv_opt "PP_BORGE_BIN" with
        | Some b when String.trim b <> "" -> b
        | _ -> "borge")
  in
  let tmp = Filename.temp_file "pp_borge_validate_" ".borg" in
  Fun.protect
    ~finally:(fun () ->
      try Sys.remove tmp with Sys_error _ -> ())
    (fun () ->
      let oc = open_out_bin tmp in
      Fun.protect
        ~finally:(fun () -> close_out_noerr oc)
        (fun () -> output_string oc revised_text);
      let env = Unix.environment () in
      let argv = [| bin; "parse"; "--json"; tmp |] in
      let ic_out, oc_in, ic_err = Unix.open_process_args_full bin argv env in
      close_out_noerr oc_in;
      let stdout_s = read_all_channel ic_out in
      let stderr_s = read_all_channel ic_err in
      let status = Unix.close_process_full (ic_out, oc_in, ic_err) in
      match status with
      | Unix.WEXITED 0 -> (
          try
            let json = Yojson.Safe.from_string (String.trim stdout_s) in
            match json with
            | `Assoc kvs ->
                let valid =
                  match List.assoc_opt "valid" kvs with
                  | Some (`Bool b) -> b
                  | _ -> false
                in
                let has_project =
                  match List.assoc_opt "project" kvs with
                  | Some (`String s) -> String.trim s <> ""
                  | _ -> false
                in
                let sections = Option.value (assoc_int kvs "sections") ~default:0 in
                if not valid then
                  let msg =
                    Option.value (assoc_string kvs "message")
                      ~default:"borge reported valid=false"
                  in
                  Error msg
                else if (not has_project) && sections <= 0 then
                  Error "borge document declares no project or section"
                else Ok json
            | _ -> Error "unexpected borge parse JSON shape"
          with Yojson.Json_error msg ->
            Error ("failed to decode borge parse output: " ^ msg))
      | Unix.WEXITED code ->
          let detail =
            let s = String.trim stderr_s in
            if s <> "" then s
            else
              let o = String.trim stdout_s in
              if o <> "" then o
              else Printf.sprintf "borge parse exited with code %d" code
          in
          Error detail
      | Unix.WSIGNALED sig_n ->
          Error (Printf.sprintf "borge parse killed by signal %d" sig_n)
      | Unix.WSTOPPED sig_n ->
          Error (Printf.sprintf "borge parse stopped by signal %d" sig_n))

(** The v2 Borge edit protocol (habitat-book.borg:252-264).
    Checks [expected_claim] AND [expected_spec_version] BEFORE calling
    [parse revised_text]. On parse failure writes nothing anywhere and moves
    zero card pins. On acceptance bumps [spec_version] (+1), stores the
    parsed Borge AST + revised text, writes one claim + one projection
    version + one Git write, and moves zero card pins. *)
let edit_borge ~expected_claim ~expected_spec_version ~revised_text
    ~(parse : string -> (Yojson.Safe.t, string) result) (t : t) :
    (t * effects, write_error * effects) result =
  match t with
  | Note _ -> Error (Wrong_subtype Note_subtype, no_effects)
  | Borge b ->
      if not (String.equal b.claim expected_claim) then
        Error
          ( Claim_mismatch { expected = expected_claim; actual = b.claim },
            no_effects )
      else if b.spec_version <> expected_spec_version then
        Error
          ( Stale_version { expected = expected_spec_version; actual = b.spec_version },
            no_effects )
      else (
        match parse revised_text with
        | Error msg -> Error (Parse_failed msg, no_effects)
        | Ok ast_json ->
            let updated =
              Borge
                {
                  b with
                  spec_version = b.spec_version + 1;
                  borge_ast = Some ast_json;
                  raw_borge = Some revised_text;
                }
            in
            Ok
              ( updated,
                {
                  no_effects with
                  claims = 1;
                  projection_versions = 1;
                  git_writes = 1;
                  card_pins = 0;
                } ))
