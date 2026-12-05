(** The document family: notes and Borge as typed subtypes of one read model.
    Spec: borge/habitat-book.borg#habitat-book/document-subtypes.

    Unified READING does not require a unified storage format. Both subtypes
    share [view] (title / prose / children, plus Borge status and provenance
    so the shared reader drops nothing), while their write surfaces stay
    disjoint:

      - [save_note] is the generic notes save path. It applies only to a
        NoteDocument; a BorgeDocument handed to it is refused before any
        write, creating no claim and no projection version.
      - [edit_borge] is the (v2) Borge edit path. A document that fails the
        Borge parse writes nothing anywhere (no new claim version, no card
        pin movement); a stale expected spec_version is refused the same way.

    Every write returns its [effects] accounting, so a refusal is provably
    empty at the call site. This module is NOT a second Borge parser: the
    parse is a callback borge supplies, per ONE PARSER, TWO PROJECTIONS. *)

type kind = Note | Borge

let kind_name = function Note -> "NoteDocument" | Borge -> "BorgeDocument"

(** Git provenance: a Borge document always says where it came from. *)
type provenance = { path : string; commit : string }

type t = {
  id : string;  (** document identity *)
  revision : int;  (** storage revision of the note row / card *)
  title : string;
  prose : string;
  children : t list;
  source : string;  (** source-reference: garden/slug, or the .borg path *)
  kind : kind;
  borge : borge_meta option;  (** present iff kind = Borge *)
}

and borge_meta = {
  claim : string;
  spec_version : int;
  project : string;
  status : string;
  provenance : provenance;
}

(** The shared read model: one title/prose/children tree for both subtypes. *)
type view = {
  title : string;
  prose : string;
  children : view list;
  status : string option;
  provenance : provenance option;
}

let rec view (t : t) : view =
  {
    title = t.title;
    prose = t.prose;
    children = List.map view t.children;
    status = (match t.borge with Some b -> Some b.status | None -> None);
    provenance = (match t.borge with Some b -> Some b.provenance | None -> None);
  }

(** Write accounting. A refusal must leave every field at zero. *)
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
  | Wrong_subtype of kind  (** the generic notes path was handed a BorgeDocument *)
  | Missing_borge_meta  (** a BorgeDocument without claim/spec_version *)
  | Parse_failed of string
  | Stale_version of { expected : int; actual : int }

let error_text = function
  | Wrong_subtype k -> kind_name k ^ " is not a NoteDocument"
  | Missing_borge_meta -> "BorgeDocument without claim/spec_version"
  | Parse_failed msg -> "borge parse failed: " ^ msg
  | Stale_version { expected; actual } ->
      Printf.sprintf "stale spec_version: expected %d, document is %d" expected actual

(** The generic notes save path: NoteDocument only, never a BorgeDocument.
    The subtype check comes FIRST: no claim, no projection version, no row. *)
let save_note ~expected_revision t =
  match t.kind with
  | Borge -> Error (Wrong_subtype Borge, no_effects)
  | Note ->
      if t.revision <> expected_revision then
        Error (Stale_version { expected = expected_revision; actual = t.revision }, no_effects)
      else Ok ({ t with revision = t.revision + 1 }, { no_effects with note_rows = 1 })

(** The Borge edit path (the FUTURE V2 WRITE PROTOCOL). [parse] is borge's own
    parser applied to the whole revised text, so raw-text editing covers the
    complete format. Order is the protocol's: claim + expected version first
    (a stale expectation is an obituary-style refusal, never a clobber), then
    validate and parse, and only an accepted edit writes — one claim version,
    one reconciled projection version, one Git write. Card pins move only
    after an explicit re-pin, so an accepted edit moves none. *)
let edit_borge ~expected_spec_version ~parse t =
  match (t.kind, t.borge) with
  | Borge, Some meta ->
      if meta.spec_version <> expected_spec_version then
        Error
          ( Stale_version { expected = expected_spec_version; actual = meta.spec_version },
            no_effects )
      else (
        match parse t with
        | Error msg -> Error (Parse_failed msg, no_effects)
        | Ok parsed -> (
            match (parsed.kind, parsed.borge) with
            | Borge, Some _ ->
                Ok
                  ( parsed,
                    { no_effects with claims = 1; projection_versions = 1; git_writes = 1 } )
            | _ -> Error (Missing_borge_meta, no_effects)))
  | Borge, None -> Error (Missing_borge_meta, no_effects)
  | Note, _ -> Error (Wrong_subtype Note, no_effects)
