(* Tree core ops -> SEXP (borge/trees.borg: core-ops, ocaml-sexp, process).

   Tree_algebra.ml is the executable spec: total functions over an immutable
   forest returning Ok value | Error kind. This module is the BINDING the
   chapter's 2026-10-06 decision asks for -- the core ops are OCaml and hand
   the interpreter its OWN AST shapes (VStr / VSymbol / VList / VPair / VBool
   / VInt / VFloat), so no JSON encode/decode happens between the algebra and
   the calling env.

   Shapes (the JSON-dict alists existing callers already consume, reached
   without a Yojson stop):
     result  = (:ok value) | (:error kind reason)
     node    = ((path . s) (kind . s) (type . s|nil) (body . s) (author . s)
                (created_at . f) (updated_at . f) (hash . s))
     ref     = ((path . s) (kind . s) (type . s|nil) (hash . s) [(body . s)])
                                                      ; shallow unless with-body
     listing = ((items . (ref ...)) (next . cursor|nil) (truncated . #t|#f)
                (total-hint . n))
     error   = (:error kind reason), kind in missing|denied|conflict|
               too-large|bad-path

   The three chapter sections this file lands:
     core-ops   the 15-op core behind ONE total dispatcher [run]: bad arity,
                bad paths and unknown op names are ANSWERS (a bad-path error
                value), never exceptions, and every listing is shallow unless
                the caller passes with-body.
     ocaml-sexp the encoders below ([node_value], [ref_value],
                [listing_value], [version_value], [diag_value],
                [error_value], [result_value]) -- direct AST construction.
     process    [solid_prims] / [incident_prims] / [classify_prim]: the rim
                inventory step A asks for (every tree/* prim the image
                registers, classified against this chapter), plus the
                fixture/bench work that image/test/tree_algebra_test.ml owns.
                image/test/tree_sexp_test.ml pins the inventory against the
                LIVE prim catalog. *)

module A = Tree_algebra
open Pricklypear_lisp.Ast

type value_ = Pricklypear_lisp.Ast.value

(* ------------------------------------------------------------------ *)
(* ocaml-sexp: value constructors                                     *)
(* ------------------------------------------------------------------ *)

let vstr s = VStr s
let vsym s = VSymbol s
let vint n = VInt (Int64.of_int n)
let vbool b = VBool b
let nil = VNil

(** An alist of (string . value) pairs: the dict shape json-parse yields and
    dict-get/dict-keys consume, built here with no JSON in the path. *)
let dict (fields : (string * value_) list) : value_ =
  VList (List.map (fun (k, v) -> VPair (VStr k, v)) fields)

let opt_str = function Some s -> VStr s | None -> VNil

let error_value (e : A.error) : value_ =
  VList [ vsym "error"; vsym (A.error_kind e); vstr (A.error_reason e) ]

let ok_value (v : value_) : value_ = VList [ vsym "ok"; v ]

let result_value (f : 'a -> value_) (r : 'a A.result) : value_ =
  match r with Ok v -> ok_value (f v) | Error e -> error_value e

let node_value (n : A.node) : value_ =
  dict
    [ ("path", vstr n.A.path)
    ; ("kind", vstr n.A.kind)
    ; ("type", opt_str n.A.type_name)
    ; ("body", vstr n.A.body)
    ; ("author", vstr n.A.author)
    ; ("created_at", VFloat n.A.created_at)
    ; ("updated_at", VFloat n.A.updated_at)
    ; ("hash", vstr n.A.hash)
    ]

(** SHALLOW by default: path/kind/type/hash only. The body rides along only
    when the algebra was asked for it (the 268KB-for-89-nodes fix). *)
let ref_value (r : A.ref_) : value_ =
  let base =
    [ ("path", vstr r.A.r_path)
    ; ("kind", vstr r.A.r_kind)
    ; ("type", opt_str r.A.r_type)
    ; ("hash", vstr r.A.r_hash)
    ]
  in
  dict (match r.A.r_body with Some b -> base @ [ ("body", vstr b) ] | None -> base)

let listing_value (item : 'a -> value_) (l : 'a A.listing) : value_ =
  dict
    [ ("items", VList (List.map item l.A.items))
    ; ("next", opt_str l.A.next)
    ; ("truncated", vbool l.A.truncated)
    ; ("total-hint", vint l.A.total_hint)
    ]

let version_value (v : A.version) : value_ =
  dict
    [ ("hash", vstr v.A.v_hash)
    ; ("body", vstr v.A.v_body)
    ; ("author", vstr v.A.v_author)
    ; ("updated_at", VFloat v.A.v_updated_at)
    ]

let diag_value (d : A.diagnostic) : value_ =
  dict [ ("path", vstr d.A.d_path); ("problem", vstr d.A.d_problem) ]

let resolved_value (r : A.resolved) : value_ =
  dict
    [ ("zone", vstr (A.zone_name r.A.zone))
    ; ("zone-key", vstr (A.zone_key r.A.zone))
    ; ("owner", opt_str r.A.owner)
    ; ("space", opt_str r.A.space)
    ; ("type", opt_str r.A.type_name)
    ; ("id", opt_str r.A.id)
    ]

(* ------------------------------------------------------------------ *)
(* Argument coercion (the prim ABI: a value list)                     *)
(* ------------------------------------------------------------------ *)

let arg (args : value_ list) (i : int) : value_ =
  match List.nth_opt args i with Some v -> v | None -> VNil

let str_arg ?(default = "") (v : value_) : string =
  match v with VStr s -> s | VSymbol s -> s | _ -> default

let int_arg ?(default = 0) (v : value_) : int =
  match v with
  | VInt n -> Int64.to_int n
  | VFloat f -> int_of_float f
  | VStr s -> (match int_of_string_opt s with Some n -> n | None -> default)
  | _ -> default

let bool_arg ?(default = false) (v : value_) : bool =
  match v with VBool b -> b | VStr "#t" | VStr "true" -> true | _ -> default

(* A cursor/optional string: nil (or absent) means "from the start". *)
let cursor_arg (v : value_) : string option =
  match v with VNil -> None | VStr "" -> None | VStr s -> Some s | _ -> None

let type_arg (v : value_) : string option =
  match v with VNil | VStr "" -> None | _ -> Some (str_arg v)

(* A zone filter is a zone-ROOT path (data.shared, data.u.<owner>,
   data.s.<space>, b.<branch>), or :any. *)
let zone_arg (v : value_) : A.zone_filter A.result =
  match v with
  | VNil | VStr "" | VStr "any" | VStr ":any" | VSymbol "any" | VSymbol ":any" ->
      Ok A.Any
  | VStr p -> (
      match A.resolve_path p with Ok r -> Ok (A.Only r.A.zone) | Error e -> Error e)
  | _ -> Error (A.Bad_path "zone")

(* Optional equality predicate list for [find]: an alist of (field . value)
   or ((field value) ...) pairs. *)
let where_arg (v : value_) : (string * string) list =
  match v with
  | VList xs ->
      List.filter_map
        (function
          | VPair (k, v) -> Some (str_arg k, str_arg v)
          | VList [ k; v ] -> Some (str_arg k, str_arg v)
          | _ -> None)
        xs
  | _ -> []

(* ------------------------------------------------------------------ *)
(* core-ops: the 15-op surface, one total dispatcher                  *)
(* ------------------------------------------------------------------ *)

(** name, signature, shape. The 15 ops of the chapter's op-list, in order;
    [run] accepts exactly these names. *)
let core_ops : (string * string * string) list =
  [ ("node-get", "[path]", "node | :error missing|denied|bad-path")
  ; ("node-put", "[path kind type|nil body [expected-hash]]", ":ok hash")
  ; ("node-delete", "[path [recursive]]", ":ok nil | :error missing")
  ; ("node-exists", "[path]", ":ok #t|#f")
  ; ("children", "[path [limit [cursor [with-body]]]]", "listing of shallow refs")
  ; ("subtree", "[path depth [limit [cursor [with-body]]]]", "listing, depth N = N levels")
  ; ("find", "[zone|nil kind|nil type|nil [prefix [limit [cursor [with-body [where]]]]]]",
     "listing over the index, never a forest scan")
  ; ("count", "[zone|nil kind|nil type|nil [prefix]]", ":ok n (indexed)")
  ; ("move", "[path new-parent]", ":ok new-path")
  ; ("copy", "[path new-parent]", ":ok new-path (deep)")
  ; ("ancestors", "[path]", ":ok (node ...) root-first")
  ; ("search-text", "[zone|nil query [limit [cursor [with-body]]]]",
     "listing, visibility-enforced")
  ; ("history", "[path [limit [cursor]]]", "listing of versions, newest first")
  ; ("validate", "[]", ":ok (diagnostic ...) (empty = clean)")
  ; ("resolve-path", "[path]", ":ok (zone owner space type id)")
  ]

let op_names : string list = List.map (fun (n, _, _) -> n) core_ops

(** The restricted dispatcher: total. Every answer is a value; the store is
    returned alongside so a caller (test or prim rim) can thread writes. *)
let run (t : A.t) ~(caller : A.caller) ~(now : float) (op : string)
    (args : value_ list) : value_ * A.t =
  let error e = (error_value e, t) in
  let bad_args () =
    error (A.Bad_path (Printf.sprintf "bad args: %s" op))
  in
  let listing (r : A.ref_ A.listing A.result) =
    (result_value (listing_value ref_value) r, t)
  in
  match op with
  | "node-get" -> (
      match arg args 0 with
      | VStr path -> (result_value node_value (A.get t ~caller ~path), t)
      | _ -> bad_args ())
  | "node-put" -> (
      (* CAS: the 5th argument is the hash the caller read; "" = create only. *)
      match arg args 0 with
      | VStr path ->
          let kind = str_arg ~default:"datum" (arg args 1) in
          let type_name = type_arg (arg args 2) in
          let body = str_arg (arg args 3) in
          (* CAS: nil = no expectation; "" = CREATE-ONLY (the algebra calls
             the absent-state hash "absent"). Non-string non-nil is a bad arg
             so invalid CAS values never silently bypass the check. *)
          (match arg args 4 with
           | VNil ->
               (match A.put t ~caller ~now ~path ~kind ?type_name ~body () with
                | Ok (hash, t') -> (ok_value (vstr hash), t')
                | Error e -> (error_value e, t))
           | VStr "" ->
               (match A.put t ~caller ~now ~path ~kind ?type_name ~body
                        ~expected:"absent" () with
                | Ok (hash, t') -> (ok_value (vstr hash), t')
                | Error e -> (error_value e, t))
           | VStr s ->
               (match A.put t ~caller ~now ~path ~kind ?type_name ~body
                        ~expected:s () with
                | Ok (hash, t') -> (ok_value (vstr hash), t')
                | Error e -> (error_value e, t))
           | _ -> bad_args ())
      | _ -> bad_args ())
  | "node-delete" -> (
      match arg args 0 with
      | VStr path -> (
          let recursive = bool_arg (arg args 1) in
          match A.delete t ~caller ~path ~recursive with
          | Ok ((), t') -> (ok_value nil, t')
          | Error e -> (error_value e, t))
      | _ -> bad_args ())
  | "node-exists" -> (
      match arg args 0 with
      | VStr path -> (
          match A.exists t ~caller ~path with
          | Ok b -> (ok_value (vbool b), t)
          | Error e -> (error_value e, t))
      | _ -> bad_args ())
  | "children" -> (
      match arg args 0 with
      | VStr path ->
          let limit = int_arg ~default:100 (arg args 1) in
          let cursor = cursor_arg (arg args 2) in
          let with_body = bool_arg (arg args 3) in
          listing
            (A.children t ~caller ~path ~limit ?cursor ~with_body ())
      | _ -> bad_args ())
  | "subtree" -> (
      match arg args 0 with
      | VStr path ->
          let depth = int_arg ~default:1 (arg args 1) in
          let limit = int_arg ~default:100 (arg args 2) in
          let cursor = cursor_arg (arg args 3) in
          let with_body = bool_arg (arg args 4) in
          listing
            (A.subtree t ~caller ~path ~depth ~limit ?cursor ~with_body ())
      | _ -> bad_args ())
  | "find" -> (
      match zone_arg (arg args 0) with
      | Error e -> error e
      | Ok zone ->
          let kind = type_arg (arg args 1) in
          let type_name = type_arg (arg args 2) in
          let prefix = str_arg (arg args 3) in
          let limit = int_arg ~default:100 (arg args 4) in
          let cursor = cursor_arg (arg args 5) in
          let with_body = bool_arg (arg args 6) in
          let where = where_arg (arg args 7) in
          listing
            (A.find t ~caller ~zone ?kind ?type_name ~prefix ~where ~limit
               ?cursor ~with_body ()))
  | "count" -> (
      match zone_arg (arg args 0) with
      | Error e -> error e
      | Ok zone ->
          let kind = type_arg (arg args 1) in
          let type_name = type_arg (arg args 2) in
          let prefix = str_arg (arg args 3) in
          (result_value vint (A.count t ~caller ~zone ?kind ?type_name ~prefix ()), t))
  | "move" -> (
      match arg args 0 with
      | VStr path -> (
          match arg args 1 with
          | VStr new_parent -> (
              match A.move t ~caller ~now ~path ~new_parent with
              | Ok (p, t') -> (ok_value (vstr p), t')
              | Error e -> (error_value e, t))
          | _ -> bad_args ())
      | _ -> bad_args ())
  | "copy" -> (
      match arg args 0 with
      | VStr path -> (
          match arg args 1 with
          | VStr new_parent -> (
              match A.copy t ~caller ~now ~path ~new_parent with
              | Ok (p, t') -> (ok_value (vstr p), t')
              | Error e -> (error_value e, t))
          | _ -> bad_args ())
      | _ -> bad_args ())
  | "ancestors" -> (
      match arg args 0 with
      | VStr path ->
          (result_value (fun ns -> VList (List.map node_value ns))
             (A.ancestors t ~caller ~path), t)
      | _ -> bad_args ())
  | "search-text" -> (
      match zone_arg (arg args 0) with
      | Error e -> error e
      | Ok zone ->
          let query = str_arg (arg args 1) in
          let limit = int_arg ~default:100 (arg args 2) in
          let cursor = cursor_arg (arg args 3) in
          let with_body = bool_arg (arg args 4) in
          listing
            (A.search_text t ~caller ~zone ~query ~limit ?cursor ~with_body ()))
  | "history" -> (
      match arg args 0 with
      | VStr path ->
          let limit = int_arg ~default:100 (arg args 1) in
          let cursor = cursor_arg (arg args 2) in
          (result_value (listing_value version_value)
             (A.history t ~caller ~path ~limit ?cursor ()), t)
      | _ -> bad_args ())
  | "validate" ->
      (result_value (fun ds -> VList (List.map diag_value ds)) (Ok (A.validate t)), t)
  | "resolve-path" -> (
      match arg args 0 with
      | VStr path -> (result_value resolved_value (A.resolve_path path), t)
      | _ -> bad_args ())
  | _ -> error (A.Bad_path ("unknown op: " ^ op))

(* ------------------------------------------------------------------ *)
(* process: the rim inventory                                         *)
(* ------------------------------------------------------------------ *)

(** The contract table step A asks for, scoped to what this chapter closed.
    [Solid] = the prim delegates to a total store read/write with the section
    contracts (distinct errors, or a paginated/shallow answer); [Broken] =
    one of the 2026-10-05/06 incidents the chapter is chartered from;
    [Underspecified] = still carries a legacy shape this chapter does not yet
    give a total contract. *)
type contract = Solid | Underspecified | Broken

let contract_name = function
  | Solid -> "solid"
  | Underspecified -> "underspecified"
  | Broken -> "broken"

(** tree/* prims whose answers satisfy the chapter's contracts today: the
    answer comes from an INDEXED store read or a versioned/CAS write, and a
    failure is a distinct error (never an empty list). *)
let solid_prims : string list =
  [ "tree/get"
  ; "tree/get-many"
  ; "tree/log"
  ; "tree/at"
  ; "tree/diff"
  ; "tree/lens-get"
  ; "tree/lens-children"
  ; "tree/lens-subtree"
  ; "tree/upsert"
  ; "tree/put"
  ; "tree/put-if"
  ; "tree/delete"
  ; "tree/move"
  ; "tree/reorder"
  ; "tree/move-before"
  ; "tree/move-after"
  ; "tree/siblings"
  ; "tree/next"
  ; "tree/prev"
  ; "tree/insert-child"
  ; "tree/get-uuid"
  ; "tree/find-by"
  ; "tree/search-text"
  ; "tree/path-label"
  ; "tree/parent"
  ; "tree/leaf"
  ; "tree/segments"
  ; "tree/child"
  ; "tree/ancestors"
  ; "tree/garden-root"
  ; "tree/resolve-path"
  ; "tree/inventory"
  ]

(** Legacy-shaped answers the chapter's §contracts has not reached yet: a bare
    VList where the contract asks for {items,next,truncated,total-hint}, full
    bodies where it asks for shallow refs, or a payload (HTML) the chapter
    does not contract. Recorded, not hidden. *)
let underspecified_prims : (string * string) list =
  [ ("tree/list", "bare VList page; no cursor/next/truncated/total-hint")
  ; ("tree/children-of", "cap-only child list; no cursor/next")
  ; ("tree/subtree", "cap-only descendant list; no depth arg, no cursor")
  ; ("tree/list-kind", "bare list; no cursor/next")
  ; ("tree/note-index", "bare path list; no cursor/next")
  ; ("tree/note-index-full", "full bodies in one payload; no shallow refs")
  ; ("tree/children-html", "HTML projection; outside this chapter's data contract")
  ]

(** The incident the chapter is chartered from that is still a live prim:
    tree/folder-index answers [] for both "empty folder" and "denied", which
    is exactly the ambiguity §contracts retires. (The 500- and 5000-node cap
    undercounts lived in the Lisp card/pulse consumers, not in a tree prim.) *)
let incident_prims : (string * string) list =
  [ ("tree/folder-index", "[] is also the answer for denied (2026-10-05)") ]

(** The whole tree/* rim the image registers (image/lib/prims_data.ml). *)
let all_tree_prims : string list =
  solid_prims
  @ List.map fst underspecified_prims
  @ List.map fst incident_prims

(** Total over every name: an unknown tree/* prim is Underspecified, never a
    crash, so a newly registered prim shows up here instead of escaping the
    inventory. *)
let classify_prim (name : string) : contract =
  if name = "" then Underspecified
  else if List.mem name solid_prims then Solid
  else
    match List.assoc_opt name incident_prims with
    | Some _ -> Broken
    | None -> Underspecified

(** The inventory as (name, contract, note), sorted by name. *)
let inventory () : (string * contract * string) list =
  List.sort
    (fun (a, _, _) (b, _, _) -> String.compare a b)
    (List.map (fun n -> (n, Solid, "indexed store read / versioned write"))
       solid_prims
    @ List.map (fun (n, why) -> (n, Underspecified, why)) underspecified_prims
    @ List.map (fun (n, why) -> (n, Broken, why)) incident_prims)

(** SEXP projection of [inventory ()] for the live [(tree/inventory)] prim:
    list of alists with keys name / contract / note, built directly as AST. *)
let inventory_value () : value_ =
  VList
    (List.map
       (fun (name, c, note) ->
         dict
           [ ("name", vstr name)
           ; ("contract", vstr (contract_name c))
           ; ("note", vstr note)
           ])
       (inventory ()))
