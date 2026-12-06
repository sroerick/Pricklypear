(* Spec pin for borge/trees.borg#core-ops / #ocaml-sexp / #process.

   The chapter's 2026-10-06 decision: the core ops are OCaml and return SEXP
   values — the interpreter's own AST shapes — with no JSON encode/decode in
   the hot path. These tests hold that decision to something mechanical:

   C1. core-ops: the op-list's 15 names are exactly [Tree_sexp.core_ops], and
       [Tree_sexp.run] is TOTAL — a bad arity, a bad path or an unknown op
       name is an ANSWER (:error bad-path), never an exception. Every one of
       the 15 ops is exercised positively (get, put, delete, exists, children,
       subtree, find + where, count, move, copy, ancestors, search-text,
       history, validate, resolve-path).
   C2. ocaml-sexp: every answer is built from VStr/VSymbol/VList/VPair/VBool/
       VInt/VFloat — checked structurally (the alist/dict shape callers
       already consume) and by identity (a body containing JSON braces comes
       back byte-identical, so nothing re-serialized it).
   C3. contracts through the binding: shallow refs by default (the
       268KB-for-89-nodes fix), with-body opt-in, every listing carries
       {items,next,truncated,total-hint} with a round-tripping cursor, depth N
       = N levels uniformly, and all 5 distinct error kinds (missing, denied,
       conflict, too-large, bad-path) are distinguishable.
   C4. concurrency through the binding: node-put with an expected hash is the
       CAS ("" = create only, stale hash conflicts, invalid CAS type rejects).
   C5. process: the inventory covers EVERY tree/* prim the image registers —
       read out of image/lib/prims_data.ml itself, so a newly registered prim
       cannot escape the classification — [classify_prim] is total, and the
       live Nopales prims [tree/resolve-path] and [tree/inventory] return
       SEXP shapes through [Session.make] + [Control_rim].

   No DB, no Eio: the forest is Tree_algebra.t (and a no-DB Session for prim
   wiring checks). *)

module A = Pricklypear_image_lib.Tree_algebra
module S = Pricklypear_image_lib.Tree_sexp
module Ast = Pricklypear_lisp.Ast

open Ast

let alice = A.make_caller "alice"
let bob = A.make_caller "bob"
let now0 = 1.0e9
let enc = Pricklypear_image_lib.Tree_store.enc_label
let root = "data.u." ^ enc "alice"

let put_ok t ~caller ~path ~kind ?type_name ~body ~now () =
  match A.put t ~caller ~now ~path ~kind ?type_name ~body () with
  | Ok (_, t') -> t'
  | Error e ->
      Alcotest.failf "put %s: %s (%s)" path (A.error_kind e) (A.error_reason e)

(* Clean, orphan-free garden fixture:
     root (depth 0)
     ├── root.archive          (depth 1, folder)
     ├── root.folder           (depth 1, folder)
     │   └── root.folder.f1    (depth 2, folder)
     ├── root.notes            (depth 1, folder)
     └── root.todo             (depth 1, folder)
         ├── root.todo.i1      (depth 2, datum/todo)
         │   ├── root.todo.i1.s1      (depth 3, datum/sub)
         │   │   └── root.todo.i1.s1.leaf (depth 4, datum/sub)
         │   └── root.todo.i1.s2      (depth 3, datum/sub)
         ├── root.todo.i2      (depth 2, datum/todo)
         ├── root.todo.i3      (depth 2, datum/todo)
         └── root.todo.i4      (depth 2, datum/todo)

   Counts:
   - direct children of root (depth 1): 4 (archive, folder, notes, todo)
   - depth 2 under root: 4 + 5 = 9 (adds folder.f1 and todo.i1..i4)
   - depth 3 under root: 9 + 2 = 11 (adds i1.s1, i1.s2)
   - depth 4 under root: 11 + 1 = 12 (adds i1.s1.leaf)
   - datum/todo count: 4 (i1..i4) *)
let fixture () =
  let t =
    put_ok A.empty ~caller:alice ~path:root ~kind:"folder" ~body:"{}" ~now:now0 ()
  in
  let t =
    List.fold_left
      (fun t name ->
        put_ok t ~caller:alice ~path:(root ^ "." ^ name) ~kind:"folder"
          ~body:"{}" ~now:now0 ())
      t [ "archive"; "folder"; "notes"; "todo" ]
  in
  let t =
    List.fold_left
      (fun t i ->
        put_ok t ~caller:alice ~path:(root ^ ".todo.i" ^ string_of_int i)
          ~kind:"datum" ~type_name:"todo"
          ~body:(Printf.sprintf "{\"item_id\":\"i%d\",\"title\":\"task %d\"}" i i)
          ~now:now0 ())
      t [ 1; 2; 3; 4 ]
  in
  let t =
    put_ok t ~caller:alice ~path:(root ^ ".folder.f1") ~kind:"folder"
      ~body:"{\"title\":\"folder one\"}" ~now:now0 ()
  in
  let t =
    List.fold_left
      (fun t i ->
        put_ok t ~caller:alice ~path:(root ^ ".todo.i1.s" ^ string_of_int i)
          ~kind:"datum" ~type_name:"sub"
          ~body:(Printf.sprintf "{\"item_id\":\"s%d\"}" i) ~now:now0 ())
      t [ 1; 2 ]
  in
  put_ok t ~caller:alice ~path:(root ^ ".todo.i1.s1.leaf") ~kind:"datum"
    ~type_name:"sub" ~body:"{\"item_id\":\"leaf\",\"note\":\"needle\"}" ~now:now0 ()

(* ---- value inspection helpers ---- *)

let is_error_value = function
  | VList (VSymbol "error" :: _) -> true
  | _ -> false

let is_ok_value = function
  | VList (VSymbol "ok" :: _) -> true
  | _ -> false

let ok_payload = function
  | VList [ VSymbol "ok"; v ] -> v
  | _ -> Alcotest.fail "expected an :ok value"

let err_kind = function
  | VList [ VSymbol "error"; VSymbol k; VStr _ ] -> k
  | _ -> Alcotest.fail "expected an :error value"

(* A dict/alist as (key, value) pairs — the shape json-parse/dict-get yield. *)
let fields = function
  | VList xs ->
      List.map
        (function VPair (VStr k, v) -> (k, v) | _ -> Alcotest.fail "not an alist")
        xs
  | _ -> Alcotest.fail "not an alist"

let field key v =
  match List.assoc_opt key (fields v) with
  | Some x -> x
  | None -> Alcotest.failf "missing field %s" key

let keys v = List.map fst (fields v)

let str = function
  | VStr s -> s
  | VSymbol s -> s
  | VNil -> ""
  | _ -> Alcotest.fail "not a string"

let int_of = function
  | VInt n -> Int64.to_int n
  | _ -> Alcotest.fail "not an int"

let bool_of = function VBool b -> b | _ -> Alcotest.fail "not a bool"

let list_of = function
  | VList xs -> xs
  | _ -> Alcotest.fail "not a list"

(* ---- C1: core-ops ---- *)

let t_core_ops_are_the_fifteen () =
  Alcotest.(check int) "15 ops" 15 (List.length S.core_ops);
  Alcotest.(check (list string))
    "op-list order" S.op_names
    [ "node-get"; "node-put"; "node-delete"; "node-exists"; "children"
    ; "subtree"; "find"; "count"; "move"; "copy"; "ancestors"; "search-text"
    ; "history"; "validate"; "resolve-path" ]

(* Total: EVERY op answers with a value even when handed nothing. *)
let t_dispatcher_is_total () =
  let t = fixture () in
  List.iter
    (fun op ->
      let v, t' = S.run t ~caller:alice ~now:now0 op [] in
      Alcotest.(check bool) (op ^ " answers") true
        (is_ok_value v || is_error_value v);
      Alcotest.(check int) (op ^ " is read-only on bad args") (A.length t)
        (A.length t'))
    S.op_names;
  let v, _ = S.run t ~caller:alice ~now:now0 "no-such-op" [] in
  Alcotest.(check string) "unknown op" "bad-path" (err_kind v)

(* All five distinct error kinds through the SEXP dispatcher. *)
let t_five_distinct_error_kinds () =
  let t = fixture () in
  (* 1. bad-path *)
  let v, _ = S.run t ~caller:alice ~now:now0 "node-get" [ VStr "lib/junk" ] in
  Alcotest.(check string) "bad-path" "bad-path" (err_kind v);
  (* 2. denied (checked before lookup) *)
  let v, _ = S.run t ~caller:alice ~now:now0 "node-get" [ VStr "data.u.bob.todo.x" ] in
  Alcotest.(check string) "denied foreign garden" "denied" (err_kind v);
  let v, _ = S.run t ~caller:bob ~now:now0 "node-get" [ VStr (root ^ ".todo.i99") ] in
  Alcotest.(check string) "denied before lookup" "denied" (err_kind v);
  (* 3. missing (distinct from denied and from empty list) *)
  let v, _ = S.run t ~caller:alice ~now:now0 "node-get" [ VStr (root ^ ".todo.absent") ] in
  Alcotest.(check string) "missing" "missing" (err_kind v);
  let v, _ = S.run t ~caller:alice ~now:now0 "children" [ VStr (root ^ ".todo.absent") ] in
  Alcotest.(check string) "missing parent on children" "missing" (err_kind v);
  (* 4. conflict *)
  let v, _ =
    S.run t ~caller:alice ~now:now0 "node-put"
      [ VStr (root ^ ".todo.i1"); VStr "datum"; VStr "todo"; VStr "{}"; VStr "wrong-hash" ]
  in
  Alcotest.(check string) "conflict" "conflict" (err_kind v);
  (* 5. too-large *)
  let huge = String.make (A.max_body_bytes + 1) 'x' in
  let v, _ =
    S.run t ~caller:alice ~now:now0 "node-put"
      [ VStr (root ^ ".todo.big"); VStr "datum"; VStr "todo"; VStr huge; VNil ]
  in
  Alcotest.(check string) "too-large" "too-large" (err_kind v)

(* ---- C2: ocaml-sexp shapes ---- *)

let t_node_shape () =
  let t = fixture () in
  let v, _ = S.run t ~caller:alice ~now:now0 "node-get" [ VStr (root ^ ".todo.i1") ] in
  let node = ok_payload v in
  Alcotest.(check (list string))
    "node keys" (keys node)
    [ "path"; "kind"; "type"; "body"; "author"; "created_at"; "updated_at"; "hash" ];
  Alcotest.(check string) "path" (root ^ ".todo.i1") (str (field "path" node));
  Alcotest.(check string) "type" "todo" (str (field "type" node));
  Alcotest.(check string) "author" "alice" (str (field "author" node))

(* The body crosses by IDENTITY: braces and quotes come back byte-for-byte,
   so no JSON encoder/decoder touched it. *)
let t_body_is_not_reserialized () =
  let body = "{\"a\": 1,  \"b\":[true, null], \"c\":\"x\"}" in
  let path = root ^ ".note.n1" in
  let v, t =
    S.run A.empty ~caller:alice ~now:now0 "node-put"
      [ VStr path; VStr "note"; VStr "markdown"; VStr body; VNil ]
  in
  Alcotest.(check bool) "put ok" true (is_ok_value v);
  let v, _ = S.run t ~caller:alice ~now:now0 "node-get" [ VStr path ] in
  let node = ok_payload v in
  Alcotest.(check string) "verbatim body" body (str (field "body" node));
  Alcotest.(check string) "hash is the algebra's"
    (A.hash_body body)
    (str (field "hash" node))

let t_resolve_path_shape () =
  let v, _ =
    S.run A.empty ~caller:alice ~now:now0 "resolve-path" [ VStr "data.shared.todo.x" ]
  in
  let r = ok_payload v in
  Alcotest.(check string) "zone" "shared" (str (field "zone" r));
  Alcotest.(check string) "zone-key" "shared/" (str (field "zone-key" r));
  Alcotest.(check string) "type" "todo" (str (field "type" r));
  Alcotest.(check string) "id" "x" (str (field "id" r));
  let v, _ = S.run A.empty ~caller:alice ~now:now0 "resolve-path" [ VStr "lib/x" ] in
  Alcotest.(check string) "bad path" "bad-path" (err_kind v)

(* ---- C3: contracts through the binding ---- *)

let t_shallow_by_default () =
  let t = fixture () in
  let v, _ = S.run t ~caller:alice ~now:now0 "children" [ VStr root; VInt 100L ] in
  let l = ok_payload v in
  Alcotest.(check (list string))
    "listing keys" (keys l)
    [ "items"; "next"; "truncated"; "total-hint" ];
  let items = list_of (field "items" l) in
  Alcotest.(check int) "four direct children of root" 4 (List.length items);
  Alcotest.(check int) "total-hint matches" 4 (int_of (field "total-hint" l));
  Alcotest.(check bool) "not truncated" false (bool_of (field "truncated" l));
  List.iter
    (fun it ->
      Alcotest.(check (list string))
        "shallow ref keys" (keys it) [ "path"; "kind"; "type"; "hash" ])
    items;
  (* with-body is opt-in (4th arg). *)
  let v, _ =
    S.run t ~caller:alice ~now:now0 "children"
      [ VStr (root ^ ".todo"); VInt 100L; VNil; VBool true ]
  in
  let items = list_of (field "items" (ok_payload v)) in
  Alcotest.(check int) "four todo children" 4 (List.length items);
  Alcotest.(check bool) "bodies present on opt-in" true
    (List.for_all (fun it -> List.mem "body" (keys it)) items)

(* A walk that follows `next` yields every item exactly once. *)
let t_cursor_round_trip () =
  let t = fixture () in
  let walk_children parent limit =
    let rec walk cursor pages acc =
      let v, _ =
        S.run t ~caller:alice ~now:now0 "children"
          [ VStr parent; VInt (Int64.of_int limit)
          ; (match cursor with Some c -> VStr c | None -> VNil) ]
      in
      let l = ok_payload v in
      let paths =
        List.map (fun it -> str (field "path" it)) (list_of (field "items" l))
      in
      let acc = List.rev_append paths acc in
      Alcotest.(check bool) "total-hint >= page" true
        (int_of (field "total-hint" l) >= List.length paths);
      match field "next" l with
      | VNil ->
          Alcotest.(check int) "last page total-hint equals its size"
            (List.length paths) (int_of (field "total-hint" l));
          Alcotest.(check bool) "last page not truncated" false
            (bool_of (field "truncated" l));
          (List.rev acc, pages + 1)
      | VStr c ->
          Alcotest.(check bool) "page truncated" true
            (bool_of (field "truncated" l));
          walk (Some c) (pages + 1) acc
      | _ -> Alcotest.fail "next is neither nil nor a cursor"
    in
    walk None 0 []
  in
  let got_root, pages_root = walk_children root 2 in
  Alcotest.(check int) "two pages of 2" 2 pages_root;
  Alcotest.(check (list string))
    "root children in order"
    [ root ^ ".archive"; root ^ ".folder"; root ^ ".notes"; root ^ ".todo" ]
    got_root;
  let got_todos, pages_todos = walk_children (root ^ ".todo") 3 in
  Alcotest.(check int) "two uneven pages (3 + 1)" 2 pages_todos;
  Alcotest.(check (list string))
    "todo children in order"
    [ root ^ ".todo.i1"; root ^ ".todo.i2"; root ^ ".todo.i3"; root ^ ".todo.i4" ]
    got_todos

(* Depth N = N levels below the path, uniformly. *)
let t_subtree_depth () =
  let t = fixture () in
  let count depth =
    let v, _ =
      S.run t ~caller:alice ~now:now0 "subtree"
        [ VStr root; VInt (Int64.of_int depth) ]
    in
    List.length (list_of (field "items" (ok_payload v)))
  in
  Alcotest.(check int) "depth 1 = 4 direct children" 4 (count 1);
  Alcotest.(check int) "depth 2 = 4 + 5 grandchildren" 9 (count 2);
  Alcotest.(check int) "depth 3 = 9 + 2 great-grandchildren" 11 (count 3);
  Alcotest.(check int) "depth 4 = 11 + 1 leaf" 12 (count 4)

let t_count_and_find () =
  let t = fixture () in
  let v, _ =
    S.run t ~caller:alice ~now:now0 "count"
      [ VStr root; VStr "datum"; VStr "todo" ]
  in
  Alcotest.(check int) "four todos in the garden" 4 (int_of (ok_payload v));
  let v, _ =
    S.run t ~caller:alice ~now:now0 "find"
      [ VStr root; VStr "datum"; VStr "todo"; VStr ""; VInt 100L ]
  in
  let items = list_of (field "items" (ok_payload v)) in
  Alcotest.(check int) "find page" 4 (List.length items);
  Alcotest.(check bool) "find shallow by default" true
    (List.for_all (fun it -> not (List.mem "body" (keys it))) items);
  (* Batch where filter (8th arg): isolates matching body field. *)
  let v, _ =
    S.run t ~caller:alice ~now:now0 "find"
      [ VStr root; VStr "datum"; VStr "todo"; VStr ""; VInt 100L; VNil
      ; VBool false; VList [ VPair (VStr "item_id", VStr "i2") ] ]
  in
  let matched = list_of (field "items" (ok_payload v)) in
  Alcotest.(check int) "where matches single row" 1 (List.length matched);
  Alcotest.(check string) "matched path" (root ^ ".todo.i2")
    (str (field "path" (List.hd matched)));
  (* Cross-zone find/count without the capability is denied, not empty. *)
  let v, _ = S.run t ~caller:alice ~now:now0 "count" [ VNil; VNil; VNil ] in
  Alcotest.(check string) "cross-zone count denied" "denied" (err_kind v);
  let v, _ = S.run t ~caller:alice ~now:now0 "find" [ VSymbol ":any" ] in
  Alcotest.(check string) "cross-zone find denied" "denied" (err_kind v)

let t_search_text_and_ancestors () =
  let t = fixture () in
  (* search-text inside alice's garden finds "needle" on the deep leaf *)
  let v, _ =
    S.run t ~caller:alice ~now:now0 "search-text"
      [ VStr root; VStr "needle"; VInt 10L; VNil; VBool false ]
  in
  let hits = list_of (field "items" (ok_payload v)) in
  Alcotest.(check int) "one hit" 1 (List.length hits);
  Alcotest.(check string) "hit path" (root ^ ".todo.i1.s1.leaf")
    (str (field "path" (List.hd hits)));
  Alcotest.(check bool) "search-text shallow by default" false
    (List.mem "body" (keys (List.hd hits)));
  (* Cross-zone search-text without capability is denied *)
  let v, _ =
    S.run t ~caller:alice ~now:now0 "search-text" [ VNil; VStr "needle" ]
  in
  Alcotest.(check string) "cross-zone search-text denied" "denied" (err_kind v);
  (* Cross-user garden search-text is denied *)
  let v, _ =
    S.run t ~caller:bob ~now:now0 "search-text" [ VStr root; VStr "needle" ]
  in
  Alcotest.(check string) "bob cannot search alice garden" "denied" (err_kind v);
  (* ancestors returns root-first node list excluding the node itself *)
  let v, _ =
    S.run t ~caller:alice ~now:now0 "ancestors"
      [ VStr (root ^ ".todo.i1.s1.leaf") ]
  in
  let ancs =
    List.map (fun n -> str (field "path" n)) (list_of (ok_payload v))
  in
  Alcotest.(check (list string))
    "root-first ancestors"
    [ root; root ^ ".todo"; root ^ ".todo.i1"; root ^ ".todo.i1.s1" ]
    ancs

let t_history_and_validate () =
  (* Build a clean chain root -> root.todo -> root.todo.h1 so validate is 0. *)
  let t =
    put_ok A.empty ~caller:alice ~path:root ~kind:"folder" ~body:"{}" ~now:now0 ()
  in
  let t =
    put_ok t ~caller:alice ~path:(root ^ ".todo") ~kind:"folder" ~body:"{}"
      ~now:now0 ()
  in
  let hpath = root ^ ".todo.h1" in
  let v, t =
    S.run t ~caller:alice ~now:now0 "node-put"
      [ VStr hpath; VStr "datum"; VStr "todo"; VStr "{\"v\":1}"; VNil ]
  in
  Alcotest.(check bool) "first put" true (is_ok_value v);
  let v, t =
    S.run t ~caller:alice ~now:(now0 +. 1.0) "node-put"
      [ VStr hpath; VStr "datum"; VStr "todo"; VStr "{\"v\":2}"; VNil ]
  in
  Alcotest.(check bool) "second put" true (is_ok_value v);
  let v, t =
    S.run t ~caller:alice ~now:(now0 +. 2.0) "node-put"
      [ VStr hpath; VStr "datum"; VStr "todo"; VStr "{\"v\":3}"; VNil ]
  in
  Alcotest.(check bool) "third put" true (is_ok_value v);
  (* Paginated history: newest previous version first (v2 then v1). *)
  let v, _ =
    S.run t ~caller:alice ~now:now0 "history" [ VStr hpath; VInt 1L ]
  in
  let p1 = ok_payload v in
  let vs1 = list_of (field "items" p1) in
  Alcotest.(check int) "page 1 has 1 version" 1 (List.length vs1);
  Alcotest.(check string) "newest prior body is v2" "{\"v\":2}"
    (str (field "body" (List.hd vs1)));
  Alcotest.(check bool) "page 1 truncated" true (bool_of (field "truncated" p1));
  let cur = str (field "next" p1) in
  let v, _ =
    S.run t ~caller:alice ~now:now0 "history" [ VStr hpath; VInt 1L; VStr cur ]
  in
  let p2 = ok_payload v in
  let vs2 = list_of (field "items" p2) in
  Alcotest.(check int) "page 2 has 1 version" 1 (List.length vs2);
  Alcotest.(check string) "oldest prior body is v1" "{\"v\":1}"
    (str (field "body" (List.hd vs2)));
  Alcotest.(check bool) "page 2 not truncated" false
    (bool_of (field "truncated" p2));
  (* Clean forest passes validate *)
  let v, _ = S.run t ~caller:alice ~now:now0 "validate" [] in
  Alcotest.(check int) "clean forest" 0 (List.length (list_of (ok_payload v)));
  (* Intentionally orphan a node: validate must flag it (non-tautological). *)
  let _, orphan_t =
    S.run A.empty ~caller:alice ~now:now0 "node-put"
      [ VStr (root ^ ".ghost.x"); VStr "datum"; VStr "todo"; VStr "{}"; VNil ]
  in
  let v, _ = S.run orphan_t ~caller:alice ~now:now0 "validate" [] in
  let diags = list_of (ok_payload v) in
  Alcotest.(check int) "orphan detected" 1 (List.length diags);
  Alcotest.(check string) "diagnostic problem" "orphan"
    (str (field "problem" (List.hd diags)))

(* ---- C4: CAS through the binding ---- *)

let t_put_if_create_only () =
  let path = root ^ ".todo.cas1" in
  let v, t =
    S.run A.empty ~caller:alice ~now:now0 "node-put"
      [ VStr path; VStr "datum"; VStr "todo"; VStr "{\"v\":1}"; VStr "" ]
  in
  Alcotest.(check bool) "create-only put lands" true (is_ok_value v);
  let hash = str (ok_payload v) in
  let v, t' =
    S.run t ~caller:alice ~now:(now0 +. 1.0) "node-put"
      [ VStr path; VStr "datum"; VStr "todo"; VStr "{\"v\":2}"; VStr "" ]
  in
  Alcotest.(check string) "second create-only is a conflict" "conflict" (err_kind v);
  Alcotest.(check int) "loser wrote nothing" (A.length t) (A.length t');
  (* Invalid non-string CAS arg must not silently overwrite *)
  let v, t'' =
    S.run t ~caller:alice ~now:(now0 +. 1.5) "node-put"
      [ VStr path; VStr "datum"; VStr "todo"; VStr "{\"v\":99}"; VInt 123L ]
  in
  Alcotest.(check string) "invalid CAS arg rejected" "bad-path" (err_kind v);
  Alcotest.(check int) "invalid CAS wrote nothing" (A.length t) (A.length t'');
  let v, t =
    S.run t ~caller:alice ~now:(now0 +. 2.0) "node-put"
      [ VStr path; VStr "datum"; VStr "todo"; VStr "{\"v\":2}"; VStr hash ]
  in
  Alcotest.(check bool) "matching hash lands" true (is_ok_value v);
  let v, _ =
    S.run t ~caller:alice ~now:(now0 +. 3.0) "node-put"
      [ VStr path; VStr "datum"; VStr "todo"; VStr "{\"v\":3}"; VStr hash ]
  in
  Alcotest.(check string) "stale hash conflicts" "conflict" (err_kind v)

let t_delete_move_and_copy () =
  let t = fixture () in
  (* Deep copy of root.todo.i1 (has s1, s2, s1.leaf) into root.archive *)
  let v, t =
    S.run t ~caller:alice ~now:now0 "copy"
      [ VStr (root ^ ".todo.i1"); VStr (root ^ ".archive") ]
  in
  Alcotest.(check string) "copied root" (root ^ ".archive.i1")
    (str (ok_payload v));
  let v, _ =
    S.run t ~caller:alice ~now:now0 "node-exists"
      [ VStr (root ^ ".archive.i1.s1.leaf") ]
  in
  Alcotest.(check bool) "deep copy carried leaf" true (bool_of (ok_payload v));
  (* Move root.todo.i3 into root.folder.f1 *)
  let v, t =
    S.run t ~caller:alice ~now:now0 "move"
      [ VStr (root ^ ".todo.i3"); VStr (root ^ ".folder.f1") ]
  in
  Alcotest.(check string) "moved" (root ^ ".folder.f1.i3") (str (ok_payload v));
  (* Recursive delete removes folder.f1 and moved child *)
  let v, t =
    S.run t ~caller:alice ~now:now0 "node-delete"
      [ VStr (root ^ ".folder.f1"); VBool true ]
  in
  Alcotest.(check bool) "recursive delete" true (is_ok_value v);
  let v, _ =
    S.run t ~caller:alice ~now:now0 "node-exists" [ VStr (root ^ ".folder.f1") ]
  in
  Alcotest.(check bool) "parent gone" false (bool_of (ok_payload v));
  let v, _ =
    S.run t ~caller:alice ~now:now0 "node-exists"
      [ VStr (root ^ ".folder.f1.i3") ]
  in
  Alcotest.(check bool) "moved child gone too" false (bool_of (ok_payload v))

(* ---- C5: process inventory + live prim wiring ---- *)

(* The pp/ root (the directory holding pricklypear.borg); dune runs us from
   _build/default/image/test. *)
let rec repo_root n dir =
  if n > 20 then Alcotest.fail "repo root not found"
  else if Sys.file_exists (Filename.concat dir "pricklypear.borg") then dir
  else
    let nested = Filename.concat dir "pp" in
    if Sys.file_exists (Filename.concat nested "pricklypear.borg") then nested
    else if Filename.dirname dir = dir then Alcotest.fail "repo root not found"
    else repo_root (n + 1) (Filename.dirname dir)

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

(* Every `register_crud "tree/…"` name in the prim rim itself. *)
let registered_tree_prims () =
  let src =
    read_file (Filename.concat (repo_root 0 (Sys.getcwd ())) "image/lib/prims_data.ml")
  in
  let needle = "register_crud \"tree/" in
  let nl = String.length needle and n = String.length src in
  let rec scan i acc =
    if i + nl > n then List.rev acc
    else if String.sub src i nl = needle then begin
      let start = i + String.length "register_crud \"" in
      let rec close j = if j >= n || src.[j] = '"' then j else close (j + 1) in
      let stop = close start in
      let name = String.sub src start (stop - start) in
      scan (stop + 1) (name :: acc)
    end
    else scan (i + 1) acc
  in
  scan 0 []

let t_inventory_covers_the_rim () =
  let registered = registered_tree_prims () in
  Alcotest.(check bool) "the rim has tree prims" true (List.length registered > 30);
  List.iter
    (fun name ->
      Alcotest.(check bool)
        (name ^ " is classified, not siloed") true
        (List.mem name S.all_tree_prims))
    registered;
  (* Every inventory entry must correspond to a real registered prim too. *)
  List.iter
    (fun name ->
      Alcotest.(check bool)
        (name ^ " is actually registered in prims_data.ml") true
        (List.mem name registered))
    S.all_tree_prims;
  (* no duplicate rows: one prim, one line in the table *)
  let sorted = List.sort String.compare S.all_tree_prims in
  let rec uniq = function
    | a :: (b :: _ as tl) ->
        Alcotest.(check bool) ("duplicate inventory row: " ^ a) false (a = b);
        uniq tl
    | _ -> ()
  in
  uniq sorted

let t_inventory_is_total () =
  List.iter
    (fun (name, contract, _note) ->
      Alcotest.(check string) (name ^ " classifies") (S.contract_name contract)
        (S.contract_name (S.classify_prim name)))
    (S.inventory ());
  Alcotest.(check string) "unknown prim is underspecified" "underspecified"
    (S.contract_name (S.classify_prim "tree/brand-new-prim"));
  Alcotest.(check string) "an incident stays broken" "broken"
    (S.contract_name (S.classify_prim "tree/folder-index"))

(* Live prim wiring: Session.make registers tree/resolve-path and tree/inventory,
   passes Effect.classification_errors, and both return direct SEXP values. *)
let t_live_nopales_prims () =
  let main_id = "00000000-0000-0000-0000-000000000001" in
  let manifest =
    Pricklypear_common.Manifest.make ~user_id:"u-alice" ~username:"alice"
      ~branch_id:main_id ~branch_name:"main"
      ~boot_mode:Pricklypear_common.Manifest.Boot_on_connect
      ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let sess = Pricklypear_image_lib.Session.make ~manifest ~store () in
  let eval_s src =
    Pricklypear_image_lib.Control_rim.run ~prims:sess.eval_state.prims (fun () ->
        Pricklypear_lisp.Eval.eval_string_direct
          ~budget:(Pricklypear_lisp.Eval.make_budget ())
          ~prims:Pricklypear_lisp.Eval.empty_prims sess.eval_state.env src)
  in
  let r = eval_s "(tree/resolve-path \"data.shared.todo.x\")" in
  let payload = ok_payload r in
  Alcotest.(check string) "live resolve-path zone" "shared"
    (str (field "zone" payload));
  Alcotest.(check string) "live resolve-path type" "todo"
    (str (field "type" payload));
  let bad = eval_s "(tree/resolve-path \"lib/junk\")" in
  Alcotest.(check string) "live resolve-path bad-path" "bad-path" (err_kind bad);
  let inv = eval_s "(tree/inventory)" in
  let rows = list_of inv in
  Alcotest.(check int) "live inventory row count"
    (List.length (S.inventory ())) (List.length rows);
  let cls = eval_s "(tree/inventory \"tree/folder-index\")" in
  Alcotest.(check string) "live classify broken" "broken" (str cls);
  let cls2 = eval_s "(tree/inventory \"tree/resolve-path\")" in
  Alcotest.(check string) "live classify solid" "solid" (str cls2)

let () =
  Alcotest.run "tree_sexp"
    [ ( "core-ops"
      , [ Alcotest.test_case "the fifteen ops" `Quick t_core_ops_are_the_fifteen
        ; Alcotest.test_case "dispatcher is total" `Quick t_dispatcher_is_total
        ; Alcotest.test_case "all five distinct error kinds" `Quick
            t_five_distinct_error_kinds
        ; Alcotest.test_case "delete, move, and deep copy" `Quick
            t_delete_move_and_copy
        ] )
    ; ( "ocaml-sexp"
      , [ Alcotest.test_case "node shape" `Quick t_node_shape
        ; Alcotest.test_case "body crosses by identity" `Quick
            t_body_is_not_reserialized
        ; Alcotest.test_case "resolve-path shape" `Quick t_resolve_path_shape
        ] )
    ; ( "contracts"
      , [ Alcotest.test_case "shallow by default" `Quick t_shallow_by_default
        ; Alcotest.test_case "cursor round-trip" `Quick t_cursor_round_trip
        ; Alcotest.test_case "depth N = N levels" `Quick t_subtree_depth
        ; Alcotest.test_case "count, find, and where" `Quick t_count_and_find
        ; Alcotest.test_case "search-text and ancestors" `Quick
            t_search_text_and_ancestors
        ; Alcotest.test_case "history pagination and validate" `Quick
            t_history_and_validate
        ; Alcotest.test_case "CAS create-only + stale + bad arg" `Quick
            t_put_if_create_only
        ] )
    ; ( "process"
      , [ Alcotest.test_case "inventory covers the rim (exact bijection)" `Quick
            t_inventory_covers_the_rim
        ; Alcotest.test_case "classification is total" `Quick t_inventory_is_total
        ; Alcotest.test_case "live Nopales prims wired" `Quick
            t_live_nopales_prims
        ] )
    ]
