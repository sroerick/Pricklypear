(* Spec pin for borge/trees.borg#core-ops / #ocaml-sexp / #process.

   The chapter's 2026-10-06 decision: the core ops are OCaml and return SEXP
   values — the interpreter's own AST shapes — with no JSON encode/decode in
   the hot path. These tests hold that decision to something mechanical:

   C1. core-ops: the op-list's 15 names are exactly [Tree_sexp.core_ops], and
       [Tree_sexp.run] is TOTAL — a bad arity, a bad path or an unknown op
       name is an ANSWER (:error bad-path), never an exception.
   C2. ocaml-sexp: every answer is built from VStr/VSymbol/VList/VPair/VBool/
       VInt/VFloat — checked structurally (the alist/dict shape callers
       already consume) and by identity (a body containing JSON braces comes
       back byte-identical, so nothing re-serialized it).
   C3. contracts through the binding: shallow refs by default (the
       268KB-for-89-nodes fix), with-body opt-in, and every listing carries
       {items,next,truncated,total-hint} with a round-tripping cursor.
   C4. concurrency through the binding: node-put with an expected hash is the
       CAS ("" = create only).
   C5. process: the inventory covers EVERY tree/* prim the image registers —
       read out of image/lib/prims_data.ml itself, so a newly registered prim
       cannot escape the classification — and [classify_prim] is total.

   No DB, no Eio: the forest is Tree_algebra.t. *)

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

(* Two folders under the garden root, then rows inside them (each row's
   immediate parent is a stored row — the algebra's children index is the
   label-parent, exactly what an ltree level read gives — so [validate] stays
   clean too). *)
let fixture () =
  let t =
    put_ok A.empty ~caller:alice ~path:root ~kind:"folder" ~body:"{}" ~now:now0 ()
  in
  let t =
    List.fold_left
      (fun t name ->
        put_ok t ~caller:alice ~path:(root ^ "." ^ name) ~kind:"folder"
          ~body:"{}" ~now:now0 ())
      t [ "todo"; "folder" ]
  in
  let t =
    List.fold_left
      (fun t i ->
        put_ok t ~caller:alice ~path:(root ^ ".todo.i" ^ string_of_int i)
          ~kind:"datum" ~type_name:"todo"
          ~body:(Printf.sprintf "{\"item_id\":\"i%d\"}" i) ~now:now0 ())
      t [ 1; 2; 3 ]
  in
  let t =
    put_ok t ~caller:alice ~path:(root ^ ".folder.f1") ~kind:"folder"
      ~body:"{}" ~now:now0 ()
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
    ~type_name:"sub" ~body:"{\"item_id\":\"leaf\"}" ~now:now0 ()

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

let t_bad_path_is_an_answer () =
  let v, _ = S.run A.empty ~caller:alice ~now:now0 "node-get" [ VStr "lib/junk" ] in
  Alcotest.(check string) "bad path" "bad-path" (err_kind v);
  let v, _ = S.run A.empty ~caller:alice ~now:now0 "node-get" [ VStr "data.u.bob.todo.x" ] in
  (* alice resolving bob's garden: DENIED, and distinct from missing. *)
  Alcotest.(check string) "denied" "denied" (err_kind v);
  let v, _ = S.run A.empty ~caller:bob ~now:now0 "node-get" [ VStr (root ^ ".todo.i9") ] in
  Alcotest.(check string) "denied before lookup" "denied" (err_kind v)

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
  let items =
    match field "items" l with
    | VList xs -> xs
    | _ -> Alcotest.fail "items is not a list"
  in
  Alcotest.(check int)
    (Printf.sprintf "four children (total-hint %d)" (int_of (field "total-hint" l)))
    4 (List.length items);
  List.iter
    (fun it ->
      Alcotest.(check (list string))
        "shallow ref keys" (keys it) [ "path"; "kind"; "type"; "hash" ])
    items;
  (* with-body is opt-in (4th arg). *)
  let v, _ =
    S.run t ~caller:alice ~now:now0 "children"
      [ VStr root; VInt 100L; VNil; VBool true ]
  in
  let items =
    match field "items" (ok_payload v) with VList xs -> xs | _ -> []
  in
  Alcotest.(check bool) "bodies present" true
    (List.for_all (fun it -> List.mem "body" (keys it)) items)

(* A walk that follows `next` yields every item exactly once. *)
let t_cursor_round_trip () =
  let t = fixture () in
  let rec walk cursor acc =
    let v, _ =
      S.run t ~caller:alice ~now:now0 "children"
        [ VStr root; VInt 2L; (match cursor with Some c -> VStr c | None -> VNil) ]
    in
    let l = ok_payload v in
    let paths =
      match field "items" l with
      | VList xs -> List.map (fun it -> str (field "path" it)) xs
      | _ -> []
    in
    let acc = List.rev_append paths acc in
    Alcotest.(check bool) "total-hint >= page" true
      (int_of (field "total-hint" l) >= List.length paths);
    match field "next" l with
    | VNil ->
        Alcotest.(check int) "last page total-hint is its own size" 2
          (int_of (field "total-hint" l));
        Alcotest.(check bool) "last page not truncated" false
          (bool_of (field "truncated" l));
        List.rev acc
    | VStr c ->
        Alcotest.(check bool) "page truncated" true (bool_of (field "truncated" l));
        walk (Some c) acc
    | _ -> Alcotest.fail "next is neither nil nor a cursor"
  in
  let got = walk None [] in
  let expected =
    [ root ^ ".folder.f1"; root ^ ".todo.i1"; root ^ ".todo.i2"; root ^ ".todo.i3" ]
  in
  Alcotest.(check (list string)) "one pass, every child once" expected got

(* Depth N = N levels below the path, uniformly. *)
let t_subtree_depth () =
  let t = fixture () in
  let count depth =
    let v, _ =
      S.run t ~caller:alice ~now:now0 "subtree" [ VStr root; VInt (Int64.of_int depth) ]
    in
    match field "items" (ok_payload v) with VList xs -> List.length xs | _ -> 0
  in
  Alcotest.(check int) "depth 1 = children" 4 (count 1);
  Alcotest.(check int) "depth 2 = children + grandchildren" 7 (count 2);
  Alcotest.(check int) "depth 3 = the leaf" 8 (count 3)

let t_count_and_find () =
  let t = fixture () in
  let v, _ = S.run t ~caller:alice ~now:now0 "count" [ VStr root; VStr "datum"; VStr "todo" ] in
  Alcotest.(check int) "four todos in the garden" 4 (int_of (ok_payload v));
  let v, _ =
    S.run t ~caller:alice ~now:now0 "find"
      [ VStr root; VStr "datum"; VStr "todo"; VStr ""; VInt 100L ]
  in
  let l = ok_payload v in
  Alcotest.(check int) "find page" 4
    (match field "items" l with VList xs -> List.length xs | _ -> 0);
  (* Cross-zone find without the capability is denied, not empty. *)
  let v, _ = S.run t ~caller:alice ~now:now0 "count" [ VNil; VNil; VNil ] in
  Alcotest.(check string) "cross-zone denied" "denied" (err_kind v)

let t_history_and_validate () =
  let v, t =
    S.run A.empty ~caller:alice ~now:now0 "node-put"
      [ VStr (root ^ ".todo.h1"); VStr "datum"; VStr "todo"; VStr "{\"v\":1}"; VNil ]
  in
  Alcotest.(check bool) "first put" true (is_ok_value v);
  let v, t =
    S.run t ~caller:alice ~now:(now0 +. 1.0) "node-put"
      [ VStr (root ^ ".todo.h1"); VStr "datum"; VStr "todo"; VStr "{\"v\":2}"; VNil ]
  in
  Alcotest.(check bool) "second put" true (is_ok_value v);
  let v, _ = S.run t ~caller:alice ~now:now0 "history" [ VStr (root ^ ".todo.h1") ] in
  let l = ok_payload v in
  let vs =
    match field "items" l with VList xs -> xs | _ -> Alcotest.fail "no items"
  in
  Alcotest.(check int) "one previous version" 1 (List.length vs);
  Alcotest.(check string) "the old body" "{\"v\":1}"
    (str (field "body" (List.hd vs)));
  let v, _ = S.run t ~caller:alice ~now:now0 "validate" [] in
  Alcotest.(check int) "clean forest" 0
    (match ok_payload v with VList ds -> List.length ds | _ -> 0)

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

let t_delete_and_move () =
  let t = fixture () in
  let v, t =
    S.run t ~caller:alice ~now:now0 "move"
      [ VStr (root ^ ".todo.i3"); VStr (root ^ ".folder.f1") ]
  in
  Alcotest.(check string) "moved" (root ^ ".folder.f1.i3") (str (ok_payload v));
  let v, t = S.run t ~caller:alice ~now:now0 "node-delete" [ VStr (root ^ ".folder.f1"); VBool true ] in
  Alcotest.(check bool) "recursive delete" true (is_ok_value v);
  let v, _ = S.run t ~caller:alice ~now:now0 "node-exists" [ VStr (root ^ ".folder.f1") ] in
  Alcotest.(check bool) "gone" false (bool_of (ok_payload v))

(* ---- C5: process inventory ---- *)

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
  let src = read_file (Filename.concat (repo_root 0 (Sys.getcwd ())) "image/lib/prims_data.ml") in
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

let () =
  Alcotest.run "tree_sexp"
    [ ( "core-ops"
      , [ Alcotest.test_case "the fifteen ops" `Quick t_core_ops_are_the_fifteen
        ; Alcotest.test_case "dispatcher is total" `Quick t_dispatcher_is_total
        ; Alcotest.test_case "bad path / denied are answers" `Quick
            t_bad_path_is_an_answer
        ; Alcotest.test_case "delete and move" `Quick t_delete_and_move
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
        ; Alcotest.test_case "count and find" `Quick t_count_and_find
        ; Alcotest.test_case "history and validate" `Quick t_history_and_validate
        ; Alcotest.test_case "CAS create-only + stale" `Quick t_put_if_create_only
        ] )
    ; ( "process"
      , [ Alcotest.test_case "inventory covers the rim" `Quick
            t_inventory_covers_the_rim
        ; Alcotest.test_case "classification is total" `Quick t_inventory_is_total
        ] )
    ]
