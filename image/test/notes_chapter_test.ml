(** Behavioral tests for pp/borge/notes.borg.

    Loads the REAL Nopales packages (libs/std, libs/html, libs/css,
    libs/structed, libs/outline, libs/bible, libs/roam, libs/notes, libs/todo)
    into the real Nopales evaluator backed by an in-memory tree_nodes and
    data_rows store (with transactional rollback and Document_subtype guards),
    and executes scripts/import_obsidian_notes.py against a temporary vault.

    Covers:
      1. outline-actions: full structed op set in notes/outline/apply-op +
         apply-op-sel, op=eval (child/sibling/body + (self doc slug) + roam
         reindex), refile (doc + heading target) / extract via POST dispatch,
         lazy refile modal (legacy eager builders removed).
      2. garden-import: real --dry-run CLI execution on a fixture vault,
         two-pass Pass 1 upsert -> Pass 2 roam/reindex order, bible sexp
         normalization, collision resolution, and round-trip into
         notes/doc/upsert-in + roam/backlinks.
      3. tree-cutover: tree-only notes/doc/* façade, write-then-sweep +
         transactional rollback, malformed outline refusal, no-note-parent
         guard, garden/ prefix stripping, habitat-book assert-note-target
         preservation, and absence of notes/light/* bindings.
      4. unified-todos: real libs/todo/lib.pp integration — todo/promote-node
         idempotency on origin_ref, todo/from-notes-items, todo/node/unpromoted
         non-duplication, and empty-id todo/list/get / todo/tree/get guards.
      5. notes-path-migration: honest status check confirming Tree_store.garden_root
         still emits data.note.u.<user> and the stanza remains in-progress. *)

open Pricklypear_lisp.Ast
module DS = Pricklypear_image_lib.Document_subtype
module TS = Pricklypear_image_lib.Tree_store

let contains_sub hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  m = 0 || go 0

let find_pp_dir () =
  let rec up n dir =
    if n > 10 then failwith "notes_chapter_test: pp dir not found"
    else
      let direct = Filename.concat dir "libs/notes/lib.pp" in
      let nested = Filename.concat dir "pp/libs/notes/lib.pp" in
      if Sys.file_exists direct then dir
      else if Sys.file_exists nested then Filename.concat dir "pp"
      else up (n + 1) (Filename.dirname dir)
  in
  up 0 (Sys.getcwd ())

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let drop_package_form src =
  src
  |> Pricklypear_image_lib.Loader.strip_line_comments
  |> Pricklypear_lisp.Reader.read_all
  |> List.filter (function App (Var "package", _) -> false | _ -> true)
  |> List.map Pricklypear_lisp.Reader.pp_expr
  |> String.concat "\n"

type tree_entry = {
  path : string;
  kind : string;
  type_name : string;
  body_json : string;
}

type row_entry = {
  id : string;
  type_name : string;
  fields_json : string;
}

type harness = {
  prims : Pricklypear_image_lib.Primitives.t;
  env : Pricklypear_lisp.Ast.env;
  pp_dir : string;
  whoami : string ref;
  req_method : string ref;
  req_params : (string * string) list ref;
  hx_req : bool ref;
  tree : (string, tree_entry) Hashtbl.t;
  rows : row_entry list ref;
  next_uuid : int ref;
  fail_heading_id : string option ref;
}

let json_assoc_str kvs key default =
  match List.assoc_opt key kvs with
  | Some (`String s) -> s
  | _ -> default

let body_obj_of_str s =
  try
    match Yojson.Safe.from_string s with
    | `Assoc kvs -> kvs
    | _ -> []
  with _ -> []

let node_to_json (e : tree_entry) : string =
  let body = try Yojson.Safe.from_string e.body_json with _ -> `Assoc [] in
  Yojson.Safe.to_string
    (`Assoc
      [
        ("v", `Int 1);
        ("kind", `String e.kind);
        ("path", `String e.path);
        ("type", `String e.type_name);
        ("body", body);
        ("author", `String "alice");
      ])

let str_arg = function
  | VStr s | VSymbol s -> s
  | VNil -> ""
  | v -> Pricklypear_lisp.Reader.pp_value v

let is_prefix ~prefix s =
  let np = String.length prefix and ns = String.length s in
  ns >= np && String.sub s 0 np = prefix

let is_subtree ~prefix p =
  p = prefix || is_prefix ~prefix:(prefix ^ ".") p

let folder_of_note_path ~root p =
  let pre = root ^ "." in
  if not (is_prefix ~prefix:pre p) then ""
  else
    let rest = String.sub p (String.length pre) (String.length p - String.length pre) in
    match List.rev (String.split_on_char '.' rest) with
    | [] | [ _ ] -> ""
    | _slug :: rev_dirs -> String.concat "/" (List.rev rev_dirs)

let snapshot_tree tbl =
  Hashtbl.fold (fun k v acc -> (k, v) :: acc) tbl []

let restore_tree tbl snap =
  Hashtbl.clear tbl;
  List.iter (fun (k, v) -> Hashtbl.replace tbl k v) snap

let make_harness () =
  let pp_dir = find_pp_dir () in
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  let env = Pricklypear_lisp.Env.create () in
  let whoami = ref "alice" in
  let req_method = ref "GET" in
  let req_params = ref [] in
  let hx_req = ref false in
  let tree = Hashtbl.create 64 in
  let rows = ref [] in
  let next_uuid = ref 0 in
  let fail_heading_id = ref None in

  let fresh_uuid_hex () =
    incr next_uuid;
    Printf.sprintf "00000000000040008000%012x" !next_uuid
  in
  let fresh_uuid () =
    let h = fresh_uuid_hex () in
    Printf.sprintf "%s-%s-%s-%s-%s"
      (String.sub h 0 8) (String.sub h 8 4) (String.sub h 12 4)
      (String.sub h 16 4) (String.sub h 20 12)
  in
  let garden () = TS.garden_root ~user:!whoami in
  let sorted_tree_matches pred =
    Hashtbl.fold
      (fun _ e acc -> if pred e then e :: acc else acc)
      tree []
    |> List.sort (fun a b -> String.compare a.path b.path)
  in
  let build_outline_json_for note_path note_title root_body =
    let headings =
      sorted_tree_matches (fun e ->
          e.kind = "heading" && is_prefix ~prefix:(note_path ^ ".h.") e.path)
    in
    let rec build_children parent_prefix =
      let hpre = parent_prefix ^ ".h." in
      headings
      |> List.filter (fun h ->
             is_prefix ~prefix:hpre h.path
             &&
             let tail =
               String.sub h.path (String.length hpre)
                 (String.length h.path - String.length hpre)
             in
             not (String.contains tail '.'))
      |> List.map (fun h ->
             let kvs = body_obj_of_str h.body_json in
             `List
               [
                 `String (json_assoc_str kvs "id" "");
                 `String (json_assoc_str kvs "title" "");
                 `String (json_assoc_str kvs "body" "");
                 `String (json_assoc_str kvs "todo" "");
                 `List (build_children h.path);
               ])
    in
    Yojson.Safe.to_string
      (`List
        [
          `String "root";
          `String note_title;
          `String root_body;
          `String "";
          `List (build_children note_path);
        ])
  in
  let reg name fn =
    Pricklypear_image_lib.Primitives.register_sync prims name fn
  in
  reg "load-string" (fun args ->
      match args with
      | [ s ] ->
          let forms = Pricklypear_lisp.Reader.read_all (str_arg s) in
          List.fold_left
            (fun _ f ->
              Pricklypear_lisp.Eval.eval
                ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:2_000_000 ())
                ~prims:Pricklypear_lisp.Eval.empty_prims env f)
            VNil forms
      | _ -> VNil);
  reg "get" (fun args ->
      match args with
      | [ ty; id ] -> (
          let t = str_arg ty and i = str_arg id in
          match
            List.find_opt (fun r -> r.type_name = t && r.id = i) !rows
          with
          | Some r -> VPair (VStr r.id, VStr r.fields_json)
          | None -> VNil)
      | _ -> VNil);
  reg "whoami" (fun _ -> VStr !whoami);
  reg "random-uuid" (fun _ -> VStr (fresh_uuid ()));
  reg "request-method" (fun _ -> VStr !req_method);
  reg "request-param" (fun args ->
      match args with
      | [ k ] -> (
          match List.assoc_opt (str_arg k) !req_params with
          | Some v -> VStr v
          | None -> VNil)
      | _ -> VNil);
  reg "hx-request?" (fun _ -> VBool !hx_req);
  reg "render-html" (fun args ->
      match args with [ v ] -> VStr (str_arg v) | _ -> VStr "");
  reg "redirect" (fun args ->
      match args with [ v ] -> VStr ("redirect:" ^ str_arg v) | _ -> VStr "");
  reg "tree/garden-root" (fun args ->
      let u = match args with [ u ] -> str_arg u | _ -> !whoami in
      VStr (TS.garden_root ~user:u));
  reg "tree/path-label" (fun args ->
      match args with
      | [ s ] -> VStr (TS.path_label (str_arg s))
      | _ -> VStr "x");
  reg "node-path" (fun args ->
      match args with
      | [ ty; id ] ->
          let t = str_arg ty and i = str_arg id in
          VStr (Printf.sprintf "data.u.%s.%s.%s" (TS.enc_label !whoami) (TS.enc_label t) i)
      | _ -> VStr "");
  reg "tree/get" (fun args ->
      match args with
      | [ p ] -> (
          match Hashtbl.find_opt tree (str_arg p) with
          | Some e -> VStr (node_to_json e)
          | None -> VNil)
      | _ -> VNil);
  reg "tree/upsert" (fun args ->
      let path, kind, type_name, body_json =
        match args with
        | [ p; k; t; b ] ->
            ( str_arg p,
              str_arg k,
              str_arg t,
              Pricklypear_image_lib.Prims_db_common.json_body ~ctx:"tree/upsert" b )
        | _ -> ("", "", "", "{}")
      in
      (match DS.refuse_note_write_on_body ~path ~kind ~type_name ~body_json with
      | Error msg ->
          raise (Interp_error (Prim_error ("tree/upsert", msg, "wrong-subtype")))
      | Ok () -> ());
      (match !fail_heading_id with
      | Some bad_id when kind = "heading" ->
          let kvs = body_obj_of_str body_json in
          if json_assoc_str kvs "id" "" = bad_id then
            raise
              (Interp_error
                 (Prim_error ("tree/upsert", "injected mid-write failure", "db-error")))
      | _ -> ());
      let final_path =
        if String.length path >= 4
           && String.sub path (String.length path - 4) 4 = ".new"
        then
          String.sub path 0 (String.length path - 4) ^ "." ^ fresh_uuid_hex ()
        else path
      in
      Hashtbl.replace tree final_path
        { path = final_path; kind; type_name; body_json };
      VStr final_path);
  reg "tree/delete" (fun args ->
      let path, rec_flag =
        match args with
        | [ p ] -> (str_arg p, false)
        | [ p; r ] -> (str_arg p, str_arg r = "recursive")
        | _ -> ("", false)
      in
      let count = ref 0 in
      if rec_flag then (
        let targets = sorted_tree_matches (fun e -> is_subtree ~prefix:path e.path) in
        List.iter
          (fun e ->
            Hashtbl.remove tree e.path;
            incr count)
          targets)
      else if Hashtbl.mem tree path then (
        Hashtbl.remove tree path;
        incr count);
      VStr (Printf.sprintf "{\"deleted\":%d}" !count));
  reg "tree/move" (fun args ->
      match args with
      | [ old_p; new_p ] ->
          let op = str_arg old_p and np = str_arg new_p in
          let targets = sorted_tree_matches (fun e -> is_subtree ~prefix:op e.path) in
          List.iter
            (fun e ->
              Hashtbl.remove tree e.path;
              let suffix =
                String.sub e.path (String.length op)
                  (String.length e.path - String.length op)
              in
              let moved = np ^ suffix in
              Hashtbl.replace tree moved { e with path = moved })
            targets;
          VStr np
      | _ -> VNil);
  reg "tree/list" (fun args ->
      let prefix, depth_opt, limit, type_filter =
        match args with
        | [ p ] -> (str_arg p, None, 50000, None)
        | [ p; VInt d ] -> (str_arg p, Some (Int64.to_int d), 50000, None)
        | [ p; VInt d; VInt n ] ->
            (str_arg p, Some (Int64.to_int d), Int64.to_int n, None)
        | [ p; VInt d; VInt n; tf ] ->
            (str_arg p, Some (Int64.to_int d), Int64.to_int n, Some (str_arg tf))
        | _ -> ("", None, 50000, None)
      in
      let pre_dot = prefix ^ "." in
      let hits =
        sorted_tree_matches (fun e ->
            (match type_filter with
            | Some tf -> e.type_name = tf || e.kind = tf
            | None -> true)
            &&
            match depth_opt with
            | Some 1 ->
                is_prefix ~prefix:pre_dot e.path
                &&
                let tail =
                  String.sub e.path (String.length pre_dot)
                    (String.length e.path - String.length pre_dot)
                in
                not (String.contains tail '.')
            | _ -> is_subtree ~prefix e.path)
      in
      let rec take k xs =
        match (k, xs) with
        | 0, _ | _, [] -> []
        | n, x :: rest -> VStr (node_to_json x) :: take (n - 1) rest
      in
      VList (take limit hits));
  reg "tree/subtree" (fun args ->
      let prefix, limit =
        match args with
        | [ p ] -> (str_arg p, 50000)
        | [ p; VInt n ] -> (str_arg p, Int64.to_int n)
        | _ -> ("", 50000)
      in
      let hits = sorted_tree_matches (fun e -> is_subtree ~prefix e.path) in
      let rec take k xs =
        match (k, xs) with
        | 0, _ | _, [] -> []
        | n, x :: rest -> VStr (node_to_json x) :: take (n - 1) rest
      in
      VList (take limit hits));
  reg "tree/list-kind" (fun args ->
      let prefix, kind, limit =
        match args with
        | [ p; k ] -> (str_arg p, str_arg k, 2000)
        | [ p; k; VInt n ] -> (str_arg p, str_arg k, Int64.to_int n)
        | _ -> ("", "", 2000)
      in
      let hits =
        sorted_tree_matches (fun e -> is_subtree ~prefix e.path && e.kind = kind)
      in
      let rec take k xs =
        match (k, xs) with
        | 0, _ | _, [] -> []
        | n, x :: rest -> VStr (node_to_json x) :: take (n - 1) rest
      in
      VList (take limit hits));
  reg "tree/find-by" (fun args ->
      let kind_arg, field, value, limit, prefix =
        match args with
        | [ k; f; v ] -> (str_arg k, str_arg f, str_arg v, 50, garden ())
        | [ k; f; v; VInt n ] ->
            (str_arg k, str_arg f, str_arg v, Int64.to_int n, garden ())
        | [ k; f; v; VInt n; p ] ->
            (str_arg k, str_arg f, str_arg v, Int64.to_int n, str_arg p)
        | _ -> ("", "", "", 50, garden ())
      in
      let hits =
        sorted_tree_matches (fun e ->
            (kind_arg = "" || e.kind = kind_arg)
            && is_subtree ~prefix e.path
            &&
            let kvs = body_obj_of_str e.body_json in
            List.assoc_opt field kvs = Some (`String value))
      in
      let rec take k xs =
        match (k, xs) with
        | 0, _ | _, [] -> []
        | n, x :: rest -> VStr (node_to_json x) :: take (n - 1) rest
      in
      VList (take limit hits));
  reg "tree/subtree" (fun args ->
      let prefix, limit =
        match args with
        | [ p ] -> (str_arg p, 50000)
        | [ p; VInt n ] -> (str_arg p, Int64.to_int n)
        | _ -> ("", 50000)
      in
      let hits = sorted_tree_matches (fun e -> is_subtree ~prefix e.path) in
      let rec take k xs =
        match (k, xs) with
        | 0, _ | _, [] -> []
        | n, x :: rest -> VStr (node_to_json x) :: take (n - 1) rest
      in
      VList (take limit hits));
  reg "tree/list-kind" (fun args ->
      let prefix, kind, limit =
        match args with
        | [ p; k ] -> (str_arg p, str_arg k, 2000)
        | [ p; k; VInt n ] -> (str_arg p, str_arg k, Int64.to_int n)
        | _ -> ("", "", 2000)
      in
      let hits =
        sorted_tree_matches (fun e -> is_subtree ~prefix e.path && e.kind = kind)
      in
      let rec take k xs =
        match (k, xs) with
        | 0, _ | _, [] -> []
        | n, x :: rest -> VStr (node_to_json x) :: take (n - 1) rest
      in
      VList (take limit hits));
  let note_index ~with_outline args =
    let prefix =
      match args with p :: _ -> str_arg p | [] -> garden ()
    in
    let root = garden () in
    let notes =
      sorted_tree_matches (fun e -> e.kind = "note" && is_subtree ~prefix e.path)
    in
    VList
      (List.map
         (fun e ->
           let kvs = body_obj_of_str e.body_json in
           let uuid = json_assoc_str kvs "uuid" e.path in
           let title = json_assoc_str kvs "title" "" in
           let root_body = json_assoc_str kvs "body" "" in
           let outline_str =
             if with_outline then build_outline_json_for e.path title root_body
             else "[]"
           in
           let fields =
             Yojson.Safe.to_string
               (`Assoc
                 [
                   ("slug", `String (json_assoc_str kvs "slug" ""));
                   ("title", `String title);
                   ("tags", `String (json_assoc_str kvs "tags" ""));
                   ("kind", `String (json_assoc_str kvs "kind" "note"));
                   ("day", `String (json_assoc_str kvs "day" ""));
                   ("vis", `String (json_assoc_str kvs "vis" "private"));
                   ("folder", `String (folder_of_note_path ~root e.path));
                   ("_path", `String e.path);
                   ("outline", `String outline_str);
                 ])
           in
           VPair (VStr uuid, VStr fields))
         notes)
  in
  reg "tree/note-index" (note_index ~with_outline:false);
  reg "tree/note-index-full" (note_index ~with_outline:true);
  reg "tree/children-html" (fun args ->
      let prefix = match args with p :: _ -> str_arg p | [] -> garden () in
      VStr (Printf.sprintf "<ul class=\"tree-items\" data-prefix=\"%s\"></ul>" prefix));
  reg "tree/search-text" (fun args ->
      let prefix, needle =
        match args with
        | [ n ] | [ n; VInt _ ] -> (garden (), str_arg n)
        | [ p; n ] | [ p; n; VInt _ ] -> (str_arg p, str_arg n)
        | _ -> (garden (), "")
      in
      let q = String.lowercase_ascii needle in
      let hits =
        sorted_tree_matches (fun e ->
            e.kind = "note" && is_subtree ~prefix e.path
            && contains_sub (String.lowercase_ascii e.body_json) q)
        |> List.map (fun e ->
               let kvs = body_obj_of_str e.body_json in
               VStr
                 (Yojson.Safe.to_string
                    (`Assoc
                      [
                        ("slug", `String (json_assoc_str kvs "slug" ""));
                        ("title", `String (json_assoc_str kvs "title" ""));
                        ("node_id", `String "");
                        ("header_path", `String "");
                        ("matched", `String "title");
                      ])))
      in
      VList hits);
  reg "create" (fun args ->
      match args with
      | [ ty; fields ] ->
          let id = fresh_uuid () in
          let fields_json =
            Pricklypear_image_lib.Prims_db_common.json_body ~ctx:"create" fields
          in
          rows := !rows @ [ { id; type_name = str_arg ty; fields_json } ];
          VStr id
      | _ -> VNil);
  reg "update" (fun args ->
      match args with
      | [ ty; id; fields ] ->
          let t = str_arg ty and i = str_arg id in
          let f =
            Pricklypear_image_lib.Prims_db_common.json_body ~ctx:"update" fields
          in
          rows :=
            List.map
              (fun r ->
                if r.type_name = t && r.id = i then { r with fields_json = f } else r)
              !rows;
          VStr i
      | _ -> VNil);
  reg "delete" (fun args ->
      match args with
      | [ ty; id ] ->
          let t = str_arg ty and i = str_arg id in
          rows := List.filter (fun r -> not (r.type_name = t && r.id = i)) !rows;
          VBool true
      | _ -> VBool false);
  reg "rows" (fun args ->
      match args with
      | ty :: _ ->
          let t = str_arg ty in
          VList
            (List.filter_map
               (fun r ->
                 if r.type_name = t then Some (VPair (VStr r.id, VStr r.fields_json))
                 else None)
               !rows)
      | [] -> VList []);
  reg "find-rows" (fun args ->
      match args with
      | ty :: field :: value :: _ ->
          let t = str_arg ty and f = str_arg field and v = str_arg value in
          VList
            (List.filter_map
               (fun r ->
                 if r.type_name = t then
                   let kvs = body_obj_of_str r.fields_json in
                   if List.assoc_opt f kvs = Some (`String v) then
                     Some (VPair (VStr r.id, VStr r.fields_json))
                   else None
                 else None)
               !rows)
      | _ -> VList []);
  reg "__with_transaction__" (fun args ->
      match args with
      | [ VLambda _ as fn ] ->
          let t_snap = snapshot_tree tree in
          let r_snap = !rows in
          (try
             Pricklypear_lisp.Eval.apply
               ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:2_000_000 ())
               ~prims:Pricklypear_lisp.Eval.empty_prims fn []
           with ex ->
             restore_tree tree t_snap;
             rows := r_snap;
             raise ex)
      | _ -> VNil);

  Hashtbl.iter
    (fun name _ -> Pricklypear_lisp.Env.define env name (VPrim name))
    prims;
  let libs_dir = Filename.concat pp_dir "libs" in
  Unix.putenv "PP_LIBS_DIR" libs_dir;
  let h =
    {
      prims;
      env;
      pp_dir;
      whoami;
      req_method;
      req_params;
      hx_req;
      tree;
      rows;
      next_uuid;
      fail_heading_id;
    }
  in
  let load_pkg pkg =
    let path = Filename.concat (Filename.concat libs_dir pkg) "lib.pp" in
    let src = drop_package_form (read_file path) in
    let forms = Pricklypear_lisp.Reader.read_all src in
    Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
        List.iter
          (fun expr ->
            ignore
              (Pricklypear_lisp.Eval.eval
                 ~prims:Pricklypear_lisp.Eval.empty_prims h.env
                 ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:2_000_000 ())
                 expr))
          forms)
  in
  List.iter load_pkg
    [ "std"; "html"; "css"; "structed"; "outline"; "bible"; "roam"; "notes"; "todo" ];
  h

let eval_in (h : harness) (code : string) : value =
  Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
      Pricklypear_lisp.Eval.eval_string_direct
        ~prims:Pricklypear_lisp.Eval.empty_prims h.env
        ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:2_000_000 ())
        code)

let eval_checked (h : harness) (code : string) : value =
  try eval_in h code
  with Interp_error e ->
    Alcotest.failf "Interp_error: %s\n  in: %s"
      (Pricklypear_lisp.Ast.pp_interp_error e) code

let eval_str (h : harness) (code : string) : string =
  match eval_checked h code with
  | VStr s -> s
  | v -> Alcotest.failf "expected VStr, got %s" (Pricklypear_lisp.Reader.pp_value v)

let eval_pp (h : harness) (code : string) : string =
  Pricklypear_lisp.Reader.pp_value (eval_checked h code)

(* ====================================================================
   1. outline-actions
   ==================================================================== *)

let test_outline_actions_ops () =
  let h = make_harness () in
  (* Build a tree via real outline/node* and exercise EVERY structed op
     through notes/outline/apply-op and notes/outline/apply-op-sel. *)
  ignore
    (eval_checked h
       {|(define __oa_t
           (outline/node* "root" "Root" "" ""
             (list
               (outline/node* "n1" "First" "b1" ""
                 (list (outline/node* "n1a" "SubA" "" "" (list))))
               (outline/node* "n2" "Second" "b2" ""
                 (list (outline/node* "n2a" "SubB" "" "" (list))))
               (outline/node* "n3" "Third" "b3" "" (list)))))|});
  (* wrap returns (new-tree new-wrap-id) and selects the new Group parent *)
  let wrap_sel =
    match eval_checked h {|(notes/outline/apply-op-sel "s" __oa_t "wrap" "n1")|} with
    | VList [ wrapped_t; sel ] ->
        Pricklypear_lisp.Env.define h.env "__oa_w" wrapped_t;
        str_arg sel
    | _ -> Alcotest.fail "expected (tree sel) pair from wrap"
  in
  Alcotest.(check bool) "wrap creates new group id" true (wrap_sel <> "n1" && wrap_sel <> "root");
  Alcotest.(check string) "wrap puts n1 under Group" "Group"
    (eval_str h {|(outline/title (car (outline/kids __oa_w)))|});
  (* splice unwraps that Group back and selects its first child n1 *)
  let splice_res =
    eval_checked h
      (Printf.sprintf
         {|(notes/outline/apply-op-sel "s" __oa_w "splice" %S)|} wrap_sel)
  in
  (match splice_res with
  | VList [ new_t; sel ] ->
      Alcotest.(check string) "splice restores sel to n1" "n1" (str_arg sel);
      let titles =
        Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
            Pricklypear_lisp.Eval.apply
              ~budget:(Pricklypear_lisp.Eval.make_budget ())
              ~prims:Pricklypear_lisp.Eval.empty_prims
              (eval_checked h "(lambda (tr) (list/map outline/title (outline/kids tr)))")
              [ new_t ])
      in
      Alcotest.(check string) "splice restores top-level kids"
        {|("First" "Second" "Third")|}
        (Pricklypear_lisp.Reader.pp_value titles)
  | _ -> Alcotest.fail "expected (tree sel) pair from apply-op-sel");
  (* slurp-forward / barf-forward / slurp-backward / barf-backward *)
  ignore (eval_checked h {|(define __oa_sf (notes/outline/apply-op "s" __oa_t "slurp-forward" "n1"))|});
  Alcotest.(check string) "slurp-forward pulls n2 into n1 kids"
    {|("n1a" "n2")|}
    (eval_pp h {|(list/map outline/id (outline/kids (outline/find __oa_sf "n1")))|});
  ignore (eval_checked h {|(define __oa_bf (notes/outline/apply-op "s" __oa_sf "barf-forward" "n1"))|});
  Alcotest.(check string) "barf-forward restores n2 as sibling"
    {|("n1" "n2" "n3")|}
    (eval_pp h {|(list/map outline/id (outline/kids __oa_bf))|});
  ignore (eval_checked h {|(define __oa_sb (notes/outline/apply-op "s" __oa_t "slurp-backward" "n2"))|});
  Alcotest.(check string) "slurp-backward pulls n1 into n2 kids"
    {|("n1" "n2a")|}
    (eval_pp h {|(list/map outline/id (outline/kids (outline/find __oa_sb "n2")))|});
  ignore (eval_checked h {|(define __oa_bb (notes/outline/apply-op "s" __oa_sb "barf-backward" "n2"))|});
  Alcotest.(check string) "barf-backward restores n1 before n2"
    {|("n1" "n2" "n3")|}
    (eval_pp h {|(list/map outline/id (outline/kids __oa_bb))|});
  (* transpose swaps n1 and n2; raise lifts n1a next to n1 *)
  Alcotest.(check string) "transpose swaps siblings"
    {|("n2" "n1" "n3")|}
    (eval_pp h {|(list/map outline/id (outline/kids (notes/outline/apply-op "s" __oa_t "transpose" "n1")))|});
  Alcotest.(check string) "raise replaces parent n1 with n1a"
    {|("n1a" "n2" "n3")|}
    (eval_pp h {|(list/map outline/id (outline/kids (notes/outline/apply-op "s" __oa_t "raise" "n1a")))|});
  (* cycle-todo + archive + unarchive + set-title/body *)
  h.req_params := [ ("title", "Renamed"); ("body", "Updated body") ];
  Alcotest.(check string) "cycle-todo sets TODO" "TODO"
    (eval_str h {|(outline/todo (outline/find (notes/outline/apply-op "s" __oa_t "cycle-todo" "n1") "n1"))|});
  Alcotest.(check string) "archive marks node archived" "ARCHIVED"
    (eval_str h {|(outline/todo (outline/find (notes/outline/apply-op "s" __oa_t "archive" "n1") "n1"))|});
  Alcotest.(check string) "set-title updates title" "Renamed"
    (eval_str h {|(outline/title (outline/find (notes/outline/apply-op "s" __oa_t "set-title" "n1") "n1"))|});
  Alcotest.(check string) "set-body updates body" "Updated body"
    (eval_str h {|(outline/body (outline/find (notes/outline/apply-op "s" __oa_t "set-body" "n1") "n1"))|})

let test_outline_actions_eval_and_refile () =
  let h = make_harness () in
  ignore
    (eval_checked h
       {|(seq
           (notes/doc/upsert-in "target-doc" "Target"
             (outline/node* "root" "Target" "" ""
               (list (outline/node* "dst-h" "Bucket" "" "" (list))))
             "" "note" "" "")
           (notes/doc/upsert-in "src-doc" "Source"
             (outline/node* "root" "Source" "" ""
               (list
                 (outline/node* "h1" "Topic" "initial" "" (list))
                 (outline/node* "h2" "Extractable" "details" ""
                   (list (outline/node* "h2a" "Child" "" "" (list))))))
             "tag1" "note" "" ""))|});
  (* op=eval target=child binds (self doc slug) *)
  h.req_params :=
    [
      ("slug", "src-doc");
      ("op", "eval");
      ("node-id", "h1");
      ("target", "child");
      ("expr", {|(string-append slug ":" (outline/title self) ":" (notes/doc/title doc))|});
    ];
  let html_child = eval_str h {|(notes/outline/node-op)|} in
  Alcotest.(check bool) "eval child renders spliced node" true
    (contains_sub html_child "src-doc:Topic:Source");
  Alcotest.(check bool) "node-op emits OOB selected id" true
    (contains_sub html_child "hx-swap-oob=\"true\"");
  (* op=eval target=body with [[target-doc]] triggers roam/reindex uuid edge *)
  h.req_params :=
    [
      ("slug", "src-doc");
      ("op", "eval");
      ("node-id", "h1");
      ("target", "body");
      ("expr", {|"See [[target-doc]]"|});
    ];
  ignore (eval_str h {|(notes/outline/node-op)|});
  Alcotest.(check string) "body eval reindexed uuid backlink" "src-doc"
    (eval_str h {|(car (car (roam/backlinks "target-doc")))|});
  (* POST action=refile with dst_node_id moves h1 under dst-h in target-doc *)
  h.req_method := "POST";
  h.req_params :=
    [
      ("action", "refile");
      ("src_slug", "src-doc");
      ("node_id", "h1");
      ("dst_slug", "target-doc");
      ("dst_node_id", "dst-h");
    ];
  Alcotest.(check string) "POST refile redirects back to src"
    "redirect:/notes?slug=src-doc" (eval_str h {|(notes/ui/handle-post)|});
  Alcotest.(check string) "refile moved h1 under dst-h" "Topic"
    (eval_str h {|(outline/title (car (outline/kids (outline/find (notes/doc/outline (notes/doc/get "target-doc")) "dst-h"))))|});
  Alcotest.(check bool) "refile removed h1 from src-doc" true
    (eval_pp h {|(outline/find (notes/doc/outline (notes/doc/get "src-doc")) "h1")|} = "()");
  (* POST action=extract creates new note and removes h2 from src-doc *)
  h.req_params :=
    [
      ("action", "extract");
      ("src_slug", "src-doc");
      ("node_id", "h2");
    ];
  let ext_redir = eval_str h {|(notes/ui/handle-post)|} in
  Alcotest.(check string) "POST extract redirects to new slug"
    "redirect:/notes?slug=Extractable" ext_redir;
  Alcotest.(check string) "extracted note keeps children" "Child"
    (eval_str h {|(outline/title (car (outline/kids (notes/doc/outline (notes/doc/get "Extractable")))))|});
  Alcotest.(check bool) "extract removed h2 from src-doc" true
    (eval_pp h {|(outline/find (notes/doc/outline (notes/doc/get "src-doc")) "h2")|} = "()");
  (* Lazy typeahead refile modal; O(n) eager builders are removed *)
  let modal_html = eval_str h {|(notes/ui/refile-modal-body "src-doc")|} in
  Alcotest.(check bool) "refile modal targets notes-search?mode=refile" true
    (contains_sub modal_html "/partials/notes-search?mode=refile&amp;src=src-doc"
     || contains_sub modal_html "/partials/notes-search?mode=refile&src=src-doc");
  let notes_src = read_file (Filename.concat h.pp_dir "libs/notes/lib.pp") in
  List.iter
    (fun removed ->
      Alcotest.(check bool) (removed ^ " removed") false
        (contains_sub notes_src ("(define " ^ removed)))
    [ "notes/refile-form"; "notes/refile-options"; "notes/refile/form"; "notes/refile/options" ]

(* ====================================================================
   2. garden-import
   ==================================================================== *)

let with_temp_dir fn =
  let base = Filename.get_temp_dir_name () in
  let dir = Filename.concat base (Printf.sprintf "pp_notes_vault_%d_%d" (Unix.getpid ()) (Random.int 100000)) in
  Unix.mkdir dir 0o755;
  let rec rm_rf p =
    if Sys.is_directory p then (
      Array.iter (fun f -> rm_rf (Filename.concat p f)) (Sys.readdir p);
      Unix.rmdir p)
    else Sys.remove p
  in
  Fun.protect ~finally:(fun () -> if Sys.file_exists dir then rm_rf dir) (fun () -> fn dir)

let write_file path content =
  let rec ensure_dir d =
    if d <> "" && d <> "/" && not (Sys.file_exists d) then (
      ensure_dir (Filename.dirname d);
      Unix.mkdir d 0o755)
  in
  ensure_dir (Filename.dirname path);
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc content)

let run_cmd_capture cmd =
  let ic = Unix.open_process_in cmd in
  let buf = Buffer.create 1024 in
  Fun.protect
    ~finally:(fun () -> ())
    (fun () ->
      (try
         while true do
           Buffer.add_string buf (input_line ic);
           Buffer.add_char buf '\n'
         done
       with End_of_file -> ());
      let st = Unix.close_process_in ic in
      (st, Buffer.contents buf))

let test_garden_import_real_script_and_roundtrip () =
  let h = make_harness () in
  let script = Filename.concat h.pp_dir "scripts/import_obsidian_notes.py" in
  with_temp_dir (fun vault ->
      write_file (Filename.concat vault ".obsidian/app.json") "{}";
      write_file (Filename.concat vault "EXPORT/skip.md") "# Should Skip\n";
      write_file (Filename.concat vault "reading/paper.tex") "\\documentclass{article}\n";
      write_file (Filename.concat vault "reading/hosea.md")
        "---\ntitle: Hosea Study\norg_id: org-123\ntags:\n  - prophet\n  - scripture\n---\nPreamble line.\n\n# Covenant\nSee [[bible:Hosea4:6]] and [[bible:Hosea4:6|Hosea 4:6]].\n\n## Link\nPoints forward to [[Target Note|target]].\n";
      write_file (Filename.concat vault "reading/target-note.md")
        "# Target\nReached from Hosea.\n";
      write_file (Filename.concat vault "Diary/2026-12-05.md")
        "# Morning\nDaily reflection.\n";
      write_file (Filename.concat vault "alpha/dup.md") "# Alpha Dup\nA\n";
      write_file (Filename.concat vault "beta/dup.md") "# Beta Dup\nB\n";

      (* Run real --dry-run CLI *)
      let st, out =
        run_cmd_capture
          (Printf.sprintf "python3 %s --vault %s --dry-run"
             (Filename.quote script) (Filename.quote vault))
      in
      Alcotest.(check bool) "dry-run exits 0" true (st = Unix.WEXITED 0);
      Alcotest.(check bool) "md_files=5 (skips .obsidian/EXPORT/.tex)" true
        (contains_sub out "md_files=5");
      Alcotest.(check bool) "slug_collisions_resolved=1" true
        (contains_sub out "slug_collisions_resolved=1");
      Alcotest.(check bool) "bible_sexps≈2" true
        (contains_sub out "bible_sexps≈2");

      (* Exercise Python script's real 2-pass order and generated Lisp upserts *)
      let calls_file = Filename.concat vault "_calls.json" in
      let py_driver =
        Printf.sprintf
          {|python3 -c '
import importlib.util, json, sys
from pathlib import Path
spec = importlib.util.spec_from_file_location("imp", %S)
imp = importlib.util.module_from_spec(spec)
sys.modules["imp"] = imp
spec.loader.exec_module(imp)
vault = Path(%S)
calls = []
class SpyClient:
    def __init__(self, *a, **kw): pass
    def eval(self, expr):
        calls.append(expr)
        return "ok"
imp.EvalClient = SpyClient
sys.argv = ["imp", "--vault", str(vault), "--apply"]
rc = imp.main()
assert rc == 0, f"rc={rc}"
Path(%S).write_text(json.dumps(calls))
'|}
          script vault calls_file
      in
      let st2, _ = run_cmd_capture py_driver in
      Alcotest.(check bool) "spy apply exits 0" true (st2 = Unix.WEXITED 0);
      let exprs =
        match Yojson.Safe.from_string (read_file calls_file) with
        | `List xs -> List.filter_map (function `String s -> Some s | _ -> None) xs
        | _ -> Alcotest.fail "expected JSON list of eval expressions"
      in
      (* Verify Pass 1 upserts ALL notes before Pass 2 calls roam/reindex *)
      let upsert_indices = ref [] in
      let reindex_indices = ref [] in
      List.iteri
        (fun i e ->
          if contains_sub e "(notes/doc/upsert-in " then upsert_indices := i :: !upsert_indices;
          if contains_sub e "(roam/reindex " then reindex_indices := i :: !reindex_indices)
        exprs;
      Alcotest.(check int) "5 pass-1 upserts" 5 (List.length !upsert_indices);
      Alcotest.(check int) "5 pass-2 reindexes" 5 (List.length !reindex_indices);
      let max_upsert = List.fold_left max (-1) !upsert_indices in
      let min_reindex = List.fold_left min max_int !reindex_indices in
      Alcotest.(check bool) "every Pass 1 upsert finishes before any Pass 2 reindex"
        true (max_upsert < min_reindex);

      (* Execute every emitted expression in the REAL Nopales interpreter *)
      List.iter
        (fun expr ->
          if not (contains_sub expr "(load-library ") then ignore (eval_checked h expr))
        exprs;
      (* Verify imported notes landed under garden/, bible sexps preserved,
         and forward wiki link [[target_note]] resolved to a UUID backlink! *)
      Alcotest.(check string) "hosea stored under garden/reading" "garden/reading"
        (eval_str h {|(notes/doc/row-folder (notes/doc/row "hosea"))|});
      Alcotest.(check string) "garden/ prefix stripped in top-folder" "reading"
        (eval_str h {|(notes/ui/top-folder (notes/doc/row-folder (notes/doc/row "hosea")))|});
      Alcotest.(check string) "Diary note imported with kind=daily" "daily"
        (eval_str h {|(notes/doc/kind (notes/doc/get "2026_12_05"))|});
      Alcotest.(check string) "bible sexp preserved in Covenant body"
        "See (bible Hosea 4 6) and (bible Hosea 4 6 \"Hosea 4:6\")."
        (eval_str h {|(outline/body (outline/find (notes/doc/outline (notes/doc/get "hosea")) "c1"))|});
      Alcotest.(check string) "forward wiki link resolved in pass 2" "hosea"
        (eval_str h {|(car (car (roam/backlinks "target_note")))|}))

(* ====================================================================
   3. tree-cutover
   ==================================================================== *)

let test_tree_cutover_contracts () =
  let h = make_harness () in
  (* No notes/light/* bindings remain in libs/notes/lib.pp *)
  let notes_src = read_file (Filename.concat h.pp_dir "libs/notes/lib.pp") in
  Alcotest.(check bool) "no notes/light/* definitions remain" false
    (contains_sub notes_src "(define notes/light/");
  (* notes/doc/row is strictly tree-only: ignore legacy data_rows row *)
  h.rows := [ { id = "legacy-id"; type_name = "note"; fields_json = {|{"slug":"legacy-only","title":"Legacy"}|} } ];
  Alcotest.(check string) "notes/doc/row ignores legacy data_rows" "()"
    (eval_pp h {|(notes/doc/row "legacy-only")|});
  (* Seed note with headings a, b *)
  ignore
    (eval_checked h
       {|(notes/doc/upsert-in "cutover-note" "Cutover"
           (outline/node* "root" "Cutover" "root body" ""
             (list
               (outline/node* "a" "Alpha" "one" "" (list))
               (outline/node* "b" "Beta" "two" "" (list))))
           "" "note" "" "wiki")|});
  Alcotest.(check string) "notes/doc/path resolves foldered note"
    "data.note.u.alice.wiki.cutover_note"
    (eval_str h {|(notes/doc/path "cutover-note")|});
  (* Malformed outline is refused BEFORE touching existing headings *)
  let malformed_raised =
    try
      ignore
        (eval_in h
           {|(notes/doc/upsert-in "cutover-note" "Cutover"
               (outline/node* "root" "Cutover" "bad" "" (list (list "short")))
               "" "note" "" "wiki")|});
      false
    with
    | Interp_error (User_error (_, "bad-outline")) -> true
    | Interp_error e ->
        Alcotest.failf "unexpected Interp_error on malformed outline: %s"
          (Pricklypear_lisp.Ast.pp_interp_error e)
  in
  Alcotest.(check bool) "malformed child raises bad-outline" true malformed_raised;
  Alcotest.(check string) "existing headings preserved after refusal"
    {|("a" "b")|}
    (eval_pp h {|(list/map outline/id (outline/kids (notes/doc/outline (notes/doc/get "cutover-note"))))|});
  (* Transactional rollback on mid-write failure in notes/tree/save-outline *)
  h.fail_heading_id := Some "c";
  let tx_raised =
    try
      ignore
        (eval_in h
           {|(notes/doc/upsert-in "cutover-note" "Cutover"
               (outline/node* "root" "Cutover" "new root" ""
                 (list
                   (outline/node* "a" "Alpha" "one" "" (list))
                   (outline/node* "c" "Boom" "fail" "" (list))))
               "" "note" "" "wiki")|});
      false
    with _ -> true
  in
  h.fail_heading_id := None;
  Alcotest.(check bool) "mid-write failure raises" true tx_raised;
  Alcotest.(check string) "rollback kept original headings a, b"
    {|("a" "b")|}
    (eval_pp h {|(list/map outline/id (outline/kids (notes/doc/outline (notes/doc/get "cutover-note"))))|});
  (* Write-then-sweep removes stale heading b on valid save of [a] *)
  ignore
    (eval_checked h
       {|(notes/doc/upsert-in "cutover-note" "Cutover"
           (outline/node* "root" "Cutover" "updated" ""
             (list (outline/node* "a" "Alpha" "one" "" (list))))
           "" "note" "" "wiki")|});
  Alcotest.(check string) "sweep removed stale heading b"
    {|("a")|}
    (eval_pp h {|(list/map outline/id (outline/kids (notes/doc/outline (notes/doc/get "cutover-note"))))|});
  (* write-heading refuses absent note parent (no-note-parent) *)
  let no_parent_raised =
    try
      ignore
        (eval_in h
           {|(notes/tree/write-heading "data.note.u.alice.missing_note"
               (outline/node* "h1" "H" "" "" (list)))|});
      false
    with Interp_error (User_error (_, "no-note-parent")) -> true
  in
  Alcotest.(check bool) "write-heading refuses absent note parent" true no_parent_raised;
  (* habitat-book assert-note-target still refuses data.book.* / spec.* *)
  let book_refused =
    try
      ignore
        (eval_in h
           {|(notes/doc/upsert "data.book.ch.notes" "B"
               (outline/node "root" "B") "" "note" "")|});
      false
    with Interp_error (User_error (_, "wrong-subtype")) -> true
  in
  Alcotest.(check bool) "habitat-book guard preserved" true book_refused;
  (* set-folder moves note to new folder path *)
  ignore (eval_checked h {|(notes/doc/set-folder "cutover-note" "reading/notes")|});
  Alcotest.(check string) "set-folder updates path"
    "data.note.u.alice.reading.notes.cutover_note"
    (eval_str h {|(notes/doc/path "cutover-note")|})

(* ====================================================================
   4. unified-todos
   ==================================================================== *)

let test_unified_todos_bridge () =
  let h = make_harness () in
  (* Empty id guards: todo/list/get "" returns () without creating Inbox;
     todo/tree/get "todo-item" "" returns (). *)
  Alcotest.(check string) "todo/list/get empty without inbox returns ()" "()"
    (eval_pp h {|(todo/list/get "")|});
  Alcotest.(check int) "no inbox created on empty list/get" 0
    (Hashtbl.length h.tree);
  Alcotest.(check string) "todo/tree/get empty returns ()" "()"
    (eval_pp h {|(todo/tree/get "todo-item" "")|});
  (* Seed Inbox and note with two marked nodes *)
  let inbox_id = eval_str h {|(todo/list/ensure-inbox)|} in
  Alcotest.(check bool) "todo/list/get empty resolves default Inbox" true
    (eval_str h {|(dict-get (todo/list/get "") "title")|} = "Inbox");
  ignore
    (eval_checked h
       {|(notes/doc/upsert-in "work-note" "Work"
           (outline/node* "root" "Work" "" ""
             (list
               (outline/node* "t1" "Ship parser" "details" "TODO" (list))
               (outline/node* "t2" "Archive draft" "" "DONE" (list))))
           "" "note" "" "")|});
  (* Both nodes start unpromoted *)
  Alcotest.(check int) "2 unpromoted note todos initially" 2
    (match eval_checked h {|(length (todo/node/unpromoted (list)))|} with
    | VInt n -> Int64.to_int n
    | _ -> -1);
  (* Promote t1 -> creates one card; second call is idempotent *)
  let c1 =
    eval_str h (Printf.sprintf {|(todo/promote-node "work-note" "t1" %S)|} inbox_id)
  in
  let c2 =
    eval_str h (Printf.sprintf {|(todo/promote-node "work-note" "t1" %S)|} inbox_id)
  in
  Alcotest.(check bool) "promote-node returns non-empty card id" true (c1 <> "");
  Alcotest.(check string) "promote-node is idempotent on origin_ref" c1 c2;
  (* Board from-notes-items shows promoted card; unpromoted drops t1 *)
  Alcotest.(check int) "from-notes-items has 1 promoted card" 1
    (match eval_checked h {|(length (todo/from-notes-items (list)))|} with
    | VInt n -> Int64.to_int n
    | _ -> -1);
  Alcotest.(check string) "promoted card carries origin_ref" "work-note#t1"
    (eval_str h {|(dict-get (cdr (car (todo/from-notes-items (list)))) "origin_ref")|});
  Alcotest.(check string) "unpromoted now excludes t1 and keeps t2" {|("t2")|}
    (eval_pp h {|(list/map (lambda (r) (car (cdr r))) (todo/node/unpromoted (list)))|})

(* ====================================================================
   5. notes-path-migration (honest status pin)
   ==================================================================== *)

let test_notes_path_migration_honest_status () =
  let h = make_harness () in
  Alcotest.(check string) "Tree_store.garden_root still emits legacy form"
    "data.note.u.admin" (TS.garden_root ~user:"admin");
  let notes_borg = read_file (Filename.concat h.pp_dir "borge/notes.borg") in
  Alcotest.(check bool) "notes-path-migration remains in-progress in spec" true
    (contains_sub notes_borg
       "(subsection notes-path-migration\n  (doc \"Migrate the notes path grammar from legacy data.note.u.<user>.* to\n   the unified data.u.<user>.note.*\")\n  (status in-progress)")

let () =
  Alcotest.run "notes_chapter"
    [
      ( "outline-actions",
        [
          ("structed + outline apply-op & selection", `Quick, test_outline_actions_ops);
          ("eval + refile + extract + lazy modal", `Quick, test_outline_actions_eval_and_refile);
        ] );
      ( "garden-import",
        [
          ("dry-run CLI + 2-pass reindex + roundtrip", `Quick, test_garden_import_real_script_and_roundtrip);
        ] );
      ( "tree-cutover",
        [
          ("tree-only row + write-then-sweep + guards", `Quick, test_tree_cutover_contracts);
        ] );
      ( "unified-todos",
        [
          ("promote-node idempotency + unpromoted + empty guards", `Quick, test_unified_todos_bridge);
        ] );
      ( "notes-path-migration",
        [
          ("legacy garden_root + in-progress pin", `Quick, test_notes_path_migration_honest_status);
        ] );
    ]
