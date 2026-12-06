(** Behavioral tests for pp/borge/workstreams.borg:
    - scope (workstream faces, standup v2, pp-flow integration)
    - session-is-the-run (feed-inactivity reclaim, glochid:<sid>@<ts> lease)
    - glochid-runner (pp-flow.sh --runner glochid + resident /runs mock E2E)
    - projects-plan (deftype project, shared/private visibility, list.project_id,
      order/archive/collision-safety, /projects face, XSS escaping)

    Loads the REAL Nopales packages (libs/std, libs/html, libs/css,
    libs/todo, libs/kanban, libs/standup, libs/workstreams) into the real
    Nopales evaluator with an in-memory tree/space/type store (no Postgres
    required), plus exercises scripts/pp-flow.sh against a real loopback
    Httpun_eio mock habitat + resident glochid server. *)

open Pricklypear_lisp.Ast
module TS = Pricklypear_image_lib.Tree_store

let find_sub ?(from = 0) hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i =
    if i + m > n then -1
    else if String.sub hay i m = needle then i
    else go (i + 1)
  in
  if m = 0 then from else go (max 0 from)

let contains_sub hay needle = find_sub hay needle >= 0

let find_pp_dir () =
  let rec up n dir =
    if n > 10 then failwith "workstreams_test: pp dir not found"
    else
      let direct = Filename.concat dir "libs/workstreams/lib.pp" in
      let nested = Filename.concat dir "pp/libs/workstreams/lib.pp" in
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
  author : string;
  created_at : string;
}

type harness = {
  prims : Pricklypear_image_lib.Primitives.t;
  env : Pricklypear_lisp.Ast.env;
  pp_dir : string;
  whoami : string ref;
  is_admin : bool ref;
  fake_now : float ref;
  tree : (string, tree_entry) Hashtbl.t;
  types : (string, string list) Hashtbl.t;
  spaces : (string, string) Hashtbl.t;
  admitted : (string, string) Hashtbl.t;
  routes : (string, string * string) Hashtbl.t;
  req_method : string ref;
  req_params : (string * string) list ref;
  next_uuid : int ref;
}

let body_obj_of_str s =
  try
    match Yojson.Safe.from_string s with
    | `Assoc kvs -> kvs
    | _ -> []
  with _ -> []

let json_assoc_str kvs key default =
  match List.assoc_opt key kvs with
  | Some (`String s) -> s
  | _ -> default

let iso_of_epoch t =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ"
    (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

let node_to_json (e : tree_entry) : string =
  let body = try Yojson.Safe.from_string e.body_json with _ -> `Assoc [] in
  let id_tail =
    match List.rev (String.split_on_char '.' e.path) with
    | x :: _ -> x
    | [] -> ""
  in
  Yojson.Safe.to_string
    (`Assoc
      [
        ("v", `Int 1);
        ("id", `String id_tail);
        ("kind", `String e.kind);
        ("path", `String e.path);
        ("type", `String e.type_name);
        ("body", body);
        ("author", `String e.author);
        ("created_at", `String e.created_at);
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

let make_harness () =
  let pp_dir = find_pp_dir () in
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  let env = Pricklypear_lisp.Env.create () in
  let whoami = ref "admin" in
  let is_admin = ref true in
  let fake_now = ref 1_760_000_000.0 in
  let tree = Hashtbl.create 64 in
  let types = Hashtbl.create 16 in
  let spaces = Hashtbl.create 8 in
  let admitted = Hashtbl.create 16 in
  let routes = Hashtbl.create 16 in
  let req_method = ref "GET" in
  let req_params = ref [] in
  let next_uuid = ref 0 in
  let fresh_uuid_hex () =
    incr next_uuid;
    Printf.sprintf "00000000000040008000%012x" !next_uuid
  in
  let sorted_tree_matches pred =
    Hashtbl.fold (fun _ e acc -> if pred e then e :: acc else acc) tree []
    |> List.sort (fun a b -> String.compare a.path b.path)
  in
  let can_read (e : tree_entry) =
    if !whoami = "anonymous" then not (is_prefix ~prefix:"data.s." e.path)
    else if is_prefix ~prefix:"data.s." e.path then true
    else
      let my_prefix = Printf.sprintf "data.u.%s." (TS.enc_label !whoami) in
      is_prefix ~prefix:my_prefix e.path
  in
  let reg name fn =
    Pricklypear_image_lib.Primitives.register_sync prims name fn
  in
  reg "whoami" (fun _ -> VStr !whoami);
  reg "is-admin?" (fun _ -> VBool !is_admin);
  reg "now" (fun _ -> VInt (Int64.of_float !fake_now));
  reg "gen-now" (fun _ -> VInt 1L);
  reg "now-iso" (fun _ -> VStr (iso_of_epoch !fake_now));
  reg "date-today" (fun _ ->
      let tm = Unix.gmtime !fake_now in
      VStr
        (Printf.sprintf "%04d-%02d-%02d"
           (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday));
  reg "date-add-days" (fun args ->
      let days =
        match args with
        | [ VInt n ] -> Int64.to_int n
        | [ _; VInt n ] -> Int64.to_int n
        | _ -> 0
      in
      let tm = Unix.gmtime (!fake_now +. float_of_int (days * 86400)) in
      VStr
        (Printf.sprintf "%04d-%02d-%02d"
           (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday));
  reg "request-method" (fun _ -> VStr !req_method);
  reg "request-param" (fun args ->
      match args with
      | [ k ] -> (
          match List.assoc_opt (str_arg k) !req_params with
          | Some v -> VStr v
          | None -> VNil)
      | _ -> VNil);
  reg "hx-request?" (fun _ -> VBool false);
  reg "render-html" (fun args ->
      match args with [ v ] -> VStr (str_arg v) | _ -> VStr "");
  reg "html-escape" (fun args ->
      match args with
      | [ v ] ->
          let s = str_arg v in
          let b = Buffer.create (String.length s) in
          String.iter
            (function
              | '&' -> Buffer.add_string b "&amp;"
              | '<' -> Buffer.add_string b "&lt;"
              | '>' -> Buffer.add_string b "&gt;"
              | '"' -> Buffer.add_string b "&quot;"
              | '\'' -> Buffer.add_string b "&#x27;"
              | c -> Buffer.add_char b c)
            s;
          VStr (Buffer.contents b)
      | _ -> VStr "");
  reg "deftype" (fun args ->
      if not !is_admin && !whoami = "anonymous" then
        raise (Interp_error (Prim_error ("deftype", "denied", "denied")))
      else if not !is_admin then
        raise (Interp_error (Prim_error ("deftype", "admin required", "denied")))
      else
        match args with
        | ty :: fields ->
            Hashtbl.replace types (str_arg ty) (List.map str_arg fields);
            VStr (str_arg ty)
        | [] -> VNil);
  reg "type-fields" (fun args ->
      match args with
      | [ ty ] -> (
          match Hashtbl.find_opt types (str_arg ty) with
          | Some fs -> VList (List.map (fun s -> VStr s) fs)
          | None -> VNil)
      | _ -> VNil);
  reg "space-exists?" (fun args ->
      match args with
      | [ sp ] -> VBool (Hashtbl.mem spaces (str_arg sp))
      | _ -> VBool false);
  reg "space-create" (fun args ->
      match args with
      | sp :: kind :: _ ->
          Hashtbl.replace spaces (str_arg sp) (str_arg kind);
          VStr (str_arg sp)
      | [ sp ] ->
          Hashtbl.replace spaces (str_arg sp) "open";
          VStr (str_arg sp)
      | [] -> VNil);
  reg "space-admit" (fun args ->
      if not !is_admin then
        raise (Interp_error (Prim_error ("space-admit", "admin required", "denied")))
      else
        match args with
        | [ ty; sp ] ->
            Hashtbl.replace admitted (str_arg ty) (str_arg sp);
            VStr (str_arg sp)
        | _ -> VNil);
  reg "node-path" (fun args ->
      match args with
      | [ ty; id ] ->
          let t = str_arg ty and i = str_arg id in
          let space_opt =
            if !whoami <> "anonymous" then Hashtbl.find_opt admitted t
            else None
          in
          let base =
            match space_opt with
            | Some sp ->
                Printf.sprintf "data.s.%s.%s" (TS.enc_label sp) (TS.enc_label t)
            | None ->
                Printf.sprintf "data.u.%s.%s"
                  (TS.enc_label !whoami) (TS.enc_label t)
          in
          if i = "" then VStr (base ^ ".") else VStr (base ^ "." ^ i)
      | _ -> VStr "");
  reg "tree/get" (fun args ->
      match args with
      | [ p ] -> (
          match Hashtbl.find_opt tree (str_arg p) with
          | Some e when can_read e -> VStr (node_to_json e)
          | _ -> VNil)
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
      let kvs = body_obj_of_str body_json in
      let body_space = json_assoc_str kvs "space" "" in
      let is_new =
        String.length path >= 4
        && String.sub path (String.length path - 4) 4 = ".new"
      in
      let final_path =
        if is_new then
          let uid = fresh_uuid_hex () in
          if body_space <> "" then
            Printf.sprintf "data.s.%s.%s.%s"
              (TS.enc_label body_space) (TS.enc_label type_name) uid
          else
            String.sub path 0 (String.length path - 4) ^ "." ^ uid
        else path
      in
      Hashtbl.replace tree final_path
        {
          path = final_path;
          kind;
          type_name;
          body_json;
          author = !whoami;
          created_at = iso_of_epoch !fake_now;
        };
      VStr final_path);
  reg "tree/put" (fun args ->
      match args with
      | [ p; b ] ->
          let path = str_arg p in
          let body_json =
            Pricklypear_image_lib.Prims_db_common.json_body ~ctx:"tree/put" b
          in
          let existing = Hashtbl.find_opt tree path in
          let kind, type_name, created_at =
            match existing with
            | Some e -> (e.kind, e.type_name, e.created_at)
            | None -> ("folder", "", iso_of_epoch !fake_now)
          in
          Hashtbl.replace tree path
            { path; kind; type_name; body_json; author = !whoami; created_at };
          VStr path
      | _ -> VNil);
  reg "tree/delete" (fun args ->
      match args with
      | p :: _ ->
          let path = str_arg p in
          let c = if Hashtbl.mem tree path then (Hashtbl.remove tree path; 1) else 0 in
          VStr (Printf.sprintf "{\"deleted\":%d}" c)
      | [] -> VStr "{\"deleted\":0}");
  reg "tree/list" (fun args ->
      let prefix, _depth, limit, type_filter, item_filter =
        match args with
        | [ p ] -> (str_arg p, None, 50000, None, None)
        | [ p; VInt d ] -> (str_arg p, Some (Int64.to_int d), 50000, None, None)
        | [ p; VInt d; VInt n ] ->
            (str_arg p, Some (Int64.to_int d), Int64.to_int n, None, None)
        | [ p; VInt d; VInt n; tf ] ->
            (str_arg p, Some (Int64.to_int d), Int64.to_int n, Some (str_arg tf), None)
        | [ p; VInt d; VInt n; tf; item ] ->
            (str_arg p, Some (Int64.to_int d), Int64.to_int n, Some (str_arg tf), Some (str_arg item))
        | _ -> ("", None, 50000, None, None)
      in
      let hits =
        sorted_tree_matches (fun e ->
            can_read e && is_subtree ~prefix e.path
            && (match type_filter with
                | Some tf -> e.type_name = tf || e.kind = tf
                | None -> true)
            && (match item_filter with
                | Some it when it <> "" ->
                    json_assoc_str (body_obj_of_str e.body_json) "item_id" "" = it
                | _ -> true))
      in
      let rec take k xs =
        match (k, xs) with
        | 0, _ | _, [] -> []
        | n, x :: rest -> VStr (node_to_json x) :: take (n - 1) rest
      in
      VList (take limit hits));
  reg "find-rows" (fun args ->
      match args with
      | [ ty; _limit ] ->
          let t = str_arg ty in
          VList
            (sorted_tree_matches (fun e -> can_read e && e.type_name = t)
            |> List.map (fun e ->
                   let tail =
                     match List.rev (String.split_on_char '.' e.path) with
                     | x :: _ -> x
                     | [] -> ""
                   in
                   VPair (VStr tail, VStr e.body_json)))
      | ty :: field :: value :: _ ->
          let t = str_arg ty and f = str_arg field and v = str_arg value in
          VList
            (sorted_tree_matches (fun e ->
                 can_read e && e.type_name = t
                 && json_assoc_str (body_obj_of_str e.body_json) f "" = v)
            |> List.map (fun e ->
                   let tail =
                     match List.rev (String.split_on_char '.' e.path) with
                     | x :: _ -> x
                     | [] -> ""
                   in
                   VPair (VStr tail, VStr e.body_json)))
      | _ -> VList []);
  reg "get" (fun args ->
      let undash s =
        String.concat "" (String.split_on_char '-' s)
      in
      match args with
      | [ ty; id ] ->
          let t = str_arg ty and i = undash (str_arg id) in
          let hit =
            sorted_tree_matches (fun e ->
                can_read e && e.type_name = t
                &&
                match List.rev (String.split_on_char '.' e.path) with
                | tail :: _ -> undash tail = i
                | [] -> false)
          in
          (match hit with
          | e :: _ -> VStr e.body_json
          | [] -> VNil)
      | _ -> VNil);
  reg "rows" (fun args ->
      match args with
      | ty :: _ ->
          let t = str_arg ty in
          VList
            (sorted_tree_matches (fun e -> can_read e && e.type_name = t)
            |> List.map (fun e ->
                   let tail =
                     match List.rev (String.split_on_char '.' e.path) with
                     | x :: _ -> x
                     | [] -> ""
                   in
                   VPair (VStr tail, VStr e.body_json)))
      | [] -> VList []);
  reg "route" (fun args ->
      match args with
      | path :: handler :: rest ->
          let vis = match rest with v :: _ -> str_arg v | [] -> "private" in
          Hashtbl.replace routes (str_arg path) (str_arg handler, vis);
          VStr (str_arg path)
      | _ -> VNil);
  reg "route/lookup" (fun args ->
      match args with
      | [ path ] -> (
          match Hashtbl.find_opt routes (str_arg path) with
          | Some (h, _) -> VStr h
          | None -> VNil)
      | _ -> VNil);
  reg "schedule" (fun _ -> VStr "ok");
  reg "load-library" (fun _ -> VStr "ok");
  Hashtbl.iter
    (fun name _ -> Pricklypear_lisp.Env.define env name (VPrim name))
    prims;
  {
    prims;
    env;
    pp_dir;
    whoami;
    is_admin;
    fake_now;
    tree;
    types;
    spaces;
    admitted;
    routes;
    req_method;
    req_params;
    next_uuid;
  }

let eval_v h src =
  try
    let forms = Pricklypear_lisp.Reader.read_all src in
    Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
        List.fold_left
          (fun _ f ->
            Pricklypear_lisp.Eval.eval
              ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:2_000_000 ())
              ~prims:Pricklypear_lisp.Eval.empty_prims h.env f)
          VNil forms)
  with Interp_error ie ->
    Alcotest.fail (Pricklypear_lisp.Ast.pp_interp_error ie)

let eval_str h src = str_arg (eval_v h src)

let load_lib h name =
  let path = Filename.concat h.pp_dir (Printf.sprintf "libs/%s/lib.pp" name) in
  try
    let src = drop_package_form (read_file path) in
    ignore (eval_v h src)
  with Pricklypear_lisp.Reader.Reader_error (msg, ln, col) ->
    Alcotest.failf "Reader_error in %s (%d:%d): %s" name ln col msg

let boot_workstreams ?(as_admin = true) () =
  let h = make_harness () in
  h.is_admin := as_admin;
  h.whoami := if as_admin then "admin" else "alice";
  List.iter (load_lib h)
    [ "std"; "html"; "css"; "todo"; "kanban"; "standup"; "workstreams" ];
  h

(* ------------------------------------------------------------------ *)
(* 1. projects-plan: deftype, project datum, list.project_id, ordering, *)
(*    archiving, collision safety, shared vs garden, /projects route   *)
(* ------------------------------------------------------------------ *)
let test_projects_plan () =
  (* Non-admin boot must NOT crash on top-level projects-init! guard *)
  let h_non_admin = boot_workstreams ~as_admin:false () in
  let degraded_html = eval_str h_non_admin "(workstreams/projects-page)" in
  Alcotest.(check bool) "non-admin projects-page degrades cleanly" true
    (contains_sub degraded_html "Projects");

  (* Admin boot seeds project deftype automatically *)
  let h = boot_workstreams ~as_admin:true () in
  let flds = eval_v h "(type-fields (quote project))" in
  Alcotest.(check bool) "project deftype registered" true
    (match flds with
    | VList xs ->
        List.mem (VStr "title") xs && List.mem (VStr "archived") xs
    | _ -> false);

  (* Create two shared projects out of order + one private garden project *)
  let p_town =
    eval_str h
      {|(workstreams/project-create "wyo.town" "town" "roerick" "2" "#0b57a8" "campsite" "todo")|}
  in
  let p_infra =
    eval_str h
      {|(workstreams/project-create "infra" "infra" "roerick" "1" "#333333" "obsd" "todo")|}
  in
  let p_priv =
    eval_str h
      {|(workstreams/project-create "admin-secret" "secret" "admin" "0" "#999999" "garden" "")|}
  in
  Alcotest.(check bool) "created project uuids" true
    (p_town <> "" && p_infra <> "" && p_priv <> "");

  (* Verify shared vs private storage paths *)
  let shared_count =
    Hashtbl.fold
      (fun p e acc ->
        if e.type_name = "project" && is_prefix ~prefix:"data.s." p then acc + 1
        else acc)
      h.tree 0
  in
  let priv_count =
    Hashtbl.fold
      (fun p e acc ->
        if e.type_name = "project" && is_prefix ~prefix:"data.u." p then acc + 1
        else acc)
      h.tree 0
  in
  Alcotest.(check int) "two shared projects in data.s.*" 2 shared_count;
  Alcotest.(check int) "one private project in data.u.*" 1 priv_count;

  (* Ensure open todo space before creating shared lists *)
  ignore (eval_v h "(todo/ensure-space)");
  (* Create workstream lists & cards; assign lists to projects via 1 write *)
  let l_glochid = eval_str h {|(todo/list/create "glochid")|} in
  let l_obsd = eval_str h {|(todo/list/create "obsd")|} in
  let l_intake = eval_str h {|(todo/list/create "Board")|} in
  ignore (eval_str h (Printf.sprintf {|(todo/item/add %S "card-g1")|} l_glochid));
  let c2 = eval_str h (Printf.sprintf {|(todo/item/add %S "card-o1")|} l_obsd) in
  ignore (eval_str h (Printf.sprintf {|(todo/set-state %S "HUMAN-REVIEW")|} c2));
  ignore (eval_str h (Printf.sprintf {|(todo/item/add %S "card-b1")|} l_intake));

  let res_g =
    eval_str h (Printf.sprintf {|(workstreams/list-set-project %S %S)|} l_glochid p_town)
  in
  Alcotest.(check string) "list-set-project returns list id" l_glochid res_g;
  ignore (eval_str h (Printf.sprintf {|(workstreams/list-set-project %S %S)|} l_obsd p_infra));

  (* Bob (distinct identity) sees shared projects & lists, NOT admin's private project *)
  h.whoami := "bob";
  h.is_admin := false;
  let bob_projects = eval_str h "(json-emit (list/map (lambda (p) (dict-get (cdr p) \"title\")) (workstreams/projects-all)))" in
  Alcotest.(check bool) "bob sees shared wyo.town" true (contains_sub bob_projects "wyo.town");
  Alcotest.(check bool) "bob does NOT see private project" false (contains_sub bob_projects "admin-secret");

  (* Render /projects: infra (order 1) precedes wyo.town (order 2), Board in intake *)
  let html = eval_str h "(workstreams/projects-page)" in
  let idx_infra = find_sub html "<h2>infra</h2>" in
  let idx_town = find_sub html "<h2>wyo.town</h2>" in
  let idx_intake = find_sub html "<h2>intake</h2>" in
  Alcotest.(check bool) "infra before wyo.town by order" true
    (idx_infra >= 0 && idx_town > idx_infra);
  Alcotest.(check bool) "intake appears after project sections" true
    (idx_intake > idx_town);
  Alcotest.(check bool) "Board stream is in intake" true
    (contains_sub (String.sub html idx_intake (String.length html - idx_intake)) "Board");

  (* Archive infra -> its section disappears and obsd falls back cleanly to intake *)
  h.whoami := "admin";
  h.is_admin := true;
  ignore (eval_str h (Printf.sprintf {|(workstreams/project-archive %S #t)|} p_infra));
  let html_arch = eval_str h "(workstreams/projects-page)" in
  Alcotest.(check bool) "archived project heading hidden" false
    (contains_sub html_arch "<h2>infra</h2>");
  let idx_intake2 = find_sub html_arch "<h2>intake</h2>" in
  Alcotest.(check bool) "obsd moved to intake on archive" true
    (contains_sub (String.sub html_arch idx_intake2 (String.length html_arch - idx_intake2)) "obsd");

  (* Two distinct projects sharing identical title do not merge *)
  let p_dup1 = eval_str h {|(workstreams/project-create "Same" "s1" "admin" "3" "#111" "" "todo")|} in
  let p_dup2 = eval_str h {|(workstreams/project-create "Same" "s2" "admin" "4" "#222" "" "todo")|} in
  let l1 = eval_str h {|(todo/list/create "stream-one")|} in
  let l2 = eval_str h {|(todo/list/create "stream-two")|} in
  ignore (eval_str h (Printf.sprintf {|(workstreams/list-set-project %S %S)|} l1 p_dup1));
  ignore (eval_str h (Printf.sprintf {|(workstreams/list-set-project %S %S)|} l2 p_dup2));
  let html_dup = eval_str h "(workstreams/projects-page)" in
  let first_same = find_sub html_dup "<h2>Same</h2>" in
  let second_same =
    if first_same < 0 then -1
    else find_sub ~from:(first_same + 1) html_dup "<h2>Same</h2>"
  in
  Alcotest.(check bool) "two same-titled projects render separate sections" true
    (first_same >= 0 && second_same > first_same)

(* ------------------------------------------------------------------ *)
(* 2. scope: routes, XSS escaping across /workstreams /pulse /projects, *)
(*    and standup v2 integration                                       *)
(* ------------------------------------------------------------------ *)
let test_scope_routes_xss_standup () =
  let h = boot_workstreams ~as_admin:true () in
  (* Routes are bound at load time *)
  Alcotest.(check string) "/workstreams bound" "workstreams/page"
    (eval_str h {|(route/lookup "/workstreams")|});
  Alcotest.(check string) "/pulse bound" "workstreams/pulse-page"
    (eval_str h {|(route/lookup "/pulse")|});
  Alcotest.(check string) "/projects bound" "workstreams/projects-page"
    (eval_str h {|(route/lookup "/projects")|});

  ignore (eval_v h "(todo/ensure-space)");
  let pid = eval_str h {|(workstreams/project-create "<script>alert(1)</script>" "xss" "admin" "1" "#000" "" "todo")|} in
  let lid = eval_str h {|(todo/list/create "<img src=x onerror=alert(2)>")|} in
  ignore (eval_str h (Printf.sprintf {|(todo/list/set-columns %S (list "TODO" "<svg/onload=alert(3)>" "HUMAN-REVIEW" "DONE"))|} lid));
  let cid = eval_str h (Printf.sprintf {|(todo/item/add %S "<script>evil_card</script>")|} lid) in
  ignore (eval_str h (Printf.sprintf {|(todo/set-state %S "<svg/onload=alert(3)>")|} cid));
  ignore (eval_str h (Printf.sprintf {|(workstreams/list-set-project %S %S)|} lid pid));

  let ws_html = eval_str h "(workstreams/page)" in
  let pulse_html = eval_str h "(workstreams/pulse-page)" in
  let proj_html = eval_str h "(workstreams/projects-page)" in
  List.iter
    (fun (name, html) ->
      Alcotest.(check bool) (name ^ ": no raw <script>") false
        (contains_sub html "<script>");
      Alcotest.(check bool) (name ^ ": no raw <img ") false
        (contains_sub html "<img ");
      Alcotest.(check bool) (name ^ ": no raw <svg") false
        (contains_sub html "<svg"))
    [ ("workstreams", ws_html); ("pulse", pulse_html); ("projects", proj_html) ];
  Alcotest.(check bool) "escaped script tag present in /projects" true
    (contains_sub proj_html "&lt;script&gt;alert(1)&lt;/script&gt;");
  Alcotest.(check bool) "escaped svg column present in /workstreams" true
    (contains_sub ws_html "&lt;svg/onload=alert(3)&gt;");

  (* Standup v2 calls workstreams/stream-rows + column-counts + rollup *)
  let brief = eval_str h "(standup/brief)" in
  Alcotest.(check bool) "standup/brief renders Workstreams section" true
    (contains_sub brief "Workstreams:")

(* ------------------------------------------------------------------ *)
(* 3. session-is-the-run: feed-inactivity reclaim helpers             *)
(* ------------------------------------------------------------------ *)
let test_feed_inactivity_reclaim () =
  let h = boot_workstreams ~as_admin:true () in
  Alcotest.(check string) "epoch 1970" "0"
    (eval_str h {|(as-str (workstreams/iso->epoch "1970-01-01T00:00:00Z"))|});
  Alcotest.(check string) "lease-ts" "1700000123"
    (eval_str h {|(as-str (workstreams/lease-ts "glochid:abc-123@1700000123"))|});

  let lid = eval_str h {|(todo/list/create "glochid")|} in
  let cid = eval_str h (Printf.sprintf {|(todo/item/add %S "reclaim test")|} lid) in
  let t0 = int_of_float !(h.fake_now) in
  let lease = Printf.sprintf "glochid:dead-01@%d" t0 in
  ignore (eval_str h (Printf.sprintf {|(todo/item/assign %S %S)|} cid lease));

  (* Immediately after lease creation: feed NOT stale for 30m *)
  Alcotest.(check bool) "fresh glochid lease is active" false
    (eval_v h (Printf.sprintf {|(workstreams/feed-stale-mins? %S 30)|} cid) = VBool true);

  (* Advance clock by 35m with no comments: reclaimable by feed inactivity! *)
  h.fake_now := !(h.fake_now) +. 2100.0;
  Alcotest.(check bool) "inactive >30m becomes reclaimable" true
    (eval_v h (Printf.sprintf {|(workstreams/feed-stale-mins? %S 30)|} cid) = VBool true);

  (* Post a bridge progress comment at t0+35m -> feed becomes active again *)
  ignore (eval_str h (Printf.sprintf {|(todo/comment/add %S "glochid[dead-01]: progress")|} cid));
  Alcotest.(check bool) "comment refreshes feed liveness" false
    (eval_v h (Printf.sprintf {|(workstreams/feed-stale-mins? %S 30)|} cid) = VBool true)

(* ------------------------------------------------------------------ *)
(* 4. glochid-runner: pp-flow.sh --runner glochid end-to-end against   *)
(*    loopback mock habitat + mock resident glochid server             *)
(* ------------------------------------------------------------------ *)
let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let test_pp_flow_glochid_runner () =
  let pp_dir = find_pp_dir () in
  let flow_sh = Filename.concat pp_dir "scripts/pp-flow.sh" in
  let glochid_sh = Filename.concat pp_dir "scripts/pp-flow-glochid.sh" in
  (* Syntax check scripts first *)
  let rc1 = Sys.command (Printf.sprintf "sh -n %s" (Filename.quote glochid_sh)) in
  Alcotest.(check int) "pp-flow-glochid.sh syntax valid" 0 rc1;
  let rc2 = Sys.command (Printf.sprintf "sh -n %s" (Filename.quote flow_sh)) in
  Alcotest.(check int) "pp-flow.sh syntax valid" 0 rc2;

  (* Spin up a real loopback HTTP server acting as habitat /api/eval + resident glochid /runs *)
  let card_id = "11111111-2222-4333-8444-555555555555" in
  let session_id = "6930abcd-1234" in
  let lease_str = ref "" in
  let card_state = ref "CODE" in
  let card_assignee = ref "" in
  let feed_stale = ref false in
  let comments = ref [] in
  let submitted_card = ref "" in
  let status_polls = ref 0 in
  let fail_status_polls = ref false in
  let never_terminal = ref false in

  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let socket =
    Eio.Net.listen ~reuse_addr:true ~reuse_port:false ~backlog:32 ~sw net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with `Tcp (_ip, p) -> p | _ -> 0
  in
  let base_url = Printf.sprintf "http://127.0.0.1:%d" port in

  let read_body reqd =
    let body = Httpun.Reqd.request_body reqd in
    let buf = Buffer.create 256 in
    let p, u = Eio.Promise.create () in
    let rec loop () =
      Httpun.Body.Reader.schedule_read body
        ~on_eof:(fun () -> Eio.Promise.resolve u (Buffer.contents buf))
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
          loop ())
    in
    loop ();
    Eio.Promise.await p
  in
  let send_json reqd status j =
    let s = Yojson.Safe.to_string j in
    let headers =
      Httpun.Headers.of_list
        [
          ("content-type", "application/json");
          ("content-length", string_of_int (String.length s));
        ]
    in
    Httpun.Reqd.respond_with_string reqd
      (Httpun.Response.create ~headers status) s
  in
  let request_handler _sa (g : Httpun.Reqd.t Gluten.reqd) =
    let reqd = g.Gluten.reqd in
    let req = Httpun.Reqd.request reqd in
    let target = req.Httpun.Request.target in
    let path =
      match String.index_opt target '?' with
      | Some i -> String.sub target 0 i
      | None -> target
    in
    Eio.Fiber.fork ~sw (fun () ->
        match (req.Httpun.Request.meth, path) with
        | `GET, "/sessions" ->
            let headers =
              Httpun.Headers.of_list [ ("content-length", "2") ]
            in
            Httpun.Reqd.respond_with_string reqd
              (Httpun.Response.create ~headers `OK) "ok"
        | `POST, "/runs" ->
            let b = read_body reqd in
            let j = Yojson.Safe.from_string b in
            submitted_card := json_assoc_str (body_obj_of_str b) "card" "";
            ignore j;
            let lease = Printf.sprintf "glochid:%s@1760000000" session_id in
            lease_str := lease;
            send_json reqd `Accepted
              (`Assoc
                [
                  ("session_id", `String session_id);
                  ("lease", `String lease);
                  ("card", `String !submitted_card);
                  ("status", `String "running");
                ])
        | `GET, "/runs/status" ->
            if !fail_status_polls then
              let headers = Httpun.Headers.of_list [ ("content-length", "0") ] in
              Httpun.Reqd.respond_with_string reqd
                (Httpun.Response.create ~headers `Internal_server_error) ""
            else
              let query_id =
                match String.index_opt target '?' with
                | Some i ->
                    let q = String.sub target (i + 1) (String.length target - i - 1) in
                    (match String.split_on_char '=' q with
                     | [ "id"; v ] -> v
                     | _ -> "")
                | None -> ""
              in
              if query_id <> session_id then
                send_json reqd `OK
                  (`Assoc
                    [
                      ("session_id", `String query_id);
                      ("card", `String card_id);
                      ("status", `String "running");
                      ("terminal", `Bool false);
                      ("summary", `String "");
                    ])
              else begin
                incr status_polls;
                let term = (not !never_terminal) && !status_polls >= 1 in
                send_json reqd `OK
                  (`Assoc
                    [
                      ("session_id", `String session_id);
                      ("card", `String card_id);
                      ("status", `String (if term then "succeeded" else "running"));
                      ("terminal", `Bool term);
                      ( "summary",
                        `String
                          (if term then
                             "implemented feature\nEVIDENCE: dune build ok\nDESTINATION: LOGIC-REVIEW"
                           else "") );
                      ("lease", `String !lease_str);
                    ])
              end
        | `POST, "/api/eval" ->
            let b = read_body reqd in
            let expr = json_assoc_str (body_obj_of_str b) "expr" "" in
            let ok_val v =
              send_json reqd `OK (`Assoc [ ("ok", `Bool true); ("value", v) ])
            in
            if expr = "(whoami)" then ok_val (`String "alice")
            else if contains_sub expr "(todo/item/assignee" then
              ok_val (`String !card_assignee)
            else if contains_sub expr "workstreams/feed-stale-mins?" then
              ok_val (`Bool !feed_stale)
            else if contains_sub expr "(todo/item/assign" then begin
              (* capture assigned lease *)
              let marker = "\"glochid:" in
              let i = find_sub expr marker in
              if i >= 0 then (
                let j = String.index_from expr (i + 1) '"' in
                card_assignee := String.sub expr (i + 1) (j - i - 1));
              ok_val (`String card_id)
            end
            else if contains_sub expr "(todo/flow-brief" then
              ok_val
                (`String
                  (Printf.sprintf
                     "%s\nPPCUTMOCK\nBRIEF BODY\nPPCUTCOLSMOCK\n,TODO,CODE,LOGIC-REVIEW,DONE\n"
                     !card_state))
            else if contains_sub expr "(todo/item/state" then
              if contains_sub expr "todo/cycle" || contains_sub expr "todo/set-state" then begin
                (* write-back batch! *)
                (if contains_sub expr "LOGIC-REVIEW" then card_state := "LOGIC-REVIEW"
                 else card_state := "LOGIC-REVIEW");
                comments := expr :: !comments;
                card_assignee := "";
                ok_val (`String (Printf.sprintf "ev1|cmt1|%s|unassigned" !card_state))
              end
              else ok_val (`String (Printf.sprintf "ok|%s" !card_state))
            else if contains_sub expr "(todo/item/unassign" then begin
              card_assignee := "";
              ok_val (`String card_id)
            end
            else ok_val (`String "ok")
        | _ ->
            let headers = Httpun.Headers.of_list [ ("content-length", "0") ] in
            Httpun.Reqd.respond_with_string reqd
              (Httpun.Response.create ~headers `Not_found) "")
  in
  let error_handler _sa ?request:_ _err _resp = () in
  let conn_handler =
    Httpun_eio.Server.create_connection_handler ~request_handler ~error_handler ~sw
  in
  let server_sw_done, resolve_stop = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Switch.run (fun accept_sw ->
          Eio.Fiber.first
            (fun () ->
              while true do
                Eio.Net.accept_fork socket ~sw:accept_sw ~on_error:ignore
                  (fun sock addr -> conn_handler addr sock)
              done)
            (fun () -> Eio.Promise.await server_sw_done)));

  let log_dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "pp-ws-flow-test-%d" (Unix.getpid ()))
  in
  (try Unix.mkdir log_dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  Fun.protect
    ~finally:(fun () ->
      Eio.Promise.resolve resolve_stop ();
      rm_rf log_dir)
    (fun () ->
      let run_cmd args =
        let proc_mgr = Eio.Stdenv.process_mgr env in
        let full_cmd =
          Printf.sprintf
            "PP_URL=%s PP_TOKEN=tok-test PP_USER=alice GLOCHID_URL=%s PP_FLOW_LOG_DIR=%s sh %s %s >/dev/null 2>&1"
            (Filename.quote base_url) (Filename.quote base_url)
            (Filename.quote log_dir) (Filename.quote flow_sh) args
        in
        Eio.Switch.run (fun child_sw ->
            let p =
              Eio.Process.spawn ~sw:child_sw proc_mgr [ "/bin/sh"; "-c"; full_cmd ]
            in
            match Eio.Process.await p with
            | `Exited c -> c
            | `Signaled _ -> 128)
      in
      (* 1) Active glochid:<sid>@<ts> lease with active feed blocks --claim *)
      card_assignee := "glochid:other-sess@1760000000";
      feed_stale := false;
      let rc_busy = run_cmd (Printf.sprintf "--claim %s" card_id) in
      Alcotest.(check int) "active glochid lease refuses claim (rc=3)" 3 rc_busy;

      (* 2) Feed-inactivity reclaim lets --claim succeed *)
      feed_stale := true;
      let rc_reclaim = run_cmd (Printf.sprintf "--claim --runner glochid %s" card_id) in
      Alcotest.(check int) "inactive glochid lease reclaimed (rc=0)" 0 rc_reclaim;

      (* 3) Full --run --runner glochid end-to-end *)
      card_assignee := "";
      card_state := "CODE";
      let rc_run = run_cmd (Printf.sprintf "--run --runner glochid %s" card_id) in
      Alcotest.(check int) "pp-flow --runner glochid exits 0" 0 rc_run;
      Alcotest.(check string) "submitted card id to /runs" card_id !submitted_card;
      Alcotest.(check string) "card advanced to LOGIC-REVIEW" "LOGIC-REVIEW" !card_state;
      Alcotest.(check string) "claim lease released after write-back" "" !card_assignee;
      Alcotest.(check bool) "evidence comment posted on write-back" true
        (List.exists (fun s -> contains_sub s "dune build ok") !comments);

      (* 4) Malformed lease timestamps do not trigger arithmetic errors *)
      card_assignee := "glochid:bad-ts@not_digits[0]";
      let rc_malformed_glochid =
        run_cmd (Printf.sprintf "--claim --runner glochid %s" card_id)
      in
      Alcotest.(check int) "malformed glochid lease ts reclaims cleanly" 0
        rc_malformed_glochid;
      card_assignee := "executor:badpid@not_digits";
      let rc_malformed_exec = run_cmd (Printf.sprintf "--claim %s" card_id) in
      Alcotest.(check int) "malformed executor lease reclaims cleanly" 0
        rc_malformed_exec;

      (* 5) Consecutive /runs/status poll failures abort cleanly *)
      let run_env_cmd env_prefix args =
        let proc_mgr = Eio.Stdenv.process_mgr env in
        let full_cmd =
          Printf.sprintf
            "PP_URL=%s PP_TOKEN=tok-test PP_USER=alice GLOCHID_URL=%s PP_FLOW_LOG_DIR=%s %s sh %s %s >/dev/null 2>&1"
            (Filename.quote base_url) (Filename.quote base_url)
            (Filename.quote log_dir) env_prefix (Filename.quote flow_sh) args
        in
        Eio.Switch.run (fun child_sw ->
            let p =
              Eio.Process.spawn ~sw:child_sw proc_mgr [ "/bin/sh"; "-c"; full_cmd ]
            in
            match Eio.Process.await p with
            | `Exited c -> c
            | `Signaled _ -> 128)
      in
      card_assignee := "";
      card_state := "CODE";
      fail_status_polls := true;
      let rc_poll_err =
        run_env_cmd "PP_FLOW_GLOCHID_POLL_SLEEP=0.05 PP_FLOW_GLOCHID_POLL_MAX_ERRS=3"
          (Printf.sprintf "--run --runner glochid %s" card_id)
      in
      fail_status_polls := false;
      Alcotest.(check bool) "consecutive /runs/status errors exit non-zero" true
        (rc_poll_err <> 0);

      (* 6) Wall-clock timeout aborts non-terminal /runs/status polling *)
      card_assignee := "";
      card_state := "CODE";
      never_terminal := true;
      let rc_poll_timeout =
        run_env_cmd "PP_FLOW_GLOCHID_POLL_SLEEP=0.05 PP_FLOW_GLOCHID_TIMEOUT=1"
          (Printf.sprintf "--run --runner glochid %s" card_id)
      in
      never_terminal := false;
      Alcotest.(check bool) "poll timeout exits non-zero" true
        (rc_poll_timeout <> 0))

let () =
  Alcotest.run "workstreams"
    [
      ( "projects-plan",
        [ Alcotest.test_case "deftype, grouping, order, archive, visibility"
            `Quick test_projects_plan ] );
      ( "scope",
        [ Alcotest.test_case "routes, XSS escaping, standup v2"
            `Quick test_scope_routes_xss_standup ] );
      ( "session-is-the-run",
        [ Alcotest.test_case "feed-inactivity reclaim & lease ts"
            `Quick test_feed_inactivity_reclaim ] );
      ( "glochid-runner",
        [ Alcotest.test_case "pp-flow.sh --runner glochid & feed reclaim"
            `Quick test_pp_flow_glochid_runner ] );
    ]
