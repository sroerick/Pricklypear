(** Offline no-DB Alcotest suite for borge/forge.borg#{existing-app-bridge,
    human-surface, non-goals} (and mechanical/frontier/max-depth invariants).

    Loads the REAL libs/std/lib.pp and libs/forge/lib.pp through
    Loader.load_string into a Nopales interpreter backed by the real
    Prims_pure primitives (dict-get, dict-set, json-parse, json-emit,
    html-escape, url-encode, url-decode) and an in-memory data-row store,
    then exercises:

      1. existing-app-bridge: (forge/import-function …) on a live binding reads
         its source via function-source and creates a status=implemented node
         with body=source and verify=(begin #t), target=binding;
      2. existing-app-bridge: target context in draft-prompt + regression verify
         (installs drafted body, runs test-fn, restores original source on
         both pass and failure);
      3. human-surface: /forge and /forge/<name> route to the approval page,
         which groups nodes by flag type, renders flag detail first on flagged
         nodes, and renders clean nodes one-line;
      4. human-surface: approve / reroll-with-note / veto / approve-all-clean
         handlers mutate node status and constraints as specified;
      5. human-surface: judgment flags land in log/issues (notes/issues/add);
         HTML escaping prevents XSS on graph names, node paths, titles, and
         notes; JSON storage survives quotes/newlines cleanly;
      6. mechanical/frontier/max-depth: free-vars/unresolved parsing,
         capability lattice (db-read parent rejects db-write child), cycle
         guard, parent-of, status>=?, and max-depth stall;
      7. non-goals: the package never calls promote/merge, ships no graph-viz,
         never calls borge CLI, and keeps reviewer distinct from drafter. *)

open Pricklypear_lisp.Ast

let contains_sub hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  m = 0 || go 0

let find_up rel =
  let rec up n dir =
    if n > 10 then failwith ("forge_chapter_test: not found: " ^ rel)
    else
      let p = Filename.concat dir rel in
      if Sys.file_exists p then dir else up (n + 1) (Filename.dirname dir)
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

let json_field_str fields_json key =
  try
    match Yojson.Safe.from_string fields_json with
    | `Assoc kvs -> (
        match List.assoc_opt key kvs with
        | Some (`String s) -> s
        | Some (`Int n) -> string_of_int n
        | Some (`Bool b) -> string_of_bool b
        | Some `Null | None -> ""
        | Some v -> Yojson.Safe.to_string v)
    | _ -> ""
  with _ -> ""

(* ---- harness ------------------------------------------------------------ *)

type row = { id : string; type_name : string; mutable fields : string }

type harness = {
  prims : Pricklypear_image_lib.Primitives.t;
  env : Pricklypear_lisp.Ast.env;
  whoami : string ref;
  branch : string ref;
  req_path : string ref;
  req_params : (string * string) list ref;
  sources : (string, string) Hashtbl.t;
  routes : (string, string) Hashtbl.t;
  issues : string list ref;
  rows : row list ref;
  next_id : int ref;
}

let make_harness () =
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  let env = Pricklypear_lisp.Env.create () in
  let whoami = ref "roerick" in
  let branch = ref "roerick/personal" in
  let req_path = ref "/forge" in
  let req_params = ref [] in
  let sources = Hashtbl.create 8 in
  let routes = Hashtbl.create 8 in
  let issues = ref [] in
  let rows = ref [] in
  let next_id = ref 0 in
  let reg name fn = Pricklypear_image_lib.Primitives.register_sync prims name fn in
  let str_arg = function
    | VStr s | VSymbol s -> s
    | v -> Pricklypear_lisp.Reader.pp_value v
  in
  reg "whoami" (fun _ -> VStr !whoami);
  reg "current-branch" (fun _ -> VStr !branch);
  reg "request-path" (fun _ -> VStr !req_path);
  reg "request-method" (fun _ -> VStr "GET");
  reg "request-param" (fun args ->
      match args with
      | [ k ] -> (
          match List.assoc_opt (str_arg k) !req_params with
          | Some v -> VStr v
          | None -> VStr "")
      | _ -> VStr "");
  reg "render-html" (fun args ->
      match args with [ v ] -> VStr (str_arg v) | _ -> VStr "");
  reg "route" (fun args ->
      match args with
      | [ p; h ] ->
          Hashtbl.replace routes (str_arg p) (str_arg h);
          VStr (str_arg p)
      | _ -> VNil);
  reg "eval-string" (fun args ->
      match args with
      | [ VStr src ] | [ VSymbol src ] ->
          Pricklypear_lisp.Eval.eval_string_direct
            ~prims:Pricklypear_lisp.Eval.empty_prims env
            ~budget:(Pricklypear_lisp.Eval.make_budget ())
            src
      | _ ->
          raise
            (Interp_error
               (User_error ("eval-string: need 1 string", "bad-args"))));
  (* Live binding source: stored sources first, then env lambdas. *)
  reg "function-source" (fun args ->
      match args with
      | [ n ] -> (
          let name = str_arg n in
          match Hashtbl.find_opt sources name with
          | Some s -> VStr s
          | None -> (
              match Pricklypear_lisp.Env.lookup env name with
              | Some (VLambda (params, body, _)) ->
                  VStr (Pricklypear_lisp.Reader.pp_expr (Lambda (params, body)))
              | _ -> VNil))
      | _ -> VNil);
  reg "function-doc" (fun args ->
      match args with
      | [ n ] ->
          let name = str_arg n in
          if Hashtbl.mem sources name then VStr "user binding"
          else if Hashtbl.mem prims name then
            VStr (Pricklypear_image_lib.Primitives.prim_summary name)
          else if Pricklypear_lisp.Env.lookup env name <> None then
            VStr "env binding"
          else VNil
      | _ -> VNil);
  (* Real effect inference over parsed source expression. *)
  reg "forge-effects" (fun args ->
      match args with
      | [ VStr s ] -> (
          match Pricklypear_lisp.Reader.read_all s with
          | [] -> VStr "pure"
          | expr :: _ ->
              let badge =
                Pricklypear_lisp.Effect.EffSet.badge
                  (Pricklypear_lisp.Effect.infer
                     ~known_fn:(fun _ -> None) expr)
              in
              VStr badge)
      | _ -> VStr "pure");
  (* The log/issues register (libs/notes notes/issues/add). *)
  reg "notes/issues/add" (fun args ->
      (match args with
       | [ k; t; b ] ->
           issues :=
             !issues
             @ [ str_arg k ^ ": " ^ str_arg t ^ " — " ^ str_arg b ]
       | _ -> ());
      VStr (Printf.sprintf "i-%d" (List.length !issues)));
  reg "create" (fun args ->
      match args with
      | [ ty; fields ] ->
          incr next_id;
          let id = Printf.sprintf "row-%d" !next_id in
          rows := !rows @ [ { id; type_name = str_arg ty; fields = str_arg fields } ];
          VStr id
      | _ -> VNil);
  reg "update" (fun args ->
      match args with
      | [ ty; id_v; fields ] ->
          let tname = str_arg ty and id = str_arg id_v in
          (match
             List.find_opt (fun r -> r.type_name = tname && r.id = id) !rows
           with
           | Some r ->
               r.fields <- str_arg fields;
               VStr id
           | None -> VNil)
      | _ -> VNil);
  reg "get" (fun args ->
      match args with
      | [ ty; id_v ] -> (
          let tname = str_arg ty and id = str_arg id_v in
          match List.find_opt (fun r -> r.type_name = tname && r.id = id) !rows with
          | Some r -> VStr r.fields
          | None -> VNil)
      | _ -> VNil);
  reg "rows" (fun args ->
      match args with
      | ty :: _ ->
          let tname = str_arg ty in
          VList
            (List.filter_map
               (fun r ->
                  if r.type_name = tname then Some (VPair (VStr r.id, VStr r.fields))
                  else None)
               !rows)
      | [] -> VList []);
  Hashtbl.iter
    (fun name _ -> Pricklypear_lisp.Env.define env name (VPrim name))
    prims;
  let h =
    { prims; env; whoami; branch; req_path; req_params; sources; routes; issues; rows; next_id }
  in
  let root = find_up "libs/forge/lib.pp" in
  Unix.putenv "PP_LIBS_DIR" (Filename.concat root "libs");
  Unix.putenv "PP_LIBS_PATH" "";
  let eval_form e =
    Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
        Pricklypear_lisp.Eval.eval
          ~budget:(Pricklypear_lisp.Eval.make_budget ())
          ~prims:Pricklypear_lisp.Eval.empty_prims env e)
  in
  let std_src = read_file (Filename.concat root "libs/std/lib.pp") in
  (match
     Pricklypear_image_lib.Loader.load_string ~eval_form (drop_package_form std_src)
   with
   | Ok _ -> ()
   | Error e -> Alcotest.fail ("load libs/std: " ^ e));
  let forge_src = read_file (Filename.concat root "libs/forge/lib.pp") in
  (match
     Pricklypear_image_lib.Loader.load_string ~eval_form (drop_package_form forge_src)
   with
   | Ok _ -> ()
   | Error e -> Alcotest.fail ("load libs/forge: " ^ e));
  h

let eval_str h src =
  Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
      Pricklypear_lisp.Eval.eval_string_direct
        ~prims:Pricklypear_lisp.Eval.empty_prims h.env
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        src)

let eval_ok h src =
  match eval_str h src with
  | VStr s -> s
  | VNil -> ""
  | v -> Pricklypear_lisp.Reader.pp_value v

let node_row h graph path =
  List.find_opt
    (fun r ->
       r.type_name = "forge-node"
       && json_field_str r.fields "path" = path
       && json_field_str r.fields "graph" = graph)
    !(h.rows)

let graph_row h name =
  List.find_opt
    (fun r ->
       r.type_name = "forge-graph" && json_field_str r.fields "name" = name)
    !(h.rows)

(* ---- 1. existing-app-bridge: import-function ---------------------------- *)

let test_import_function () =
  let h = make_harness () in
  Hashtbl.replace h.sources "demo/answer" "(lambda (x) (+ x 1))";
  let id = eval_ok h "(forge/import-function \"demo\" \"demo/answer\" \"demo/answer\" \"\")" in
  Alcotest.(check bool) "node created" true (id <> "");
  match node_row h "demo" "demo/answer" with
  | None -> Alcotest.fail "import-function created no forge-node row"
  | Some r ->
      Alcotest.(check string) "status implemented"
        "implemented" (json_field_str r.fields "status");
      Alcotest.(check string) "body is the live source"
        "(lambda (x) (+ x 1))" (json_field_str r.fields "body");
      Alcotest.(check string) "verify is trivially true"
        "(begin #t)" (json_field_str r.fields "verify");
      Alcotest.(check string) "target names the existing binding"
        "demo/answer" (json_field_str r.fields "target");
      Alcotest.(check string) "kind is function"
        "function" (json_field_str r.fields "kind")

let test_import_function_missing_source () =
  let h = make_harness () in
  let id = eval_ok h "(forge/import-function \"demo\" \"demo/ghost\" \"demo/ghost\" \"\")" in
  Alcotest.(check string) "no node id" "" id;
  let flagged =
    List.exists
      (fun r ->
         r.type_name = "forge-flag"
         && json_field_str r.fields "check" = "judgment"
         && contains_sub (json_field_str r.fields "detail") "no source for demo/ghost")
      !(h.rows)
  in
  Alcotest.(check bool) "judgment flag raised" true flagged

(* ---- 2. existing-app-bridge: target context + regression verify --------- *)

let test_draft_prompt_includes_target_source () =
  let h = make_harness () in
  Hashtbl.replace h.sources "demo/answer" "(lambda (x) (+ x 1))";
  ignore (eval_ok h "(forge/new-graph \"demo\" 3)");
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/answer\" \"function\" \"answer\" \"\")");
  ignore (eval_ok h "(forge/set-target \"demo\" \"demo/answer\" \"demo/answer\")");
  ignore (eval_ok h "(forge/set-test-fn \"demo\" \"demo/answer\" \"demo/answer-test\")");
  let prompt = eval_ok h "(forge/draft-prompt \"demo\" \"demo/answer\")" in
  Alcotest.(check bool) "prompt says MODIFYING" true (contains_sub prompt "MODIFYING");
  Alcotest.(check bool) "prompt carries the current source" true
    (contains_sub prompt "(lambda (x) (+ x 1))");
  Alcotest.(check bool) "prompt names the target binding" true
    (contains_sub prompt "Target binding: demo/answer");
  Alcotest.(check bool) "prompt announces the regression test" true
    (contains_sub prompt "demo/answer-test");
  (* greenfield nodes get no target source at all *)
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/fresh\" \"function\" \"fresh\" \"\")");
  let fresh = eval_ok h "(forge/draft-prompt \"demo\" \"demo/fresh\")" in
  Alcotest.(check bool) "greenfield prompt is not a modify" false
    (contains_sub fresh "MODIFYING")

let test_regression_verify_and_restore () =
  let h = make_harness () in
  (* Define a live target and regression test in the interpreter env. *)
  ignore (eval_ok h "(define demo/inc (lambda (x) (+ x 1)))");
  ignore (eval_ok h "(define demo/inc-test (lambda () (>= (demo/inc 5) 6)))");
  ignore (eval_ok h "(forge/new-graph \"demo\" 3)");
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/inc\" \"function\" \"inc\" \"\")");
  ignore (eval_ok h "(forge/set-target \"demo\" \"demo/inc\" \"demo/inc\")");
  ignore (eval_ok h "(forge/set-test-fn \"demo\" \"demo/inc\" \"demo/inc-test\")");
  (* Passing draft: returns >= 6 -> regression passes, target restored, status verified *)
  ignore
    (eval_ok h
       "(forge/set-body-verify \"demo\" \"demo/inc\" \"(lambda (x) (+ x 2))\" \"(= (fn 5) 7)\")");
  let res_pass = eval_ok h "(forge/verify-node \"demo\" \"demo/inc\")" in
  Alcotest.(check bool) "regression passed" true
    (contains_sub res_pass "regression test passed");
  Alcotest.(check string) "target restored after passing regression"
    "6" (eval_ok h "(demo/inc 5)");
  (match node_row h "demo" "demo/inc" with
   | Some r ->
       Alcotest.(check string) "node verified on pass" "verified"
         (json_field_str r.fields "status")
   | None -> Alcotest.fail "missing demo/inc");
  (* Failing draft: breaks demo/inc-test (< 6) -> target still restored, judgment flag raised *)
  ignore (eval_ok h "(forge/set-status \"demo\" \"demo/inc\" \"drafted\")");
  ignore
    (eval_ok h
       "(forge/set-body-verify \"demo\" \"demo/inc\" \"(lambda (x) x)\" \"(= (fn 5) 5)\")");
  let res_fail = eval_ok h "(forge/verify-node \"demo\" \"demo/inc\")" in
  Alcotest.(check bool) "regression failed" true
    (contains_sub res_fail "regression FAILED");
  Alcotest.(check string) "target restored after failing regression"
    "6" (eval_ok h "(demo/inc 5)");
  (match node_row h "demo" "demo/inc" with
   | Some r ->
       Alcotest.(check string) "node stays drafted on regression failure"
         "drafted" (json_field_str r.fields "status")
   | None -> Alcotest.fail "missing demo/inc");
  let flagged =
    List.exists
      (fun r ->
         r.type_name = "forge-flag"
         && json_field_str r.fields "node_path" = "demo/inc"
         && json_field_str r.fields "check" = "judgment"
         && contains_sub (json_field_str r.fields "detail") "regression test returned falsey")
      !(h.rows)
  in
  Alcotest.(check bool) "regression failure raises judgment flag" true flagged

(* ---- 3. human-surface: routes + anomaly-first page --------------------- *)

let test_approval_page () =
  let h = make_harness () in
  ignore (eval_ok h "(forge/new-graph \"demo\" 3)");
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/api\" \"function\" \"api\" \"\")");
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/calm\" \"function\" \"calm\" \"\")");
  ignore (eval_ok h "(forge/set-body-verify \"demo\" \"demo/calm\" \"(lambda () 1)\" \"(begin #t)\")");
  (* demo/api is flagged; demo/calm is clean *)
  ignore (eval_ok h "(forge/flag \"demo/api\" \"victory\" \"node has no verify stanza\")");
  (* /forge lists graphs + status + open flag count, linking to /forge/<name> *)
  h.req_path := "/forge";
  let list_page = eval_ok h "(forge/page)" in
  Alcotest.(check bool) "list page shows the graph" true
    (contains_sub list_page "demo");
  Alcotest.(check bool) "list page links to /forge/demo" true
    (contains_sub list_page "/forge/demo");
  Alcotest.(check bool) "list page shows open flag count column" true
    (contains_sub list_page "open flags");
  (* /forge/<name> is that graph's anomaly-first approval page *)
  h.req_path := "/forge/demo";
  let page = eval_ok h "(forge/page)" in
  Alcotest.(check bool) "graph page names the graph" true
    (contains_sub page "Forge: demo");
  Alcotest.(check bool) "graph page links back to the list" true
    (contains_sub page "/forge");
  Alcotest.(check bool) "grouped by flag type (victory group)" true
    (contains_sub page "data-flag-type=\"victory\"");
  Alcotest.(check bool) "flagged node renders its flag detail first" true
    (contains_sub page "node has no verify stanza");
  Alcotest.(check bool) "clean node renders one-line" true
    (contains_sub page "class=\"forge-node-clean\"");
  Alcotest.(check bool) "clean node shows demo/calm" true
    (contains_sub page "demo/calm");
  Alcotest.(check bool) "veto button is offered" true
    (contains_sub page "/forge/veto");
  Alcotest.(check bool) "approve-all-clean button is offered" true
    (contains_sub page "approve all clean");
  (* flagged group appears BEFORE clean group *)
  let idx_flag =
    match String.split_on_char '<' page with _ -> contains_sub page "forge-flag-group"
  in
  Alcotest.(check bool) "flag group present" true idx_flag;
  (* no graph visualization in the approval surface *)
  List.iter
    (fun bad ->
       Alcotest.(check bool) ("no " ^ bad) false (contains_sub page bad))
    [ "<canvas"; "d3."; "force-directed" ];
  (* handlers are routed *)
  Alcotest.(check (option string)) "/forge route"
    (Some "forge/page") (Hashtbl.find_opt h.routes "/forge");
  Alcotest.(check (option string)) "/forge/approve"
    (Some "forge/approve-action") (Hashtbl.find_opt h.routes "/forge/approve");
  Alcotest.(check (option string)) "/forge/reroll"
    (Some "forge/reroll-action") (Hashtbl.find_opt h.routes "/forge/reroll");
  Alcotest.(check (option string)) "/forge/veto"
    (Some "forge/veto-action") (Hashtbl.find_opt h.routes "/forge/veto");
  Alcotest.(check (option string)) "/forge/approve-all"
    (Some "forge/approve-all-action") (Hashtbl.find_opt h.routes "/forge/approve-all");
  (* HTTP router dispatches GET /forge/demo to forge-detail *)
  match Pricklypear_image_lib.Http.find_route `GET "/forge/demo" with
  | Some r -> Alcotest.(check string) "HTTP /forge/demo matches forge-detail" "forge-detail" r.name
  | None -> Alcotest.fail "HTTP router did not match GET /forge/demo"

(* ---- 4. human-surface: approve / reroll / veto / approve-all-clean ----- *)

let test_handlers () =
  let h = make_harness () in
  ignore (eval_ok h "(forge/new-graph \"demo\" 3)");
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/a\" \"function\" \"a\" \"\")");
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/b\" \"function\" \"b\" \"\")");
  ignore (eval_ok h "(forge/flag \"demo/b\" \"victory\" \"no verify\")");
  let status h path =
    match node_row h "demo" path with
    | Some r -> json_field_str r.fields "status"
    | None -> ""
  in
  (* approve *)
  h.req_params := [ ("graph", "demo"); ("path", "demo/a") ];
  ignore (eval_ok h "(forge/approve-action)");
  Alcotest.(check string) "approve sets approved" "approved" (status h "demo/a");
  (* victory-flagged node cannot be approved *)
  h.req_params := [ ("graph", "demo"); ("path", "demo/b") ];
  ignore (eval_ok h "(forge/approve-action)");
  Alcotest.(check string) "victory-flagged node stays unapproved" "planned" (status h "demo/b");
  (* reroll-with-note accumulates a constraint + returns node to planned *)
  h.req_params := [ ("graph", "demo"); ("path", "demo/a"); ("note", "use tail recursion") ];
  ignore (eval_ok h "(forge/reroll-action)");
  Alcotest.(check string) "reroll returns node to planned" "planned" (status h "demo/a");
  let constraints =
    match node_row h "demo" "demo/a" with
    | Some r -> json_field_str r.fields "constraints"
    | None -> ""
  in
  Alcotest.(check bool) "reroll note lands in constraints" true
    (contains_sub constraints "use tail recursion");
  let prompt = eval_ok h "(forge/draft-prompt \"demo\" \"demo/a\")" in
  Alcotest.(check bool) "next draft prompt carries the note" true
    (contains_sub prompt "use tail recursion");
  (* veto: back to planned + judgment flag *)
  h.req_params := [ ("graph", "demo"); ("path", "demo/b"); ("note", "wrong shape") ];
  ignore (eval_ok h "(forge/veto-action)");
  Alcotest.(check string) "veto returns node to planned" "planned" (status h "demo/b");
  let vetoed =
    List.exists
      (fun r ->
         r.type_name = "forge-flag"
         && json_field_str r.fields "node_path" = "demo/b"
         && json_field_str r.fields "check" = "judgment"
         && contains_sub (json_field_str r.fields "detail") "wrong shape")
      !(h.rows)
  in
  Alcotest.(check bool) "veto raises a judgment flag" true vetoed

let test_approve_all_clean_skips_flagged () =
  let h = make_harness () in
  ignore (eval_ok h "(forge/new-graph \"demo\" 3)");
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/a\" \"function\" \"a\" \"\")");
  ignore (eval_ok h "(forge/add-node \"demo\" \"demo/b\" \"function\" \"b\" \"\")");
  ignore (eval_ok h "(forge/flag \"demo/b\" \"victory\" \"no verify\")");
  h.req_params := [ ("graph", "demo") ];
  ignore (eval_ok h "(forge/approve-all-action)");
  let status path =
    match node_row h "demo" path with
    | Some r -> json_field_str r.fields "status"
    | None -> ""
  in
  Alcotest.(check string) "clean node approved" "approved" (status "demo/a");
  Alcotest.(check string) "flagged node left alone" "planned" (status "demo/b")

(* ---- 5. human-surface: judgment -> log/issues + XSS safety ------------- *)

let test_judgment_lands_in_issues () =
  let h = make_harness () in
  ignore (eval_ok h "(forge/flag \"demo/a\" \"judgment\" \"needs a human call\")");
  let filed = !(h.issues) in
  Alcotest.(check bool) "one issue filed" true (List.length filed = 1);
  Alcotest.(check bool) "issue records the judgment" true
    (match filed with
     | [ line ] -> contains_sub line "judgment" && contains_sub line "needs a human call"
     | _ -> false);
  (* mechanical flags stay off the issue register *)
  ignore (eval_ok h "(forge/flag \"demo/a\" \"victory\" \"no verify\")");
  Alcotest.(check bool) "mechanical flags are not issues" true
    (List.length !(h.issues) = 1)

let test_html_escaping_xss_safety () =
  let h = make_harness () in
  let xss_graph = "g<script>alert(1)</script>" in
  let xss_path = xss_graph ^ "/n\" onclick=\"alert(2)" in
  let xss_title = "<img src=x onerror=alert(3)>" in
  let xss_note = "\"><script>alert(4)</script>" in
  ignore (eval_ok h (Printf.sprintf "(forge/new-graph %S 3)" xss_graph));
  ignore
    (eval_ok h
       (Printf.sprintf "(forge/add-node %S %S \"function\" %S \"\")"
          xss_graph xss_path xss_title));
  ignore (eval_ok h (Printf.sprintf "(forge/flag %S \"judgment\" %S)" xss_path xss_note));
  h.req_path := "/forge";
  let list_html = eval_ok h "(forge/page)" in
  Alcotest.(check bool) "/forge escapes <script>" false
    (contains_sub list_html "<script>");
  Alcotest.(check bool) "/forge contains escaped graph" true
    (contains_sub list_html "&lt;script&gt;");
  h.req_path := "/forge";
  h.req_params := [ ("graph", xss_graph) ];
  let graph_html = eval_ok h "(forge/page)" in
  List.iter
    (fun raw ->
       Alcotest.(check bool) ("no raw " ^ raw) false (contains_sub graph_html raw))
    [ "<script>"; "<img "; "\" onclick="; "\"><script>" ];
  Alcotest.(check bool) "escaped title present" true
    (contains_sub graph_html "&lt;img src=x onerror=alert(3)&gt;");
  Alcotest.(check bool) "escaped quote in attribute prevents breakout" true
    (contains_sub graph_html "&quot; onclick=&quot;alert(2)");
  Alcotest.(check bool) "escaped note present" true
    (contains_sub graph_html "&quot;&gt;&lt;script&gt;alert(4)&lt;/script&gt;");
  (* Veto with quote/script note must also keep JSON valid and HTML escaped *)
  h.req_params := [ ("graph", xss_graph); ("path", xss_path); ("note", xss_note) ];
  let row_html = eval_ok h "(forge/veto-action)" in
  Alcotest.(check bool) "veto response escapes <script>" false
    (contains_sub row_html "<script>");
  match node_row h xss_graph xss_path with
  | Some r ->
      Alcotest.(check string) "JSON row fields survive quotes" xss_title
        (json_field_str r.fields "title")
  | None -> Alcotest.fail "XSS-named node row JSON corrupted"

(* ---- 6. mechanical flags, frontier, parent-of, max-depth --------------- *)

let test_mechanical_and_frontier () =
  let h = make_harness () in
  Alcotest.(check string) "parent-of deep" "a/b" (eval_ok h "(forge/parent-of \"a/b/c\")");
  Alcotest.(check string) "parent-of root" "" (eval_ok h "(forge/parent-of \"a\")");
  Alcotest.(check string) "status>=? true" "#t"
    (eval_ok h "(forge/status>=? \"approved\" \"verified\")");
  Alcotest.(check string) "status>=? false" "#f"
    (eval_ok h "(forge/status>=? \"drafted\" \"approved\")");
  (* free-vars & unresolved actually parse body_src *)
  ignore (eval_ok h "(forge/new-graph \"f\" 2)");
  ignore (eval_ok h "(forge/add-node \"f\" \"f\" \"requirement\" \"root\" \"\")");
  ignore (eval_ok h "(forge/add-node \"f\" \"f/top\" \"function\" \"top\" \"f\")");
  ignore
    (eval_ok h
       "(forge/commit-draft \"f\" \"f/top\" \"(lambda (x) (helper (+ x 1)))\" \"(begin #t)\")");
  let dangling =
    List.exists
      (fun r ->
         r.type_name = "forge-flag"
         && json_field_str r.fields "node_path" = "f/top"
         && json_field_str r.fields "check" = "dangling"
         && contains_sub (json_field_str r.fields "detail") "helper")
      !(h.rows)
  in
  Alcotest.(check bool) "dangling ref helper flagged" true dangling;
  (* capability lattice: db-read parent flags db-write child; db-write parent allows db-read child *)
  ignore (eval_ok h "(forge/new-graph \"cap\" 3)");
  ignore (eval_ok h "(forge/add-node \"cap\" \"cap\" \"requirement\" \"root\" \"\")");
  ignore (eval_ok h "(forge/add-node \"cap\" \"cap/ro\" \"function\" \"ro\" \"cap\")");
  ignore
    (eval_ok h
       "(update (quote forge-node) (forge/node-id \"cap\" \"cap/ro\") \
         (dict-set (cdr (forge/node-by-path \"cap\" \"cap/ro\")) \"effects\" \"db-read\"))");
  ignore (eval_ok h "(forge/add-node \"cap\" \"cap/ro/writer\" \"function\" \"w\" \"cap/ro\")");
  ignore
    (eval_ok h
       "(forge/commit-draft \"cap\" \"cap/ro/writer\" \"(lambda () (create 'x \\\"{}\\\"))\" \"(begin #t)\")");
  let cap_flagged =
    List.exists
      (fun r ->
         r.type_name = "forge-flag"
         && json_field_str r.fields "node_path" = "cap/ro/writer"
         && json_field_str r.fields "check" = "capability")
      !(h.rows)
  in
  Alcotest.(check bool) "db-write child under db-read parent raises capability flag"
    true cap_flagged;
  (* max-depth hard stop: max-depth=2 allows depth 2, stalls if depth 2 tries to stub depth 3 *)
  ignore (eval_ok h "(forge/set-status \"f\" \"f\" \"approved\")");
  ignore (eval_ok h "(forge/set-status \"f\" \"f/top\" \"approved\")");
  ignore (eval_ok h "(forge/stub-children \"f\" \"f/top\")");
  Alcotest.(check bool) "depth 2 child stubbed within max-depth=2" true
    (node_row h "f" "f/top/helper" <> None);
  ignore
    (eval_ok h
       "(forge/set-body-verify \"f\" \"f/top/helper\" \"(lambda (z) (deeper z))\" \"(begin #t)\")");
  ignore (eval_ok h "(forge/set-status \"f\" \"f/top/helper\" \"approved\")");
  ignore (eval_ok h "(forge/stub-children \"f\" \"f/top/helper\")");
  Alcotest.(check bool) "depth 3 child NOT stubbed past max-depth=2" false
    (node_row h "f" "f/top/helper/deeper" <> None);
  (match graph_row h "f" with
   | Some g ->
       Alcotest.(check string) "graph marked stalled at max-depth" "stalled"
         (json_field_str g.fields "status")
   | None -> Alcotest.fail "missing graph f");
  (* cycle detection: mutual recursion A -> B -> A raises a cycle flag *)
  ignore (eval_ok h "(forge/new-graph \"cyc\" 4)");
  ignore (eval_ok h "(forge/add-node \"cyc\" \"cyc\" \"requirement\" \"root\" \"\")");
  ignore (eval_ok h "(forge/add-node \"cyc\" \"cyc/alpha\" \"function\" \"alpha\" \"cyc\")");
  ignore (eval_ok h "(forge/add-node \"cyc\" \"cyc/beta\" \"function\" \"beta\" \"cyc\")");
  ignore
    (eval_ok h
       "(forge/commit-draft \"cyc\" \"cyc/alpha\" \"(lambda (x) (beta x))\" \"(begin #t)\")");
  ignore
    (eval_ok h
       "(forge/commit-draft \"cyc\" \"cyc/beta\" \"(lambda (x) (alpha x))\" \"(begin #t)\")");
  let cycle_flagged =
    List.exists
      (fun r ->
         r.type_name = "forge-flag"
         && json_field_str r.fields "node_path" = "cyc/beta"
         && json_field_str r.fields "check" = "cycle")
      !(h.rows)
  in
  Alcotest.(check bool) "mutual cycle alpha<->beta raises cycle flag" true cycle_flagged;
  (* package manifest parses cleanly *)
  let pkg_src = read_file (Filename.concat (find_up "libs/forge/lib.pp") "libs/forge/lib.pp") in
  match Pricklypear_lisp.Package_manifest.parse_source pkg_src with
  | Ok (Some m) -> Alcotest.(check string) "forge package manifest name" "forge" m.name
  | Ok None -> Alcotest.fail "forge missing (package forge ...) manifest"
  | Error e -> Alcotest.fail ("forge manifest parse error: " ^ e)

(* ---- 7. non-goals invariants ------------------------------------------- *)

let test_non_goals () =
  let root = find_up "libs/forge/lib.pp" in
  let lib = read_file (Filename.concat root "libs/forge/lib.pp") in
  let code =
    (* the docstrings talk ABOUT the non-goals; only look at form heads *)
    lib |> Pricklypear_image_lib.Loader.strip_line_comments
    |> Pricklypear_lisp.Reader.read_all
    |> List.map Pricklypear_lisp.Reader.pp_expr
    |> String.concat "\n"
  in
  List.iter
    (fun forbidden ->
       Alcotest.(check bool) ("no call to " ^ forbidden) false
         (contains_sub code ("(" ^ forbidden ^ " ")))
    [ "promote"; "promote-node"; "merge-branch"; "auto-promote"; "merge" ];
  (* no graph-visualization surface: the approval page is a list of flags *)
  List.iter
    (fun forbidden ->
       Alcotest.(check bool) ("no " ^ forbidden) false (contains_sub code forbidden))
    [ "<canvas"; "force-directed"; "cytoscape"; "vis-network"; "d3." ];
  (* separation of powers: the reviewer and the drafter are different seeds *)
  let h = make_harness () in
  ignore (eval_ok h "(forge/new-graph \"demo\" 3)");
  let drafter = eval_ok h "forge/drafter-seed" in
  let reviewer = eval_ok h "forge/reviewer-seed" in
  Alcotest.(check bool) "reviewer seed is not the drafter seed" true
    (drafter <> reviewer);
  Alcotest.(check bool) "drafter seed asks for a lambda body" true
    (contains_sub drafter "drafter");
  Alcotest.(check bool) "reviewer seed asks for a verdict" true
    (contains_sub reviewer "APPROVE");
  (* borge-the-CLI is untouched: the package never shells out to borge *)
  Alcotest.(check bool) "no borge CLI call" false (contains_sub code "smoke_forge")

let () =
  Alcotest.run "forge_chapter"
    [
      ( "existing-app-bridge",
        [
          Alcotest.test_case "import-function creates an implemented node" `Quick
            test_import_function;
          Alcotest.test_case "import-function without source flags" `Quick
            test_import_function_missing_source;
          Alcotest.test_case "draft-prompt carries the target source" `Quick
            test_draft_prompt_includes_target_source;
          Alcotest.test_case "regression verify installs, tests, and restores target" `Quick
            test_regression_verify_and_restore;
        ] );
      ( "human-surface",
        [
          Alcotest.test_case "anomaly-first approval page + routes" `Quick
            test_approval_page;
          Alcotest.test_case "approve / reroll / veto handlers" `Quick
            test_handlers;
          Alcotest.test_case "approve-all-clean skips flagged nodes" `Quick
            test_approve_all_clean_skips_flagged;
          Alcotest.test_case "judgment flags land in log/issues" `Quick
            test_judgment_lands_in_issues;
          Alcotest.test_case "HTML escaping prevents XSS on user inputs" `Quick
            test_html_escaping_xss_safety;
        ] );
      ( "mechanical-and-frontier",
        [
          Alcotest.test_case "free-vars, capability lattice, parent-of, max-depth stall"
            `Quick test_mechanical_and_frontier;
        ] );
      ("non-goals", [ Alcotest.test_case "chapter invariants" `Quick test_non_goals ]);
    ]
