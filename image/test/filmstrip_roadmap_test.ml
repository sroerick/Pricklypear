(** Behavioral tests for pp/borge/filmstrip.borg#filmstrip-shell/roadmap-tiers
    and pp/pricklypear.borg#filmstrip.

    Loads the REAL Nopales packages (libs/std, libs/html, libs/css,
    libs/lookbook, libs/structed, libs/layout, libs/pads, libs/filmstrip)
    into Pricklypear_lisp.Eval backed by Primitives.make_with_defaults +
    Prims_hyper.register_pure_prims + an in-memory one-tree/route/request
    shim. Zero DB required.

    Verifies:
      1. The SAME workspace state lowers cleanly to:
         - live web HTML (filmstrip/page)
         - pad-tree HTML (filmstrip/scene-html / pads/render-html)
         - pad-scene JSON v0 (filmstrip/scene / pads/render-scene)
         - terminal ANSI output (filmstrip/ansi / pads/render-ansi)
         while preserving focus/selection across mutations (POST /filmstrip/focus)
         and passing pads/quarantine-check.
      2. ANSI transport/class quarantine: Tier-3 (html . ...) hx-* attrs
         and CSS class attrs are honored by HTML lowering and completely
         ignored by ANSI lowering (no hx-* or class= leaks).
      3. Host-provided seams (workspace persistence via filmstrip/ws-node /
         ws-save / filmstrip/register-store!, plus cascade inventory via
         filmstrip/apps / filmstrip/browse) override cleanly without modifying
         libs/filmstrip/lib.pp, and all lowerings consume the host seam.
      4. Route-by-route twin-pane verification loop (filmstrip/twin-pane,
         filmstrip/twin-verify) via pads/render-twin-pane and pads/verify-all.
      5. Fail-soft pane bodies when app packages (todo/notes/calendar) are
         not loaded. *)

open Pricklypear_lisp.Ast

let () = Mirage_crypto_rng_unix.use_default ()

let contains_sub hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  m = 0 || go 0

let find_libs_dir () =
  let rec up n dir =
    if n > 10 then failwith "filmstrip_roadmap_test: not found: libs/filmstrip/lib.pp"
    else
      let direct = Filename.concat dir "libs" in
      let nested = Filename.concat (Filename.concat dir "pp") "libs" in
      if Sys.file_exists (Filename.concat direct "filmstrip/lib.pp") then direct
      else if Sys.file_exists (Filename.concat nested "filmstrip/lib.pp") then nested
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

type harness = {
  prims : Pricklypear_image_lib.Primitives.t;
  env : Pricklypear_lisp.Ast.env;
  whoami : string ref;
  req_method : string ref;
  req_path : string ref;
  req_params : (string * string) list ref;
  hx_req : bool ref;
  routes : (string, string) Hashtbl.t;
  tree_nodes : (string, string) Hashtbl.t;
  types : (string, string list) Hashtbl.t;
}

let str_arg = function
  | VStr s | VSymbol s -> s
  | v -> Pricklypear_lisp.Reader.pp_value v

let eval_in (h : harness) (code : string) : value =
  try
    Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
        Pricklypear_lisp.Eval.eval_string_direct
          ~prims:Pricklypear_lisp.Eval.empty_prims h.env
          ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:4_000_000 ())
          code)
  with Pricklypear_lisp.Ast.Interp_error e ->
    Alcotest.failf "Interp_error: %s\n  in: %s"
      (Pricklypear_lisp.Ast.pp_interp_error e) code

let eval_str (h : harness) (code : string) : string =
  match eval_in h code with
  | VStr s -> s
  | v -> Alcotest.failf "expected VStr, got %s" (Pricklypear_lisp.Reader.pp_value v)

let eval_bool (h : harness) (code : string) : bool =
  match eval_in h code with
  | VBool b -> b
  | VNil -> false
  | v -> Alcotest.failf "expected VBool, got %s" (Pricklypear_lisp.Reader.pp_value v)

let eval_pp (h : harness) (code : string) : string =
  Pricklypear_lisp.Reader.pp_value (eval_in h code)

let load_pkg (h : harness) libs_dir pkg =
  let path = Filename.concat (Filename.concat libs_dir pkg) "lib.pp" in
  let src = drop_package_form (read_file path) in
  let forms = Pricklypear_lisp.Reader.read_all src in
  Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
      List.iter
        (fun expr ->
          ignore
            (Pricklypear_lisp.Eval.eval
               ~prims:Pricklypear_lisp.Eval.empty_prims h.env
               ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:4_000_000 ())
               expr))
        forms)

let rec assoc_of = function
  | VList xs ->
      List.filter_map
        (function
          | VPair (k, v) -> Some (str_arg k, str_arg v)
          | VList [ k; v ] -> Some (str_arg k, str_arg v)
          | _ -> None)
        xs
  | _ -> []

let json_of_value_str v =
  match v with
  | VStr s -> s
  | _ -> Yojson.Safe.to_string (Prims_pure.value_to_json v)

let make_harness () =
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  Pricklypear_image_lib.Prims_hyper.register_pure_prims prims;
  let env = Pricklypear_lisp.Env.create () in
  let whoami = ref "alice" in
  let req_method = ref "GET" in
  let req_path = ref "/filmstrip" in
  let req_params = ref [] in
  let hx_req = ref false in
  let routes = Hashtbl.create 32 in
  let tree_nodes = Hashtbl.create 32 in
  let types = Hashtbl.create 16 in
  let reg name fn =
    Pricklypear_image_lib.Primitives.register_sync prims name fn
  in
  reg "whoami" (fun _ -> VStr !whoami);
  reg "node-path" (fun args ->
      match args with
      | [ t; id ] ->
          VStr (Printf.sprintf "data.u.%s.%s.%s" !whoami (str_arg t) (str_arg id))
      | _ -> VStr "");
  reg "deftype" (fun args ->
      match args with
      | t :: fs ->
          let tname = str_arg t in
          Hashtbl.replace types tname (List.map str_arg fs);
          VStr tname
      | [] -> VNil);
  reg "type-fields" (fun args ->
      match args with
      | [ t ] -> (
          match Hashtbl.find_opt types (str_arg t) with
          | Some fs -> VList (List.map (fun s -> VStr s) fs)
          | None -> VNil)
      | _ -> VNil);
  reg "tree/get" (fun args ->
      match args with
      | [ p ] -> (
          let path = str_arg p in
          match Hashtbl.find_opt tree_nodes path with
          | None -> VNil
          | Some body_json ->
              let body_j =
                try Yojson.Safe.from_string body_json
                with _ -> `String body_json
              in
              VStr
                (Yojson.Safe.to_string
                   (`Assoc [ ("path", `String path); ("body", body_j) ])))
      | _ -> VNil);
  reg "tree/upsert" (fun args ->
      match args with
      | [ p; _kind; _ty; body ] ->
          let path = str_arg p in
          Hashtbl.replace tree_nodes path (json_of_value_str body);
          VStr path
      | _ -> VNil);
  reg "request-method" (fun _ -> VStr !req_method);
  reg "request-path" (fun _ -> VStr !req_path);
  reg "request-param" (fun args ->
      match args with
      | [ k ] -> (
          match List.assoc_opt (str_arg k) !req_params with
          | Some v -> VStr v
          | None -> VStr "")
      | _ -> VStr "");
  reg "hx-request?" (fun _ -> VBool !hx_req);
  reg "render-html" (fun args ->
      match args with [ v ] -> VStr (str_arg v) | _ -> VStr "");
  reg "garden-welcome" (fun _ -> VStr "Welcome from the test garden");
  reg "public-board-tiles" (fun _ -> VStr "<div class=\"board\">tiles</div>");
  reg "route" (fun args ->
      match args with
      | [ p; h ] ->
          let path = str_arg p in
          Hashtbl.replace routes path (str_arg h);
          VStr path
      | _ -> VNil);
  reg "route/lookup" (fun args ->
      match args with
      | [ p ] -> (
          match Hashtbl.find_opt routes (str_arg p) with
          | Some h -> VStr h
          | None -> VNil)
      | _ -> VNil);
  reg "route/dispatch" (fun args ->
      match args with
      | handler_v :: meth_v :: path_v :: rest ->
          let params =
            match rest with p :: _ -> assoc_of p | [] -> []
          in
          let hdrs =
            match rest with _ :: hdr :: _ -> assoc_of hdr | _ -> []
          in
          let old_m = !req_method
          and old_p = !req_path
          and old_ps = !req_params
          and old_hx = !hx_req in
          req_method := str_arg meth_v;
          req_path := str_arg path_v;
          req_params := params;
          hx_req :=
            List.exists
              (fun (k, v) ->
                String.lowercase_ascii k = "hx-request"
                && String.lowercase_ascii v = "true")
              hdrs;
          Fun.protect
            ~finally:(fun () ->
              req_method := old_m;
              req_path := old_p;
              req_params := old_ps;
              hx_req := old_hx)
            (fun () ->
              let hname = str_arg handler_v in
              Pricklypear_lisp.Eval.eval
                ~prims:Pricklypear_lisp.Eval.empty_prims env
                ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:4_000_000 ())
                (App (Var hname, [])))
      | _ -> VStr "");
  Hashtbl.iter
    (fun name _ -> Pricklypear_lisp.Env.define env name (VPrim name))
    prims;
  let h =
    {
      prims;
      env;
      whoami;
      req_method;
      req_path;
      req_params;
      hx_req;
      routes;
      tree_nodes;
      types;
    }
  in
  let libs_dir = find_libs_dir () in
  List.iter (load_pkg h libs_dir)
    [ "std"; "html"; "css"; "lookbook"; "structed"; "layout"; "pads"; "filmstrip" ];
  h

let dispatch h ~meth ~path ?(params = []) ?(hx = true) () =
  h.req_method := meth;
  h.req_path := path;
  h.req_params := params;
  h.hx_req := hx;
  match Hashtbl.find_opt h.routes path with
  | None -> Alcotest.failf "route not registered: %s" path
  | Some handler -> eval_str h (Printf.sprintf "(%s)" handler)

let install_app_fixtures h =
  ignore
    (eval_in h
       {|(seq
           (define todo/list/all
             (lambda ()
               (list (cons "l1" (dict-set* "{}" (list "title" "Inbox")))
                     (cons "l2" (dict-set* "{}" (list "title" "Someday"))))))
           (define todo/item/all
             (lambda ()
               (list (cons "i1" (dict-set* "{}" (list "list_id" "l1" "title" "Ship ANSI" "state" "todo")))
                     (cons "i2" (dict-set* "{}" (list "list_id" "l2" "title" "Read book" "state" "done"))))))
           (define notes/list-light
             (lambda ()
               (list (list "n1" "2026-12-06" "Welcome Note" "welcome-note"))))
           (define calendar/today (lambda () "2026-12-06"))
           (define calendar/all-events
             (lambda ()
               (list (cons "e1" (dict-set* "{}" (list "day" "2026-12-06" "title" "Standup"))))))
           (define todos/page (lambda () "<div>todo fragment</div>"))
           (define notes/page (lambda () "<div>notes fragment</div>"))
           (route "/todos" "todos/page")
           (route "/notes" "notes/page"))|})

(* ====================================================================
   1. Same workspace lowers cleanly to HTML, scene JSON, and ANSI
   ==================================================================== *)

let test_same_workspace_lowerings () =
  let h = make_harness () in
  install_app_fixtures h;
  (* Open /todos and /notes through real POST /filmstrip/open routes *)
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/open" ~params:[ ("route", "/todos") ] ());
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/open" ~params:[ ("route", "/notes") ] ());
  (* Cycle /notes width from third -> half, select /todos in cascade, then focus /notes *)
  let notes_id = eval_str h {|(filmstrip/pane-id (nth (nth (filmstrip/row) 1) 1))|} in
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/width" ~params:[ ("id", notes_id) ] ());
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/cascade" ~params:[ ("d", "0"); ("t", "/todos") ] ());
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/focus" ~params:[ ("dir", "right") ] ());

  (* Shared pad tree passes pads/quarantine-check cleanly *)
  let q_errs =
    eval_pp h
      {|(let ((row (filmstrip/row)))
          (pads/quarantine-check
            (filmstrip/scene-tree (nth row 0) (nth row 1) (nth row 2))))|}
  in
  Alcotest.(check string) "workspace scene-tree passes quarantine" "()" q_errs;

  (* 1a. Web shell HTML lowering (filmstrip/page) *)
  let page_html = dispatch h ~meth:"GET" ~path:"/filmstrip" ~hx:false () in
  Alcotest.(check bool) "page HTML has fs-shell" true (contains_sub page_html "id=\"fs-shell\"");
  Alcotest.(check bool) "page HTML has /todos pane third" true (contains_sub page_html "fs-pane fs-third");
  Alcotest.(check bool) "page HTML focuses /notes (fs-half focused)" true
    (contains_sub page_html "fs-pane fs-half focused");

  (* 1b. Pad-tree HTML lowering (filmstrip/scene-html) *)
  let pad_html = eval_str h "(filmstrip/scene-html)" in
  Alcotest.(check bool) "pad HTML has flex:2 for third pane" true (contains_sub pad_html "flex:2");
  Alcotest.(check bool) "pad HTML has flex:3 for half pane" true (contains_sub pad_html "flex:3");
  Alcotest.(check bool) "pad HTML renders todos + notes bodies" true
    (contains_sub pad_html "Inbox (1)" && contains_sub pad_html "Welcome Note");

  (* 1c. Scene JSON v0 lowering (filmstrip/scene) *)
  let scene_json = eval_str h "(filmstrip/scene)" in
  let j = Yojson.Safe.from_string scene_json in
  let open Yojson.Safe.Util in
  Alcotest.(check int) "scene version 0" 0 (j |> member "version" |> to_int);
  let root_kids = j |> member "root" |> member "kids" |> to_list in
  Alcotest.(check int) "scene root has 3 kids" 3 (List.length root_kids);
  let strip_cols =
    List.nth root_kids 2 |> member "kids" |> to_list
    |> List.filter (fun n -> n |> member "kind" |> to_string = "column")
  in
  Alcotest.(check int) "scene strip has 2 pane columns" 2 (List.length strip_cols);
  let p0 = List.nth strip_cols 0 and p1 = List.nth strip_cols 1 in
  Alcotest.(check string) "scene /todos grow:2" "grow:2"
    (p0 |> member "attrs" |> member "size" |> to_string);
  Alcotest.(check string) "scene /notes grow:3" "grow:3"
    (p1 |> member "attrs" |> member "size" |> to_string);
  let p0_title = List.nth (p0 |> member "kids" |> to_list) 0 in
  let p1_title = List.nth (p1 |> member "kids" |> to_list) 0 in
  Alcotest.(check bool) "scene /todos unfocused (no sel)" true
    (p0_title |> member "attrs" |> member "sel" = `Null);
  Alcotest.(check string) "scene /notes focused (sel=1)" "1"
    (p1_title |> member "attrs" |> member "sel" |> to_string);

  (* 1d. Terminal ANSI lowering (filmstrip/ansi) *)
  let ansi = eval_str h "(filmstrip/ansi)" in
  Alcotest.(check bool) "ANSI renders /todos and /notes" true
    (contains_sub ansi "/todos" && contains_sub ansi "/notes");
  Alcotest.(check bool) "ANSI places /todos and /notes on the same horizontal row" true
    (List.exists
       (fun line -> contains_sub line "/todos" && contains_sub line "/notes")
       (String.split_on_char '\n' ansi));
  Alcotest.(check bool) "ANSI highlights focused /notes with sel accent" true
    (contains_sub ansi "\027[1;36m/notes\027[0m");
  Alcotest.(check bool) "ANSI does NOT highlight unfocused /todos" false
    (contains_sub ansi "\027[1;36m/todos\027[0m");
  Alcotest.(check bool) "ANSI highlights selected cascade entry todos" true
    (contains_sub ansi "\027[1;36mtodos\027[0m");
  Alcotest.(check bool) "ANSI preserves dim hint" true
    (contains_sub ansi "\027[2mkiosk view -- edit at /filmstrip\027[0m");
  Alcotest.(check bool) "ANSI renders pane summary bodies" true
    (contains_sub ansi "Inbox (1)" && contains_sub ansi "Welcome Note");
  (* Quarantine: no web transport or CSS class leaks in ANSI *)
  Alcotest.(check bool) "ANSI quarantine: no hx-*" false (contains_sub ansi "hx-");
  Alcotest.(check bool) "ANSI quarantine: no class=" false (contains_sub ansi "class=");
  Alcotest.(check bool) "ANSI quarantine: no HTML tags" false (contains_sub ansi "<div");

  (* Width argument honored by (filmstrip/ansi width) *)
  let ansi_wide = eval_str h "(filmstrip/ansi 120)" in
  Alcotest.(check bool) "ANSI 120-col contains focused /notes" true
    (contains_sub ansi_wide "\027[1;36m/notes\027[0m");

  (* Focus mutation updates ALL lowerings in lockstep *)
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/focus" ~params:[ ("dir", "left") ] ());
  let page_html2 = dispatch h ~meth:"GET" ~path:"/filmstrip" ~hx:false () in
  let scene2 = Yojson.Safe.from_string (eval_str h "(filmstrip/scene)") in
  let ansi2 = eval_str h "(filmstrip/ansi)" in
  Alcotest.(check bool) "HTML focuses /todos after focus left" true
    (contains_sub page_html2 "fs-pane fs-third focused");
  let strip2 =
    List.nth (scene2 |> member "root" |> member "kids" |> to_list) 2
    |> member "kids" |> to_list
    |> List.filter (fun n -> n |> member "kind" |> to_string = "column")
  in
  Alcotest.(check string) "scene /todos gets sel=1 after focus left" "1"
    (List.nth (List.nth strip2 0 |> member "kids" |> to_list) 0
     |> member "attrs" |> member "sel" |> to_string);
  Alcotest.(check bool) "scene /notes loses sel after focus left" true
    (List.nth (List.nth strip2 1 |> member "kids" |> to_list) 0
     |> member "attrs" |> member "sel" = `Null);
  Alcotest.(check bool) "ANSI highlights /todos after focus left" true
    (contains_sub ansi2 "\027[1;36m/todos\027[0m");
  Alcotest.(check bool) "ANSI drops highlight from /notes after focus left" false
    (contains_sub ansi2 "\027[1;36m/notes\027[0m")

(* ====================================================================
   2. Quarantine proof: Tier-3 hx-* and class attrs never leak into ANSI
   ==================================================================== *)

let test_ansi_quarantine_with_transport_attrs () =
  let h = make_harness () in
  let ok =
    eval_bool h
      {|(let ((tree
                (pad (quote row)
                  (list (cons (quote gap) "8")
                        (cons (quote class) "fs-content")
                        (cons (quote html)
                              (list (cons (quote hx-post) "/filmstrip/open")
                                    (cons (quote hx-target) "#fs-sink"))))
                  (pad (quote column)
                    (list (cons (quote size) (list (quote grow) 2))
                          (cons (quote class) "fs-pane focused"))
                    (pad (quote text)
                      (list (cons (quote sel) "1")
                            (cons (quote class) "fs-title")
                            (cons (quote html) (list (cons (quote hx-swap) "outerHTML"))))
                      "/todos"))
                  (pad (quote column)
                    (list (cons (quote size) (list (quote grow) 3))
                          (cons (quote class) "fs-pane"))
                    (pad (quote text) (list (cons (quote class) "fs-title")) "/notes")))))
          (let ((q (pads/quarantine-check tree))
                (html-out (pads/render-html tree))
                (ansi-out (pads/render-ansi tree 80)))
            (and (null? q)
                 (string-contains? html-out "hx-post=\"/filmstrip/open\"")
                 (string-contains? html-out "class=\"fs-pane focused\"")
                 (string-contains? ansi-out "\027[1;36m/todos\027[0m")
                 (string-contains? ansi-out "/notes")
                 (not (string-contains? ansi-out "hx-"))
                 (not (string-contains? ansi-out "class="))
                 (not (string-contains? ansi-out "fs-pane"))
                 (not (string-contains? ansi-out "outerHTML")))))|}
  in
  Alcotest.(check bool) "Tier-3 hx-* and class render in HTML, quarantined from ANSI" true ok

(* ====================================================================
   3. Host seams: ws-node/ws-save + apps/browse overrides without core edits
   ==================================================================== *)

let test_host_seams_override () =
  let h = make_harness () in
  (* Verify default tree store starts empty *)
  Alcotest.(check int) "default store starts empty" 0 (Hashtbl.length h.tree_nodes);

  (* Register a host-owned backing store (simulating glochid's local file) *)
  let host_ws_box = ref "" in
  let host_writes = ref 0 in
  Pricklypear_image_lib.Primitives.register_sync h.prims "host/ws-read"
    (fun _ ->
      if !host_ws_box = "" then VNil
      else
        let body_j =
          try Yojson.Safe.from_string !host_ws_box
          with _ -> `String !host_ws_box
        in
        VStr (Yojson.Safe.to_string (`Assoc [ ("body", body_j) ])));
  Pricklypear_image_lib.Primitives.register_sync h.prims "host/ws-write"
    (fun args ->
      match args with
      | [ fields ] ->
          host_ws_box := json_of_value_str fields;
          incr host_writes;
          fields
      | _ -> VNil);
  Pricklypear_lisp.Env.define h.env "host/ws-read" (VPrim "host/ws-read");
  Pricklypear_lisp.Env.define h.env "host/ws-write" (VPrim "host/ws-write");

  (* 3a. Host overrides workspace backing via filmstrip/register-store! + apps/browse *)
  ignore
    (eval_in h
       {|(seq
           (filmstrip/register-store! host/ws-read host/ws-write)
           (define filmstrip/apps
             (lambda ()
               (list (list "chat" "/chat")
                     (list "code" "/code")
                     (list "bindings" "/bindings"))))
           (define filmstrip/browse
             (lambda (path)
               (cons (list (filmstrip/apps)) #f)))
           (define chat/page (lambda () "<div>chat host pane</div>"))
           (define code/page (lambda () "<div>code host pane</div>"))
           (route "/chat" "chat/page")
           (route "/code" "code/page"))|});

  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/open" ~params:[ ("route", "/chat") ] ());
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/open" ~params:[ ("route", "/code") ] ());
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/cascade" ~params:[ ("d", "0"); ("t", "/code") ] ());

  (* Default Postgres/one-tree backend was NEVER touched by host override *)
  Alcotest.(check int) "default tree_nodes untouched when host store registered" 0
    (Hashtbl.length h.tree_nodes);
  Alcotest.(check int) "host store recorded 3 writes (2 opens + cascade)" 3 !host_writes;

  (* All three lowerings + start menu reflect the host seams *)
  let scene_s = eval_str h "(filmstrip/scene)" in
  let ansi_s = eval_str h "(filmstrip/ansi)" in
  let page_s = dispatch h ~meth:"GET" ~path:"/filmstrip" ~hx:false () in

  Alcotest.(check bool) "scene reflects host /chat and /code panes" true
    (contains_sub scene_s "/chat" && contains_sub scene_s "/code");
  Alcotest.(check bool) "scene reflects host cascade selection on code" true
    (let j = Yojson.Safe.from_string scene_s in
     let open Yojson.Safe.Util in
     let col0 =
       List.nth (j |> member "root" |> member "kids" |> to_list) 0
       |> member "kids" |> to_list |> List.hd |> member "kids" |> to_list
     in
     List.exists
       (fun n ->
         n |> member "text" |> to_string = "code"
         && n |> member "attrs" |> member "sel" = `String "1")
       col0);
  Alcotest.(check bool) "ANSI reflects host panes + focused /code + selected cascade code" true
    (contains_sub ansi_s "/chat"
     && contains_sub ansi_s "\027[1;36m/code\027[0m"
     && contains_sub ansi_s "\027[1;36mcode\027[0m");
  Alcotest.(check bool) "ANSI does NOT list habitat /todos when host apps overrode it" false
    (contains_sub ansi_s "todos");
  Alcotest.(check bool) "HTML page renders host panes + host start menu" true
    (contains_sub page_s "/chat" && contains_sub page_s "/bindings");

  (* 3b. Direct redefinition of filmstrip/ws-node and filmstrip/ws-save also works *)
  let alt_box = ref "" in
  Pricklypear_image_lib.Primitives.register_sync h.prims "alt/ws-read"
    (fun _ ->
      if !alt_box = "" then VNil
      else
        let body_j =
          try Yojson.Safe.from_string !alt_box
          with _ -> `String !alt_box
        in
        VStr (Yojson.Safe.to_string (`Assoc [ ("body", body_j) ])));
  Pricklypear_image_lib.Primitives.register_sync h.prims "alt/ws-write"
    (fun args ->
      match args with
      | [ fields ] ->
          alt_box := json_of_value_str fields;
          fields
      | _ -> VNil);
  Pricklypear_lisp.Env.define h.env "alt/ws-read" (VPrim "alt/ws-read");
  Pricklypear_lisp.Env.define h.env "alt/ws-write" (VPrim "alt/ws-write");
  ignore
    (eval_in h
       {|(seq
           (define filmstrip/ws-node (lambda () (alt/ws-read)))
           (define filmstrip/ws-save (lambda (fields) (alt/ws-write fields))))|});
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/open" ~params:[ ("route", "/chat") ] ());
  let ansi_alt = eval_str h "(filmstrip/ansi)" in
  Alcotest.(check bool) "ws-node/ws-save override writes to alt store" true (!alt_box <> "");
  Alcotest.(check bool) "ws-node/ws-save override lowers /chat in ANSI" true
    (contains_sub ansi_alt "\027[1;36m/chat\027[0m");
  Alcotest.(check bool) "ws-node/ws-save override does not include /code from first host store" false
    (contains_sub ansi_alt "/code")

(* ====================================================================
   4. Twin-pane verify loop + fail-soft pane bodies without app packages
   ==================================================================== *)

let test_twin_pane_verify_and_fail_soft () =
  let h = make_harness () in
  (* No todo/notes/calendar packages loaded: /todos pane fails soft in scene & ansi *)
  ignore
    (eval_in h
       {|(seq
           (define todos/page (lambda () "<div>stub</div>"))
           (route "/todos" "todos/page"))|});
  ignore (dispatch h ~meth:"POST" ~path:"/filmstrip/open" ~params:[ ("route", "/todos") ] ());
  let scene_soft = eval_str h "(filmstrip/scene)" in
  let ansi_soft = eval_str h "(filmstrip/ansi)" in
  Alcotest.(check bool) "fail-soft scene body when todo/list/all unbound" true
    (contains_sub scene_soft "open in browser /filmstrip");
  Alcotest.(check bool) "fail-soft ansi body when todo/list/all unbound" true
    (contains_sub ansi_soft "open in browser /filmstrip");

  (* Twin-pane verify loop: green route + red drifted route *)
  let green_ok =
    eval_bool h
      {|(let ((rep
                (filmstrip/twin-verify
                  (list
                    (list "/card"
                      (lambda () (layout/card "Hi" (html/p "Body")))
                      (lambda () (pads/layout-card-pad "Hi" (html/p "Body"))))))))
          (and (pads/port-gate? rep)
               (= (pads/attr (quote green) rep) 1)
               (= (pads/attr (quote red) rep) 0)))|}
  in
  Alcotest.(check bool) "filmstrip/twin-verify green route passes port gate" true green_ok;

  let twin_red_html =
    eval_str h
      {|(pads/render-html
          (filmstrip/twin-pane "/filmstrip"
            "<div class=\"legacy\">old</div>"
            (pad (quote column) (list) "new")))|}
  in
  Alcotest.(check bool) "filmstrip/twin-pane renders drifted red badge + both sides" true
    (contains_sub twin_red_html "pads-twin-pane"
     && contains_sub twin_red_html "badge-red"
     && contains_sub twin_red_html "pads-twin-legacy"
     && contains_sub twin_red_html "pads-twin-pads")

let () =
  Alcotest.run "filmstrip_roadmap"
    [ ( "roadmap-tiers"
      , [ Alcotest.test_case "same-workspace-three-lowerings" `Quick
            test_same_workspace_lowerings
        ; Alcotest.test_case "ansi-quarantine-with-transport-attrs" `Quick
            test_ansi_quarantine_with_transport_attrs
        ; Alcotest.test_case "host-seams-override" `Quick
            test_host_seams_override
        ; Alcotest.test_case "twin-pane-verify-and-fail-soft" `Quick
            test_twin_pane_verify_and_fail_soft
        ] )
    ]
