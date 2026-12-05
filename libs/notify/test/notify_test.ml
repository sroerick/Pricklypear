(** Pricklypear Notify — real Nopales evaluation tests for
    borge/notify.borg#notify/ntfy-delivery (libs/ntfy/lib.pp) and
    borge/notify.borg#notify/in-habitat-feed (libs/notify/lib.pp).

    Evaluates the shipped Nopales package sources directly via
    Pricklypear_lisp + Pricklypear_pure_prims against an in-memory store
    and mock HTTP/request prims (no Postgres, no network). *)

open Pricklypear_lisp.Ast

module Eval = Pricklypear_lisp.Eval
module Env = Pricklypear_lisp.Env
module Reader = Pricklypear_lisp.Reader
module Control = Pricklypear_lisp.Control
module Manifest = Pricklypear_lisp.Package_manifest

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let strip_line_comments (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec go i in_str esc =
    if i >= len then Buffer.contents buf
    else
      let c = s.[i] in
      if in_str then (
        Buffer.add_char buf c;
        if esc then go (i + 1) true false
        else if c = '\\' then go (i + 1) true true
        else if c = '"' then go (i + 1) false false
        else go (i + 1) true false)
      else if c = '"' then (
        Buffer.add_char buf c;
        go (i + 1) true false)
      else if c = ';' then
        let rec skip j =
          if j >= len then len
          else if s.[j] = '\n' then (Buffer.add_char buf '\n'; j + 1)
          else skip (j + 1)
        in
        go (skip (i + 1)) false false
      else (
        Buffer.add_char buf c;
        go (i + 1) false false)
  in
  go 0 false false

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let str_of_atom = function
  | VStr s | VSymbol s -> s
  | v -> failwith ("expected string/symbol, got " ^ Reader.pp_value v)

type http_call = {
  url : string;
  headers_json : string;
  body : string;
}

type harness = {
  env : env;
  prims : Eval.prim_table;
  run : expr -> value;
  eval_str : string -> value;
  deftypes : (string * string list) list ref;
  routes : (string * string) list ref;
  manifests : Manifest.t list ref;
  rows_tbl : (string, (string * string) list) Hashtbl.t;
  http_calls : http_call list ref;
  http_handler : (http_call -> value) ref;
  req_method : string ref;
  req_hx : bool ref;
  req_params : (string * string) list ref;
  clock_tick : int ref;
}

let make_harness () : harness =
  let prims = Eval.make_prim_table () in
  Prims_pure.install prims;
  let deftypes = ref [] in
  let routes = ref [] in
  let manifests = ref [] in
  let rows_tbl : (string, (string * string) list) Hashtbl.t = Hashtbl.create 16 in
  let next_id = ref 0 in
  let http_calls = ref [] in
  let http_handler =
    ref (fun _ ->
        VStr {|{"ok":true,"status":200,"headers":{},"body":"{\"id\":\"ok-1\"}","err":"","kind":"ok"}|})
  in
  let req_method = ref "GET" in
  let req_hx = ref false in
  let req_params = ref [] in
  let clock_tick = ref 0 in
  let reg name fn = Hashtbl.replace prims name fn in
  reg "deftype" (fun args ->
      match args with
      | ty :: fields ->
          let tname = str_of_atom ty in
          let fnames = List.map str_of_atom fields in
          deftypes := (tname, fnames) :: !deftypes;
          VStr ("defined type " ^ tname)
      | [] -> raise (Interp_error (Prim_error ("deftype", "need type name", "bad-args"))));
  reg "route" (fun args ->
      match args with
      | [ VStr path; VStr handler ] ->
          routes := (path, handler) :: !routes;
          VStr path
      | _ -> raise (Interp_error (Prim_error ("route", "need path handler", "bad-args"))));
  reg "create" (fun args ->
      match args with
      | [ ty; VStr fields_json ] ->
          let tname = str_of_atom ty in
          incr next_id;
          let id = Printf.sprintf "%s-%04d" tname !next_id in
          let prev = Option.value ~default:[] (Hashtbl.find_opt rows_tbl tname) in
          Hashtbl.replace rows_tbl tname (prev @ [ (id, fields_json) ]);
          VStr id
      | _ -> raise (Interp_error (Prim_error ("create", "need type fields-json", "bad-args"))));
  reg "rows" (fun args ->
      match args with
      | [ ty ] | [ ty; VInt _ ] ->
          let tname = str_of_atom ty in
          let rs = Option.value ~default:[] (Hashtbl.find_opt rows_tbl tname) in
          VList (List.map (fun (id, json) -> VPair (VStr id, VStr json)) rs)
      | _ -> raise (Interp_error (Prim_error ("rows", "need type [limit]", "bad-args"))));
  reg "update-field" (fun args ->
      match args with
      | [ ty; VStr id; VStr field; VStr value ] ->
          let tname = str_of_atom ty in
          let rs = Option.value ~default:[] (Hashtbl.find_opt rows_tbl tname) in
          let updated =
            List.map
              (fun (rid, json) ->
                if rid <> id then (rid, json)
                else
                  let j =
                    match Yojson.Safe.from_string json with
                    | `Assoc kvs ->
                        let v_json =
                          if value = "true" then `Bool true
                          else if value = "false" then `Bool false
                          else `String value
                        in
                        `Assoc ((field, v_json) :: List.remove_assoc field kvs)
                    | other -> other
                  in
                  (rid, Yojson.Safe.to_string j))
              rs
          in
          Hashtbl.replace rows_tbl tname updated;
          VStr id
      | _ ->
          raise
            (Interp_error
               (Prim_error ("update-field", "need type id field value", "bad-args"))));
  reg "now-iso" (fun _ ->
      incr clock_tick;
      VStr (Printf.sprintf "2026-12-05T09:00:%02dZ" !clock_tick));
  reg "http-post" (fun args ->
      match args with
      | [ VStr url; VStr headers_json; VStr body ] ->
          let call = { url; headers_json; body } in
          http_calls := call :: !http_calls;
          !http_handler call
      | _ ->
          raise
            (Interp_error
               (Prim_error ("http-post", "need url headers-json body", "bad-args"))));
  reg "hx-request?" (fun _ -> VBool !req_hx);
  reg "request-method" (fun _ -> VStr !req_method);
  reg "request-param" (fun args ->
      match args with
      | [ VStr k ] ->
          (match List.assoc_opt k !req_params with
           | Some v -> VStr v
           | None -> VNil)
      | _ -> VNil);
  reg "redirect" (fun args ->
      match args with
      | [ VStr target ] -> VStr ("__redirect__:" ^ target)
      | _ -> raise (Interp_error (Prim_error ("redirect", "need target", "bad-args"))));
  let env = Env.create () in
  Hashtbl.iter (fun name _ -> Env.define env name (VPrim name)) prims;
  let run expr =
    let budget = Eval.make_budget () in
    Control.run_sync ~prims (fun () -> Eval.eval ~budget ~prims env expr)
  in
  let eval_str code =
    let forms = Reader.read_all (strip_line_comments code) in
    List.fold_left (fun _ f -> run f) VNil forms
  in
  let load_package path =
    let forms = Reader.read_all (strip_line_comments (read_file path)) in
    List.iter
      (fun form ->
        match form with
        | App (Var "package", _) ->
            (match Manifest.parse_form form with
             | Ok m -> manifests := m :: !manifests
             | Error e -> failwith ("package manifest parse error: " ^ e))
        | _ -> ignore (run form))
      forms
  in
  let load_define path name =
    let forms = Reader.read_all (strip_line_comments (read_file path)) in
    match
      List.find_opt
        (function App (Var "define", Var n :: _) -> n = name | _ -> false)
        forms
    with
    | Some form -> ignore (run form)
    | None -> failwith ("missing define " ^ name ^ " in " ^ path)
  in
  let libs_dir =
    if Sys.file_exists "../../std/lib.pp" then "../.."
    else if Sys.file_exists "libs/std/lib.pp" then "libs"
    else
      let rec up n d =
        if n > 10 then failwith "notify_test: libs/ directory not found"
        else
          let cand = Filename.concat d "libs" in
          if Sys.file_exists (Filename.concat cand "std/lib.pp") then cand
          else up (n + 1) (Filename.dirname d)
      in
      up 0 (Sys.getcwd ())
  in
  let lib_path pkg = Filename.concat (Filename.concat libs_dir pkg) "lib.pp" in
  (* Load std's json-escape, full libs/html, libs/ntfy, and libs/notify *)
  load_define (lib_path "std") "json-escape";
  load_package (lib_path "html");
  load_package (lib_path "ntfy");
  load_package (lib_path "notify");
  {
    env;
    prims;
    run;
    eval_str;
    deftypes;
    routes;
    manifests;
    rows_tbl;
    http_calls;
    http_handler;
    req_method;
    req_hx;
    req_params;
    clock_tick;
  }

let expect_vstr label = function
  | VStr s -> s
  | v -> Alcotest.failf "%s: expected VStr, got %s" label (Reader.pp_value v)

let expect_vint label = function
  | VInt n -> Int64.to_int n
  | v -> Alcotest.failf "%s: expected VInt, got %s" label (Reader.pp_value v)

(* ---- ntfy-delivery tests ----------------------------------------------- *)

let test_ntfy_missing_config_clean_error () =
  let h = make_harness () in
  match h.eval_str {|(ntfy/send "Hello" "World")|} with
  | v -> Alcotest.failf "expected error when ntfy-config missing, got %s" (Reader.pp_value v)
  | exception Interp_error (User_error (msg, _)) ->
      Alcotest.(check bool) "mentions ntfy-config" true
        (contains ~needle:"ntfy-config" msg)
  | exception exn ->
      Alcotest.failf "expected clean User_error, got %s" (Printexc.to_string exn)

let test_ntfy_incomplete_config_never_leaks_secret () =
  let h = make_harness () in
  let secret_token = "tk_super_secret_bearer_999" in
  let secret_topic = "priv-topic-secret-888" in
  (* Missing topic with secret token present *)
  ignore
    (h.eval_str
       (Printf.sprintf
          {|(create 'ntfy-config "{\"url\":\"https://ntfy.sh\",\"topic\":\"\",\"token\":\"%s\"}")|}
          secret_token));
  (match h.eval_str {|(ntfy/send "Hello" "World")|} with
   | _ -> Alcotest.fail "expected error on blank topic"
   | exception Interp_error (User_error (msg, _)) ->
       Alcotest.(check bool) "error does not leak token" false
         (contains ~needle:secret_token msg));
  (* Missing url with secret topic and token present *)
  Hashtbl.clear h.rows_tbl;
  ignore
    (h.eval_str
       (Printf.sprintf
          {|(create 'ntfy-config "{\"url\":\"\",\"topic\":\"%s\",\"token\":\"%s\"}")|}
          secret_topic secret_token));
  match h.eval_str {|(ntfy/send "Hello" "World")|} with
  | _ -> Alcotest.fail "expected error on blank url"
  | exception Interp_error (User_error (msg, _)) ->
      Alcotest.(check bool) "error does not leak topic" false
        (contains ~needle:secret_topic msg);
      Alcotest.(check bool) "error does not leak token" false
        (contains ~needle:secret_token msg)

let test_ntfy_send_headers_and_opts () =
  let h = make_harness () in
  ignore
    (h.eval_str
       {|(create 'ntfy-config "{\"url\":\"https://ntfy.example.org/\",\"topic\":\"/my-secret-topic\",\"token\":\"tok-xyz\"}")|});
  (* 1. Convenience (ntfy/send title body) *)
  let resp =
    expect_vstr "ntfy/send"
      (h.eval_str {|(ntfy/send "Daily \"Quote\"" "Line 1\nLine 2")|})
  in
  let resp_j = Yojson.Safe.from_string resp in
  Alcotest.(check bool) "payload ok" true
    Yojson.Safe.Util.(resp_j |> member "ok" |> to_bool);
  let c1 = List.hd !(h.http_calls) in
  Alcotest.(check string) "normalized url/topic"
    "https://ntfy.example.org/my-secret-topic" c1.url;
  Alcotest.(check string) "body delivered" "Line 1\nLine 2" c1.body;
  let hdr1 = Yojson.Safe.from_string c1.headers_json in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "Title escaped & parsed" {|Daily "Quote"|}
    (hdr1 |> member "Title" |> to_string);
  Alcotest.(check string) "Priority defaults to default" "default"
    (hdr1 |> member "Priority" |> to_string);
  Alcotest.(check string) "Bearer token sent" "Bearer tok-xyz"
    (hdr1 |> member "Authorization" |> to_string);
  Alcotest.(check bool) "Click omitted when empty" true
    (hdr1 |> member "Click" = `Null);
  Alcotest.(check bool) "Tags omitted when empty" true
    (hdr1 |> member "Tags" = `Null);
  (* 2. Full (ntfy/send/opts title body click priority tags) *)
  ignore
    (h.eval_str
       {|(ntfy/send/opts "Standup" "Ready for review" "https://pricklypear.rocks/notify" "high" "bell,cactus")|});
  let c2 = List.hd !(h.http_calls) in
  let hdr2 = Yojson.Safe.from_string c2.headers_json in
  Alcotest.(check string) "Title" "Standup" (hdr2 |> member "Title" |> to_string);
  Alcotest.(check string) "Priority high" "high" (hdr2 |> member "Priority" |> to_string);
  Alcotest.(check string) "Tags" "bell,cactus" (hdr2 |> member "Tags" |> to_string);
  Alcotest.(check string) "Click" "https://pricklypear.rocks/notify"
    (hdr2 |> member "Click" |> to_string);
  Alcotest.(check string) "Authorization" "Bearer tok-xyz"
    (hdr2 |> member "Authorization" |> to_string)

let test_ntfy_4xx_returns_and_transient_raises () =
  let h = make_harness () in
  ignore
    (h.eval_str
       {|(create 'ntfy-config "{\"url\":\"https://ntfy.sh\",\"topic\":\"t1\"}")|});
  (* 4xx returns payload dict so caller can inspect *)
  h.http_handler :=
    (fun _ ->
      VStr {|{"ok":false,"status":429,"headers":{},"body":"rate limited","err":"HTTP 429","kind":"http-client-error"}|});
  let r429 = expect_vstr "429 dict" (h.eval_str {|(ntfy/send "Ping" "Body")|}) in
  let j = Yojson.Safe.from_string r429 in
  let open Yojson.Safe.Util in
  Alcotest.(check bool) "429 ok=false" false (j |> member "ok" |> to_bool);
  Alcotest.(check int) "429 status" 429 (j |> member "status" |> to_int);
  Alcotest.(check string) "429 kind" "http-client-error" (j |> member "kind" |> to_string);
  (* Transient raises so jobs runner retries *)
  h.http_handler :=
    (fun _ ->
      raise
        (Interp_error
           (Prim_error ("http-post", "transient: curl: (7) Failed to connect", "transient"))));
  match h.eval_str {|(ntfy/send "Ping" "Body")|} with
  | _ -> Alcotest.fail "expected transient Prim_error to propagate"
  | exception Interp_error (Prim_error ("http-post", _msg, kind)) ->
      Alcotest.(check string) "transient propagated" "transient" kind

(* ---- in-habitat-feed tests --------------------------------------------- *)

let test_notify_manifest_schema_and_routes () =
  let h = make_harness () in
  (* Manifest has nav contribution *)
  let notify_m =
    List.find_opt (fun (m : Manifest.t) -> m.name = "notify") !(h.manifests)
  in
  (match notify_m with
   | None -> Alcotest.fail "missing (package notify ...) manifest"
   | Some m ->
       Alcotest.(check bool) "contributes nav notify/nav-badge" true
         (List.exists
            (function
              | Manifest.Nav "notify/nav-badge" -> true
              | _ -> false)
            m.contributions));
  (* Type declaration *)
  (match List.assoc_opt "notification" !(h.deftypes) with
   | None -> Alcotest.fail "notification deftype not registered"
   | Some fields ->
       List.iter
         (fun f ->
           Alcotest.(check bool) ("field " ^ f) true (List.mem f fields))
         [ "title"; "body"; "link"; "source"; "read"; "created_at" ]);
  (* Routes registered *)
  List.iter
    (fun (p, fn) ->
      Alcotest.(check (option string)) ("route " ^ p) (Some fn)
        (List.assoc_opt p !(h.routes)))
    [ ("/partials/notify/badge", "notify/badge-route")
    ; ("/partials/notify/feed", "notify/feed-route")
    ; ("/notify", "notify/page") ]

let test_notify_aggregate_unread_and_mark_read () =
  let h = make_harness () in
  Alcotest.(check int) "initially 0 unread" 0
    (expect_vint "unread 0" (h.eval_str "(notify/unread-count)"));
  let id1 =
    expect_vstr "id1"
      (h.eval_str {|(notify/from "todo" "Ship release" "Card due today" "/todos")|})
  in
  let _id2 =
    expect_vstr "id2"
      (h.eval_str {|(notify/from "flashcards" "12 cards due" "Review queue ready" "/flashcards")|})
  in
  let id3 =
    expect_vstr "id3"
      (h.eval_str {|(notify "Mention in lobby" "Alice mentioned you" "/chat")|})
  in
  Alcotest.(check int) "3 unread across packages" 3
    (expect_vint "unread 3" (h.eval_str "(notify/unread-count)"));
  (* Newest-first ordering *)
  let first_id =
    expect_vstr "newest first"
      (h.eval_str "(car (car (notify/rows 100)))")
  in
  Alcotest.(check string) "newest row is id3" id3 first_id;
  (* Mark one read *)
  ignore (h.eval_str (Printf.sprintf {|(notify/mark-read %S)|} id1));
  Alcotest.(check int) "2 unread after mark-read" 2
    (expect_vint "unread 2" (h.eval_str "(notify/unread-count)"));
  (* Mark all read *)
  let marked = expect_vint "mark-all-read" (h.eval_str "(notify/mark-all-read)") in
  Alcotest.(check int) "marked 2 rows" 2 marked;
  Alcotest.(check int) "0 unread after mark-all-read" 0
    (expect_vint "unread 0" (h.eval_str "(notify/unread-count)"))

let test_notify_deliver_fanout () =
  let h = make_harness () in
  (* Without ntfy-config: in-habitat write still succeeds *)
  let id1 =
    expect_vstr "deliver no-ntfy"
      (h.eval_str {|(notify/deliver "dabar" "Daily Verse" "John 3:16" "/dabar?ref=John+3:16")|})
  in
  Alcotest.(check bool) "id non-empty" true (String.length id1 > 0);
  Alcotest.(check int) "1 unread in habitat" 1
    (expect_vint "unread 1" (h.eval_str "(notify/unread-count)"));
  Alcotest.(check int) "no http-post without config" 0 (List.length !(h.http_calls));
  (* With ntfy-config: writes in-habitat AND pushes via ntfy *)
  ignore
    (h.eval_str
       {|(create 'ntfy-config "{\"url\":\"https://ntfy.sh\",\"topic\":\"room-1\"}")|});
  let _id2 =
    expect_vstr "deliver with-ntfy"
      (h.eval_str {|(notify/deliver "chat" "DM from Bob" "Hey!" "https://pricklypear.rocks/chat")|})
  in
  Alcotest.(check int) "2 unread in habitat" 2
    (expect_vint "unread 2" (h.eval_str "(notify/unread-count)"));
  Alcotest.(check int) "1 http-post fired" 1 (List.length !(h.http_calls));
  let call = List.hd !(h.http_calls) in
  Alcotest.(check string) "pushed to topic" "https://ntfy.sh/room-1" call.url;
  Alcotest.(check string) "body matches" "Hey!" call.body

let test_notify_fragments_and_hx_poll () =
  let h = make_harness () in
  (* Chrome nav badge *)
  let nav = expect_vstr "nav-badge" (h.eval_str "(notify/nav-badge)") in
  Alcotest.(check bool) "nav badge polls /partials/notify/badge" true
    (contains ~needle:{|hx-get="/partials/notify/badge"|} nav);
  Alcotest.(check bool) "nav badge trigger load + poll" true
    (contains ~needle:{|hx-trigger="load, every 30s"|} nav);
  Alcotest.(check bool) "nav badge links to /notify" true
    (contains ~needle:{|href="/notify"|} nav);
  (* Badge route with 0 unread -> fragment without chrome *)
  let b0 = expect_vstr "badge 0" (h.eval_str "(notify/badge-route)") in
  Alcotest.(check bool) "render-html sentinel" true
    (String.starts_with ~prefix:"__html__:" b0);
  Alcotest.(check bool) "no html document chrome" false
    (contains ~needle:"<html" b0 || contains ~needle:"<body" b0);
  Alcotest.(check bool) "no unread class when 0" false
    (contains ~needle:"notify-badge-unread" b0);
  (* Add 2 rows from different packages, including XSS characters *)
  ignore (h.eval_str {|(notify/from "todo" "<script>alert(1)</script>" "Body & more" "/todos")|});
  ignore (h.eval_str {|(notify/from "chat" "New mention" "Check lobby" "/chat")|});
  let b2 = expect_vstr "badge 2" (h.eval_str "(notify/badge-route)") in
  Alcotest.(check bool) "badge shows count (2)" true
    (contains ~needle:"notify (2)" b2);
  Alcotest.(check bool) "badge has unread class" true
    (contains ~needle:"notify-badge-unread" b2);
  (* Feed route fragment without chrome *)
  let feed = expect_vstr "feed-route" (h.eval_str "(notify/feed-route)") in
  Alcotest.(check bool) "feed render-html sentinel" true
    (String.starts_with ~prefix:"__html__:" feed);
  Alcotest.(check bool) "feed has no <html> or <h1> chrome" false
    (contains ~needle:"<html" feed || contains ~needle:"<h1>" feed);
  Alcotest.(check bool) "feed hx-polls /partials/notify/feed" true
    (contains ~needle:{|hx-get="/partials/notify/feed"|} feed);
  Alcotest.(check bool) "feed shows [todo] source" true
    (contains ~needle:"[todo]" feed);
  Alcotest.(check bool) "feed shows [chat] source" true
    (contains ~needle:"[chat]" feed);
  Alcotest.(check bool) "feed HTML-escapes script tag" false
    (contains ~needle:"<script>" feed);
  Alcotest.(check bool) "feed has escaped script text" true
    (contains ~needle:"&lt;script&gt;alert(1)&lt;/script&gt;" feed);
  (* /notify page GET: hx-request? true -> bare fragment; false -> full page with h1 *)
  h.req_method := "GET";
  h.req_hx := true;
  let frag_page = expect_vstr "notify/page hx" (h.eval_str "(notify/page)") in
  Alcotest.(check bool) "hx GET omits h1 wrapper" false
    (contains ~needle:"<h1>" frag_page);
  h.req_hx := false;
  let full_page = expect_vstr "notify/page full" (h.eval_str "(notify/page)") in
  Alcotest.(check bool) "full GET includes h1 Notifications" true
    (contains ~needle:"<h1>Notifications</h1>" full_page);
  (* POST mark-all-read: hx returns updated fragment, non-hx redirects *)
  h.req_method := "POST";
  h.req_params := [ ("action", "mark-all-read") ];
  h.req_hx := true;
  let post_frag = expect_vstr "post hx" (h.eval_str "(notify/page)") in
  Alcotest.(check bool) "post hx shows All caught up" true
    (contains ~needle:"All caught up" post_frag);
  Alcotest.(check int) "0 unread after POST" 0
    (expect_vint "unread 0" (h.eval_str "(notify/unread-count)"));
  h.req_hx := false;
  let post_redir = expect_vstr "post non-hx" (h.eval_str "(notify/page)") in
  Alcotest.(check string) "non-hx redirects to /notify" "__redirect__:/notify" post_redir

let test_notify_safe_link_blocks_xss () =
  let h = make_harness () in
  let expect_bool label expected expr =
    match h.eval_str expr with
    | VBool b -> Alcotest.(check bool) label expected b
    | v -> Alcotest.failf "%s: expected VBool, got %s" label (Reader.pp_value v)
  in
  (* Unsafe schemes & protocol-relative URLs rejected *)
  expect_bool "javascript:" false {|(notify/safe-link? "javascript:alert(1)")|};
  expect_bool "JavaScript: mixed case" false {|(notify/safe-link? "JavaScript:alert(1)")|};
  expect_bool "leading whitespace javascript:" false {|(notify/safe-link? "  javascript:alert(1)")|};
  expect_bool "data:" false {|(notify/safe-link? "data:text/html,<script>alert(1)</script>")|};
  expect_bool "protocol-relative //" false {|(notify/safe-link? "//evil.test/phish")|};
  expect_bool "vbscript:" false {|(notify/safe-link? "vbscript:msgbox(1)")|};
  expect_bool "empty" false {|(notify/safe-link? "")|};
  (* Safe relative paths & http(s) allowed *)
  expect_bool "relative /notes/1" true {|(notify/safe-link? "/notes/1")|};
  expect_bool "https://wyo.town" true {|(notify/safe-link? "https://wyo.town")|};
  expect_bool "http://example.com" true {|(notify/safe-link? "http://example.com/ok")|};
  (* Rendered feed HTML omits <a href=...> for unsafe links and keeps safe anchors *)
  ignore (h.eval_str {|(notify/from "evil" "Bad JS" "x" "javascript:alert(1)")|});
  ignore (h.eval_str {|(notify/from "evil" "Bad Data" "x" "data:text/html,<b>hi</b>")|});
  ignore (h.eval_str {|(notify/from "evil" "Bad Proto" "x" "//evil.test")|});
  ignore (h.eval_str {|(notify/from "notes" "Good Note" "x" "/notes/1")|});
  ignore (h.eval_str {|(notify/from "web" "Good Web" "x" "https://wyo.town")|});
  let feed = expect_vstr "safe-link feed" (h.eval_str "(notify/feed-route)") in
  Alcotest.(check bool) "no javascript: href" false
    (contains ~needle:"javascript:" feed);
  Alcotest.(check bool) "no data: href" false
    (contains ~needle:"data:text/html" feed);
  Alcotest.(check bool) "no //evil.test href" false
    (contains ~needle:{|href="//evil.test"|} feed);
  Alcotest.(check bool) "unsafe titles render as <strong>" true
    (contains ~needle:"<strong>Bad JS</strong>" feed
     && contains ~needle:"<strong>Bad Data</strong>" feed
     && contains ~needle:"<strong>Bad Proto</strong>" feed);
  Alcotest.(check bool) "safe relative link renders anchor" true
    (contains ~needle:{|<a href="/notes/1">Good Note</a>|} feed);
  Alcotest.(check bool) "safe https link renders anchor" true
    (contains ~needle:{|<a href="https://wyo.town">Good Web</a>|} feed)

let () =
  Alcotest.run "pricklypear-notify"
    [ ( "ntfy-delivery"
      , [ ("missing ntfy-config raises clean User_error", `Quick,
           test_ntfy_missing_config_clean_error)
        ; ("incomplete config never leaks topic or token", `Quick,
           test_ntfy_incomplete_config_never_leaks_secret)
        ; ("send headers (Title, Priority, Tags, Click, Authorization)", `Quick,
           test_ntfy_send_headers_and_opts)
        ; ("4xx returns payload dict and transient raises", `Quick,
           test_ntfy_4xx_returns_and_transient_raises) ] )
    ; ( "in-habitat-feed"
      , [ ("manifest nav contribution, notification schema, and routes", `Quick,
           test_notify_manifest_schema_and_routes)
        ; ("uniform multi-package aggregation, unread counts, mark-read", `Quick,
           test_notify_aggregate_unread_and_mark_read)
        ; ("notify/deliver writes in-habitat and fans out to ntfy", `Quick,
           test_notify_deliver_fanout)
        ; ("hx-poll badge and chrome-free feed fragments + /notify POST", `Quick,
           test_notify_fragments_and_hx_poll)
        ; ("safe-link? blocks javascript:/data:// XSS and allows / and http(s)", `Quick,
           test_notify_safe_link_blocks_xss) ] ) ]
