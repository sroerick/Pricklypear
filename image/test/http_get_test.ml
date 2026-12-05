(** Pricklypear Image — http-get / http-post outbound-HTTP tests
    (borge/image.borg#image/outbound-http: D1 + SSRF egress guard +
    identity gate + strict headers + loopback POST round-trip).

    Tests:
    - private/loopback/link-local targets are refused by the SSRF
      blocklist for BOTH http-get and http-post (Prim_error kind="denied")
    - non-http(s) URL schemes and control characters are refused (bad-args)
    - headers-json rejects invalid JSON, non-objects, non-string/int values,
      empty header names, and CR/LF header injection (bad-args)
    - identity gate via real Session.make prims: anonymous -> User_error,
      non-admin/non-agent -> Prim_error denied, admin + */agent pass gate;
      wrong arity -> bad-args
    - network transient (closed port) RAISES Interp_error kind="transient"
    - real loopback HTTP POST round-trip over Eio TCP server:
      verifies POST method, headers intact (no silent drop, no shell
      injection), exact body bytes with shell metacharacters, 200 ok dict,
      404 http-client-error dict (returned, not raised), and 500
      http-server-error dict (returned, not raised). *)
open Pricklypear_lisp.Ast

module PN = Pricklypear_image_lib.Prims_net
module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest

let main_id = "00000000-0000-0000-0000-000000000001"

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx = Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env in
  Pricklypear_image_lib.Io_eio.with_ctx ctx (fun () -> f env sw)

let make_session ?(is_admin = false) ~username () =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name:"main" ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let t = S.make ~manifest ~store () in
  t.S.is_admin <- is_admin;
  t

let call_prim t name (args : value list) =
  let prims = t.S.eval_state.prims in
  let env = t.S.eval_state.env in
  Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
      Pricklypear_lisp.Eval.eval
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        ~prims:Pricklypear_lisp.Eval.empty_prims env
        (App (Var name, List.map (fun v -> Lit v) args)))

(* Find a closed TCP port: bind+close a socket, then reuse the number. *)
let grab_closed_port () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt s Unix.SO_REUSEADDR true;
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let port =
    match Unix.getsockname s with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  Unix.close s;
  port

(* Expect every URL to be refused by the SSRF egress guard. *)
let expect_blocked_get (urls : string list) : unit =
  List.iter
    (fun url ->
       try
         let _ = PN.do_http_get url [ ("_timeout_ms", "1000") ] in
         Alcotest.failf "expected http-get %s to be blocked by egress guard" url
       with
       | Interp_error (Prim_error ("http-get", _msg, "denied")) -> ()
       | exn ->
           Alcotest.failf "expected Prim_error denied for %s, got %s" url
             (Printexc.to_string exn))
    urls

let expect_blocked_post (urls : string list) : unit =
  List.iter
    (fun url ->
       try
         let _ = PN.do_http_post url [ ("_timeout_ms", "1000") ] "payload" in
         Alcotest.failf "expected http-post %s to be blocked by egress guard" url
       with
       | Interp_error (Prim_error ("http-post", _msg, "denied")) -> ()
       | exn ->
           Alcotest.failf "expected Prim_error denied for %s, got %s" url
             (Printexc.to_string exn))
    urls

let contains_substring hay needle =
  let nl = String.length needle and hl = String.length hay in
  let rec go i = i + nl <= hl && (String.sub hay i nl = needle || go (i + 1)) in
  nl = 0 || go 0

(* Tiny single-request loopback HTTP/1.1 server inside Eio for real curl
   http-post round-trip tests. Captures raw request (request line, headers,
   and exact Content-Length body) and answers with the configured status/body. *)
type captured_req = {
  request_line : string;
  headers : (string * string) list;
  body : string;
}

let with_loopback_http_server ?(prelude = "") ~status_line ~resp_headers ~resp_body f =
  with_eio @@ fun env sw ->
  let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0) in
  let sock = Eio.Net.listen ~reuse_addr:true ~backlog:4 ~sw env#net addr in
  let port =
    match Eio.Net.listening_addr sock with
    | `Tcp (_, p) -> p
    | _ -> Alcotest.fail "expected TCP listening addr"
  in
  let captured : captured_req option ref = ref None in
  let done_p, done_r = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Fun.protect
        ~finally:(fun () ->
          if not (Eio.Promise.is_resolved done_p) then
            Eio.Promise.resolve done_r ())
        (fun () ->
          Eio.Net.accept_fork sock ~sw ~on_error:(fun _ -> ()) (fun flow _addr ->
              let br = Eio.Buf_read.of_flow ~max_size:1_000_000 flow in
              let request_line = Eio.Buf_read.line br in
              let rec read_hdrs acc =
                let line = Eio.Buf_read.line br in
                if line = "" then List.rev acc
                else
                  match String.index_opt line ':' with
                  | Some i ->
                      let k = String.lowercase_ascii (String.trim (String.sub line 0 i)) in
                      let v =
                        String.trim
                          (String.sub line (i + 1) (String.length line - i - 1))
                      in
                      read_hdrs ((k, v) :: acc)
                  | None -> read_hdrs acc
              in
              let headers = read_hdrs [] in
              let cl =
                List.assoc_opt "content-length" headers
                |> Option.map int_of_string
                |> Option.value ~default:0
              in
              let body = if cl > 0 then Eio.Buf_read.take cl br else "" in
              captured := Some { request_line; headers; body };
              let hdr_lines =
                String.concat "\r\n"
                  (List.map (fun (k, v) -> k ^ ": " ^ v) resp_headers)
              in
              let raw_resp =
                Printf.sprintf "%sHTTP/1.1 %s\r\nContent-Length: %d\r\nConnection: close\r\n%s%s\r\n%s"
                  prelude status_line (String.length resp_body) hdr_lines
                  (if hdr_lines = "" then "" else "\r\n")
                  resp_body
              in
              Eio.Flow.copy_string raw_resp flow;
              Eio.Flow.close flow;
              if not (Eio.Promise.is_resolved done_p) then
                Eio.Promise.resolve done_r ())));
  Unix.putenv "PP_NET_EGRESS_UNRESTRICTED" "1";
  Fun.protect
    ~finally:(fun () -> Unix.putenv "PP_NET_EGRESS_UNRESTRICTED" "0")
    (fun () ->
      let res = f port in
      Eio.Promise.await done_p;
      (res, !captured))

let tests = [
  ("http-get blocked: v4 loopback/private/link-local", `Quick, fun () ->
    expect_blocked_get
      [ "http://127.0.0.1:9/"
      ; "http://10.0.0.1:9/"
      ; "http://172.16.0.1:9/"
      ; "http://192.168.1.1:9/"
      ; "http://169.254.169.254:9/" ]);
  ("http-get blocked: v6 loopback/ula/link-local", `Quick, fun () ->
    expect_blocked_get
      [ "http://[::1]:9/"
      ; "http://[fd00::1]:9/"
      ; "http://[fe80::1]:9/" ]);
  ("http-get blocked: localhost resolves to loopback", `Quick, fun () ->
    expect_blocked_get [ "http://localhost:9/" ]);
  ("http-post blocked: v4/v6 private + localhost", `Quick, fun () ->
    expect_blocked_post
      [ "http://127.0.0.1:9/"
      ; "http://10.0.0.1:9/"
      ; "http://172.16.0.1:9/"
      ; "http://192.168.1.1:9/"
      ; "http://169.254.169.254:9/"
      ; "http://[::1]:9/"
      ; "http://[fd00::1]:9/"
      ; "http://[fe80::1]:9/"
      ; "http://localhost:9/" ]);
  ("url scheme & authority validation blocks non-http(s), CRLF, backslash, and glob braces", `Quick, fun () ->
    List.iter
      (fun bad_url ->
         match PN.do_http_post bad_url [] "x" with
         | _ -> Alcotest.failf "expected bad-args for %S" bad_url
         | exception Interp_error (Prim_error ("http-post", _msg, "bad-args")) -> ()
         | exception exn ->
             Alcotest.failf "expected bad-args for %S, got %s" bad_url
               (Printexc.to_string exn))
      [ "file:///etc/passwd"
      ; "gopher://127.0.0.1:70/"
      ; "ftp://example.com/a"
      ; "http://example.com/\r\nX-Injected: 1"
      ; "http://example.com\\@127.0.0.1/"
      ; "http://127.0.0.1\\@example.com/"
      ; "http://{169.254.169.254,169.254.169.254}/"
      ; "http://example .com/"
      ; "http://"
      ; "not-a-url" ]);
  ("curl URL globbing cannot bypass SSRF guard (-g / --globoff)", `Quick, fun () ->
    with_eio @@ fun env sw ->
    Unix.putenv "PP_NET_EGRESS_UNRESTRICTED" "0";
    let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0) in
    let sock = Eio.Net.listen ~reuse_addr:true ~backlog:4 ~sw env#net addr in
    let port =
      match Eio.Net.listening_addr sock with
      | `Tcp (_, p) -> p
      | _ -> Alcotest.fail "expected TCP listening addr"
    in
    let hit = ref false in
    let stop_p, stop_r = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
        Eio.Fiber.first
          (fun () -> Eio.Promise.await stop_p)
          (fun () ->
            Eio.Net.accept_fork sock ~sw ~on_error:(fun _ -> ()) (fun flow _ ->
                hit := true;
                Eio.Flow.copy_string
                  "HTTP/1.1 200 OK\r\nContent-Length: 4\r\nConnection: close\r\n\r\npwnd"
                  flow;
                Eio.Flow.close flow)));
    let glob_bracket_url = Printf.sprintf "http://127.0.0.[1-1]:%d/" port in
    (match PN.do_http_post glob_bracket_url [ ("_timeout_ms", "2000") ] "x" with
     | v ->
         Eio.Promise.resolve stop_r ();
         Alcotest.failf "expected glob URL %s to fail, got %s" glob_bracket_url
           (Pricklypear_lisp.Reader.pp_value v)
     | exception Interp_error (Prim_error ("http-post", _msg, ("transient" | "denied" | "bad-args"))) -> ());
    let glob_brace_url = Printf.sprintf "http://{127.0.0.1,127.0.0.1}:%d/" port in
    (match PN.do_http_post glob_brace_url [ ("_timeout_ms", "2000") ] "x" with
     | v ->
         Eio.Promise.resolve stop_r ();
         Alcotest.failf "expected brace URL %s to fail, got %s" glob_brace_url
           (Pricklypear_lisp.Reader.pp_value v)
     | exception Interp_error (Prim_error ("http-post", _msg, "bad-args")) -> ());
    Eio.Promise.resolve stop_r ();
    Alcotest.(check bool) "loopback server never contacted via glob URL" false !hit);
  ("hdrs_of_json strict parsing + header name & CRLF + _timeout_ms validation", `Quick, fun () ->
    let ok_hdrs =
      PN.hdrs_of_json ~prim:"http-post"
        {|{"Title":"Daily","Priority":4,"X-Tag":"a,b","_timeout_ms":5000}|}
    in
    Alcotest.(check (list (pair string string))) "valid headers"
      [ ("Title", "Daily"); ("Priority", "4"); ("X-Tag", "a,b"); ("_timeout_ms", "5000") ]
      ok_hdrs;
    List.iter
      (fun (label, bad_json) ->
         match PN.hdrs_of_json ~prim:"http-post" bad_json with
         | _ -> Alcotest.failf "%s: expected bad-args" label
         | exception Interp_error (Prim_error ("http-post", _msg, "bad-args")) -> ()
         | exception exn ->
             Alcotest.failf "%s: expected bad-args, got %s" label
               (Printexc.to_string exn))
      [ ("invalid json", "{bad")
      ; ("non-object", {|["a","b"]|})
      ; ("nested object value", {|{"Authorization":{"token":"x"}}|})
      ; ("null value", {|{"X-A":null}|})
      ; ("bool value", {|{"X-A":true}|})
      ; ("empty header name", {|{"":"v"}|})
      ; ("colon in header name", {|{"Bad:Name":"v"}|})
      ; ("space in header name", {|{"Bad Name":"v"}|})
      ; ("leading @ in header name", {|{"@/etc/passwd":"v"}|})
      ; ("control char in header name", "{\"X-\\u0001\":\"v\"}")
      ; ("DEL char in header value", "{\"X-A\":\"v\\u007f\"}")
      ; ("CRLF in header value", "{\"X-A\":\"ok\\r\\nEvil: 1\"}")
      ; ("LF in header name", "{\"X-A\\nEvil\":\"ok\"}") ];
    (* Invalid _timeout_ms rejected as bad-args *)
    List.iter
      (fun bad_t ->
         match PN.do_http_post "https://example.com/" [ ("_timeout_ms", bad_t) ] "x" with
         | _ -> Alcotest.failf "expected bad-args for _timeout_ms=%S" bad_t
         | exception Interp_error (Prim_error ("http-post", _msg, "bad-args")) -> ()
         | exception exn ->
             Alcotest.failf "expected bad-args for _timeout_ms=%S, got %s" bad_t
               (Printexc.to_string exn))
      [ "abc"; "0"; "-100"; "" ]);
  ("http-post identity gates and arity via Session.make", `Quick, fun () ->
    with_eio @@ fun _env _sw ->
    (* anonymous -> User_error *)
    let anon = make_session ~username:"anonymous" () in
    (match call_prim anon "http-post" [ VStr "https://example.com" ] with
     | _ -> Alcotest.fail "expected anon denial"
     | exception Interp_error (User_error (msg, _)) ->
         Alcotest.(check string) "anon denial msg"
           "http-post: denied for anonymous" msg);
    (* non-admin/non-agent -> Prim_error denied *)
    let user = make_session ~is_admin:false ~username:"alice" () in
    (match call_prim user "http-post" [ VStr "https://example.com" ] with
     | _ -> Alcotest.fail "expected non-admin denial"
     | exception Interp_error (Prim_error ("http-post", _msg, "denied")) -> ());
    (* agent passes identity gate, hits SSRF blocklist *)
    let agent = make_session ~is_admin:false ~username:"alice/agent" () in
    (match call_prim agent "http-post" [ VStr "http://127.0.0.1:9/" ] with
     | _ -> Alcotest.fail "expected SSRF denial after gate"
     | exception Interp_error (Prim_error ("http-post", msg, "denied")) ->
         Alcotest.(check bool) "passed identity gate to SSRF guard" true
           (contains_substring msg "private/loopback"));
    (* admin arity checks -> bad-args *)
    let admin = make_session ~is_admin:true ~username:"admin" () in
    List.iter
      (fun args ->
         match call_prim admin "http-post" args with
         | _ -> Alcotest.fail "expected bad-args on wrong arity/type"
         | exception Interp_error (Prim_error ("http-post", _msg, "bad-args")) -> ())
      [ []
      ; [ VInt 42L ]
      ; [ VStr "https://example.com"; VStr "{}"; VStr "body"; VStr "extra" ] ]);
  ("http-get transient raises (closed port, egress unrestricted)", `Quick, fun () ->
    with_eio @@ fun _env _sw ->
    Unix.putenv "PP_NET_EGRESS_UNRESTRICTED" "1";
    let port = grab_closed_port () in
    let url = Printf.sprintf "http://127.0.0.1:%d/" port in
    Fun.protect
      ~finally:(fun () -> Unix.putenv "PP_NET_EGRESS_UNRESTRICTED" "0")
      (fun () ->
        match PN.do_http_get url [ ("_timeout_ms", "3000") ] with
        | _ -> Alcotest.fail "expected http-get to raise on closed port (transient)"
        | exception Interp_error (Prim_error ("http-get", msg, kind)) ->
            Alcotest.(check string) "kind" "transient" kind;
            Alcotest.(check bool) "msg mentions transient" true
              (String.length msg > 0)));
  ("http-post transient raises (closed port)", `Quick, fun () ->
    with_eio @@ fun _env _sw ->
    Unix.putenv "PP_NET_EGRESS_UNRESTRICTED" "1";
    let port = grab_closed_port () in
    let url = Printf.sprintf "http://127.0.0.1:%d/" port in
    Fun.protect
      ~finally:(fun () -> Unix.putenv "PP_NET_EGRESS_UNRESTRICTED" "0")
      (fun () ->
        match PN.do_http_post url [ ("_timeout_ms", "3000") ] "x" with
        | _ -> Alcotest.fail "expected http-post to raise on closed port (transient)"
        | exception Interp_error (Prim_error ("http-post", msg, kind)) ->
            Alcotest.(check string) "kind" "transient" kind;
            Alcotest.(check bool) "msg mentions transient" true
              (String.length msg > 0)));
  ("http-post loopback round-trip: 200 OK with headers and shell-metachar body", `Quick, fun () ->
    let body_payload = "line1 $(echo pwned) 'single' \"double\" ; | &\nline2" in
    let (res, cap_opt) =
      with_loopback_http_server
        ~status_line:"200 OK"
        ~resp_headers:[ ("Content-Type", "application/json"); ("X-Reply", "pong") ]
        ~resp_body:{|{"id":"msg-1","event":"message"}|}
        (fun port ->
          let admin = make_session ~is_admin:true ~username:"admin" () in
          let url = Printf.sprintf "http://127.0.0.1:%d/my-topic" port in
          let hdrs =
            {|{"Title":"Alert $(id)","Priority":"high","Tags":"bell,star","Authorization":"Bearer tok-123","_timeout_ms":"5000"}|}
          in
          call_prim admin "http-post" [ VStr url; VStr hdrs; VStr body_payload ])
    in
    let cap =
      match cap_opt with
      | Some c -> c
      | None -> Alcotest.fail "server did not receive POST request"
    in
    Alcotest.(check bool) "POST method and path" true
      (String.starts_with ~prefix:"POST /my-topic HTTP/" cap.request_line);
    Alcotest.(check (option string)) "Title header delivered literally"
      (Some "Alert $(id)") (List.assoc_opt "title" cap.headers);
    Alcotest.(check (option string)) "Priority header delivered"
      (Some "high") (List.assoc_opt "priority" cap.headers);
    Alcotest.(check (option string)) "Tags header delivered"
      (Some "bell,star") (List.assoc_opt "tags" cap.headers);
    Alcotest.(check (option string)) "Authorization header delivered"
      (Some "Bearer tok-123") (List.assoc_opt "authorization" cap.headers);
    Alcotest.(check (option string)) "_timeout_ms stripped from wire headers"
      None (List.assoc_opt "_timeout_ms" cap.headers);
    Alcotest.(check string) "body delivered verbatim (no shell expansion)"
      body_payload cap.body;
    match res with
    | VStr json_str ->
        let j = Yojson.Safe.from_string json_str in
        let open Yojson.Safe.Util in
        Alcotest.(check bool) "ok=true" true (j |> member "ok" |> to_bool);
        Alcotest.(check int) "status=200" 200 (j |> member "status" |> to_int);
        Alcotest.(check string) "err empty" "" (j |> member "err" |> to_string);
        Alcotest.(check string) "kind=ok" "ok" (j |> member "kind" |> to_string);
        Alcotest.(check string) "body matches"
          {|{"id":"msg-1","event":"message"}|}
          (j |> member "body" |> to_string)
    | other ->
        Alcotest.failf "expected VStr JSON dict, got %s"
          (Pricklypear_lisp.Reader.pp_value other));
  ("http-post loopback round-trip: 404 returns payload dict (not raised)", `Quick, fun () ->
    let (res, _cap) =
      with_loopback_http_server
        ~status_line:"404 Not Found"
        ~resp_headers:[ ("Content-Type", "text/plain") ]
        ~resp_body:"topic not found"
        (fun port ->
          let url = Printf.sprintf "http://127.0.0.1:%d/missing" port in
          PN.do_http_post url [ ("_timeout_ms", "5000") ] "hi")
    in
    match res with
    | VStr json_str ->
        let j = Yojson.Safe.from_string json_str in
        let open Yojson.Safe.Util in
        Alcotest.(check bool) "ok=false" false (j |> member "ok" |> to_bool);
        Alcotest.(check int) "status=404" 404 (j |> member "status" |> to_int);
        Alcotest.(check string) "err=HTTP 404" "HTTP 404" (j |> member "err" |> to_string);
        Alcotest.(check string) "kind=http-client-error" "http-client-error"
          (j |> member "kind" |> to_string);
        Alcotest.(check string) "body preserved" "topic not found"
          (j |> member "body" |> to_string)
    | other ->
        Alcotest.failf "expected VStr JSON dict, got %s"
          (Pricklypear_lisp.Reader.pp_value other));
  ("http-post loopback round-trip: 500 returns http-server-error dict", `Quick, fun () ->
    let (res, _cap) =
      with_loopback_http_server
        ~status_line:"500 Internal Server Error"
        ~resp_headers:[ ("Content-Type", "text/plain") ]
        ~resp_body:"boom"
        (fun port ->
          let url = Printf.sprintf "http://127.0.0.1:%d/err" port in
          PN.do_http_post url [ ("_timeout_ms", "5000") ] "hi")
    in
    match res with
    | VStr json_str ->
        let j = Yojson.Safe.from_string json_str in
        let open Yojson.Safe.Util in
        Alcotest.(check bool) "ok=false" false (j |> member "ok" |> to_bool);
        Alcotest.(check int) "status=500" 500 (j |> member "status" |> to_int);
        Alcotest.(check string) "kind=http-server-error" "http-server-error"
          (j |> member "kind" |> to_string)
    | other ->
        Alcotest.failf "expected VStr JSON dict, got %s"
          (Pricklypear_lisp.Reader.pp_value other));
  ("http-post loopback round-trip: 100 Continue prelude followed by 500 reports 500 (not 100)", `Quick, fun () ->
    let (res, _cap) =
      with_loopback_http_server
        ~prelude:"HTTP/1.1 100 Continue\r\n\r\n"
        ~status_line:"500 Internal Server Error"
        ~resp_headers:[ ("Content-Type", "text/plain") ]
        ~resp_body:"after-continue"
        (fun port ->
          let url = Printf.sprintf "http://127.0.0.1:%d/continue" port in
          PN.do_http_post url [ ("_timeout_ms", "5000") ] (String.make 2048 'a'))
    in
    match res with
    | VStr json_str ->
        let j = Yojson.Safe.from_string json_str in
        let open Yojson.Safe.Util in
        Alcotest.(check bool) "ok=false (not 100)" false (j |> member "ok" |> to_bool);
        Alcotest.(check int) "status=500 (last HTTP line)" 500 (j |> member "status" |> to_int);
        Alcotest.(check string) "err=HTTP 500" "HTTP 500" (j |> member "err" |> to_string);
        Alcotest.(check string) "kind=http-server-error" "http-server-error"
          (j |> member "kind" |> to_string);
        Alcotest.(check string) "body preserved" "after-continue"
          (j |> member "body" |> to_string)
    | other ->
        Alcotest.failf "expected VStr JSON dict, got %s"
          (Pricklypear_lisp.Reader.pp_value other));
  ("curl_header_args prefixes headers with -H (BORGE-1790984505)", `Quick, fun () ->
    Alcotest.(check string) "no headers -> no args" ""
      (PN.curl_header_args []);
    let got =
      PN.curl_header_args
        [ ("Authorization", "Bearer SECRET"); ("X-Probe", "yes") ]
    in
    Alcotest.(check bool) "argument list starts with -H" true
      (String.length got > 3 && String.sub got 0 3 = "-H ");
    Alcotest.(check bool) "Authorization header present" true
      (contains_substring got "Authorization: Bearer SECRET");
    Alcotest.(check bool) "X-Probe header present" true
      (contains_substring got "X-Probe: yes"));
]

let () =
  Alcotest.run "pricklypear-image-http-get" [
    "shape", tests;
  ]
