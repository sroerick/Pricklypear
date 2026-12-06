(** Prim registration extracted from session.ml (Eio-floor Phase 4). *)
open Session_types

(* outbound-HTTP hardening (i-1787971188) ----------------------------- *)

(* Unique temp file created with perms 0o600 via Unix.openfile O_EXCL —
   never world-readable, no name/symlink race. Filename.temp_file is
   avoided on purpose: creation mode and perms stay explicit here. *)
let make_private_temp (prefix : string) (suffix : string) : string =
  let tmpdir = Filename.get_temp_dir_name () in
  let rec attempt n =
    let path =
      Filename.concat tmpdir
        (prefix ^ string_of_int (Unix.getpid ()) ^ "-" ^ string_of_int n
         ^ suffix)
    in
    (match
       (try
          Some
            (Unix.openfile path
               [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600)
        with Unix.Unix_error (Unix.EEXIST, _, _) -> None)
     with
     | Some fd -> Unix.close fd; path
     | None -> attempt (n + 1))
  in
  attempt 0

(* url_host / url_port / private_subnets / addr_is_private / egress_pin moved
   VERBATIM to Egress (leaf module) in the 2026-10 security pass so
   llm_client + net_prims share the SAME envelope without a module cycle.
   Thin aliases keep this module's call sites unchanged. *)
let url_host = Egress.url_host
let url_port = Egress.url_port
let private_subnets = Egress.private_subnets
let addr_is_private = Egress.addr_is_private
let egress_pin = Egress.egress_pin

(* Shared outbound-HTTP engine behind http-get (borge/image.borg
   primitives-layer) and http-post (borge/image.borg outbound-http).
   Same curl-backed shape, same payload-dict contract, same
   transient-vs-semantic discipline; [name] tags Prim_errors, [meth]
   is the HTTP verb, [body] is Some for send verbs (POST:
   --data-binary @file). Hardening (i-1787971188) covers both verbs:
   SSRF egress blocklist, 0600 O_EXCL temp files, Fun.protect
   cleanup. *)
(* Build curl -H arguments for outbound headers. Each header MUST carry the
   "-H " prefix: without it curl treats "K: V" as a malformed URL operand,
   continues past it, and sends the request with NO headers (BORGE-1790984505,
   silent header drop). Exposed so the regression test can assert the prefix. *)
let curl_header_args (hdrs : (string * string) list) : string =
  String.concat " "
    (List.map
       (fun (k, v) -> "-H " ^ Llm_client.shell_quote (k ^ ": " ^ v))
       hdrs)

(* Validate outbound HTTP URL scheme, authority, and control characters before
   DNS resolution or curl invocation. Only http:// and https:// are allowed
   (blocks file://, gopher://, ftp://, etc. which bypass host-based egress
   checks when url_host returns ""). Also rejects backslashes, whitespace, and
   curl globbing braces in authority to prevent parser differentials between
   Egress.url_host and curl. *)
let validate_http_url ~(prim : string) (url : string) : unit =
  let open Pricklypear_lisp.Ast in
  let fail msg = raise (Interp_error (Prim_error (prim, msg, "bad-args"))) in
  let lower = String.lowercase_ascii url in
  let scheme_len =
    if String.length lower > 7 && String.sub lower 0 7 = "http://" then 7
    else if String.length lower > 8 && String.sub lower 0 8 = "https://" then 8
    else 0
  in
  if scheme_len = 0 then fail "url must start with http:// or https://";
  String.iter
    (fun c ->
      let code = Char.code c in
      if code < 0x20 || code = 0x7f then
        fail "url must not contain control characters")
    url;
  let rest = String.sub url scheme_len (String.length url - scheme_len) in
  let cut_at s c =
    match String.index_opt s c with
    | Some i -> String.sub s 0 i
    | None -> s
  in
  let authority = cut_at (cut_at (cut_at rest '/') '?') '#' in
  if authority = "" then fail "url must include a host";
  String.iter
    (fun c ->
      match c with
      | '\\' -> fail "url authority must not contain backslash"
      | '{' | '}' -> fail "url authority must not contain globbing braces"
      | ' ' | '\t' -> fail "url authority must not contain whitespace"
      | _ -> ())
    authority

(* Strict headers-json parser shared by http-get / http-post (image.outbound-http):
   an object mapping valid header names to string (or int) values, rejecting
   control characters, colons/whitespace/leading '@' in header names, and CR/LF
   in values (blocks header injection and curl -H @file reads). Anything else is
   a loud bad-args Prim_error, never a silent drop (i-hdrs-silent-drop). *)
let hdrs_of_json ~(prim : string) (hdrs_json : string)
    : (string * string) list =
  let open Pricklypear_lisp.Ast in
  let fail msg = raise (Interp_error (Prim_error (prim, msg, "bad-args"))) in
  let valid_hdr_name k =
    let len = String.length k in
    if len = 0 || k.[0] = '@' then false
    else
      let rec check i =
        if i >= len then true
        else
          let c = k.[i] in
          let code = Char.code c in
          if code <= 0x20 || code >= 0x7f || c = ':' then false
          else check (i + 1)
      in
      check 0
  in
  let has_bad_val_ctl s =
    let len = String.length s in
    let rec check i =
      if i >= len then false
      else
        let c = s.[i] in
        let code = Char.code c in
        if (code < 0x20 && c <> '\t') || code = 0x7f then true
        else check (i + 1)
    in
    check 0
  in
  let j =
    try Yojson.Safe.from_string hdrs_json
    with e -> fail ("headers-json: invalid JSON: " ^ Printexc.to_string e)
  in
  match j with
  | `Assoc kvs ->
      List.map
        (fun (k, v) ->
           if not (valid_hdr_name k) then
             fail (Printf.sprintf "headers-json: invalid header name %S" k);
           let sv =
             match v with
             | `String s -> s
             | `Int n -> string_of_int n
             | _ ->
                 fail
                   (Printf.sprintf
                      "headers-json: value for %S must be a string or int, got %s"
                      k (Yojson.Safe.to_string v))
           in
           if has_bad_val_ctl sv then
             fail (Printf.sprintf "headers-json: invalid control char in value for %S" k);
           (k, sv))
        kvs
  | other ->
      fail
        ("headers-json: need a JSON object of string values, got "
         ^ Yojson.Safe.to_string other)

let do_http (name : string)
    (meth : string)
    (body : string option)
    (url : string)
    (req_hdrs : (string * string) list)
    : Pricklypear_lisp.Ast.value =
  let open Pricklypear_lisp.Ast in
  (match Security_mid.check_taint_for_prim name with
   | Ok () -> ()
   | Error msg -> raise (Interp_error (Prim_error (name, msg, "tainted"))));
  validate_http_url ~prim:name url;
  let shell_quote = Llm_client.shell_quote in
  let timeout =
    match List.assoc_opt "_timeout_ms" req_hdrs with
    | None -> 20000
    | Some s ->
        (match int_of_string_opt (String.trim s) with
         | Some n when n > 0 -> n
         | _ ->
             raise
               (Interp_error
                  (Prim_error (name, "_timeout_ms must be a positive integer", "bad-args"))))
  in
  let real_hdrs =
    List.filter (fun (k, _) -> k <> "_timeout_ms") req_hdrs
  in
  let hdr_args = curl_header_args real_hdrs in
  (* SSRF guard: refuse targets that resolve into loopback/private/
     link-local space so tenant lisp cannot reach internal services
     (DB, admin faces, cloud metadata). Opt-out: env
     PP_NET_EGRESS_UNRESTRICTED=1.

     TOCTOU CLOSED (i-1788670187): the validated address is PINNED into
     curl via --resolve host:port:ip, so the fetch cannot re-resolve to a
     different (private) address between the check and the connection.

     KNOWN RESIDUAL (documented, accepted): curl -L follows redirects
     itself — a public URL that 3xx-redirects to a NEW hostname re-resolves
     unpinned and can still bounce past this blocklist. The pin covers the
     initial request only. Closing the redirect path needs a local proxy
     or curl metadata hooks; unchanged scope. *)
  let resolve_pin =
    if Egress.unrestricted () then None
    else
      (match egress_pin url with
         | None -> None
         | Some (host, ip, blocked) ->
             if blocked then
               raise
                 (Interp_error
                    (Prim_error
                       ( name
                       , "blocked: target host resolves to a private/loopback/link-local address (egress restricted)"
                       , "denied" )));
             (match ip with
              | "" -> None
              | ip ->
                  let port = match url_port url with Some p -> p | None -> "80" in
                  Some (Printf.sprintf "%s:%s:%s" host port ip)))
  in
  let hdr_tmp = ref "" and body_tmp = ref "" and req_tmp = ref "" in
  (* Fun.protect keeps hdr/body/req temp files off disk on every path,
     including exceptions from temp creation, curl and parsing. *)
  Fun.protect
    (fun () ->
      try
        hdr_tmp := make_private_temp "pp_http_" ".hdr";
        body_tmp := make_private_temp "pp_http_" ".body";
        (* Send-verb payload: write the body to a private temp file and
           hand curl --data-binary @file (never the command line). *)
        (match body with
         | Some b ->
             let req = make_private_temp "pp_http_" ".req" in
             req_tmp := req;
             let oc = open_out_bin req in
             output_string oc b;
             close_out oc
         | None -> ());
        let meth_args =
          match body with
          | Some _ ->
              Printf.sprintf "-X %s --data-binary @%s" (shell_quote meth)
                (shell_quote !req_tmp)
          | None -> ""
        in
        let pin_arg =
          match resolve_pin with
          | Some pin -> "--resolve " ^ shell_quote pin
          | None -> ""
        in
        let cmd =
          Printf.sprintf
            "curl -sS -g -L --max-redirs 5 --proto =http,https --proto-redir =http,https %s -D %s -o %s --max-time %d %s %s -- %s 2>&1"
            pin_arg
            (shell_quote !hdr_tmp)
            (shell_quote !body_tmp)
            (max 1 (timeout / 1000))
            meth_args
            hdr_args
            (shell_quote url)
        in
        let stderr =
          Io_eio.sh_capture
            ~timeout_s:(float_of_int timeout /. 1000. +. 5.)
            cmd
        in
        let resp_body =
          try
            let ic = open_in_bin !body_tmp in
            let n = in_channel_length ic in
            let s = really_input_string ic n in
            close_in ic; s
          with _ -> ""
        in
        let hdr_blob =
          try
            let ic = open_in_bin !hdr_tmp in
            let n = in_channel_length ic in
            let s = really_input_string ic n in
            close_in ic; s
          with _ -> ""
        in
        (* status: parse the LAST HTTP/x.y NNN line (after 100 Continue
           preludes or redirects). *)
        let status =
          let lines = String.split_on_char '\n' hdr_blob in
          List.fold_left
            (fun acc line ->
              let line = String.trim line in
              if String.length line >= 8
                 && String.sub line 0 5 = "HTTP/"
              then
                (match String.split_on_char ' ' line with
                 | _ :: n :: _ ->
                     (match int_of_string_opt (String.trim n) with
                      | Some code -> code
                      | None -> acc)
                 | _ -> acc)
              else acc)
            0 lines
        in
        let headers_json = Prims_pure.http_parse_headers hdr_blob in
        (* D1: network-transient detection. curl writes errors to stderr
           (curl: (NN) ...) or returns non-zero. A status of 0 means no
           HTTP response was received → transient network failure. *)
        let curl_err =
          if stderr = "" then ""
          else if String.length stderr > 5
                  && (String.sub stderr 0 5 = "curl "
                      || String.sub stderr 0 5 = "curl:") then
            String.trim stderr
          else ""
        in
        if status = 0 && curl_err <> "" then
          (* Network transient: DNS, connection refused, timeout, etc.
             RAISE so guard handlers see a real error (design note §4b). *)
          raise
            (Interp_error
               (Prim_error
                  ( name
                  , "transient: " ^ curl_err
                  , "transient" )))
        else if status = 0 then
          (* No status AND no curl error — still a transient (no response). *)
          raise
            (Interp_error
               (Prim_error
                  ( name
                  , "transient: no HTTP response"
                  , "transient" )))
        else
          (* Semantic HTTP response (2xx/3xx/4xx/5xx). Return a payload
             dict with ok/err/kind so callers can branch without string
             parsing. 4xx/5xx are NOT raised — they're real responses the
             caller may want to inspect (design note §4b). *)
          let ok = status < 400 in
          let err = if ok then "" else Printf.sprintf "HTTP %d" status in
          let kind =
            if ok then "ok"
            else if status >= 500 then "http-server-error"
            else "http-client-error"
          in
          let result_json =
            let open Yojson.Safe in
            `Assoc
              [ ("ok", `Bool ok)
              ; ("status", `Int status)
              ; ("headers",
                 (try from_string headers_json with _ -> `Null))
              ; ("body", `String resp_body)
              ; ("err", `String err)
              ; ("kind", `String kind) ]
          in
          Security_mid.mark_tainted (name ^ ":" ^ url);
          (VStr (Yojson.Safe.to_string result_json))
      with exn ->
        match exn with
        | Interp_error _ as e -> raise e
        | _ ->
            raise
              (Interp_error
                 (Prim_error
                    ( name
                    , "transient: " ^ Printexc.to_string exn
                    , "transient" ))))
    ~finally:(fun () ->
      (try if !hdr_tmp <> "" then Sys.remove !hdr_tmp with _ -> ());
      (try if !body_tmp <> "" then Sys.remove !body_tmp with _ -> ());
      (try if !req_tmp <> "" then Sys.remove !req_tmp with _ -> ()))

(* Compatibility alias: http-get engine under its pre-refactor name
   (session.ml binding + http_get_test.ml). *)
let do_http_get (url : string) (req_hdrs : (string * string) list) :
    Pricklypear_lisp.Ast.value =
  do_http "http-get" "GET" None url req_hdrs

let do_http_post (url : string) (req_hdrs : (string * string) list) (body : string) :
    Pricklypear_lisp.Ast.value =
  do_http "http-post" "POST" (Some body) url req_hdrs

let register (t : t) (tbl : Primitives.t) : unit =
  let deny_anon name =
    raise
      (Pricklypear_lisp.Ast.Interp_error
         (Pricklypear_lisp.Ast.User_error
            (name ^ ": denied for anonymous", "bad-args")))
  in
  (* (sleep seconds) -> VNil after delay. Host-owned concurrency surface
     (BORGE-1785211069). Caps at 60s per call so a runaway form cannot
     park the image forever. Uses Io_eio.sleep (yields the fiber; does
     not block the scheduler for the full duration). *)
  Primitives.register tbl "sleep"
    (fun args ->
      let secs =
        match args with
        | [ Pricklypear_lisp.Ast.VInt n ] -> Int64.to_float n
        | [ Pricklypear_lisp.Ast.VFloat f ] -> f
        | [ Pricklypear_lisp.Ast.VStr s ] ->
            (try float_of_string (String.trim s) with _ -> -1.0)
        | _ -> -1.0
      in
      if secs < 0.0 then
        (raise (Pricklypear_lisp.Ast.Interp_error (Pricklypear_lisp.Ast.Prim_error ("sleep", "need non-negative seconds", "bad-args"))))
      else
        let secs = min secs 60.0 in
        let () = Io_eio.sleep secs in
        Pricklypear_lisp.Ast.VNil);
  let is_admin_or_agent () =
    let uname =
      match Request_context.get () with
      | Some c -> (Request_context.manifest c).username
      | None -> t.manifest.username
    in
    if t.is_admin || String.ends_with ~suffix:"/agent" uname then true
    else
      (* auth 008: native agents are users with user_type='agent',
         whatever their username (M1 hand-created agent-prickle has no
         "/agent" suffix). One lookup per outbound-http call; the
         lookup is exception-safe (None on DB trouble -> deny closed). *)
      (match Auth_store.get_user_by_username t.store uname with
       | Some u -> u.user_type = "agent"
       | None -> false)
  in
  (* Identity gate shared by http-get / http-post (image.outbound-http):
     SSRF confinement is by CALLER, not by destination allowlist. *)
  let gate_http name =
    let uname =
      match Request_context.get () with
      | Some c -> (Request_context.manifest c).username
      | None -> t.manifest.username
    in
    if uname = "anonymous" then deny_anon name
    else if not (is_admin_or_agent ()) then
      (raise (Pricklypear_lisp.Ast.Interp_error
                (Pricklypear_lisp.Ast.Prim_error
                   (name, "denied (admin/agent/human only)", "denied"))))
    else
      match Authz.check_trifecta t ~capability:Authz.Net_egress () with
      | Ok () -> ()
      | Error msg ->
          raise
            (Pricklypear_lisp.Ast.Interp_error
               (Pricklypear_lisp.Ast.Prim_error (name, msg, "denied")))
  in
  Primitives.register tbl "http-get"
    (fun args ->
      gate_http "http-get";
      match args with
      | [ Pricklypear_lisp.Ast.VStr url ] ->
          do_http "http-get" "GET" None url []
      | [ Pricklypear_lisp.Ast.VStr url; Pricklypear_lisp.Ast.VStr hdrs_json ] ->
          do_http "http-get" "GET" None url (hdrs_of_json ~prim:"http-get" hdrs_json)
      | _ ->
          (raise (Pricklypear_lisp.Ast.Interp_error (Pricklypear_lisp.Ast.Prim_error ("http-get", "need url [headers-json]", "bad-args")))));
  (* (http-post url [headers-json [body]]) -> payload dict VStr
     {ok,status,headers,body,err,kind}. Same gate + contract as
     http-get (borge/image.borg outbound-http). 4xx/5xx RETURN; curl
     transport failure RAISES transient so jobs backoff sees it. *)
  Primitives.register tbl "http-post"
    (fun args ->
      gate_http "http-post";
      match args with
      | [ Pricklypear_lisp.Ast.VStr url ] ->
          do_http "http-post" "POST" (Some "") url []
      | [ Pricklypear_lisp.Ast.VStr url; Pricklypear_lisp.Ast.VStr hdrs_json ] ->
          do_http "http-post" "POST" (Some "") url (hdrs_of_json ~prim:"http-post" hdrs_json)
      | [ Pricklypear_lisp.Ast.VStr url; Pricklypear_lisp.Ast.VStr hdrs_json;
          Pricklypear_lisp.Ast.VStr body ] ->
          do_http "http-post" "POST" (Some body) url (hdrs_of_json ~prim:"http-post" hdrs_json)
      | _ ->
          (raise (Pricklypear_lisp.Ast.Interp_error (Pricklypear_lisp.Ast.Prim_error ("http-post", "need url [headers-json [body]]", "bad-args")))))
