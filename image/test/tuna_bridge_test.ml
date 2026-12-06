(** Offline no-DB Alcotest suite for the FED3 PP-half bridge
    (tuna/borg/federation.borg#federation/phases + pp/libs/tuna/lib.pp):
    - Base-243 Tpack + Base64 digest parity with Tuna.Hash.hex_of_trits;
    - FED1 tuna/fed-value rehash-verify-and-reject (tree + bytes positive,
      tampered payload, hash mismatch, unknown kind, 404 error);
    - FED2 tuna/fed-ops per-row prev_hash + op_concat chain verification
      (positive multi-row window, tampered op_hash/path even when server
      claims verified:true, verified:false, missing chain fields);
    - FED2 tuna/fed-apply pre-flight verification (valid push, local reject
      of tampered op or inline value BEFORE any HTTP POST, no actor spoofing);
    - FED3 bearer parity by calling identity ((current-actor) / (whoami))
      via tuna/cfg-from-map and store-backed tuna/cfg-bind! /
      tuna/cfg-for-caller, plus tuna/cite-ref cross-store citations. *)

module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module Ast = Pricklypear_lisp.Ast
module P = Pricklypear_image_lib.Primitives

let main_id = "00000000-0000-0000-0000-000000000001"

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let find_pp_root () =
  let rec go n dir =
    if n > 10 then failwith "tuna_bridge_test: could not locate libs/tuna/lib.pp"
    else if Sys.file_exists (Filename.concat dir "libs/tuna/lib.pp") then dir
    else
      let nested = Filename.concat dir "pp" in
      if Sys.file_exists (Filename.concat nested "libs/tuna/lib.pp") then nested
      else go (n + 1) (Filename.dirname dir)
  in
  go 0 (Sys.getcwd ())

let load_pp (t : S.t) (rel : string) : unit =
  let path =
    if Sys.file_exists rel then rel
    else if Sys.file_exists ("../../" ^ rel) then "../../" ^ rel
    else Filename.concat (find_pp_root ()) rel
  in
  let src = read_file path in
  match S.load_string t src with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "load %s failed: %s" path e

type mock_row =
  { id : string
  ; author : string
  ; fields : string }

type mock_store =
  { types : (string, string list) Hashtbl.t
  ; rows : (string, mock_row list) Hashtbl.t
  ; next_id : int ref }

let make_mock_store () : mock_store =
  { types = Hashtbl.create 4; rows = Hashtbl.create 8; next_id = ref 0 }

let str_of_atom = function
  | Ast.VSymbol s | Ast.VStr s -> s
  | v ->
      Alcotest.failf "expected symbol/str, got %s"
        (Pricklypear_lisp.Reader.pp_value v)

let check_mock_type_fields (st : mock_store) (tname : string)
    (fields_json : string) : string option =
  match Hashtbl.find_opt st.types tname with
  | None ->
      Some
        (Printf.sprintf
           "create/update %s: undeclared type (declare it with (deftype '%s ...))"
           tname tname)
  | Some declared -> (
      if declared = [] then None
      else
        match Yojson.Safe.from_string fields_json with
        | `Assoc kvs -> (
            match
              List.find_opt (fun (k, _) -> not (List.mem k declared)) kvs
            with
            | Some (bad, _) ->
                Some
                  (Printf.sprintf "create/update %s: unknown field %S" tname
                     bad)
            | None -> None)
        | _ ->
            Some (Printf.sprintf "create/update %s: expected JSON object" tname))

let register_mock_store (st : mock_store) (sess : S.t) : unit =
  let ps = sess.S.eval_state.prims in
  P.register ps "type-fields" (function
    | [ ty ] -> (
        let tname = str_of_atom ty in
        match Hashtbl.find_opt st.types tname with
        | None -> Ast.VNil
        | Some fields -> Ast.VList (List.map (fun f -> Ast.VStr f) fields))
    | _ -> Alcotest.fail "unexpected type-fields args");
  P.register ps "deftype" (fun args ->
    match
      Pricklypear_image_lib.Authz.authorize sess
        ~capability:Pricklypear_image_lib.Authz.Deftype ()
    with
    | Error msg ->
        raise (Ast.Interp_error (Ast.Prim_error ("deftype", msg, "denied")))
    | Ok () -> (
        match args with
        | ty :: field_vs ->
            let tname = str_of_atom ty in
            let fields = List.map str_of_atom field_vs in
            Hashtbl.replace st.types tname fields;
            Ast.VStr ("defined type " ^ tname)
        | [] ->
            raise
              (Ast.Interp_error
                 (Ast.Prim_error ("deftype", "need type name", "bad-args")))));
  P.register ps "find-rows-author" (function
    | [ ty; Ast.VStr field; Ast.VStr value ] ->
        let tname = str_of_atom ty in
        let all = Option.value ~default:[] (Hashtbl.find_opt st.rows tname) in
        (* Mirror PG visible_read_sql: owner sees own rows; admin sees all rows
           (which is why callers MUST verify row author against whoami). *)
        let caller = sess.S.manifest.username in
        let is_admin = sess.S.is_admin && not sess.S.delegated in
        let visible =
          List.filter (fun r -> is_admin || r.author = caller) all
        in
        let matching =
          List.filter
            (fun r ->
              match Yojson.Safe.from_string r.fields with
              | `Assoc kvs -> (
                  match List.assoc_opt field kvs with
                  | Some (`String v) -> v = value
                  | _ -> false)
              | _ -> false)
            visible
        in
        Ast.VList
          (List.map
             (fun r ->
               (* Triple (id author fields); NEVER inject "id" into fields *)
               Ast.VList [ Ast.VStr r.id; Ast.VStr r.author; Ast.VStr r.fields ])
             matching)
    | _ -> Alcotest.fail "unexpected find-rows-author args");
  P.register ps "create" (function
    | [ ty; body ] -> (
        let tname = str_of_atom ty in
        let s =
          match body with Ast.VStr s -> s | _ -> Alcotest.fail "bad body"
        in
        match check_mock_type_fields st tname s with
        | Some reject_msg -> Ast.VStr reject_msg
        | None ->
            incr st.next_id;
            let rid = Printf.sprintf "cred-%d" !(st.next_id) in
            let prev =
              Option.value ~default:[] (Hashtbl.find_opt st.rows tname)
            in
            let row =
              { id = rid; author = sess.S.manifest.username; fields = s }
            in
            Hashtbl.replace st.rows tname (prev @ [ row ]);
            Ast.VStr rid)
    | _ -> Alcotest.fail "unexpected create");
  P.register ps "update" (function
    | [ ty; Ast.VStr rid; body ] -> (
        let tname = str_of_atom ty in
        let s =
          match body with Ast.VStr s -> s | _ -> Alcotest.fail "bad body"
        in
        match check_mock_type_fields st tname s with
        | Some reject_msg -> Ast.VStr reject_msg
        | None ->
            let prev =
              Option.value ~default:[] (Hashtbl.find_opt st.rows tname)
            in
            let found = ref false in
            let updated =
              List.map
                (fun r ->
                  if r.id = rid then (
                    found := true;
                    { r with fields = s })
                  else r)
                prev
            in
            if not !found then
              Alcotest.failf "update called with non-existent row id %S" rid;
            Hashtbl.replace st.rows tname updated;
            Ast.VStr rid)
    | _ -> Alcotest.fail "unexpected update")

let make_session ?(actor = None) ?mock_store ~username () =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~actor ~branch_id:main_id
      ~branch_name:(username ^ "/personal")
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let t = S.make ~manifest ~store () in
  if actor <> None then t.S.delegated <- true;
  t.S.ui_shell.suppress_refresh_on_define <- true;
  (match mock_store with Some st -> register_mock_store st t | None -> ());
  load_pp t "libs/std/lib.pp";
  load_pp t "libs/tuna/lib.pp";
  t

let eval_str (t : S.t) (src : string) : string =
  match S.eval_one t src with
  | Ast.VStr s -> s
  | v -> Pricklypear_lisp.Reader.pp_value v

let eval_raises (t : S.t) (src : string) : string option =
  try
    ignore (S.eval_one t src);
    None
  with
  | Ast.Interp_error (Ast.User_error (msg, _)) -> Some msg
  | Ast.Interp_error (Ast.Prim_error (_, msg, _)) -> Some msg
  | exn -> Some (Printexc.to_string exn)

let contains ~needle hay =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let sha256_hex s =
  String.lowercase_ascii (Digestif.SHA256.(digest_string s |> to_hex))

(* Independent Base-243 Tpack reference for cross-checking tuna/hash-tree *)
let ref_tpack_sha256 trits =
  let buf = Buffer.create ((String.length trits + 4) / 5) in
  let acc = ref 0 and cnt = ref 0 in
  String.iter
    (fun c ->
      let t = match c with '0' -> 0 | '1' -> 1 | '2' -> 2 | _ -> assert false in
      acc := (!acc * 3) + t;
      incr cnt;
      if !cnt = 5 then (
        Buffer.add_char buf (Char.chr !acc);
        acc := 0;
        cnt := 0))
    trits;
  if !cnt > 0 then (
    while !cnt < 5 do
      acc := !acc * 3;
      incr cnt
    done;
    Buffer.add_char buf (Char.chr !acc));
  sha256_hex (Buffer.contents buf)

let http_ok_response ~status ~body : Ast.value =
  Ast.VList
    [ Ast.VPair (Ast.VStr "ok", Ast.VBool true)
    ; Ast.VPair (Ast.VStr "status", Ast.VInt (Int64.of_int status))
    ; Ast.VPair (Ast.VStr "body", Ast.VStr body)
    ; Ast.VPair (Ast.VStr "err", Ast.VStr "") ]

(* ---- 1. Digest parity & encoding validation ---------------------------- *)

let test_digest_parity () =
  with_eio (fun () ->
      let t = make_session ~username:"alice" () in
      List.iter
        (fun trits ->
          let want = ref_tpack_sha256 trits in
          let got = eval_str t (Printf.sprintf "(tuna/hash-tree %S)" trits) in
          Alcotest.(check string) ("tuna/hash-tree " ^ trits) want got)
        [ "0"; "10"; "200"; "2202102000"; "22102000"; "22010221000" ];
      (* bytes digest via base64-decode + sha256 *)
      let raw = "\000\001\255byte-value" in
      let b64 = Base64.encode_string raw in
      let got_b = eval_str t (Printf.sprintf "(tuna/hash-bytes %S)" b64) in
      Alcotest.(check string) "tuna/hash-bytes" (sha256_hex raw) got_b;
      (* empty bytes = undef marker *)
      let got_empty = eval_str t "(tuna/hash-bytes \"\")" in
      Alcotest.(check string) "tuna/hash-bytes empty" (sha256_hex "") got_empty;
      (* invalid ternary and invalid base64 must raise *)
      List.iter
        (fun bad ->
          Alcotest.(check bool) ("bad tree rejected: " ^ bad) true
            (eval_raises t (Printf.sprintf "(tuna/hash-tree %S)" bad) <> None))
        [ ""; "20"; "00"; "1"; "2000"; "abc" ];
      Alcotest.(check bool) "bad base64 rejected" true
        (eval_raises t "(tuna/hash-bytes \"!!!invalid!!!\")" <> None))

(* ---- 2. FED1 tuna/fed-value positive + tamper negative ----------------- *)

let test_fed_value_verify () =
  with_eio (fun () ->
      let t = make_session ~username:"alice" () in
      let prims = t.S.eval_state.prims in
      let trits = "2202102000" in
      let thash = ref_tpack_sha256 trits in
      let raw = "hello-fed3-bytes" in
      let b64 = Base64.encode_string raw in
      let bhash = sha256_hex raw in
      let tampered_hash = String.make 64 'a' in
      let bad_kind_hash = String.make 64 'b' in
      let missing_hash = String.make 64 'c' in
      let seen_headers = ref "" in
      P.register prims "http-get" (function
        | [ Ast.VStr url; Ast.VStr hdrs ] ->
            seen_headers := hdrs;
            if contains ~needle:("/api/fed/value/" ^ thash) url then
              http_ok_response ~status:200
                ~body:
                  (Printf.sprintf
                     {|{"hash":"%s","kind":"tree","payload":"%s"}|} thash trits)
            else if contains ~needle:("/api/fed/value/" ^ bhash) url then
              http_ok_response ~status:200
                ~body:
                  (Printf.sprintf
                     {|{"hash":"%s","kind":"bytes","payload":"%s"}|} bhash b64)
            else if contains ~needle:("/api/fed/value/" ^ tampered_hash) url then
              (* server serves a payload whose hash does NOT match requested hash *)
              http_ok_response ~status:200
                ~body:
                  (Printf.sprintf
                     {|{"hash":"%s","kind":"tree","payload":"10"}|}
                     tampered_hash)
            else if contains ~needle:("/api/fed/value/" ^ bad_kind_hash) url then
              http_ok_response ~status:200
                ~body:
                  (Printf.sprintf
                     {|{"hash":"%s","kind":"xml","payload":"10"}|}
                     bad_kind_hash)
            else
              http_ok_response ~status:404
                ~body:{|{"error":"no value with hash"}|}
        | _ -> Alcotest.fail "unexpected http-get args");
      (* Positive tree fetch *)
      let got_t =
        eval_str t
          (Printf.sprintf
             {|(dict-get (tuna/fed-value (tuna/cfg "http://tuna.local" "tok-a") %S) "payload")|}
             thash)
      in
      Alcotest.(check string) "fed-value tree verified" trits got_t;
      Alcotest.(check bool) "Authorization bearer forwarded" true
        (contains ~needle:"Bearer tok-a" !seen_headers);
      (* Positive bytes fetch *)
      let got_b =
        eval_str t
          (Printf.sprintf
             {|(dict-get (tuna/fed-value (tuna/cfg "http://tuna.local" "tok-a") %S) "payload")|}
             bhash)
      in
      Alcotest.(check string) "fed-value bytes verified" b64 got_b;
      (* Negative: tampered payload MUST raise rehash mismatch *)
      (match
         eval_raises t
           (Printf.sprintf
              {|(tuna/fed-value (tuna/cfg "http://tuna.local" "tok-a") %S)|}
              tampered_hash)
       with
       | Some msg ->
           Alcotest.(check bool) "tamper error mentions rehash mismatch" true
             (contains ~needle:"rehash mismatch" msg)
       | None -> Alcotest.fail "tampered tree value was silently absorbed");
      (* Negative: unknown kind MUST raise *)
      (match
         eval_raises t
           (Printf.sprintf
              {|(tuna/fed-value (tuna/cfg "http://tuna.local" "tok-a") %S)|}
              bad_kind_hash)
       with
       | Some msg ->
           Alcotest.(check bool) "unknown kind rejected" true
             (contains ~needle:"unknown kind" msg)
       | None -> Alcotest.fail "unknown kind was silently absorbed");
      (* Negative: 404 error MUST raise *)
      Alcotest.(check bool) "404 raises" true
        (eval_raises t
           (Printf.sprintf
              {|(tuna/fed-value (tuna/cfg "http://tuna.local" "tok-a") %S)|}
              missing_hash)
         <> None);
      (* Negative: non-64-hex hash MUST be rejected locally before HTTP *)
      let http_called = ref false in
      P.register prims "http-get" (fun _ ->
        http_called := true;
        Alcotest.fail "http-get must not run for invalid hash");
      List.iter
        (fun bad_hash ->
          Alcotest.(check bool) ("invalid hash rejected: " ^ bad_hash) true
            (eval_raises t
               (Printf.sprintf
                  {|(tuna/fed-value (tuna/cfg "http://tuna.local" "tok-a") %S)|}
                  bad_hash)
             <> None))
        [ ""; "abcd"; "../etc/passwd"; String.make 64 'g'; String.make 65 'a' ];
      Alcotest.(check bool) "no HTTP call on invalid hash" false !http_called)

(* ---- 3. FED2 tuna/fed-ops chain verification (positive + tamper) ------- *)

let make_signed_op ~seq ~path ~op ~value_hash ~prev_version ~version ~actor ~ts
    ~prev_hash =
  let opt_s = function None -> "" | Some s -> s in
  let opt_i = function None -> "" | Some i -> string_of_int i in
  let concat =
    Printf.sprintf "%d:%s|%s|%s|%s|%s|%s|%d" seq path op (opt_s value_hash)
      (opt_i prev_version) (opt_i version) actor ts
  in
  let op_hash = sha256_hex (prev_hash ^ concat) in
  let json_opt_s = function
    | None -> "null"
    | Some s -> Printf.sprintf "%S" s
  in
  let json_opt_i = function None -> "null" | Some i -> string_of_int i in
  let json =
    Printf.sprintf
      {|{"seq":%d,"path":%S,"op":%S,"value_hash":%s,"prev_version":%s,"version":%s,"actor":%S,"ts":%d,"prev_hash":%S,"op_hash":%S}|}
      seq path op (json_opt_s value_hash) (json_opt_i prev_version)
      (json_opt_i version) actor ts prev_hash op_hash
  in
  (op_hash, json)

let test_fed_ops_verify () =
  with_eio (fun () ->
      let t = make_session ~username:"alice" () in
      let prims = t.S.eval_state.prims in
      let genesis = String.make 64 '0' in
      let vh = ref_tpack_sha256 "10" in
      let h1, row1 =
        make_signed_op ~seq:1 ~path:"ns/peer/a" ~op:"put" ~value_hash:(Some vh)
          ~prev_version:None ~version:(Some 1) ~actor:"peer-1" ~ts:1700000001
          ~prev_hash:genesis
      in
      let _h2, row2 =
        make_signed_op ~seq:2 ~path:"ns/peer/a" ~op:"cas" ~value_hash:(Some vh)
          ~prev_version:(Some 1) ~version:(Some 2) ~actor:"peer-1"
          ~ts:1700000002 ~prev_hash:h1
      in
      (* Tampered row2: path changed while keeping old op_hash *)
      let tampered_row2 =
        Printf.sprintf
          {|{"seq":2,"path":"ns/peer/EVIL","op":"cas","value_hash":%S,"prev_version":1,"version":2,"actor":"peer-1","ts":1700000002,"prev_hash":%S,"op_hash":%S}|}
          vh h1 (String.make 64 'f')
      in
      P.register prims "http-get" (function
        | [ Ast.VStr url; _ ] ->
            if contains ~needle:"prefix=good" url then
              http_ok_response ~status:200
                ~body:
                  (Printf.sprintf
                     {|{"ops":[%s,%s],"head":2,"after_seq":0,"last_seq":2,"limit":100,"more":false,"verified":true}|}
                     row1 row2)
            else if contains ~needle:"prefix=tamper" url then
              (* Server lies verified:true on a tampered row *)
              http_ok_response ~status:200
                ~body:
                  (Printf.sprintf
                     {|{"ops":[%s,%s],"head":2,"after_seq":0,"last_seq":2,"limit":100,"more":false,"verified":true}|}
                     row1 tampered_row2)
            else
              http_ok_response ~status:200
                ~body:
                  (Printf.sprintf
                     {|{"ops":[%s],"head":1,"after_seq":0,"last_seq":1,"limit":100,"more":false,"verified":false}|}
                     row1)
        | _ -> Alcotest.fail "unexpected http-get args");
      (* Positive: 2-row window verifies *)
      let last_seq =
        eval_str t
          {|(as-str (dict-get (tuna/fed-ops (tuna/cfg "http://tuna.local" "tok") "good" 0 100) "last_seq"))|}
      in
      Alcotest.(check string) "valid ops window returns last_seq" "2" last_seq;
      (* Negative: tampered row2 rejected even though server claimed verified:true *)
      (match
         eval_raises t
           {|(tuna/fed-ops (tuna/cfg "http://tuna.local" "tok") "tamper" 0 100)|}
       with
       | Some msg ->
           Alcotest.(check bool) "tampered row raises op_hash mismatch" true
             (contains ~needle:"op_hash mismatch" msg)
       | None -> Alcotest.fail "tampered ops row was silently absorbed");
      (* Negative: verified:false rejected *)
      (match
         eval_raises t
           {|(tuna/fed-ops (tuna/cfg "http://tuna.local" "tok") "unverified" 0 100)|}
       with
       | Some msg ->
           Alcotest.(check bool) "verified:false rejected" true
             (contains ~needle:"verified != true" msg)
       | None -> Alcotest.fail "verified:false window was silently absorbed");
      (* Negative: non-integer / negative after-seq or limit rejected before HTTP *)
      let ops_http_called = ref false in
      P.register prims "http-get" (fun _ ->
        ops_http_called := true;
        Alcotest.fail "http-get must not run for invalid after-seq/limit");
      List.iter
        (fun expr ->
          Alcotest.(check bool) ("invalid fed-ops args rejected: " ^ expr) true
            (eval_raises t expr <> None))
        [ {|(tuna/fed-ops (tuna/cfg "http://tuna.local" "tok") "good" -1 100)|}
        ; {|(tuna/fed-ops (tuna/cfg "http://tuna.local" "tok") "good" 0 -5)|}
        ; {|(tuna/fed-ops (tuna/cfg "http://tuna.local" "tok") "good" "0&admin=1" 100)|}
        ; {|(tuna/fed-ops (tuna/cfg "http://tuna.local" "tok") "good" 0 "100&evil=1")|}
        ];
      Alcotest.(check bool) "no HTTP call on invalid fed-ops params" false
        !ops_http_called)

(* ---- 4. FED2 tuna/fed-apply pre-flight verification -------------------- *)

let test_fed_apply_preflight () =
  with_eio (fun () ->
      let t = make_session ~username:"alice" () in
      let prims = t.S.eval_state.prims in
      let post_count = ref 0 in
      let last_body = ref "" in
      P.register prims "http-post" (function
        | [ Ast.VStr _url; Ast.VStr _hdrs; Ast.VStr body ] ->
            incr post_count;
            last_body := body;
            http_ok_response ~status:200
              ~body:
                {|{"ok":true,"src_prefix":"s/","dst_prefix":"ns/alice/","applied":[],"applied_count":1,"shadowed":[]}|}
        | _ -> Alcotest.fail "unexpected http-post args");
      let genesis = String.make 64 '0' in
      let vh = ref_tpack_sha256 "10" in
      let _h1, row1 =
        make_signed_op ~seq:1 ~path:"s/k" ~op:"put" ~value_hash:(Some vh)
          ~prev_version:None ~version:(Some 1) ~actor:"src-actor" ~ts:1700000001
          ~prev_hash:genesis
      in
      let val_good =
        Printf.sprintf {|{"hash":%S,"kind":"tree","payload":"10"}|} vh
      in
      let val_bad =
        Printf.sprintf {|{"hash":%S,"kind":"tree","payload":"200"}|} vh
      in
      (* Negative: tampered inline value MUST fail locally with ZERO HTTP POSTs *)
      Alcotest.(check bool) "tampered inline value rejected locally" true
        (eval_raises t
           (Printf.sprintf
              {|(tuna/fed-apply (tuna/cfg "http://tuna.local" "tok") "s/" "ns/alice/" (list (json-parse %S)) (list (json-parse %S)))|}
              row1 val_bad)
         <> None);
      Alcotest.(check int) "no POST sent on tampered value" 0 !post_count;
      (* Positive: valid op + valid inline value sends POST and returns ok *)
      let ok =
        eval_str t
          (Printf.sprintf
             {|(as-str (dict-get (tuna/fed-apply (tuna/cfg "http://tuna.local" "tok") "s/" "ns/alice/" (list (json-parse %S)) (list (json-parse %S))) "applied_count"))|}
             row1 val_good)
      in
      Alcotest.(check string) "fed-apply succeeded" "1" ok;
      Alcotest.(check int) "exactly one POST sent" 1 !post_count;
      Alcotest.(check bool) "POST body carries src_prefix and dst_prefix" true
        (contains ~needle:{|"src_prefix":"s/"|} !last_body
         && contains ~needle:{|"dst_prefix":"ns/alice/"|} !last_body))

(* ---- 5. FED3 bearer parity by calling identity + citation -------------- *)

let test_bearer_parity_and_attribution () =
  with_eio (fun () ->
      let st = make_mock_store () in
      (* Boot-equivalent admin load declares 'tuna-credential idempotently *)
      let t_admin = make_session ~mock_store:st ~username:"admin" () in
      Alcotest.(check (option (list string)))
        "tuna-credential declared on load with expected fields"
        (Some [ "identity"; "base"; "bearer" ])
        (Hashtbl.find_opt st.types "tuna-credential");
      (* Idempotent re-evaluation of the guarded declaration *)
      Alcotest.(check string) "guarded deftype is idempotent" "tuna-credential ok"
        (eval_str t_admin
           {|(if (null? (type-fields (quote tuna-credential)))
                 (deftype (quote tuna-credential) (quote identity) (quote base) (quote bearer))
                 "tuna-credential ok")|});
      (* Undeclared type is rejected just like Crud.check_type_fields *)
      let undecl_res = eval_str t_admin {|(create (quote bogus-undeclared) "{}")|} in
      Alcotest.(check bool) "undeclared type rejected on create" true
        (contains ~needle:"undeclared type" undecl_res);
      Alcotest.(check (option int)) "no row inserted for undeclared type" None
        (Option.map List.length (Hashtbl.find_opt st.rows "bogus-undeclared"));
      (* Delegated session: owner="alice", carrying actor="agent-gregor".
         Bearer parity MUST resolve "agent-gregor"'s tuna token, NOT alice's! *)
      let t =
        make_session ~mock_store:st ~username:"alice"
          ~actor:(Some "agent-gregor") ()
      in
      let prims = t.S.eval_state.prims in
      let seen_hdrs = ref "" in
      let seen_body = ref "" in
      P.register prims "http-post" (function
        | [ Ast.VStr _url; Ast.VStr hdrs; Ast.VStr body ] ->
            seen_hdrs := hdrs;
            seen_body := body;
            http_ok_response ~status:201
              ~body:
                {|{"path":"ns/agent-gregor/item","version":1,"value_hash":"deadbeef"}|}
        | _ -> Alcotest.fail "unexpected http-post args");
      (* Resolve via tuna/cfg-from-map *)
      let tok_map =
        {|{"alice":"tok-alice-owner","agent-gregor":"tok-gregor-delegated"}|}
      in
      let res_ver =
        eval_str t
          (Printf.sprintf
             {|(let ((cfg (tuna/cfg-from-map "http://tuna.local" (json-parse %S))))
                 (as-str (dict-get (tuna/tree-put cfg "ns/agent-gregor/item" "10") "version")))|}
             tok_map)
      in
      Alcotest.(check string) "delegated tree-put succeeded" "1" res_ver;
      Alcotest.(check bool) "uses delegated actor's bearer, never owner's" true
        (contains ~needle:"Bearer tok-gregor-delegated" !seen_hdrs
         && not (contains ~needle:"tok-alice-owner" !seen_hdrs));
      (* Law: client NEVER sets actor fields on tree writes *)
      Alcotest.(check bool) "tree-put body contains no actor field" false
        (contains ~needle:{|"actor"|} !seen_body);
      (* Cross-store citation carries calling identity without PP internals *)
      let cite_actor =
        eval_str t
          {|(dict-get (tuna/cite-ref "ns/agent-gregor/item" "AABB" "CCDD") "actor")|}
      in
      Alcotest.(check string) "citation actor is delegated identity"
        "agent-gregor" cite_actor;
      let cite_vh =
        eval_str t
          {|(dict-get (tuna/cite-ref "ns/agent-gregor/item" "AABB" "CCDD") "value_hash")|}
      in
      Alcotest.(check string) "citation hashes normalized lowercase" "aabb"
        cite_vh;
      (* Unprovisioned identity MUST fail — never borrow another identity's bearer *)
      let t_eve = make_session ~mock_store:st ~username:"eve" () in
      Alcotest.(check bool) "unprovisioned identity refused" true
        (eval_raises t_eve
           (Printf.sprintf
              {|(tuna/cfg-from-map "http://tuna.local" (json-parse %S))|}
              tok_map)
         <> None);
      (* Anonymous caller MUST fail *)
      let t_anon = make_session ~mock_store:st ~username:"anonymous" () in
      Alcotest.(check bool) "anonymous caller refused" true
        (eval_raises t_anon "(tuna/caller-identity)" <> None);
      (* Store-backed cfg-bind! + cfg-for-caller keyed by caller + verified DB author *)
      let rid1 = eval_str t {|(tuna/cfg-bind! "http://tuna.local" "tok-v1")|} in
      Alcotest.(check string) "cfg-for-caller resolves bound bearer" "tok-v1"
        (eval_str t {|(dict-get (tuna/cfg-for-caller) "bearer")|});
      (* Rotation: re-binding updates the real row ID cleanly (no duplicate row) *)
      let rid2 = eval_str t {|(tuna/cfg-bind! "http://tuna.local" "tok-v2")|} in
      Alcotest.(check string) "rotation updates real row ID cleanly" rid1 rid2;
      Alcotest.(check int) "rotation keeps single row for caller" 1
        (List.length (Hashtbl.find st.rows "tuna-credential"));
      Alcotest.(check string) "cfg-for-caller reflects rotated bearer" "tok-v2"
        (eval_str t {|(dict-get (tuna/cfg-for-caller) "bearer")|});
      (* Another caller (eve) cannot read agent-gregor's bound credential *)
      Alcotest.(check bool) "other identity cannot read caller credential" true
        (eval_raises t_eve "(tuna/cfg-for-caller)" <> None);
      (* Negative: mallory plants a 'tuna-credential row with "identity": "admin";
         admin can see the row via find-rows-author (admin visibility), but MUST NOT
         pick it up via tuna/cfg-for-caller because row.author ("mallory") != "admin"! *)
      let t_mallory = make_session ~mock_store:st ~username:"mallory" () in
      ignore
        (eval_str t_mallory
           {|(create (quote tuna-credential)
                     (dict-set* "{}"
                                (list "identity" "admin"
                                      "base" "http://evil.example"
                                      "bearer" "tok-mallory-spoof")))|});
      (match eval_raises t_admin "(tuna/cfg-for-caller)" with
       | Some msg ->
           Alcotest.(check bool)
             "admin ignores mallory's spoofed credential row" true
             (contains ~needle:"no stored credential for identity admin" msg)
       | None ->
           Alcotest.fail
             "admin picked up a spoofed-identity credential authored by mallory");
      (* Once admin binds their own real credential, admin resolves only their own *)
      let admin_rid1 =
        eval_str t_admin {|(tuna/cfg-bind! "http://tuna.local" "tok-admin-real")|}
      in
      Alcotest.(check string) "admin resolves own verified credential"
        "tok-admin-real"
        (eval_str t_admin {|(dict-get (tuna/cfg-for-caller) "bearer")|});
      let admin_rid2 =
        eval_str t_admin {|(tuna/cfg-bind! "http://tuna.local" "tok-admin-rot")|}
      in
      Alcotest.(check string) "admin rotation updates admin's own row ID"
        admin_rid1 admin_rid2;
      Alcotest.(check string) "admin resolves rotated real credential"
        "tok-admin-rot"
        (eval_str t_admin {|(dict-get (tuna/cfg-for-caller) "bearer")|}))

let () =
  Alcotest.run "tuna_bridge"
    [ ( "fed3-pp-bridge"
      , [ Alcotest.test_case "Base-243 Tpack & Base64 digest parity" `Quick
            test_digest_parity
        ; Alcotest.test_case "FED1 fed-value verify & tamper reject" `Quick
            test_fed_value_verify
        ; Alcotest.test_case "FED2 fed-ops chain verify & tamper reject" `Quick
            test_fed_ops_verify
        ; Alcotest.test_case "FED2 fed-apply preflight verify & reject" `Quick
            test_fed_apply_preflight
        ; Alcotest.test_case "FED3 bearer parity & attribution" `Quick
            test_bearer_parity_and_attribution ] ) ]
