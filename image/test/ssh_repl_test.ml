(** No-DB Alcotest suite for borge/auth.borg#auth/user-ssh-repl:
    - OpenSSH public key parsing, canonicalization (comment-invariant), and
      SHA-256 fingerprint determinism;
    - PP_SSH_PORT opt-in env parsing;
    - Deterministic host key derivation from seed;
    - Full in-memory cryptographic SSH protocol tests ([Awa.Client] <->
      [Ssh_repl.Conn]) with real Ed25519 keys:
        1. Valid Ed25519 key authenticates alice, attaches whoami=alice +
           branch=alice/personal, runs interactive REPL turns + multi-line
           define + :quit;
        2. One-shot Channel_exec evaluates '(whoami)' and closes cleanly;
        3. Unknown key is rejected (auth fails, no shell attached);
        4. Cross-user impersonation (alice's key claiming bob) is rejected;
        5. Password-only authentication is unconditionally rejected;
        6. Claimed username "anonymous" is unconditionally rejected;
        7. Concurrent SSH connections (alice + bob) get isolated per-connection
           Session.t instances (no shared global env). *)

module A = Pricklypear_image_lib.Auth_store
module S = Pricklypear_image_lib.Session
module Ssh = Pricklypear_image_lib.Ssh_repl
module M = Pricklypear_common.Manifest

let main_id = "00000000-0000-0000-0000-000000000001"

let () = Mirage_crypto_rng_unix.use_default ()

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let now () = Mtime.of_uint64_ns 1_000_000_000L

let contains ~needle hay =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let make_user ~id ~username ?(is_admin = false) ?(user_type = "human")
    ?(parent_user_id = None) () : A.user =
  { A.id; username; is_admin; user_type; parent_user_id }

let make_isolated_session (u : A.user) : S.t =
  let branch_name = u.A.username ^ "/personal" in
  let manifest =
    M.make ~user_id:u.A.id ~username:u.A.username ~branch_id:main_id
      ~branch_name ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

(* Drive Awa.Client <-> Ssh_repl.Conn until both sides go quiescent, close,
   or client reports auth rejection. *)
let exchange ~(client : Awa.Client.t ref) ~(server : Ssh.Conn.t)
    ~(server_out : string) : Awa.Client.event list * string option =
  let events = ref [] in
  let client_err = ref None in
  let rec pump s_bytes =
    if String.length s_bytes = 0 || !client_err <> None then ()
    else
      match Awa.Client.incoming !client (now ()) s_bytes with
      | Error e -> client_err := Some e
      | Ok (c', c_out_list, evs) ->
          client := c';
          events := !events @ evs;
          let c_bytes = String.concat "" c_out_list in
          if String.length c_bytes > 0 && not (Ssh.Conn.is_closed server) then
            match Ssh.Conn.feed server c_bytes with
            | Error e -> Alcotest.fail ("server feed error: " ^ e)
            | Ok (next_s, _keep) -> pump next_s
  in
  pump server_out;
  (!events, !client_err)

let send_client_bytes_res ~(client : Awa.Client.t ref) ~(server : Ssh.Conn.t)
    (bytes : string) : Awa.Client.event list * string option =
  match Ssh.Conn.feed server bytes with
  | Error e -> Alcotest.fail ("server feed error: " ^ e)
  | Ok (s_out, _keep) -> exchange ~client ~server ~server_out:s_out

let send_client_bytes ~(client : Awa.Client.t ref) ~(server : Ssh.Conn.t)
    (bytes : string) : Awa.Client.event list =
  match send_client_bytes_res ~client ~server bytes with
  | evs, None -> evs
  | _, Some e -> Alcotest.fail ("unexpected client error: " ^ e)

let collect_channel_data (evs : Awa.Client.event list) : string =
  evs
  |> List.filter_map (function `Channel_data (_, d) -> Some d | _ -> None)
  |> String.concat ""

let has_established (evs : Awa.Client.event list) : bool =
  List.exists (function `Established _ -> true | _ -> false) evs

let has_disconnected (evs : Awa.Client.event list) : bool =
  List.exists (function `Disconnected -> true | _ -> false) evs

(* ---- Pure key parsing & env tests -------------------------------------- *)

let test_openssh_key_canonicalization () =
  let priv = Awa.Keys.of_seed `Ed25519 "alice-test-key-seed-000000000001" in
  let pub = Awa.Hostkey.pub_of_priv priv in
  let bare = Ssh.openssh_of_pubkey pub in
  let with_comment = bare ^ " alice@laptop" in
  Alcotest.(check bool) "bare starts with ssh-ed25519" true
    (String.starts_with ~prefix:"ssh-ed25519 " bare);
  (match A.parse_openssh_pubkey with_comment with
   | Ok canonical ->
       Alcotest.(check string) "comment stripped to canonical key" bare canonical
   | Error e -> Alcotest.fail ("parse_openssh_pubkey failed: " ^ e));
  Alcotest.(check string) "fingerprint invariant to comment"
    (A.ssh_fingerprint bare) (A.ssh_fingerprint with_comment);
  Alcotest.(check bool) "empty key rejected" true
    (Result.is_error (A.parse_openssh_pubkey "   "));
  Alcotest.(check bool) "unsupported key type rejected" true
    (Result.is_error (A.parse_openssh_pubkey "ssh-dss AAAA"));
  Alcotest.(check bool) "invalid base64 blob rejected" true
    (Result.is_error (A.parse_openssh_pubkey "ssh-ed25519 !!!not-b64!!!"))

let test_ssh_port_opt () =
  let saved = Sys.getenv_opt "PP_SSH_PORT" in
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "PP_SSH_PORT" (Option.value saved ~default:""))
    (fun () ->
      Unix.putenv "PP_SSH_PORT" "";
      Alcotest.(check (option int)) "empty -> None" None (Ssh.ssh_port_opt ());
      Unix.putenv "PP_SSH_PORT" "2222";
      Alcotest.(check (option int)) "valid port" (Some 2222)
        (Ssh.ssh_port_opt ());
      Unix.putenv "PP_SSH_PORT" "0";
      Alcotest.(check (option int)) "port 0 -> None" None (Ssh.ssh_port_opt ());
      Unix.putenv "PP_SSH_PORT" "99999";
      Alcotest.(check (option int)) "port >65535 -> None" None
        (Ssh.ssh_port_opt ());
      Unix.putenv "PP_SSH_PORT" "abc";
      Alcotest.(check (option int)) "non-int -> None" None (Ssh.ssh_port_opt ()))

let test_hostkey_seed_determinism () =
  let k1 = Ssh.hostkey_of_seed "image-host-seed-aaaaaaaaaaaaaaaa" in
  let k2 = Ssh.hostkey_of_seed "image-host-seed-aaaaaaaaaaaaaaaa" in
  let k3 = Ssh.hostkey_of_seed "image-host-seed-bbbbbbbbbbbbbbbb" in
  let p1 = Ssh.openssh_of_pubkey (Awa.Hostkey.pub_of_priv k1) in
  let p2 = Ssh.openssh_of_pubkey (Awa.Hostkey.pub_of_priv k2) in
  let p3 = Ssh.openssh_of_pubkey (Awa.Hostkey.pub_of_priv k3) in
  Alcotest.(check string) "same seed -> same host pubkey" p1 p2;
  Alcotest.(check bool) "different seed -> different host pubkey" true (p1 <> p3)

(* ---- Full cryptographic SSH protocol tests ----------------------------- *)

let host_key = Ssh.hostkey_of_seed "server-host-key-seed-00000000001"
let alice_priv = Awa.Keys.of_seed `Ed25519 "alice-client-key-seed-0000000001"
let bob_priv = Awa.Keys.of_seed `Ed25519 "bob-client-key-seed-000000000002"
let stranger_priv = Awa.Keys.of_seed `Ed25519 "stranger-key-seed-00000000000003"

let alice_pub = Ssh.openssh_of_pubkey (Awa.Hostkey.pub_of_priv alice_priv)
let bob_pub = Ssh.openssh_of_pubkey (Awa.Hostkey.pub_of_priv bob_priv)

let alice_user = make_user ~id:"u-alice" ~username:"alice" ()
let bob_user = make_user ~id:"u-bob" ~username:"bob" ()

let make_registry_verifier ?(log : (string * bool) list ref = ref []) () :
    Ssh.verifier =
  fun ~username ~openssh ~source_ip:_ ->
    let key = A.ssh_canonical openssh in
    let hit =
      if String.lowercase_ascii username = "alice" && key = alice_pub then
        Some alice_user
      else if String.lowercase_ascii username = "bob" && key = bob_pub then
        Some bob_user
      else None
    in
    log := (username, hit <> None) :: !log;
    hit

let connect_client ?close_session ~user ~auth ~verify ~make_session () =
  let server, server_init =
    Ssh.Conn.create ~host_key ~verify ~make_session ?close_session
      ~source_ip:(Some "127.0.0.1") ()
  in
  let c0, c_init = Awa.Client.make ~user auth in
  let client = ref c0 in
  let evs1, err1 =
    send_client_bytes_res ~client ~server (String.concat "" c_init)
  in
  let evs2, err2 =
    match err1 with
    | Some _ -> ([], err1)
    | None -> exchange ~client ~server ~server_out:server_init
  in
  (client, server, evs1 @ evs2, err2)

let test_valid_ssh_shell_repl () =
  with_eio (fun () ->
      let auth_log = ref [] in
      let closed_count = ref 0 in
      let client, server, evs, err =
        connect_client
          ~close_session:(fun s ->
            incr closed_count;
            Pricklypear_image_lib.Store.close s.S.store)
          ~user:"alice" ~auth:(`Pubkey alice_priv)
          ~verify:(make_registry_verifier ~log:auth_log ())
          ~make_session:make_isolated_session ()
      in
      Alcotest.(check (option string)) "no client error" None err;
      Alcotest.(check bool) "SSH session established" true (has_established evs);
      Alcotest.(check (option string)) "authenticated user is alice"
        (Some "alice")
        (Option.map (fun (u : A.user) -> u.A.username) (Ssh.Conn.auth_user server));
      Alcotest.(check bool) "auth_log recorded success" true
        (List.mem ("alice", true) !auth_log);
      (* Request interactive shell *)
      let c', req_bytes =
        Result.get_ok (Awa.Client.outgoing_request !client Awa.Ssh.Shell)
      in
      client := c';
      let evs_shell = send_client_bytes ~client ~server req_bytes in
      let banner = collect_channel_data evs_shell in
      Alcotest.(check bool) "banner identifies alice" true
        (contains ~needle:"whoami=alice" banner);
      Alcotest.(check bool) "banner identifies alice/personal" true
        (contains ~needle:"branch=alice/personal" banner);
      (* Send (whoami) and (current-branch) *)
      let send_cmd cmd =
        let c', chunks = Result.get_ok (Awa.Client.outgoing_data !client cmd) in
        client := c';
        send_client_bytes ~client ~server (String.concat "" chunks)
        |> collect_channel_data
      in
      let out_who = send_cmd "(whoami)\n" in
      Alcotest.(check bool) "(whoami) => alice" true
        (contains ~needle:"\"alice\"" out_who);
      let out_br = send_cmd "(current-branch)\n" in
      Alcotest.(check bool) "(current-branch) => alice/personal" true
        (contains ~needle:"\"alice/personal\"" out_br);
      (* Multi-line define + eval *)
      let out_part1 = send_cmd "(define answer\n" in
      Alcotest.(check bool) "continuation prompt shown" true
        (contains ~needle:"(define) |" out_part1);
      ignore (send_cmd "  (+ 20 22))\n");
      let out_val = send_cmd "answer\n" in
      Alcotest.(check bool) "defined value evaluates to 42" true
        (contains ~needle:"42" out_val);
      (* :quit closes cleanly *)
      let out_bye = send_cmd ":quit\n" in
      Alcotest.(check bool) ":quit says bye" true (contains ~needle:"bye" out_bye);
      Alcotest.(check bool) "connection closed after :quit" true
        (Ssh.Conn.is_closed server);
      Alcotest.(check int) "session store closed on :quit" 1 !closed_count;
      (* Repeated cleanup is idempotent. *)
      Ssh.Conn.cleanup server;
      Alcotest.(check int) "cleanup is idempotent" 1 !closed_count)

let test_valid_ssh_exec () =
  with_eio (fun () ->
      let closed_count = ref 0 in
      let client, server, evs, err =
        connect_client
          ~close_session:(fun s ->
            incr closed_count;
            Pricklypear_image_lib.Store.close s.S.store)
          ~user:"alice" ~auth:(`Pubkey alice_priv)
          ~verify:(make_registry_verifier ())
          ~make_session:make_isolated_session ()
      in
      Alcotest.(check (option string)) "no client error" None err;
      Alcotest.(check bool) "SSH session established" true (has_established evs);
      let c', req_bytes =
        Result.get_ok
          (Awa.Client.outgoing_request !client (Awa.Ssh.Exec "(whoami)"))
      in
      client := c';
      let evs_exec = send_client_bytes ~client ~server req_bytes in
      let out = collect_channel_data evs_exec in
      Alcotest.(check bool) "exec returns \"alice\"" true
        (contains ~needle:"\"alice\"" out);
      Alcotest.(check bool) "exec closes channel when done" true
        (Ssh.Conn.is_closed server);
      Alcotest.(check int) "exec closes per-connection store" 1 !closed_count)

let test_abrupt_disconnect_and_pty_crlf () =
  with_eio (fun () ->
      let closed_count = ref 0 in
      let client, server, evs, err =
        connect_client
          ~close_session:(fun s ->
            incr closed_count;
            Pricklypear_image_lib.Store.close s.S.store)
          ~user:"alice" ~auth:(`Pubkey alice_priv)
          ~verify:(make_registry_verifier ())
          ~make_session:make_isolated_session ()
      in
      Alcotest.(check (option string)) "no client error" None err;
      Alcotest.(check bool) "established" true (has_established evs);
      (* Send Pty_req BEFORE Start_shell (standard OpenSSH order). *)
      let c', pty_bytes =
        Result.get_ok
          (Awa.Client.outgoing_request !client
             (Awa.Ssh.Pty_req ("xterm-256color", 80l, 24l, 0l, 0l, "")))
      in
      client := c';
      ignore (send_client_bytes ~client ~server pty_bytes);
      let c', shell_bytes =
        Result.get_ok (Awa.Client.outgoing_request !client Awa.Ssh.Shell)
      in
      client := c';
      let banner =
        send_client_bytes ~client ~server shell_bytes |> collect_channel_data
      in
      Alcotest.(check bool) "pty before shell enables CRLF in greeting" true
        (contains ~needle:"\r\n" banner);
      (* Abrupt disconnect (without :quit) -> Conn.cleanup closes store once. *)
      Alcotest.(check int) "store open while shell active" 0 !closed_count;
      Ssh.Conn.cleanup server;
      Alcotest.(check int) "abrupt teardown closes store" 1 !closed_count;
      Ssh.Conn.cleanup server;
      Alcotest.(check int) "double cleanup is idempotent" 1 !closed_count)

let test_unknown_key_denied () =
  with_eio (fun () ->
      let auth_log = ref [] in
      let _client, server, evs, err =
        connect_client ~user:"alice" ~auth:(`Pubkey stranger_priv)
          ~verify:(make_registry_verifier ~log:auth_log ())
          ~make_session:make_isolated_session ()
      in
      Alcotest.(check bool) "unknown key not established" false
        (has_established evs);
      Alcotest.(check bool) "client saw auth rejection" true
        (err <> None || has_disconnected evs);
      Alcotest.(check (option string)) "no authenticated user" None
        (Option.map (fun (u : A.user) -> u.A.username) (Ssh.Conn.auth_user server));
      Alcotest.(check bool) "failed verify logged" true
        (List.mem ("alice", false) !auth_log))

let test_cross_user_impersonation_denied () =
  with_eio (fun () ->
      (* Even with a buggy verifier that returns alice_user when alice's key is
         presented for username="bob", Ssh_repl.Conn enforces claimed username
         == verified username and MUST reject! *)
      let leaky_verifier ~username:_ ~openssh ~source_ip:_ =
        if A.ssh_canonical openssh = alice_pub then Some alice_user else None
      in
      let _client, server, evs, err =
        connect_client ~user:"bob" ~auth:(`Pubkey alice_priv)
          ~verify:leaky_verifier ~make_session:make_isolated_session ()
      in
      Alcotest.(check bool) "impersonation not established" false
        (has_established evs);
      Alcotest.(check bool) "client saw auth rejection" true (err <> None);
      Alcotest.(check (option string)) "no user attached on impersonation" None
        (Option.map (fun (u : A.user) -> u.A.username) (Ssh.Conn.auth_user server)))

let test_password_only_user_cannot_ssh () =
  with_eio (fun () ->
      let verifier_called = ref false in
      let verify ~username:_ ~openssh:_ ~source_ip:_ =
        verifier_called := true;
        Some alice_user
      in
      let _client, server, evs, err =
        connect_client ~user:"alice" ~auth:(`Password "correct-password")
          ~verify ~make_session:make_isolated_session ()
      in
      Alcotest.(check bool) "password auth not established" false
        (has_established evs);
      Alcotest.(check bool) "client saw auth rejection" true (err <> None);
      Alcotest.(check (option string)) "password auth attaches no user" None
        (Option.map (fun (u : A.user) -> u.A.username) (Ssh.Conn.auth_user server));
      Alcotest.(check bool) "pubkey verifier never called for password auth" false
        !verifier_called)

let test_anonymous_ssh_denied () =
  with_eio (fun () ->
      let permissive_verify ~username:_ ~openssh:_ ~source_ip:_ =
        Some (make_user ~id:"u-anon" ~username:"anonymous" ())
      in
      let _client, server, evs, err =
        connect_client ~user:"anonymous" ~auth:(`Pubkey alice_priv)
          ~verify:permissive_verify ~make_session:make_isolated_session ()
      in
      Alcotest.(check bool) "anonymous never established" false
        (has_established evs);
      Alcotest.(check bool) "client saw auth rejection" true (err <> None);
      Alcotest.(check (option string)) "anonymous never attached" None
        (Option.map (fun (u : A.user) -> u.A.username) (Ssh.Conn.auth_user server)))

let test_concurrent_users_isolated_sessions () =
  with_eio (fun () ->
      let verify = make_registry_verifier () in
      let c_alice, s_alice, evs_a, err_a =
        connect_client ~user:"alice" ~auth:(`Pubkey alice_priv) ~verify
          ~make_session:make_isolated_session ()
      in
      let c_bob, s_bob, evs_b, err_b =
        connect_client ~user:"bob" ~auth:(`Pubkey bob_priv) ~verify
          ~make_session:make_isolated_session ()
      in
      Alcotest.(check (option string)) "alice no err" None err_a;
      Alcotest.(check (option string)) "bob no err" None err_b;
      Alcotest.(check bool) "alice established" true (has_established evs_a);
      Alcotest.(check bool) "bob established" true (has_established evs_b);
      let open_shell client server =
        let c', req =
          Result.get_ok (Awa.Client.outgoing_request !client Awa.Ssh.Shell)
        in
        client := c';
        ignore (send_client_bytes ~client ~server req)
      in
      open_shell c_alice s_alice;
      open_shell c_bob s_bob;
      let send client server cmd =
        let c', chunks = Result.get_ok (Awa.Client.outgoing_data !client cmd) in
        client := c';
        send_client_bytes ~client ~server (String.concat "" chunks)
        |> collect_channel_data
      in
      (* Alice defines a binding on her SSH session *)
      ignore (send c_alice s_alice "(define alice-secret 777)\n");
      let a_val = send c_alice s_alice "alice-secret\n" in
      Alcotest.(check bool) "alice sees own binding" true
        (contains ~needle:"777" a_val);
      (* Bob's SSH session MUST NOT see Alice's binding *)
      let b_val = send c_bob s_bob "alice-secret\n" in
      Alcotest.(check bool) "bob does NOT see alice's binding" true
        (contains ~needle:"unbound variable" b_val);
      let b_who = send c_bob s_bob "(whoami)\n" in
      Alcotest.(check bool) "bob whoami is bob" true
        (contains ~needle:"\"bob\"" b_who))

let () =
  Alcotest.run "ssh-repl"
    [
      ( "keys-and-config",
        [
          Alcotest.test_case "OpenSSH key parse/canonical/fingerprint" `Quick
            test_openssh_key_canonicalization;
          Alcotest.test_case "PP_SSH_PORT opt-in env parsing" `Quick
            test_ssh_port_opt;
          Alcotest.test_case "hostkey seed determinism" `Quick
            test_hostkey_seed_determinism;
        ] );
      ( "ssh-protocol",
        [
          Alcotest.test_case "valid Ed25519 key -> shell REPL as alice" `Quick
            test_valid_ssh_shell_repl;
          Alcotest.test_case "valid Ed25519 key -> one-shot exec" `Quick
            test_valid_ssh_exec;
          Alcotest.test_case "abrupt disconnect cleanup + PTY before shell CRLF"
            `Quick test_abrupt_disconnect_and_pty_crlf;
          Alcotest.test_case "unknown key denied + logged" `Quick
            test_unknown_key_denied;
          Alcotest.test_case "cross-user key impersonation denied" `Quick
            test_cross_user_impersonation_denied;
          Alcotest.test_case "password-only user cannot SSH" `Quick
            test_password_only_user_cannot_ssh;
          Alcotest.test_case "anonymous SSH denied" `Quick
            test_anonymous_ssh_denied;
          Alcotest.test_case "concurrent alice & bob sessions isolated" `Quick
            test_concurrent_users_isolated_sessions;
        ] );
    ]
