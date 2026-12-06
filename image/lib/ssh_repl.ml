(** Pricklypear Image — per-user SSH public-key REPL door (auth.user-ssh-repl).

    Option A (product primary): in-process [awa] SSH server listening on
    [PP_SSH_PORT] when set (opt-in; unset = no SSH listener).

    Security invariants:
      - Pubkey-only authentication: [Password] auth is ALWAYS rejected so
        password-only users without an [ssh_key] credential cannot SSH.
      - Cryptographic signature verification via [Awa.Server.verify_pubkeyauth]
        before consulting the credential store (never raw key-equality oracle).
      - Claimed SSH username MUST match the verified credential's owner
        (case-insensitive), and ["anonymous"] is unconditionally denied.
      - Per-connection [Session.t]: each authenticated SSH connection attaches
        its own session on [<username>/personal] (or [<parent>/agent] for
        agent users) with [whoami = username] and [author = username];
        sessions are never shared across SSH users and drop on disconnect
        without touching browser cookies.
      - Host key seed persists in [system_keys(id = 'image_ssh_hostkey_seed')]
        via [Auth_store.get_or_create_ssh_hostkey_seed].

    The sans-I/O protocol state machine ([Conn]) is separated from the Eio.Net
    accept loop ([serve]) so unit tests can drive full [Awa.Client] <->
    [Conn] handshakes, Ed25519 signature checks, rejection paths, and
    multi-user REPL isolation entirely offline without Postgres or sockets. *)

(** Parse optional [PP_SSH_PORT] env var. Unset, empty, or out-of-range
    returns [None] (opt-in SSH listener). *)
let ssh_port_opt () : int option =
  match Sys.getenv_opt "PP_SSH_PORT" with
  | None -> None
  | Some raw -> (
      match int_of_string_opt (String.trim raw) with
      | Some p when p > 0 && p <= 65535 -> Some p
      | _ -> None)

(** Convert an [Awa.Hostkey.pub] into canonical OpenSSH text
    ("<key-type> <base64-blob>", no comment). *)
let openssh_of_pubkey (pk : Awa.Hostkey.pub) : string =
  Awa.Hostkey.sshname pk ^ " "
  ^ Base64.encode_string (Awa.Wire.blob_of_pubkey pk)

(** Derive the Ed25519 SSH server host key deterministically from [seed]. *)
let hostkey_of_seed (seed : string) : Awa.Hostkey.priv =
  Awa.Keys.of_seed `Ed25519 seed

let now_mtime () : Mtime.t =
  let ns = Int64.of_float (Unix.gettimeofday () *. 1e9) in
  Mtime.of_uint64_ns ns

(** Credential verifier callback: given claimed SSH [username], canonical
    [openssh] public key, and optional [source_ip], return [Some user] iff
    the key belongs to [username]. *)
type verifier =
  username:string ->
  openssh:string ->
  source_ip:string option ->
  Auth_store.user option

(** Per-connection session constructor: given the authenticated [user],
    return a fresh, isolated [Session.t] attached to that user's home branch. *)
type session_factory = Auth_store.user -> Session.t

(** Per-connection session cleanup hook: closes the ephemeral session's
    Postgres connection on shell/exec completion or disconnect so connections
    cannot leak Postgres backends or fds. *)
type session_closer = Session.t -> unit

let default_close_session (s : Session.t) : unit =
  Store.close s.Session.store

module Conn = struct
  type shell_state = {
    chan : int32;
    session : Session.t;
    le : Lineedit.t;
    line_buf : Buffer.t;
    turn_buf : Buffer.t;
    mutable crlf : bool;
  }

  type t = {
    mutable server : Auth_store.user Awa.Server.t;
    mutable in_buf : string;
    verify : verifier;
    make_session : session_factory;
    close_session : session_closer;
    source_ip : string option;
    mutable pty_requested : bool;
    mutable shell : shell_state option;
    mutable closed : bool;
  }

  let emit_msgs (t : t) (out : Buffer.t) (msgs : Awa.Ssh.message list) :
      (unit, string) result =
    List.fold_left
      (fun acc msg ->
        match acc with
        | Error _ as e -> e
        | Ok () -> (
            match Awa.Server.output_msg t.server msg with
            | Error e -> Error e
            | Ok (srv, bytes) ->
                t.server <- srv;
                Buffer.add_string out bytes;
                Ok ()))
      (Ok ()) msgs

  let emit_channel_data (t : t) (out : Buffer.t) (chan : int32) (data : string)
      : (unit, string) result =
    if String.length data = 0 then Ok ()
    else
      match Awa.Server.output_channel_data t.server chan data with
      | Error e -> Error e
      | Ok (srv, frags) ->
          t.server <- srv;
          emit_msgs t out frags

  let close_active_session (t : t) : unit =
    match t.shell with
    | None -> ()
    | Some sh ->
        t.shell <- None;
        (try t.close_session sh.session with _ -> ())

  let close_channel (t : t) (out : Buffer.t) (chan : int32) : unit =
    let srv, eof_bytes = Awa.Server.eof t.server chan in
    t.server <- srv;
    List.iter (Buffer.add_string out) eof_bytes;
    let srv, close_opt = Awa.Server.close t.server chan in
    t.server <- srv;
    (match close_opt with Some b -> Buffer.add_string out b | None -> ());
    close_active_session t;
    t.closed <- true

  let eval_in_session (session : Session.t) ~(source_ip : string option)
      (input : string) : string =
    let ctx =
      Request_context.make
        ~manifest:(Session.manifest session)
        ~env:(Session.env session)
        ~is_admin:(Session.is_admin session)
        ~routes:(Request_context.copy_routes (Session.routes session))
        ~source_ip
    in
    try
      let v =
        Request_context.with_current ctx (fun () ->
            Session.eval_one session input)
      in
      Pricklypear_lisp.Reader.pp_value v
    with
    | Pricklypear_lisp.Ast.Interp_error e -> "error: " ^ Lineedit.pp_error e
    | Pricklypear_lisp.Reader.Reader_error e -> Lineedit.pp_reader_error e
    | exn -> "error: " ^ Printexc.to_string exn

  let nl (sh : shell_state) = if sh.crlf then "\r\n" else "\n"

  let start_shell (t : t) (out : Buffer.t) (chan : int32)
      (user : Auth_store.user) : (unit, string) result =
    close_active_session t;
    let session = t.make_session user in
    let uname = Session.username session in
    let branch = Session.branch_name session in
    let le = Lineedit.create ~username:uname ~branch in
    let sh =
      {
        chan;
        session;
        le;
        line_buf = Buffer.create 128;
        turn_buf = Buffer.create 256;
        crlf = t.pty_requested;
      }
    in
    t.shell <- Some sh;
    let greeting =
      Printf.sprintf
        "Pricklypear SSH REPL (whoami=%s, branch=%s). Type :quit to exit.%s%s"
        uname branch (nl sh) (Lineedit.prompt le)
    in
    emit_channel_data t out chan greeting

  let process_line (t : t) (out : Buffer.t) (sh : shell_state) (line : string)
      : (unit, string) result =
    let eol = nl sh in
    if Buffer.length sh.turn_buf = 0 && Lineedit.is_quit line then begin
      let _ = emit_channel_data t out sh.chan ("bye" ^ eol) in
      close_channel t out sh.chan;
      Ok ()
    end
    else begin
      if Buffer.length sh.turn_buf > 0 then Buffer.add_char sh.turn_buf '\n';
      Buffer.add_string sh.turn_buf line;
      let acc = Buffer.contents sh.turn_buf in
      if Pricklypear_lisp.Reader.is_complete acc then begin
        Buffer.clear sh.turn_buf;
        if not (Lineedit.has_code acc) then
          emit_channel_data t out sh.chan (Lineedit.prompt sh.le)
        else begin
          Lineedit.record sh.le acc;
          let res = eval_in_session sh.session ~source_ip:t.source_ip acc in
          Lineedit.set_branch sh.le (Session.branch_name sh.session);
          emit_channel_data t out sh.chan (res ^ eol ^ Lineedit.prompt sh.le)
        end
      end
      else
        emit_channel_data t out sh.chan
          (Lineedit.continuation_prompt sh.le acc)
    end

  let handle_shell_data (t : t) (out : Buffer.t) (sh : shell_state)
      (data : string) : (unit, string) result =
    let n = String.length data in
    let rec loop i =
      if i >= n || t.closed then Ok ()
      else
        match data.[i] with
        | '\x04' when Buffer.length sh.line_buf = 0 && Buffer.length sh.turn_buf = 0 ->
            (* Ctrl-D on empty line -> clean EOF *)
            close_channel t out sh.chan;
            Ok ()
        | '\x03' ->
            (* Ctrl-C -> cancel current partial input *)
            Buffer.clear sh.line_buf;
            Buffer.clear sh.turn_buf;
            (match emit_channel_data t out sh.chan ("^C" ^ nl sh ^ Lineedit.prompt sh.le) with
             | Ok () -> loop (i + 1)
             | Error _ as e -> e)
        | '\r' ->
            let line = Buffer.contents sh.line_buf in
            Buffer.clear sh.line_buf;
            let next_i =
              if i + 1 < n && data.[i + 1] = '\n' then i + 2 else i + 1
            in
            (match process_line t out sh line with
             | Ok () -> loop next_i
             | Error _ as e -> e)
        | '\n' ->
            let line = Buffer.contents sh.line_buf in
            Buffer.clear sh.line_buf;
            (match process_line t out sh line with
             | Ok () -> loop (i + 1)
             | Error _ as e -> e)
        | '\x7f' | '\b' ->
            let len = Buffer.length sh.line_buf in
            if len > 0 then begin
              let s = Buffer.sub sh.line_buf 0 (len - 1) in
              Buffer.clear sh.line_buf;
              Buffer.add_string sh.line_buf s
            end;
            loop (i + 1)
        | c ->
            Buffer.add_char sh.line_buf c;
            loop (i + 1)
    in
    loop 0

  let authenticated_user (t : t) : Auth_store.user option =
    match t.server.Awa.Server.auth_state with
    | Awa.Server.Done u -> Some u
    | Preauth | Inprogress _ -> None

  let handle_event (t : t) (out : Buffer.t) (ev : Awa.Server.event) :
      (unit, string) result =
    match ev with
    | Awa.Server.Userauth (_username, (Awa.Server.Password _ as ua)) -> (
        (* auth.user-ssh-repl: password-only users without ssh_key CANNOT SSH. *)
        match Awa.Server.reject_userauth t.server ua with
        | Error e -> Error e
        | Ok (srv, msg) ->
            t.server <- srv;
            emit_msgs t out [ msg ])
    | Awa.Server.Userauth (username, (Awa.Server.Pubkey pk as ua)) -> (
        let claimed = String.lowercase_ascii (String.trim username) in
        let verified_user =
          if claimed = "" || claimed = "anonymous" then None
          else if not (Awa.Server.verify_pubkeyauth ~user:username pk) then None
          else
            let openssh = openssh_of_pubkey (Awa.Server.pubkey_of_pubkeyauth pk) in
            match t.verify ~username ~openssh ~source_ip:t.source_ip with
            | Some u
              when String.lowercase_ascii (String.trim u.Auth_store.username)
                   = claimed ->
                Some u
            | _ -> None
        in
        match verified_user with
        | Some user -> (
            match Awa.Server.accept_userauth t.server ua user with
            | Error e -> Error e
            | Ok (srv, msg) ->
                t.server <- srv;
                emit_msgs t out [ msg ])
        | None -> (
            match Awa.Server.reject_userauth t.server ua with
            | Error e -> Error e
            | Ok (srv, msg) ->
                t.server <- srv;
                emit_msgs t out [ msg ]))
    | Awa.Server.Start_shell chan -> (
        match authenticated_user t with
        | None -> Error "shell requested before authentication"
        | Some user -> start_shell t out chan user)
    | Awa.Server.Channel_exec (chan, cmd) -> (
        match authenticated_user t with
        | None -> Error "exec requested before authentication"
        | Some user ->
            let session = t.make_session user in
            let res =
              Fun.protect
                ~finally:(fun () ->
                  try t.close_session session with _ -> ())
                (fun () ->
                  if String.trim cmd = "" then ""
                  else eval_in_session session ~source_ip:t.source_ip cmd ^ "\n")
            in
            let r = emit_channel_data t out chan res in
            close_channel t out chan;
            r)
    | Awa.Server.Channel_data (chan, data) -> (
        match (authenticated_user t, t.shell) with
        | Some _, Some sh when sh.chan = chan -> handle_shell_data t out sh data
        | _ -> Ok ())
    | Awa.Server.Pty _ ->
        t.pty_requested <- true;
        (match t.shell with Some sh -> sh.crlf <- true | None -> ());
        Ok ()
    | Awa.Server.Pty_set _ | Awa.Server.Set_env _ -> Ok ()
    | Awa.Server.Channel_subsystem (chan, _) ->
        let _ =
          emit_channel_data t out chan "subsystems are not supported\n"
        in
        close_channel t out chan;
        Ok ()
    | Awa.Server.Channel_eof chan ->
        close_channel t out chan;
        Ok ()
    | Awa.Server.Disconnected _ ->
        close_active_session t;
        t.closed <- true;
        Ok ()

  let create ~(host_key : Awa.Hostkey.priv) ~(verify : verifier)
      ~(make_session : session_factory)
      ?(close_session : session_closer = default_close_session)
      ?(source_ip : string option = None) () : t * string =
    let server, init_msgs = Awa.Server.make host_key in
    let c =
      {
        server;
        in_buf = "";
        verify;
        make_session;
        close_session;
        source_ip;
        pty_requested = false;
        shell = None;
        closed = false;
      }
    in
    let out = Buffer.create 256 in
    (match emit_msgs c out init_msgs with
     | Ok () -> ()
     | Error e -> failwith ("ssh_repl: initial banner failed: " ^ e));
    (c, Buffer.contents out)

  (** Idempotent cleanup for connection teardown (EOF, TCP reset, or error).
      Always closes any active per-connection session store. *)
  let cleanup (t : t) : unit =
    close_active_session t;
    t.closed <- true

  let feed (t : t) (bytes : string) : (string * bool, string) result =
    if t.closed then Ok ("", false)
    else begin
      t.in_buf <- t.in_buf ^ bytes;
      let out = Buffer.create 256 in
      let rec pump () =
        if t.closed then Ok (Buffer.contents out, false)
        else
          match Awa.Server.pop_msg2 t.server t.in_buf with
          | Error e -> Error e
          | Ok (srv, None, rest) ->
              t.server <- srv;
              t.in_buf <- rest;
              Ok (Buffer.contents out, not t.closed)
          | Ok (srv, Some msg, rest) -> (
              t.server <- srv;
              t.in_buf <- rest;
              match Awa.Server.input_msg t.server msg (now_mtime ()) with
              | Error e -> Error e
              | Ok (srv2, replies, ev_opt) -> (
                  t.server <- srv2;
                  match emit_msgs t out replies with
                  | Error e -> Error e
                  | Ok () -> (
                      match ev_opt with
                      | None -> pump ()
                      | Some ev -> (
                          match handle_event t out ev with
                          | Error e -> Error e
                          | Ok () -> pump ()))))
      in
      pump ()
    end

  let is_closed (t : t) : bool = t.closed
  let auth_user (t : t) : Auth_store.user option = authenticated_user t
end

(** Build an isolated per-connection [Session.t] attached to the authenticated
    SSH user's home branch ([<user>/personal] for humans, [<parent>/agent] for
    agent users). Mirrors [Session_registry.make_user_session] without sharing
    any registry slot across connections or touching browser cookies. *)
let make_ssh_session ~(boot : Session.t) (user : Auth_store.user) : Session.t =
  let cfg = Store.config boot.Session.store in
  let store = Store.make ~cfg ~branch_id:Store.system_main_id () in
  Store.connect store;
  let manifest =
    Pricklypear_common.Manifest.make ~user_id:user.Auth_store.id
      ~username:user.Auth_store.username ~branch_id:Store.system_main_id
      ~branch_name:"system/main"
      ~boot_mode:boot.Session.manifest.boot_mode
      ~image_version:boot.Session.manifest.image_version ()
  in
  let s = Session.make ~rehydrate_on_create:false ~manifest ~store () in
  Session.attach_identity s ~user_id:user.Auth_store.id
    ~username:user.Auth_store.username ~is_admin:user.Auth_store.is_admin
    ~auth_token:None ~checkout_personal_now:true
    ~user_type:user.Auth_store.user_type
    ~parent_user_id:user.Auth_store.parent_user_id
    ~delegated:false ~actor:None ();
  s

let peer_ip_string = function
  | `Tcp (addr, _port) -> Some (Format.asprintf "%a" Eio.Net.Ipaddr.pp addr)
  | `Unix p -> Some p

(** Eio SSH REPL server loop. Listens on [port] (opt-in via [PP_SSH_PORT]),
    authenticates each connection against [credentials(kind='ssh_key')] for
    the claimed username, and attaches an isolated per-connection Nopales REPL
    session. *)
let serve ~(boot : Session.t) ~(port : int) () : unit =
  let ctx = Io_eio.Ctx.get () in
  let seed = Auth_store.get_or_create_ssh_hostkey_seed boot.Session.store in
  let host_key = hostkey_of_seed seed in
  let addr = `Tcp (Eio.Net.Ipaddr.V4.any, port) in
  let sock =
    Eio.Net.listen ~sw:ctx.sw ~reuse_addr:true ~backlog:16 ctx.net addr
  in
  Printf.eprintf "[ssh-repl] listening on 0.0.0.0:%d (pubkey-only)\n%!" port;
  let verify ~username ~openssh ~source_ip =
    Auth_store.verify_ssh_key_for_user boot.Session.store ~username
      ~openssh_or_blob:openssh ?source_ip ()
  in
  let make_session user = make_ssh_session ~boot user in
  let rec accept_loop () =
    match Eio.Net.accept ~sw:ctx.sw sock with
    | flow, peer ->
        Eio.Fiber.fork ~sw:ctx.sw (fun () ->
            let source_ip = peer_ip_string peer in
            let conn_ref : Conn.t option ref = ref None in
            Fun.protect
              ~finally:(fun () ->
                (match !conn_ref with
                 | Some c -> Conn.cleanup c
                 | None -> ());
                try Eio.Flow.close flow with _ -> ())
              (fun () ->
                try
                  let conn, init_bytes =
                    Conn.create ~host_key ~verify ~make_session ~source_ip ()
                  in
                  conn_ref := Some conn;
                  Eio.Flow.copy_string init_bytes flow;
                  let buf = Cstruct.create 4096 in
                  let rec io_loop () =
                    match Eio.Flow.single_read flow buf with
                    | 0 -> ()
                    | n -> (
                        let chunk = Cstruct.to_string ~off:0 ~len:n buf in
                        match Conn.feed conn chunk with
                        | Ok (reply, keep_open) ->
                            if String.length reply > 0 then
                              Eio.Flow.copy_string reply flow;
                            if keep_open then io_loop ()
                        | Error e ->
                            Printf.eprintf "[ssh-repl] protocol error: %s\n%!" e)
                    | exception End_of_file -> ()
                  in
                  io_loop ()
                with
                | End_of_file -> ()
                | exn ->
                    Printf.eprintf "[ssh-repl] connection error: %s\n%!"
                      (Printexc.to_string exn)));
        accept_loop ()
    | exception exn ->
        Printf.eprintf "[ssh-repl] accept error: %s\n%!"
          (Printexc.to_string exn);
        Io_eio.sleep 0.2;
        accept_loop ()
  in
  accept_loop ()
