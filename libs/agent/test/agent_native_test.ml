(** Pricklypear Agent-Native — real Nopales evaluation tests for
    borge/agent-native.borg:
      - #identities      (identity resolution, one-step provision, token rotation,
                          per-agent tool namespace, author attribution)
      - #rooms           (space membership + RLS visibility isolation, newest-first
                          room/scan with verified DB author + wake_id)
      - #tool-loop       (quiet/loud wake, crash replay dedupe, Tier-0 loop brake,
                          addressed protocol gate, 3-strike quarantine + session
                          rotation, Budget_exceeded propagation past guard)
      - #push            (mention, wake-failure, tool-proposal triggers; network-down
                          logging + non-fatal wake + next-tick retry flush)
      - #glochid-pairing (two residences sharing one room transcript + append-only
                          glochid-call/result with verified-author ACL) *)

open Pricklypear_lisp.Ast

module Eval = Pricklypear_lisp.Eval
module Env = Pricklypear_lisp.Env
module Reader = Pricklypear_lisp.Reader
module Control = Pricklypear_lisp.Control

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

let expect_vstr label = function
  | VStr s -> s
  | v -> Alcotest.failf "%s: expected VStr, got %s" label (Reader.pp_value v)

let rec to_list = function
  | VNil -> []
  | VList xs -> xs
  | VPair (a, d) -> a :: to_list d
  | v -> Alcotest.failf "expected list, got %s" (Reader.pp_value v)

let expect_vbool label = function
  | VBool b -> b
  | v -> Alcotest.failf "%s: expected VBool, got %s" label (Reader.pp_value v)

type row_rec = {
  id : string;
  author : string;
  space : string option;
  fields : string;
}

type space_rec = {
  is_open : bool;
  members : string list;
}

type http_call = {
  url : string;
  headers_json : string;
  body : string;
}

type token_rec = {
  cid : string;
  owner_uid : string;
  label : string;
  raw : string;
  revoked : bool;
}

type harness = {
  env : env;
  prims : Eval.prim_table;
  eval_str : ?max_steps:int -> string -> value;
  current_user : string ref;
  is_admin : bool ref;
  rows_tbl : (string, row_rec list) Hashtbl.t;
  spaces : (string, space_rec) Hashtbl.t;
  admitted : (string, string) Hashtbl.t;
  room_protocols : (string, string) Hashtbl.t;
  agent_say_calls : (string * string * int) list ref;
  agent_say_handler : (string -> string -> int -> string) ref;
  session_counter : int ref;
  http_calls : http_call list ref;
  http_handler : (http_call -> value) ref;
  users : (string * string * string * string option) list ref;
  tokens : token_rec list ref;
  fail_find_rows_author : bool ref;
}

let json_field (fields_json : string) (k : string) : string =
  match Yojson.Safe.from_string fields_json with
  | `Assoc kvs -> (
      match List.assoc_opt k kvs with
      | Some (`String s) -> s
      | Some (`Int i) -> string_of_int i
      | Some (`Bool b) -> if b then "true" else "false"
      | _ -> "")
  | _ -> ""

let make_harness () : harness =
  let prims = Eval.make_prim_table () in
  Prims_pure.install prims;
  let current_user = ref "agent-prickle" in
  let is_admin = ref false in
  let rows_tbl : (string, row_rec list) Hashtbl.t = Hashtbl.create 16 in
  let spaces : (string, space_rec) Hashtbl.t = Hashtbl.create 16 in
  let admitted : (string, string) Hashtbl.t = Hashtbl.create 16 in
  let room_protocols : (string, string) Hashtbl.t = Hashtbl.create 8 in
  Hashtbl.replace room_protocols "lobby" "legacy";
  (* Seed default open space for lobby *)
  Hashtbl.replace spaces "chat-lobby" { is_open = true; members = [] };
  Hashtbl.replace admitted "chat-message" "chat-lobby";
  let next_id = ref 0 in
  let agent_say_calls = ref [] in
  let agent_say_handler = ref (fun _sid _prompt _steps -> "Hello from agent-prickle.") in
  let session_counter = ref 0 in
  let http_calls = ref [] in
  let http_handler =
    ref (fun _ ->
        VStr {|{"ok":true,"status":200,"headers":{},"body":"{\"id\":\"ok\"}","err":"","kind":"ok"}|})
  in
  let users =
    ref
      [ ("u-admin", "admin", "human", None)
      ; ("u-gregor", "gregor", "human", None)
      ; ("u-prickle", "agent-prickle", "agent", Some "u-admin")
      ]
  in
  let tokens : token_rec list ref = ref [] in
  let fail_find_rows_author = ref false in
  let tok_seq = ref 0 in
  let reg name fn = Hashtbl.replace prims name fn in

  let visible_to (r : row_rec) : bool =
    let me = !current_user in
    if r.author = me then true
    else
      match r.space with
      | None -> false
      | Some sp -> (
          match Hashtbl.find_opt spaces sp with
          | None -> false
          | Some s -> s.is_open || List.mem me s.members)
  in

  let visible_rows tname =
    let all = Option.value ~default:[] (Hashtbl.find_opt rows_tbl tname) in
    List.filter visible_to all
  in

  reg "whoami" (fun _ -> VStr !current_user);

  reg "create" (fun args ->
      match args with
      | [ ty; VStr fields_json ] ->
          let tname = str_of_atom ty in
          incr next_id;
          let id = Printf.sprintf "%s-%04d" tname !next_id in
          let sp = Hashtbl.find_opt admitted tname in
          let r = { id; author = !current_user; space = sp; fields = fields_json } in
          let prev = Option.value ~default:[] (Hashtbl.find_opt rows_tbl tname) in
          Hashtbl.replace rows_tbl tname (prev @ [ r ]);
          VStr id
      | _ -> raise (Interp_error (Prim_error ("create", "need type fields", "bad-args"))));

  reg "rows" (fun args ->
      match args with
      | [ ty ] | [ ty; VInt _ ] ->
          let tname = str_of_atom ty in
          let rs = visible_rows tname in
          VList (List.map (fun r -> VPair (VStr r.id, VStr r.fields)) rs)
      | _ -> raise (Interp_error (Prim_error ("rows", "bad args", "bad-args"))));

  let filter_rows rs field value =
    List.filter (fun r -> json_field r.fields field = value) rs
  in

  reg "find-rows" (fun args ->
      match args with
      | [ ty; VStr field; VStr value ] ->
          let rs = filter_rows (visible_rows (str_of_atom ty)) field value in
          VList (List.map (fun r -> VPair (VStr r.id, VStr r.fields)) rs)
      | _ -> raise (Interp_error (Prim_error ("find-rows", "bad args", "bad-args"))));

  reg "find-rows-author" (fun args ->
      if !fail_find_rows_author then
        raise (Interp_error (Prim_error ("find-rows-author", "db unavailable", "transient")))
      else
        match args with
        | [ ty; VStr field; VStr value ] ->
            let rs = filter_rows (visible_rows (str_of_atom ty)) field value in
            VList
              (List.map
                 (fun r -> VList [ VStr r.id; VStr r.author; VStr r.fields ])
                 rs)
        | _ -> raise (Interp_error (Prim_error ("find-rows-author", "bad args", "bad-args"))));

  reg "rows-author" (fun args ->
      match args with
      | [ ty ] | [ ty; VInt _ ] ->
          let rs = visible_rows (str_of_atom ty) in
          VList
            (List.map
               (fun r -> VList [ VStr r.id; VStr r.author; VStr r.fields ])
               rs)
      | _ -> raise (Interp_error (Prim_error ("rows-author", "bad args", "bad-args"))));

  reg "update-field" (fun args ->
      match args with
      | [ ty; VStr id; VStr field; VStr value ] ->
          let tname = str_of_atom ty in
          let rs = Option.value ~default:[] (Hashtbl.find_opt rows_tbl tname) in
          let updated =
            List.map
              (fun r ->
                if r.id <> id then r
                else
                  let j =
                    match Yojson.Safe.from_string r.fields with
                    | `Assoc kvs ->
                        `Assoc ((field, `String value) :: List.remove_assoc field kvs)
                    | other -> other
                  in
                  { r with fields = Yojson.Safe.to_string j })
              rs
          in
          Hashtbl.replace rows_tbl tname updated;
          VStr id
      | _ -> raise (Interp_error (Prim_error ("update-field", "bad args", "bad-args"))));

  reg "space-exists?" (fun args ->
      match args with
      | [ VStr sp ] -> VBool (Hashtbl.mem spaces sp)
      | _ -> raise (Interp_error (Prim_error ("space-exists?", "bad args", "bad-args"))));

  reg "space-create" (fun args ->
      match args with
      | [ VStr sp ] ->
          Hashtbl.replace spaces sp { is_open = false; members = [ !current_user ] };
          VStr sp
      | [ VStr sp; VStr "open" ] ->
          Hashtbl.replace spaces sp { is_open = true; members = [ !current_user ] };
          VStr sp
      | _ -> raise (Interp_error (Prim_error ("space-create", "bad args", "bad-args"))));

  reg "space-admit" (fun args ->
      match args with
      | [ ty; VStr sp ] ->
          Hashtbl.replace admitted (str_of_atom ty) sp;
          VStr sp
      | _ -> raise (Interp_error (Prim_error ("space-admit", "bad args", "bad-args"))));

  reg "space-add-member" (fun args ->
      match args with
      | [ VStr sp; VStr uname ] ->
          let cur =
            Option.value
              ~default:{ is_open = false; members = [] }
              (Hashtbl.find_opt spaces sp)
          in
          let members =
            if List.mem uname cur.members then cur.members else uname :: cur.members
          in
          Hashtbl.replace spaces sp { cur with members };
          VStr "ok"
      | _ -> raise (Interp_error (Prim_error ("space-add-member", "bad args", "bad-args"))));

  reg "space-remove-member" (fun args ->
      match args with
      | [ VStr sp; VStr uname ] ->
          (match Hashtbl.find_opt spaces sp with
           | Some cur ->
               let members = List.filter (fun m -> m <> uname) cur.members in
               Hashtbl.replace spaces sp { cur with members }
           | None -> ());
          VStr "ok"
      | _ -> raise (Interp_error (Prim_error ("space-remove-member", "bad args", "bad-args"))));

  reg "space-members" (fun args ->
      match args with
      | [ VStr sp ] ->
          let members =
            match Hashtbl.find_opt spaces sp with
            | Some cur -> cur.members
            | None -> []
          in
          VList (List.map (fun m -> VStr m) members)
      | _ -> raise (Interp_error (Prim_error ("space-members", "bad args", "bad-args"))));

  reg "create-agent" (fun args ->
      if not !is_admin then
        raise (Interp_error (Prim_error ("create-agent", "requires admin", "denied")))
      else
        match args with
        | [ VStr parent ] ->
            let uname = parent ^ "/agent" in
            let existing =
              List.find_opt (fun (_, u, _, _) -> u = uname) !users
            in
            (match existing with
             | Some (uid, _, _, _) -> VStr uid
             | None ->
                 let p_opt = List.find_opt (fun (_, u, _, _) -> u = parent) !users in
                 (match p_opt with
                  | None ->
                      (* Match kernel prims_auth.ml:347-348: returns VStr "create-agent: <err>" *)
                      VStr ("create-agent: no such parent user: " ^ parent)
                  | Some (_, _, utype, _) when utype <> "human" ->
                      VStr "create-agent: agent cannot be a parent of another agent"
                  | Some (pid, _, _, _) ->
                      let uid = "u-" ^ parent ^ "-agent" in
                      users := (uid, uname, "agent", Some pid) :: !users;
                      VStr uid))
        | _ -> raise (Interp_error (Prim_error ("create-agent", "bad args", "bad-args"))));

  reg "issue-token" (fun args ->
      match args with
      | [ VStr uid; VStr label ] ->
          if not !is_admin then
            raise (Interp_error (Prim_error ("issue-token", "requires admin", "denied")))
          else (
            incr tok_seq;
            let cid = Printf.sprintf "cred-%d" !tok_seq in
            let raw = Printf.sprintf "pp_tok_%d_%s" !tok_seq label in
            tokens := { cid; owner_uid = uid; label; raw; revoked = false } :: !tokens;
            VStr raw)
      | _ -> raise (Interp_error (Prim_error ("issue-token", "bad args", "bad-args"))));

  reg "rotate-token" (fun args ->
      match args with
      | [ VStr cid ] ->
          let caller_uid =
            match List.find_opt (fun (_, u, _, _) -> u = !current_user) !users with
            | Some (id, _, _, _) -> id
            | None -> ""
          in
          (match List.find_opt (fun tk -> tk.cid = cid && not tk.revoked) !tokens with
           | None ->
               raise (Interp_error (Prim_error ("rotate-token", "no such token", "not-found")))
           | Some tk when (not !is_admin) && tk.owner_uid <> caller_uid ->
               raise (Interp_error (Prim_error ("rotate-token", "denied: not your token", "denied")))
           | Some tk ->
               incr tok_seq;
               let new_cid = Printf.sprintf "cred-%d" !tok_seq in
               let raw = Printf.sprintf "pp_tok_%d_rot" !tok_seq in
               tokens :=
                 { cid = new_cid; owner_uid = tk.owner_uid; label = tk.label; raw; revoked = false }
                 :: List.map (fun x -> if x.cid = cid then { x with revoked = true } else x) !tokens;
               VStr raw)
      | _ -> raise (Interp_error (Prim_error ("rotate-token", "bad args", "bad-args"))));

  reg "agent-session-new" (fun _args ->
      incr session_counter;
      VStr (Printf.sprintf "sess-%d" !session_counter));

  reg "agent-say" (fun args ->
      match args with
      | [ VStr sid; VStr prompt; VInt steps ] ->
          let n = Int64.to_int steps in
          agent_say_calls := (sid, prompt, n) :: !agent_say_calls;
          VStr (!agent_say_handler sid prompt n)
      | _ -> raise (Interp_error (Prim_error ("agent-say", "bad args", "bad-args"))));

  reg "http-post" (fun args ->
      match args with
      | [ VStr url; VStr headers_json; VStr body ] ->
          let c = { url; headers_json; body } in
          http_calls := c :: !http_calls;
          !http_handler c
      | _ -> raise (Interp_error (Prim_error ("http-post", "bad args", "bad-args"))));

  reg "chat/timestamp" (fun _ -> VStr "2026-12-05T10:00:00Z");

  reg "chat/room-protocol" (fun args ->
      match args with
      | [ VStr room ] ->
          VStr (Option.value ~default:"addressed" (Hashtbl.find_opt room_protocols room))
      | _ -> VStr "addressed");

  reg "ai/seed+verse-range" (fun args ->
      match args with
      | VStr seed :: _ -> VStr (seed ^ " [Josh 24:15]")
      | _ -> VStr "");

  let env = Env.create () in
  Hashtbl.iter (fun name _ -> Env.define env name (VPrim name)) prims;
  List.iter
    (fun name -> Env.define env name (VPrim name))
    [ "apply"; "list/map"; "list/filter"; "list/foldl"; "list/foldr" ];

  let run ?(max_steps = 400_000) expr =
    let budget = Eval.make_budget ~limit:max_steps () in
    Control.run_with_rim ~prims (fun () -> Eval.eval ~budget ~prims env expr)
  in
  let eval_str ?(max_steps = 400_000) code =
    let forms = Reader.read_all (strip_line_comments code) in
    List.fold_left (fun _ f -> run ~max_steps f) VNil forms
  in
  let load_package path =
    let forms = Reader.read_all (strip_line_comments (read_file path)) in
    List.iter
      (fun form ->
        match form with
        | App (Var "package", _) -> ()
        | _ -> ignore (run form))
      forms
  in
  let libs_dir =
    if Sys.file_exists "../../std/lib.pp" then "../.."
    else if Sys.file_exists "libs/std/lib.pp" then "libs"
    else
      let rec up n d =
        if n > 10 then failwith "agent_native_test: libs/ directory not found"
        else
          let cand = Filename.concat d "libs" in
          if Sys.file_exists (Filename.concat cand "std/lib.pp") then cand
          else up (n + 1) (Filename.dirname d)
      in
      up 0 (Sys.getcwd ())
  in
  let lib_path pkg = Filename.concat (Filename.concat libs_dir pkg) "lib.pp" in
  load_package (lib_path "std");
  load_package (lib_path "ntfy");
  load_package (lib_path "agent");
  {
    env;
    prims;
    eval_str;
    current_user;
    is_admin;
    rows_tbl;
    spaces;
    admitted;
    room_protocols;
    agent_say_calls;
    agent_say_handler;
    session_counter;
    http_calls;
    http_handler;
    users;
    tokens;
    fail_find_rows_author;
  }

(* ---- 1. identities ----------------------------------------------------- *)

let test_identities_provision_rotate_and_namespace () =
  let h = make_harness () in
  (* Identity tracks active authenticated user (supports a second bot user) *)
  h.current_user := "gregor/agent";
  Alcotest.(check string) "identity reflects whoami" "gregor/agent"
    (expect_vstr "identity" (h.eval_str "(agent/identity)"));
  h.current_user := "anonymous";
  Alcotest.(check string) "anonymous falls back to agent/bot" "agent-prickle"
    (expect_vstr "fallback" (h.eval_str "(agent/identity)"));
  (* Per-agent tool namespace *)
  Alcotest.(check string) "tool namespace" "agent-prickle/check-todo"
    (expect_vstr "tool-name"
       (h.eval_str {|(agent/tool-name "agent-prickle" "check-todo")|}));
  (match h.eval_str {|(agent/tool-name "agent-prickle" "bad/name")|} with
   | _ -> Alcotest.fail "expected error on slash in tool name"
   | exception Interp_error (User_error _) -> ());
  (* Non-admin cannot provision *)
  h.current_user := "agent-prickle";
  h.is_admin := false;
  (match h.eval_str {|(agent/provision "gregor" "cron")|} with
   | _ -> Alcotest.fail "expected denied for non-admin provision"
   | exception Interp_error (Prim_error ("create-agent", _, "denied")) -> ());
  (* Admin provision with nonexistent parent matches kernel "create-agent: ..." error string
     and raises cleanly WITHOUT minting any token *)
  h.current_user := "admin";
  h.is_admin := true;
  let tok_count_before = List.length !(h.tokens) in
  (match h.eval_str {|(agent/provision "no-such-human" "cron")|} with
   | v -> Alcotest.failf "expected error on bad parent, got %s" (Reader.pp_value v)
   | exception Interp_error (User_error (msg, _)) ->
       Alcotest.(check bool) "surfaces create-agent error" true
         (contains ~needle:"create-agent:" msg));
  Alcotest.(check int) "no token minted on create-agent failure" tok_count_before
    (List.length !(h.tokens));
  (* Admin one-step provision: bot user + token + personal branch *)
  h.current_user := "admin";
  h.is_admin := true;
  let prov_json =
    expect_vstr "provision" (h.eval_str {|(agent/provision "gregor" "cron")|})
  in
  let open Yojson.Safe.Util in
  let j = Yojson.Safe.from_string prov_json in
  Alcotest.(check string) "username" "gregor/agent" (j |> member "username" |> to_string);
  Alcotest.(check string) "personal branch" "gregor/agent/personal"
    (j |> member "branch" |> to_string);
  let tok1 = j |> member "token" |> to_string in
  Alcotest.(check bool) "token minted" true (String.starts_with ~prefix:"pp_tok_" tok1);
  (* Token rotation: owner bot can rotate own token, foreign bot denied *)
  let cid1 = (List.hd !(h.tokens)).cid in
  h.current_user := "agent-prickle";
  h.is_admin := false;
  (match h.eval_str (Printf.sprintf {|(agent/rotate-token %S)|} cid1) with
   | _ -> Alcotest.fail "foreign bot must not rotate another bot's token"
   | exception Interp_error (Prim_error ("rotate-token", _, "denied")) -> ());
  h.current_user := "gregor/agent";
  let tok2 =
    expect_vstr "rotated token"
      (h.eval_str (Printf.sprintf {|(agent/rotate-token %S)|} cid1))
  in
  Alcotest.(check bool) "new token differs" true (tok1 <> tok2);
  let old_tk = List.find (fun tk -> tk.cid = cid1) !(h.tokens) in
  Alcotest.(check bool) "old token revoked" true old_tk.revoked

(* ---- 2. rooms ---------------------------------------------------------- *)

let test_rooms_rls_isolation_and_author_scan () =
  let h = make_harness () in
  (* Admin creates member-gated room space for agent-lab *)
  h.current_user := "admin";
  h.is_admin := true;
  let sp =
    expect_vstr "ensure-space"
      (h.eval_str {|(agent/room-ensure-space "agent-lab" #f)|})
  in
  Alcotest.(check string) "space name" "room-agent-lab" sp;
  ignore (h.eval_str {|(agent/room-add-member "agent-lab" "agent-prickle")|});
  ignore (h.eval_str {|(agent/room-add-member "agent-lab" "bot-two")|});
  (* Admin and agent-prickle post rows into agent-lab *)
  let id1 =
    expect_vstr "msg1"
      (h.eval_str
         {|(create 'chat-message "{\"room_id\":\"agent-lab\",\"from\":\"admin\",\"body\":\"hi lab\",\"created_at\":\"2026-12-05T10:00:01Z\",\"wake_id\":\"\"}")|})
  in
  h.current_user := "agent-prickle";
  h.is_admin := false;
  let id2 =
    expect_vstr "msg2"
      (h.eval_str
         {|(create 'chat-message "{\"room_id\":\"agent-lab\",\"from\":\"spoofed-human\",\"body\":\"ack\",\"created_at\":\"2026-12-05T10:00:02Z\",\"wake_id\":\"agent-lab-1\"}")|})
  in
  (* Member bot-two sees both rows newest-first with VERIFIED DB author & wake_id *)
  h.current_user := "bot-two";
  let scan_all = to_list (h.eval_str {|(agent/room-scan "agent-lab" "")|}) in
  (match List.map to_list scan_all with
   | [ [ VStr r_id2; VStr r_auth2; VStr r_wid2; _ ]
     ; [ VStr r_id1; VStr r_auth1; VStr r_wid1; _ ] ] ->
       Alcotest.(check string) "newest first id" id2 r_id2;
       Alcotest.(check string) "verified DB author ignores forged from" "agent-prickle" r_auth2;
       Alcotest.(check string) "wake_id intact" "agent-lab-1" r_wid2;
       Alcotest.(check string) "older second id" id1 r_id1;
       Alcotest.(check string) "admin author intact" "admin" r_auth1;
       Alcotest.(check string) "empty wake_id" "" r_wid1
   | _ -> Alcotest.failf "unexpected scan_all: %d rows" (List.length scan_all));
  (* Since-cursor scan returns strictly newer rows *)
  let scan_since =
    to_list (h.eval_str (Printf.sprintf {|(agent/room-scan "agent-lab" %S)|} id1))
  in
  (match List.map to_list scan_since with
   | [ [ VStr r_id2; VStr r_auth2; VStr r_wid2; _ ] ] ->
       Alcotest.(check string) "only row after cursor" id2 r_id2;
       Alcotest.(check string) "author" "agent-prickle" r_auth2;
       Alcotest.(check string) "wake_id" "agent-lab-1" r_wid2
   | _ -> Alcotest.failf "unexpected scan_since: %d rows" (List.length scan_since));
  (* Non-member bot sees NOTHING (RLS-enforced) *)
  h.current_user := "outsider-bot";
  let outsider_scan = h.eval_str {|(agent/room-scan "agent-lab" "")|} in
  Alcotest.(check string) "non-member sees nothing" "()" (Reader.pp_value outsider_scan);
  (* Fail-closed: find-rows-author error MUST propagate, NEVER silently fall back to forgeable "from" *)
  h.current_user := "bot-two";
  h.fail_find_rows_author := true;
  (match h.eval_str {|(agent/room-scan "agent-lab" "")|} with
   | v ->
       Alcotest.failf "room-scan must fail closed when find-rows-author errors, got %s"
         (Reader.pp_value v)
   | exception Interp_error (Prim_error ("find-rows-author", _, "transient")) -> ());
  h.fail_find_rows_author := false

(* ---- 3. tool-loop ------------------------------------------------------ *)

let test_tool_loop_wake_dedupe_tier0_and_addressing () =
  let h = make_harness () in
  (* Seed initial lobby message by admin *)
  h.current_user := "admin";
  let m1 =
    expect_vstr "m1"
      (h.eval_str
         {|(create 'chat-message "{\"room_id\":\"lobby\",\"from\":\"admin\",\"body\":\"seed\",\"created_at\":\"2026-12-05T10:00:00Z\"}")|})
  in
  (* First wake initializes cursor quietly with 0 provider calls *)
  h.current_user := "agent-prickle";
  Alcotest.(check string) "init-quiet" "lobby: init-quiet"
    (expect_vstr "w0" (h.eval_str "(agent/wake)"));
  Alcotest.(check int) "0 provider calls on init" 0 (List.length !(h.agent_say_calls));
  (* Quiet tick: 0 provider calls, 0 new rows *)
  Alcotest.(check string) "quiet" "lobby: quiet"
    (expect_vstr "w1" (h.eval_str "(agent/wake)"));
  Alcotest.(check int) "0 provider calls on quiet" 0 (List.length !(h.agent_say_calls));
  (* Human posts new message -> loud tick posts EXACTLY ONE Tier-0 reply with wake_id *)
  h.current_user := "gregor";
  let _m2 =
    expect_vstr "m2"
      (h.eval_str
         {|(create 'chat-message "{\"room_id\":\"lobby\",\"from\":\"gregor\",\"body\":\"status?\",\"created_at\":\"2026-12-05T10:01:00Z\"}")|})
  in
  h.current_user := "agent-prickle";
  h.agent_say_handler := (fun _ _ _ -> "All systems green.");
  Alcotest.(check string) "posted" "lobby: posted"
    (expect_vstr "w2" (h.eval_str "(agent/wake)"));
  Alcotest.(check int) "1 provider call" 1 (List.length !(h.agent_say_calls));
  let msgs = Option.value ~default:[] (Hashtbl.find_opt h.rows_tbl "chat-message") in
  Alcotest.(check int) "3 total messages (2 human + 1 reply)" 3 (List.length msgs);
  let reply = List.nth msgs 2 in
  Alcotest.(check string) "reply DB author is bot" "agent-prickle" reply.author;
  Alcotest.(check string) "reply carries deterministic wake_id"
    ("lobby-" ^ m1) (json_field reply.fields "wake_id");
  (* Tier-0 loop brake: reply NEVER carries turn or to *)
  Alcotest.(check string) "no turn field" "" (json_field reply.fields "turn");
  Alcotest.(check string) "no to field" "" (json_field reply.fields "to");
  (* Crash between post and advance: rewind cursor to m1 -> replay-quiet, 0 new calls/posts *)
  let st_row = List.hd (Option.value ~default:[] (Hashtbl.find_opt h.rows_tbl "agent-state")) in
  ignore (h.eval_str (Printf.sprintf {|(update-field 'agent-state %S "cursor" %S)|} st_row.id m1));
  Alcotest.(check string) "replay-quiet" "lobby: replay-quiet"
    (expect_vstr "w3" (h.eval_str "(agent/wake)"));
  Alcotest.(check int) "still 1 provider call (no double-call)" 1 (List.length !(h.agent_say_calls));
  let msgs2 = Option.value ~default:[] (Hashtbl.find_opt h.rows_tbl "chat-message") in
  Alcotest.(check int) "still 3 messages (no double-post)" 3 (List.length msgs2);
  (* Addressed room protocol: Tier-0 held, Tier-1 addressed triggers turn *)
  Hashtbl.replace h.room_protocols "dm-1" "addressed";
  ignore (h.eval_str {|(define agent/rooms (list "dm-1"))|});
  h.current_user := "gregor";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"dm-1\",\"from\":\"gregor\",\"body\":\"hello\",\"created_at\":\"2026-12-05T10:02:00Z\"}")|});
  h.current_user := "agent-prickle";
  Alcotest.(check string) "dm init" "dm-1: init-quiet"
    (expect_vstr "dm0" (h.eval_str "(agent/wake)"));
  h.current_user := "gregor";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"dm-1\",\"from\":\"gregor\",\"body\":\"@agent-prickle just a note\",\"created_at\":\"2026-12-05T10:02:01Z\"}")|});
  h.current_user := "agent-prickle";
  let held = expect_vstr "held" (h.eval_str "(agent/wake)") in
  Alcotest.(check bool) "holds unaddressed tier 0 even with @name in body" true
    (contains ~needle:"holding 1 unaddressed" held);
  Alcotest.(check int) "0 extra provider calls while holding" 1 (List.length !(h.agent_say_calls));
  (* Now send explicit Tier-1 turn:true to:agent-prickle *)
  h.current_user := "gregor";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"dm-1\",\"from\":\"gregor\",\"body\":\"your turn\",\"turn\":\"true\",\"to\":\"agent-prickle\",\"created_at\":\"2026-12-05T10:02:02Z\"}")|});
  h.current_user := "agent-prickle";
  Alcotest.(check string) "tier-1 addressed posts" "dm-1: posted"
    (expect_vstr "dm1" (h.eval_str "(agent/wake)"));
  Alcotest.(check int) "provider called once for tier-1" 2 (List.length !(h.agent_say_calls));
  (* Multi-bot generalization: second bot gregor/agent wakes under its OWN identity *)
  Hashtbl.replace h.room_protocols "team-room" "addressed";
  ignore (h.eval_str {|(define agent/rooms (list "team-room"))|});
  h.current_user := "admin";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"team-room\",\"from\":\"admin\",\"body\":\"open\",\"created_at\":\"2026-12-05T10:03:00Z\"}")|});
  h.current_user := "gregor/agent";
  Alcotest.(check string) "second bot init-quiet" "team-room: init-quiet"
    (expect_vstr "b2-init" (h.eval_str "(agent/wake)"));
  (* Message addressed to agent-prickle does NOT wake gregor/agent *)
  h.current_user := "admin";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"team-room\",\"from\":\"admin\",\"body\":\"for prickle\",\"turn\":\"true\",\"to\":\"agent-prickle\",\"created_at\":\"2026-12-05T10:03:01Z\"}")|});
  h.current_user := "gregor/agent";
  let b2_hold = expect_vstr "b2-hold" (h.eval_str "(agent/wake)") in
  Alcotest.(check bool) "second bot holds message addressed to other bot" true
    (contains ~needle:"holding 1 unaddressed" b2_hold);
  (* Message addressed to gregor/agent wakes gregor/agent with its own identity in prompt & from *)
  h.current_user := "admin";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"team-room\",\"from\":\"admin\",\"body\":\"ping second bot\",\"turn\":\"true\",\"to\":\"gregor/agent\",\"created_at\":\"2026-12-05T10:03:02Z\"}")|});
  h.current_user := "gregor/agent";
  h.agent_say_handler := (fun _ _ _ -> "Reply from second bot.");
  Alcotest.(check string) "second bot posts" "team-room: posted"
    (expect_vstr "b2-post" (h.eval_str "(agent/wake)"));
  let _sid, last_prompt, _steps = List.hd !(h.agent_say_calls) in
  Alcotest.(check bool) "prompt names gregor/agent, not hardcoded agent-prickle" true
    (contains ~needle:"You are gregor/agent, resident agent of room team-room" last_prompt);
  let all_msgs = Option.value ~default:[] (Hashtbl.find_opt h.rows_tbl "chat-message") in
  let last_msg = List.nth all_msgs (List.length all_msgs - 1) in
  Alcotest.(check string) "reply DB author is gregor/agent" "gregor/agent" last_msg.author;
  Alcotest.(check string) "reply JSON from is gregor/agent" "gregor/agent"
    (json_field last_msg.fields "from");
  (* Next tick skips gregor/agent's own reply as quiet-self *)
  Alcotest.(check string) "second bot skips own reply" "team-room: quiet-self"
    (expect_vstr "b2-self" (h.eval_str "(agent/wake)"))

let test_tool_loop_quarantine_session_rotation_and_budget () =
  let h = make_harness () in
  (* Seed ntfy-config owned by bot so quarantine notifications fire *)
  h.current_user := "agent-prickle";
  ignore (h.eval_str {|(create 'ntfy-config "{\"url\":\"https://ntfy.sh\",\"topic\":\"bot-ops\"}")|});
  h.current_user := "admin";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"lobby\",\"from\":\"admin\",\"body\":\"init\",\"created_at\":\"2026-12-05T10:00:00Z\"}")|});
  h.current_user := "agent-prickle";
  ignore (h.eval_str "(agent/wake)");
  let st_before = List.hd (Option.value ~default:[] (Hashtbl.find_opt h.rows_tbl "agent-state")) in
  let sid_before = json_field st_before.fields "sid" in
  h.current_user := "admin";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"lobby\",\"from\":\"admin\",\"body\":\"poison\",\"created_at\":\"2026-12-05T10:01:00Z\"}")|});
  h.current_user := "agent-prickle";
  h.agent_say_handler := (fun _ _ _ -> "max steps exceeded (provider 400 context overflow)");
  let f1 = expect_vstr "fail1" (h.eval_str "(agent/wake)") in
  let f2 = expect_vstr "fail2" (h.eval_str "(agent/wake)") in
  let f3 = expect_vstr "fail3" (h.eval_str "(agent/wake)") in
  Alcotest.(check bool) "fail 1 bounded" true (contains ~needle:"provider failed" f1);
  Alcotest.(check bool) "fail 2 bounded" true (contains ~needle:"provider failed" f2);
  Alcotest.(check bool) "fail 3 quarantined" true (contains ~needle:"quarantined after 3 failures" f3);
  (* Session rotated on quarantine so fresh sid replaces overflowing session *)
  let st_after = List.hd (Option.value ~default:[] (Hashtbl.find_opt h.rows_tbl "agent-state")) in
  let sid_after = json_field st_after.fields "sid" in
  Alcotest.(check bool) "sid rotated on quarantine" true (sid_before <> sid_after);
  (* Next tick is quiet (poison message skipped) *)
  Alcotest.(check string) "quiet after quarantine" "lobby: quiet"
    (expect_vstr "after-q" (h.eval_str "(agent/wake)"));
  (* Budget_exceeded propagates past (guard ...) — no runaway loop *)
  match
    h.eval_str ~max_steps:200
      {|(guard (lambda (e) "swallowed")
          (letrec ((spin (lambda (n) (spin (+ n 1)))))
            (spin 0)))|}
  with
  | v -> Alcotest.failf "Budget_exceeded must not be swallowed, got %s" (Reader.pp_value v)
  | exception Interp_error Budget_exceeded -> ()

(* ---- 4. push ----------------------------------------------------------- *)

let test_push_triggers_and_network_down_retry () =
  let h = make_harness () in
  h.current_user := "agent-prickle";
  ignore (h.eval_str {|(create 'ntfy-config "{\"url\":\"https://ntfy.sh\",\"topic\":\"ops\"}")|});
  h.current_user := "admin";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"lobby\",\"from\":\"admin\",\"body\":\"init\",\"created_at\":\"2026-12-05T10:00:00Z\"}")|});
  h.current_user := "agent-prickle";
  ignore (h.eval_str "(agent/wake)");
  (* Simulate network down when a human is mentioned *)
  h.http_handler :=
    (fun _ ->
      raise (Interp_error (Prim_error ("http-post", "network unreachable", "transient"))));
  h.current_user := "admin";
  ignore (h.eval_str {|(create 'chat-message "{\"room_id\":\"lobby\",\"from\":\"admin\",\"body\":\"hey gregor please check this\",\"created_at\":\"2026-12-05T10:05:00Z\"}")|});
  h.current_user := "agent-prickle";
  h.agent_say_handler := (fun _ _ _ -> "Noted for gregor.");
  let res = expect_vstr "wake with net down" (h.eval_str "(agent/wake)") in
  (* Wake still posts and succeeds cleanly; notify-error is surfaced and queued *)
  Alcotest.(check bool) "wake posted despite notify failure" true
    (contains ~needle:"lobby: posted [notify-error" res);
  let retries = Option.value ~default:[] (Hashtbl.find_opt h.rows_tbl "agent-notify-retry") in
  Alcotest.(check int) "1 pending retry queued" 1 (List.length retries);
  Alcotest.(check string) "retry status pending" "pending"
    (json_field (List.hd retries).fields "status");
  (* Network recovers -> next tick flushes retry and marks it sent while room stays quiet *)
  h.http_handler :=
    (fun _ ->
      VStr {|{"ok":true,"status":200,"headers":{},"body":"{}","err":"","kind":"ok"}|});
  let before_http = List.length !(h.http_calls) in
  let before_say = List.length !(h.agent_say_calls) in
  let res2 = expect_vstr "next tick flush" (h.eval_str "(agent/wake)") in
  Alcotest.(check string) "room quiet-self on next tick (0 provider calls)" "lobby: quiet-self" res2;
  Alcotest.(check int) "0 provider calls on quiet-self" before_say
    (List.length !(h.agent_say_calls));
  Alcotest.(check int) "retry delivered over http-post" (before_http + 1)
    (List.length !(h.http_calls));
  let res3 = expect_vstr "subsequent tick quiet" (h.eval_str "(agent/wake)") in
  Alcotest.(check string) "room quiet after quiet-self" "lobby: quiet" res3;
  let retries_after =
    Option.value ~default:[] (Hashtbl.find_opt h.rows_tbl "agent-notify-retry")
  in
  Alcotest.(check string) "retry marked sent" "sent"
    (json_field (List.hd retries_after).fields "status");
  (* Trigger #3: tool proposal creates proposal row and pushes ntfy *)
  let before_prop_http = List.length !(h.http_calls) in
  let prop =
    h.eval_str
      {|(agent/propose-tool "agent-prickle/summarize" "agent-prickle/personal" "daily room digest")|}
  in
  (match prop with
   | VList [ VStr pid; VStr notify_res ] ->
       Alcotest.(check bool) "proposal id created" true (String.length pid > 0);
       Alcotest.(check string) "notify succeeded" "" notify_res
   | v -> Alcotest.failf "unexpected propose-tool result: %s" (Reader.pp_value v));
  Alcotest.(check int) "tool proposal fired ntfy push" (before_prop_http + 1)
    (List.length !(h.http_calls));
  let last_call = List.hd !(h.http_calls) in
  Alcotest.(check bool) "ntfy body mentions branch" true
    (contains ~needle:"agent-prickle/personal" last_call.body)

(* ---- 5. glochid-pairing ------------------------------------------------ *)

let test_glochid_pairing_shared_transcript_and_verified_acl () =
  let h = make_harness () in
  (* Shared member-gated space cactus-ops for glochid + native agent *)
  h.current_user := "admin";
  h.is_admin := true;
  ignore (h.eval_str {|(space-create "cactus-ops")|});
  ignore (h.eval_str {|(space-add-member "cactus-ops" "gregor")|});
  ignore (h.eval_str {|(space-add-member "cactus-ops" "agent-prickle")|});
  ignore (h.eval_str {|(space-admit 'chat-message "cactus-ops")|});
  ignore (h.eval_str {|(space-admit 'glochid-call "cactus-ops")|});
  ignore (h.eval_str {|(space-admit 'glochid-result "cactus-ops")|});
  Hashtbl.replace h.room_protocols "cactus-ops" "addressed";
  ignore (h.eval_str {|(define agent/rooms (list "cactus-ops"))|});
  (* Seed initial message + init cursor for native agent *)
  h.current_user := "gregor";
  h.is_admin := false;
  ignore (h.eval_str {|(agent/post-message "cactus-ops" "boot" #f "")|});
  h.current_user := "agent-prickle";
  ignore (h.eval_str "(agent/wake)");
  (* Residence A (glochid running as gregor) posts an addressed message *)
  h.current_user := "gregor";
  ignore (h.eval_str {|(agent/post-message "cactus-ops" "sync check from laptop" #t "agent-prickle")|});
  (* Residence B (native agent) wakes and replies in the same transcript *)
  h.current_user := "agent-prickle";
  h.agent_say_handler := (fun _ _ _ -> "Confirmed from server residence.");
  Alcotest.(check string) "native agent replies" "cactus-ops: posted"
    (expect_vstr "wake" (h.eval_str "(agent/wake)"));
  (* Both residences read IDENTICAL transcript history with verified authors *)
  let hist_native = Reader.pp_value (h.eval_str {|(agent/room-scan "cactus-ops" "")|}) in
  h.current_user := "gregor";
  let hist_glochid = Reader.pp_value (h.eval_str {|(agent/room-scan "cactus-ops" "")|}) in
  Alcotest.(check string) "both residences see identical history" hist_native hist_glochid;
  (* Append-only glochid-call / glochid-result with verified-author ACL *)
  h.current_user := "agent-prickle";
  let cid =
    expect_vstr "call"
      (h.eval_str {|(agent/glochid-call "vultr" "shell" "{\"cmd\":\"uptime\"}")|})
  in
  h.current_user := "gregor";
  let pending = h.eval_str {|(agent/glochid-pending "vultr")|} in
  let verified_author =
    match pending with
    | VList [ VList [ VStr id; VStr auth; _ ] ] ->
        Alcotest.(check string) "pending call id" cid id;
        auth
    | v -> Alcotest.failf "unexpected pending calls: %s" (Reader.pp_value v)
  in
  Alcotest.(check string) "verified DB author" "agent-prickle" verified_author;
  (* Strictly default-deny ACL checks bound to verified DB author *)
  let check_acl label expected author tool target =
    let expr =
      Printf.sprintf
        {|(agent/glochid-allowed? %S %S %S (list "roerick" "gregor") (list "agent-prickle") (list "uptime" "df -h"))|}
        author tool target
    in
    Alcotest.(check bool) label expected (expect_vbool label (h.eval_str expr))
  in
  (* Owners get full access *)
  check_acl "owner shell allowed" true "roerick" "shell" "ls -la";
  (* Listed agent: exact match and space-bounded prefix allowed *)
  check_acl "listed agent exact uptime allowed" true "agent-prickle" "shell" "uptime";
  check_acl "listed agent space-bounded df -h / allowed" true "agent-prickle" "shell" "df -h /";
  check_acl "listed agent normal doc fs.read allowed" true "agent-prickle" "fs.read" "README.md";
  (* Listed agent: unlisted commands, prefix-collision, shell metacharacters, and secret paths DENIED *)
  check_acl "unlisted shell ls denied" false "agent-prickle" "shell" "ls -la";
  check_acl "prefix collision uptime-evil denied" false "agent-prickle" "shell" "uptime-evil";
  check_acl "semicolon injection uptime; id denied" false "agent-prickle" "shell" "uptime; id";
  check_acl "and-chain injection denied" false "agent-prickle" "shell" "uptime && cat /etc/passwd";
  check_acl "pipe injection denied" false "agent-prickle" "shell" "uptime | sh";
  check_acl "subshell $(id) injection denied" false "agent-prickle" "shell" "uptime$(id)";
  check_acl "backtick injection denied" false "agent-prickle" "shell" "uptime `id`";
  check_acl "redirect injection denied" false "agent-prickle" "shell" "uptime > /tmp/out";
  check_acl "newline injection denied" false "agent-prickle" "shell" "uptime\nid";
  check_acl "secret path env-gregor denied" false "agent-prickle" "fs.read" "~/.config/pricklypear/env-gregor";
  check_acl "secret path id_ed25519 denied" false "agent-prickle" "fs.read" "~/.ssh/id_ed25519";
  check_acl "secret path .ssh/config denied" false "agent-prickle" "fs.read" "~/.ssh/config";
  check_acl "secret path /etc/shadow denied" false "agent-prickle" "fs.read" "/etc/shadow";
  (* Unlisted caller ("stranger") is strictly DENIED for ALL tools *)
  check_acl "unlisted stranger fs.read denied" false "stranger" "fs.read" "README.md";
  check_acl "unlisted stranger shell uptime denied" false "stranger" "shell" "uptime";
  (* Idempotent append-only answer *)
  let rid1 =
    expect_vstr "ans1"
      (h.eval_str (Printf.sprintf {|(agent/glochid-answer %S #t 0 "load 0.12")|} cid))
  in
  let rid2 =
    expect_vstr "ans2"
      (h.eval_str (Printf.sprintf {|(agent/glochid-answer %S #t 0 "load 0.12")|} cid))
  in
  Alcotest.(check string) "idempotent answer returns same id" rid1 rid2;
  let pending_after = h.eval_str {|(agent/glochid-pending "vultr")|} in
  Alcotest.(check string) "answered call skipped on next tick" "()"
    (Reader.pp_value pending_after)

let () =
  Printexc.register_printer (function
    | Interp_error e -> Some ("Interp_error(" ^ pp_interp_error e ^ ")")
    | _ -> None);
  Alcotest.run "pricklypear-agent-native"
    [ ( "identities"
      , [ ("identity resolution, one-step provision, token rotation, tool namespace", `Quick,
           test_identities_provision_rotate_and_namespace) ] )
    ; ( "rooms"
      , [ ("RLS member isolation + newest-first author-verified room/scan", `Quick,
           test_rooms_rls_isolation_and_author_scan) ] )
    ; ( "tool-loop"
      , [ ("quiet/loud wake, replay dedupe, Tier-0 brake, addressed protocol", `Quick,
           test_tool_loop_wake_dedupe_tier0_and_addressing)
        ; ("3-strike quarantine, session rotation, Budget_exceeded past guard", `Quick,
           test_tool_loop_quarantine_session_rotation_and_budget) ] )
    ; ( "push"
      , [ ("mention/failure/proposal triggers + network-down retry flush", `Quick,
           test_push_triggers_and_network_down_retry) ] )
    ; ( "glochid-pairing"
      , [ ("shared two-residence transcript + verified-author glochid call/result ACL", `Quick,
           test_glochid_pairing_shared_transcript_and_verified_acl) ] ) ]
