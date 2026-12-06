(** The run primitive's runner identity boundary
    (borge/run-primitive.borg#identity).

    ONE IDENTITY PER RUNNER, never roerick's: a sidecar runner authenticates
    with its OWN revocable Bearer [credential] (minted with [issue-token],
    issued-at + ttl so rotation is a revoke + mint), and every prim it asks
    the seam for is checked against that runner's ALLOWLIST. Allowlists
    default DENY-ALL; the runner's allowlist separates the exact read/data
    kernel prims needed by [todo/*] from the high-level [todo/*] / comments
    surface allowlist, and can never name a prim on the agent-native
    deny-list (checkout, forks/merges, promote, auth/session;
    borge/agent-native.borg tool-loop) - the floor is anchored to
    [Authz.capability_of_prim] and wins even if an allowlist (or a
    hand-edited row) names the prim.

    Keys and transcripts live in mode-600 env files ([check_env_file_mode_600]),
    never in run rows, logs, or chat: [check_row] / [check_chat] refuse a
    secret-bearing field and [redact] scrubs Bearer tokens, inline keys,
    JSON token fields, and PEM blocks out of any line destined for a log.

    Pure policy + Unix stat check; no DB, no Eio, no clock of its own
    (callers pass [now]). *)

module Hygiene = Pricklypear_common.Runner_hygiene

(* --- The agent-native deny-list floor (anchored to Authz) --------------- *)

(** Exhaustive mapping from [Authz.capability] to floor denial group.
    Leaving no wildcard ensures any new capability added to [Authz] must be
    explicitly classified here. Only [Branch_read], [Data_read], and
    non-branch [Data_write] are outside the floor (controlled by the
    runner's explicit allowlist). *)
let capability_floored (cap : Authz.capability) : string option =
  match cap with
  | Authz.Reseed_main
  | Authz.Reseed_branch
  | Authz.Branch_move
  | Authz.Branch_push
  | Authz.Code_persist
  | Authz.Deftype
  | Authz.Load_library
  | Authz.Token_own
  | Authz.Token_other
  | Authz.Delegated_token_manage
  | Authz.User_admin
  | Authz.Retention_admin
  | Authz.Promote_own
  | Authz.Bench
  | Authz.Agent_session
  | Authz.Net_egress ->
      Some (Authz.string_of_capability cap)
  | Authz.Branch_read | Authz.Data_read | Authz.Data_write -> None

(** Branch/sync [Data_write] prims and special forms that do not have a
    dedicated non-[Data_write] capability in [Authz.prim_capabilities] (or
    are Lisp special forms outside the prim catalog). *)
let floor_extra_exact : string list =
  [ "define"
  ; "delegate-token"
  ; "fork-data"
  ; "merge-data"
  ; "abandon-data"
  ; "lens/fork"
  ; "sync/push"
  ; "sync/push2"
  ]

(** Whole families the floor refuses: the branch-op, session, auth,
    delegated-token, promote, and sync/push prefixes, plus the credential
    suffix families. *)
let floor_prefixes : string list =
  [ "branch/"; "session/"; "auth/"; "delegated-token"; "promote"; "sync/push" ]

let floor_suffixes : string list = [ "-token"; "-tokens"; "ssh-key"; "llm-key" ]

let starts_with ~(prefix : string) (s : string) : bool =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let ends_with ~(suffix : string) (s : string) : bool =
  let n = String.length suffix and m = String.length s in
  m >= n && String.sub s (m - n) n = suffix

let floor_extra_denies (n : string) : string option =
  if List.mem n floor_extra_exact then Some "branch/sync/code"
  else if List.exists (fun p -> starts_with ~prefix:p n) floor_prefixes then
    Some "branch/session/auth/promote/sync"
  else if List.exists (fun s -> ends_with ~suffix:s n) floor_suffixes then
    Some "auth-session (credentials)"
  else None

(** [floor_denies name] = [Some group] when the agent-native deny-list
    (anchored to [Authz.capability_of_prim]) refuses [name], [None] when
    the floor is silent (the allowlist then decides). Case- and whitespace-
    insensitive so a differently-cased or padded name cannot slip past. *)
let floor_denies (name : string) : string option =
  let n = String.lowercase_ascii (String.trim name) in
  if n = "" then None
  else
    match Authz.capability_of_prim n with
    | Some cap -> (
        match capability_floored cap with
        | Some group -> Some group
        | None -> floor_extra_denies n)
    | None -> floor_extra_denies n

(* --- The runner allowlist ----------------------------------------------- *)

(** (a) Exact read/data kernel prims needed by [todo/*] (distinct from the
    high-level [todo/*] / comments package surface below). *)
let todo_kernel_prims : string list =
  [ "get"
  ; "rows"
  ; "find-rows"
  ; "create"
  ; "update"
  ; "update-field"
  ; "whoami"
  ; "current-author"
  ; "current-actor"
  ]

(** (b1) High-level [todo/*] / comments read surface. *)
let todo_read : string list =
  [ "todo/item/get"
  ; "todo/item/all"
  ; "todo/item/active"
  ; "todo/item/queue"
  ; "todo/flow-brief"
  ; "todo/comment/list"
  ; "todo/event/list"
  ]

(** (b2) High-level [todo/*] / comments write surface. *)
let todo_write : string list =
  [ "todo/item/add"
  ; "todo/item/claim"
  ; "todo/item/heartbeat"
  ; "todo/item/assign"
  ; "todo/comment/add"
  ; "todo/event/record"
  ]

(** (b) Combined high-level [todo/*] / comments surface allowlist. *)
let todo_surface_prims : string list = todo_read @ todo_write

(** DENY-ALL default: exactly the kernel read/data + [todo/*] surface prims
    a runner step needs, nothing else. Every other registered prim (such as
    [delete], [tree/put], [submit-job], [http-post], [load-string]) is
    denied because it is not named here. *)
let default_allowlist : string list = todo_kernel_prims @ todo_surface_prims

(** Validate a candidate allowlist: empty is a configuration error (a runner
    with no prims is a bug, not a lockdown), blank names are refused, and
    any deny-list-floor name is REFUSED before the allowlist is ever
    consulted - the floor is a floor, not a policy a row can override.
    Trims names and collapses duplicates while preserving order. *)
let make_allowlist (names : string list) : (string list, string) result =
  let rec go seen = function
    | [] -> Ok (List.rev seen)
    | raw :: rest ->
        let name = String.trim raw in
        if name = "" then
          Error "runner allowlist entry must be a non-empty prim name"
        else (
          match floor_denies name with
          | Some group ->
              Error
                (Printf.sprintf
                   "%s: refused in a runner allowlist (agent-native deny-list \
                    floor: %s)"
                   name group)
          | None ->
              if List.mem name seen then go seen rest
              else go (name :: seen) rest)
  in
  match names with
  | [] ->
      Error
        "runner allowlist is empty (allowlists default DENY-ALL; name the \
         todo read/write and comment prims the run needs)"
  | _ -> go [] names

(* --- Revocable per-runner credential ------------------------------------ *)

type credential =
  { runner : string  (** the runner's OWN normalized identity, never roerick's *)
  ; instance_id : string  (** which sidecar process *)
  ; token_id : string  (** revocable credential id (not the raw Bearer) *)
  ; allowlist : string list
  ; issued_at : float
  ; expires_at : float
  ; revoked_at : float option
  }

(** The operator identity a runner credential may never carry: attribution
    follows acted_by, and a run's actor is the runner, not roerick. *)
let operator_identity = Hygiene.operator_identity

let normalize_runner = Hygiene.normalize_runner
let validate_runner_identity = Hygiene.validate_runner_identity

let default_ttl_s = 3600.

let mint ?(issued_at = 0.) ?(ttl_s = default_ttl_s)
    ?(allowlist = default_allowlist) ~(runner : string) ~(instance_id : string)
    ~(token_id : string) () : (credential, string) result =
  match validate_runner_identity runner with
  | Error e -> Error e
  | Ok norm_runner ->
      let instance_id = String.trim instance_id in
      let token_id = String.trim token_id in
      if instance_id = "" then Error "runner instance_id is required"
      else if token_id = "" then Error "credential token_id is required"
      else if not (Float.is_finite issued_at) then
        Error "credential issued_at must be finite"
      else if (not (Float.is_finite ttl_s)) || ttl_s <= 0. then
        Error "credential ttl_s must be finite and positive"
      else (
        match make_allowlist allowlist with
        | Error e -> Error e
        | Ok allowlist ->
            Ok
              { runner = norm_runner
              ; instance_id
              ; token_id
              ; allowlist
              ; issued_at
              ; expires_at = issued_at +. ttl_s
              ; revoked_at = None
              })

(** Revoke (reap, rotation, or a human at the operator console). A revoked
    credential denies on its NEXT call, never retroactively mid-call. *)
let revoke (c : credential) ~(at : float) : credential =
  { c with revoked_at = Some at }

(** The one seam decision: deny unless this live credential's allowlist names
    the prim AND the agent-native deny-list floor is silent about it. *)
let authorize (c : credential) ~(now : float) ~(prim : string) :
    (unit, string) result =
  match c.revoked_at with
  | Some _ -> Error (Printf.sprintf "%s: credential revoked" c.token_id)
  | None ->
      if (not (Float.is_finite now)) || now >= c.expires_at then
        Error (Printf.sprintf "%s: credential expired" c.token_id)
      else
        let prim = String.trim prim in
        if prim = "" then Error "prim name is required"
        else (
          match floor_denies prim with
          | Some group ->
              Error
                (Printf.sprintf
                   "%s: denied by the agent-native deny-list floor (%s)" prim
                   group)
          | None ->
              if List.mem prim c.allowlist then Ok ()
              else
                Error
                  (Printf.sprintf
                     "%s: denied (not in runner %s's allowlist; allowlists \
                      default DENY-ALL)"
                     prim c.runner))

(** Is this credential live at [now]? Used by the supervisor before it
    dispatches a step, so an expired/revoked runner never spawns. *)
let usable (c : credential) ~(now : float) : bool =
  c.revoked_at = None && Float.is_finite now && now < c.expires_at

(* --- Runtime session gate wiring ---------------------------------------- *)

(** Bind a runner credential's prim gate onto a [Session_types.t] so
    [/api/prim] and [Session.eval_under_rim] enforce the allowlist and
    agent-native deny-list floor on every prim call. *)
let attach_to_session ?(now = Unix.gettimeofday) (t : Session_types.t)
    (c : credential) : unit =
  t.Session_types.runner_gate <-
    Some (fun prim -> authorize c ~now:(now ()) ~prim)

let clear_session_gate (t : Session_types.t) : unit =
  t.Session_types.runner_gate <- None

let authorize_session (t : Session_types.t) ~(prim : string) :
    (unit, string) result =
  match t.Session_types.runner_gate with
  | None -> Ok ()
  | Some gate -> gate prim

(* --- Mode-600 env file validation --------------------------------------- *)

(** Validate that an env/secrets file exists, is a regular file (never a
    symlink via [Unix.lstat]), and has no group or world permission bits
    ([st_perm land 0o077 = 0] via [Unix.stat]). *)
let check_env_file_mode_600 (path : string) : (unit, string) result =
  let path = String.trim path in
  if path = "" then Error "env file path is required"
  else
    try
      let lst = Unix.lstat path in
      let st = Unix.stat path in
      Hygiene.validate_env_file_stat
        ~lstat_is_symlink:(lst.Unix.st_kind = Unix.S_LNK)
        ~lstat_is_reg:(lst.Unix.st_kind = Unix.S_REG)
        ~stat_is_reg:(st.Unix.st_kind = Unix.S_REG)
        ~stat_perm:st.Unix.st_perm path
    with Unix.Unix_error (err, _, _) ->
      Error (Printf.sprintf "%s: %s" path (Unix.error_message err))

(* --- Secret hygiene: rows, logs, chat ---------------------------------- *)

let forbidden_segments = Hygiene.forbidden_segments
let segments = Hygiene.segments
let forbidden_field = Hygiene.forbidden_field
let value_leaks_secret = Hygiene.value_leaks_secret
let max_field_chars = Hygiene.max_field_chars
let check_row = Hygiene.check_row
let check_chat = Hygiene.check_chat
let redact = Hygiene.redact

(** The runner's log line: identity + instance + the redacted message. The
    raw Bearer never appears; [redact] also catches one a caller pasted in. *)
let log_line (c : credential) ~(message : string) : string =
  Printf.sprintf "run[%s] runner=%s instance=%s %s" c.token_id c.runner
    c.instance_id (redact message)
