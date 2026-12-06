(** One permission model for the OCaml layer (borge/authz-matrix.borg).

    Migration complete (Steps 1–6):
    - Single identity-class computation ([identity_class_of_session]) reading
      the per-request snapshot ([Request_context.get]) with strict fail-closed
      precedence: blank/anonymous first, then [t.delegated] BEFORE admin
      (a delegated session never inherits Admin), then DB-verified admin
      ([Prims_db_common.is_verified_admin]) whenever a DB connection is live
      or [~verify_db_admin:true] is passed.
    - Declarative capability table ([decision]) covering all gate families
      (reseed, branch ops, code persist, deftype, load-library, tokens &
      SSH keys, delegated-token minting, user/retention admin, data writes/
      reads, promote, bench, agent sessions, network egress).
    - Unified owner rule ([authorize_owner]) subsuming both
      [branch_owner_authorized] (with agent tenant-strip and no delegated
      admin bypass) and the reseed namespace rule ([owner_namespace_ok]).
    - Runtime enforcement wired across [session_control_prims.ml],
      [session.ml], [prims_data.ml], [prims_auth.ml], [prims_code.ml],
      [prims_agent.ml], and [prims_llm.ml].
    - §5 boot assertion ([assert_all_privileged_prims_mapped]), called from
      [Session.make] alongside [Effect.classification_errors]: every
      registered prim touching a privileged effect surface (WriteDb, Branch,
      Publish, Ai, Net) must appear in [prim_capabilities] or fail boot.

    Factory identities (10-23 roerick design, runner = glochid): session
    usernames ending "-build" / "-review" are per-project factory
    identities (pp-build / pp-review for pricklypear). Their rows grant
    READ ONLY - no push, no promote, no write verb at all - so the kernel
    denies a factory card that asks for a promote before any PP code
    runs, and pp-review cannot self-approve. *)

type identity_class =
  | Anonymous
  | Self_human
  | Self_agent
  | Factory_build  (** per-project factory identity "<project>-build" *)
  | Factory_review  (** per-project factory identity "<project>-review" *)
  | Delegated
  | Tenant
  | Admin

let string_of_identity_class = function
  | Anonymous -> "anonymous"
  | Self_human -> "self-human"
  | Self_agent -> "self-agent"
  | Factory_build -> "factory-build"
  | Factory_review -> "factory-review"
  | Delegated -> "delegated"
  | Tenant -> "tenant"
  | Admin -> "admin"

(** Every class, in the canonical matrix column order (section 2). The
    full matrix suite (test/authz_matrix_test.ml) walks these against
    every capability, so a row cannot gain or lose a class unnoticed. *)
let all_identity_classes : identity_class list =
  [ Anonymous; Self_human; Self_agent; Factory_build; Factory_review;
    Delegated; Tenant; Admin ]

let ends_with ~(suffix : string) (s : string) : bool =
  let n = String.length s and m = String.length suffix in
  n >= m && String.sub s (n - m) m = suffix

let active_request_context () : Request_context.t option =
  try Request_context.get ()
  with Stdlib.Effect.Unhandled _ -> None

(** Per-request username snapshot (avoids the cotenant race where the
    live [t.manifest] is mid-swap). Falls back to [t.manifest.username]
    outside HTTP or outside an Eio scheduler. *)
let effective_username (t : Session_types.t) : string =
  match active_request_context () with
  | Some c -> (Request_context.manifest c).username
  | None -> t.manifest.username

(** Unified DB-backed admin verification (spec §4.1). Delegates to
    [Prims_db_common.is_verified_admin], which rejects delegated sessions,
    blank/anonymous usernames, and any caller whose live [users.is_admin]
    row in PG is not true. *)
let is_verified_admin (t : Session_types.t) : bool =
  Prims_db_common.is_verified_admin ~t ()

(** Admin verification with the documented no-DB ["admin"] bootstrap valve
    (only active when no PG connection is attached and the session is not
    delegated). On live DB boots, PG is always authoritative. *)
let is_admin_or_bootstrap (t : Session_types.t) : bool =
  if t.delegated then false
  else if is_verified_admin t then true
  else
    Store_db.current_conn t.store = None
    && String.trim (effective_username t) = "admin"

(** The ONE identity-class computation. Every gate site calls this instead
    of re-deriving its own idea of "who am I" (spec §1/§5).

    Precedence (fail-closed):
    1. Blank/whitespace or ["anonymous"] username -> [Anonymous] (never
       elevates to [Self_human], [Delegated], or [Admin]).
    2. [t.delegated] -> [Delegated] BEFORE admin (a delegated session
       carrying an admin owner's username NEVER gets [Admin]).
    3. Admin: whenever a DB connection is live OR [~verify_db_admin:true],
       re-verified via [is_verified_admin] (never trusts stale [t.is_admin]
       alone). On no-DB pure matrix calls ([~verify_db_admin:false]),
       honors the session/request admin flag.
    4. Factory suffix (["-build"] / ["-review"]) -> [Factory_build] /
       [Factory_review].
    5. [PP_PROFILE] set -> [Tenant].
    6. Agent ([~user_type:(Some "agent")] from PG or [".../agent"] suffix)
       -> [Self_agent]; else [Self_human]. *)
let identity_class_of_session
    ?(verify_db_admin = false)
    ?(user_type : string option)
    (t : Session_types.t) : identity_class =
  let u = String.trim (effective_username t) in
  if u = "" || u = "anonymous" then Anonymous
  else if t.delegated then Delegated
  else
    let is_admin =
      if verify_db_admin || Store_db.current_conn t.store <> None then
        is_verified_admin t
      else
        match active_request_context () with
        | Some c -> Request_context.is_admin c && t.is_admin
        | None -> t.is_admin
    in
    if is_admin then Admin
    else if ends_with ~suffix:"-build" u then Factory_build
    else if ends_with ~suffix:"-review" u then Factory_review
    else
      match Profile.name () with
      | Some _ -> Tenant
      | None ->
          let is_agent =
            match user_type with
            | Some "agent" -> true
            | Some _ -> false
            | None -> ends_with ~suffix:"/agent" u
          in
          if is_agent then Self_agent else Self_human

(** A capability is a gated surface from the matrix (spec §3/§4).
    A variant, not a string, so rule rows stay compiler-checked. *)
type capability =
  | Reseed_main
  | Reseed_branch
  | Branch_move  (** checkout / fork / merge *)
  | Branch_push  (** promote family: pull/push/pick/ingest/cp-restore/unbind *)
  | Branch_read
  | Code_persist  (** define / route / package / AI install persistence *)
  | Deftype
  | Load_library
  | Token_own  (** issue/list/revoke/rotate own credentials & SSH/LLM keys *)
  | Token_other  (** third-party credential admin *)
  | Delegated_token_manage  (** mint-delegated-token (admin or agent only) *)
  | User_admin
  | Retention_admin
  | Data_write
  | Data_read
  | Promote_own
  | Bench  (** bench / unbounded eval harness (spec §4.7) *)
  | Agent_session  (** durable AI agent sessions & chat (spec §3.6/§4.10) *)
  | Net_egress  (** outbound HTTP / raw TCP egress *)

let string_of_capability = function
  | Reseed_main -> "reseed-main"
  | Reseed_branch -> "reseed-branch"
  | Branch_move -> "branch-move"
  | Branch_push -> "branch-push"
  | Branch_read -> "branch-read"
  | Code_persist -> "code-persist"
  | Deftype -> "deftype"
  | Load_library -> "load-library"
  | Token_own -> "token-own"
  | Token_other -> "token-other"
  | Delegated_token_manage -> "delegated-token-manage"
  | User_admin -> "user-admin"
  | Retention_admin -> "retention-admin"
  | Data_write -> "data-write"
  | Data_read -> "data-read"
  | Promote_own -> "promote-own"
  | Bench -> "bench"
  | Agent_session -> "agent-session"
  | Net_egress -> "net-egress"

(** Every capability, the matrix rows (section 3 gate families). The
    suite asserts each one has exactly one expected row. *)
let all_capabilities : capability list =
  [ Reseed_main; Reseed_branch; Branch_move; Branch_push; Branch_read;
    Code_persist; Deftype; Load_library; Token_own; Token_other;
    Delegated_token_manage; User_admin; Retention_admin; Data_write;
    Data_read; Promote_own; Bench; Agent_session; Net_egress ]

type decision =
  | Allow
  | Deny of string  (** centralized denial string *)
  | Owner_scope of (string -> string -> string)
    (** the owner-namespace rule (909f295); the function takes the
        ASKED-FOR owner first, then the session's own username, and
        returns the denial string *)

(** The matrix as data (spec §3 & §4). *)
let decision (c : capability) (k : identity_class) : decision =
  match (c, k) with
  | Reseed_main, Admin -> Allow
  | Reseed_main, (Delegated | Tenant) ->
      Deny "reseed-package: denied for delegated sessions and tenants"
  | Reseed_main, _ -> Deny "reseed-package: requires admin"
  | Reseed_branch, (Admin | Self_human | Self_agent) -> Allow
  | Reseed_branch, (Delegated | Tenant) ->
      Owner_scope (fun ref own ->
          Printf.sprintf
            "reseed-package: '%s' is outside your namespace (you may only reseed branches of '%s')"
            ref own)
  | Reseed_branch, Anonymous ->
      Deny "reseed-package: requires authentication"
  | Reseed_branch, (Factory_build | Factory_review) ->
      Deny "factory identities cannot reseed"
  | Branch_move, (Admin | Self_human | Self_agent | Tenant | Delegated) ->
      Allow
      (* agent_branch_lock (soft denial) + per-branch owner rules stay
         at the call sites; the table carries only the class gate *)
  | Branch_move, (Factory_build | Factory_review) ->
      Deny "factory identities cannot move branches"
  | Branch_move, Anonymous -> Deny "denied for anonymous"
  | Branch_push, (Admin | Self_human | Self_agent | Tenant | Delegated) ->
      Allow  (* owner/promote rules stay at the call sites *)
  | Branch_push, (Factory_build | Factory_review) ->
      Deny "factory identities cannot push or promote"
  | Branch_push, Anonymous -> Deny "denied for anonymous"
  | Branch_read, (Admin | Self_human | Self_agent | Tenant | Delegated
                 | Factory_build | Factory_review) ->
      Allow  (* branch_readable owner rules stay at the call sites *)
  | Branch_read, Anonymous -> Deny "denied for anonymous"
  | Code_persist, (Admin | Self_human | Self_agent) -> Allow
  | Code_persist, Delegated -> Deny "delegation is for data, never for code"
  | Code_persist, Tenant -> Deny "denied for tenants (code persistence)"
  | Code_persist, Anonymous -> Deny "denied for anonymous"
  | Code_persist, (Factory_build | Factory_review) ->
      Deny "factory identities cannot persist code"
  | Deftype, (Admin | Self_human | Self_agent) -> Allow
  | Deftype, (Delegated | Tenant) ->
      Deny "deftype: denied for delegated sessions and tenants"
  | Deftype, Anonymous -> Deny "deftype: denied for anonymous"
  | Deftype, (Factory_build | Factory_review) ->
      Deny "factory identities cannot deftype"
  | Load_library, _ ->
      Allow  (* the seeded-only rule for delegated stays at the call site *)
  | Token_own, (Admin | Self_human | Self_agent | Tenant) -> Allow
  | Token_own, Delegated ->
      Deny "denied: delegation is for data, never for credentials"
  | Token_own, Anonymous -> Deny "denied for anonymous"
  | Token_own, (Factory_build | Factory_review) ->
      Deny "factory identities cannot manage tokens"
  | Token_other, Admin -> Allow
  | Token_other, Delegated ->
      Deny "denied: delegation is for data, never for credentials"
  | Token_other, _ -> Deny "admin only"
  | Delegated_token_manage, (Admin | Self_agent) -> Allow
  | Delegated_token_manage, Delegated ->
      Deny "denied: delegation is for data, never for credentials"
  | Delegated_token_manage, Anonymous -> Deny "requires authentication"
  | Delegated_token_manage, (Factory_build | Factory_review) ->
      Deny "factory identities cannot manage delegated tokens"
  | Delegated_token_manage, (Self_human | Tenant) ->
      Deny "denied: token minting requires an admin or agent identity"
  | User_admin, Admin -> Allow
  | User_admin, Delegated -> Deny "denied for delegated sessions"
  | User_admin, _ -> Deny "admin only"
  | Retention_admin, Admin -> Allow
  | Retention_admin, Delegated -> Deny "denied for delegated sessions"
  | Retention_admin, _ -> Deny "admin only"
  | Data_write, (Admin | Self_human | Self_agent | Tenant | Delegated) ->
      Allow  (* RLS + space guards stay at the call sites *)
  | Data_write, Anonymous -> Deny "denied for anonymous"
  | Data_write, (Factory_build | Factory_review) ->
      Deny "factory identities cannot write data"
  | Data_read, _ -> Allow  (* RLS + vis floors stay at the call sites *)
  | Promote_own, (Admin | Self_agent) -> Allow
  | Promote_own, (Factory_build | Factory_review) ->
      Deny "factory identities cannot promote"
  | Promote_own, _ -> Deny "promote requires an agent user"
  | Bench, (Admin | Self_human | Self_agent) -> Allow
  | Bench, Anonymous -> Deny "bench: denied for anonymous"
  | Bench, Delegated -> Deny "bench: denied for delegated sessions"
  | Bench, Tenant -> Deny "bench: denied for tenants"
  | Bench, (Factory_build | Factory_review) ->
      Deny "factory identities cannot run bench"
  | Agent_session, (Admin | Self_human | Self_agent) -> Allow
  | Agent_session, Anonymous -> Deny "agent: denied for anonymous"
  | Agent_session, Delegated -> Deny "agent: denied for delegated sessions"
  | Agent_session, Tenant -> Deny "agent: denied for tenants"
  | Agent_session, (Factory_build | Factory_review) ->
      Deny "factory identities cannot invoke agent sessions"
  | Net_egress, (Admin | Self_agent) -> Allow
  | Net_egress, Anonymous -> Deny "denied for anonymous"
  | Net_egress, Delegated -> Deny "denied for delegated sessions"
  | Net_egress, Tenant -> Deny "denied for tenants"
  | Net_egress, (Factory_build | Factory_review) ->
      Deny "factory identities cannot perform network egress"
  | Net_egress, Self_human -> Deny "denied (admin/agent only)"

(** Unified owner-authorization rule (spec §4.2 — subsumes
    [branch_owner_authorized] and the reseed namespace rule).

    - [~allow_admin:true] (default): a non-delegated, DB-verified admin
      (or the no-DB ["admin"] bootstrap valve) may target any owner.
      Delegated sessions NEVER get admin bypass even when acting for an
      admin owner.
    - [~allow_agent_tenant:true] (default): an agent ["<parent>/agent"]
      may target its parent tenant ["<parent>"] as well as its own
      ["<parent>/agent"].
    - Blank or ["anonymous"] callers fail closed ([false]). *)
let authorize_owner
    ?(allow_admin = true)
    ?(allow_agent_tenant = true)
    (t : Session_types.t) (owner : string) : bool =
  let u = String.trim (effective_username t) in
  let owner = String.trim owner in
  if u = "" || u = "anonymous" || owner = "" then false
  else if allow_admin && is_admin_or_bootstrap t then true
  else
    let tenant =
      if allow_agent_tenant && ends_with ~suffix:"/agent" u then
        let n = String.length u and m = String.length "/agent" in
        if n > m then String.sub u 0 (n - m) else u
      else u
    in
    owner = u || owner = tenant

(** Bare namespace predicate for call sites that require an exact
    namespace match with no admin or agent-tenant expansion
    (reseed_package's 909f295 gate). *)
let owner_namespace_ok (t : Session_types.t) (owner : string) : bool =
  authorize_owner ~allow_admin:false ~allow_agent_tenant:false t owner

(** Lethal-trifecta posture (security.borg#laws/mid-level/lethal-trifecta):
    an agent/delegated loop becomes dangerous when one context holds all
    three of (1) private data access, (2) untrusted content ingestion, and
    (3) an effect/egress channel. *)
type trifecta_legs = {
  private_data : bool;
  untrusted_ingest : bool;
  effect_egress : bool;
  lethal : bool;
  reason : string option;
}

let is_egress_capability = function
  | Net_egress -> true
  | _ -> false

let trifecta_legs_of_session
    ?(verify_db_admin = false)
    ?(user_type : string option)
    ?(untrusted_ingest : bool option)
    ?(capability : capability option)
    (t : Session_types.t) : trifecta_legs =
  let k = identity_class_of_session ~verify_db_admin ?user_type t in
  let private_data = k <> Anonymous && decision Data_read k = Allow in
  let ingest =
    t.untrusted_ingest
    || Option.value untrusted_ingest ~default:false
    || ((Pricklypear_lisp.Budget.taint_enforced ()
         || k = Self_agent || k = Delegated)
        && Pricklypear_lisp.Budget.is_tainted ())
  in
  let effect_egress =
    match capability with
    | Some c -> is_egress_capability c
    | None -> decision Net_egress k = Allow
  in
  let lethal = private_data && ingest && effect_egress in
  let reason =
    if lethal then
      Some
        (Printf.sprintf
           "lethal-trifecta: %s session ingesting untrusted content cannot hold ambient egress (%s)"
           (string_of_identity_class k)
           (match capability with
            | Some c -> string_of_capability c
            | None -> "net-egress"))
    else None
  in
  { private_data; untrusted_ingest = ingest; effect_egress; lethal; reason }

(** Structural guard breaking the lethal trifecta at the capability gate:
    a session ingesting untrusted content cannot simultaneously hold
    [Net_egress]. *)
let check_trifecta
    ?(verify_db_admin = false)
    ?(user_type : string option)
    ?(untrusted_ingest : bool option)
    (t : Session_types.t)
    ~(capability : capability) () : (unit, string) result =
  let legs =
    trifecta_legs_of_session ~verify_db_admin ?user_type ?untrusted_ingest
      ~capability t
  in
  if legs.lethal then
    Error (Option.value legs.reason ~default:"lethal-trifecta denied")
  else Ok ()

(** The ONE entry point call sites route through. [owner] is the resource
    namespace owner for [Owner_scope] rows (the branch owner prefix). *)
let authorize
    ?(verify_db_admin = false)
    ?(user_type : string option)
    (t : Session_types.t)
    ~(capability : capability)
    ?(owner : string option) () : (unit, string) result =
  let k = identity_class_of_session ~verify_db_admin ?user_type t in
  let u = String.trim (effective_username t) in
  match decision capability k with
  | Allow ->
      check_trifecta ~verify_db_admin ?user_type t ~capability ()
  | Deny msg -> Error msg
  | Owner_scope f -> (
      match owner with
      | Some o when owner_namespace_ok t o -> Ok ()
      | Some o -> Error (f o u)
      | None -> Error (f "?" u))

(* ---- §5 Boot assertion: every privileged prim mapped to a capability --- *)

(** Declarative prim -> capability map. Every registered prim whose
    [Pricklypear_lisp.Effect] classification touches a privileged surface
    ([WriteDb], [Branch], [Publish], [Ai], or [Net]) MUST appear here
    exactly once; [Session.make] calls [assert_all_privileged_prims_mapped]
    at boot so an unregistered privileged prim fails boot instead of
    quietly staying open. Gated read-side prims are mapped here too. *)
let prim_capabilities : (string * capability) list =
  [ (* Reseed & package loading *)
    ("reseed-package", Reseed_branch);
    ("load-library", Load_library);
    (* Branch movement (checkout / fork / merge) *)
    ("fork", Branch_move);
    ("merge", Branch_move);
    ("checkout", Branch_move);
    ("branch/delete", Branch_move);
    ("branch/rename", Branch_move);
    ("branch/land", Reseed_main);
    (* Branch push / sync / checkpoints *)
    ("branch/pull", Branch_push);
    ("branch/push", Branch_push);
    ("branch/cp", Branch_push);
    ("branch/cp-restore", Branch_push);
    ("branch/pick", Branch_push);
    ("branch/ingest", Branch_push);
    ("unbind", Branch_push);
    ("prune-synced", Branch_push);
    (* Branch read surfaces *)
    ("branch/status", Branch_read);
    ("branch/tree", Branch_read);
    ("branch/cp-list", Branch_read);
    ("branch/cp-diff", Branch_read);
    ("branch/log", Branch_read);
    ("branch/defs", Branch_read);
    ("code-history", Branch_read);
    ("code-diff", Branch_read);
    ("diff", Branch_read);
    ("function-source", Branch_read);
    ("function-ast", Branch_read);
    ("find-code", Branch_read);
    (* Code / route / package / AI-install persistence *)
    ("route", Code_persist);
    ("public-route", Code_persist);
    ("load-string", Code_persist);
    ("eval-string", Code_persist);
    ("code-restore", Code_persist);
    ("stub-function", Code_persist);
    ("package-enable", Code_persist);
    ("package-disable", Code_persist);
    ("propose-function", Code_persist);
    ("install-function", Code_persist);
    ("llm-inner", Code_persist);
    ("llm-outer", Code_persist);
    ("llm-rewrite", Code_persist);
    ("llm-seed", Code_persist);
    (* Schema authority *)
    ("deftype", Deftype);
    (* Bench / route execution harnesses *)
    ("bench", Bench);
    ("route/dispatch", Bench);
    ("verify-route", Bench);
    (* Restricted read-only eval & type metadata *)
    ("example-eval", Data_read);
    ("type-fields", Data_read);
    (* Credentials, tokens, SSH keys, LLM keys, promote toggle *)
    ("issue-token", Token_own);
    ("list-tokens", Token_own);
    ("revoke-token", Token_own);
    ("rotate-token", Token_own);
    ("list-delegated-tokens", Token_own);
    ("revoke-delegated-token", Token_own);
    ("add-ssh-key", Token_own);
    ("list-ssh-keys", Token_own);
    ("revoke-ssh-key", Token_own);
    ("verify-ssh-key", Token_own);
    ("set-allow-agent-promote", Token_own);
    ("set-llm-key", Token_own);
    ("clear-llm-key", Token_own);
    ("llm-key-status", Token_own);
    (* Delegated token minting *)
    ("mint-delegated-token", Delegated_token_manage);
    (* Promote *)
    ("promote", Promote_own);
    (* Admin surfaces (users, main promotion, schema migration, ops) *)
    ("create-user", User_admin);
    ("delete-user", User_admin);
    ("create-agent", User_admin);
    ("set-user-type", User_admin);
    ("set-password", User_admin);
    ("promote-to-main", User_admin);
    ("migrate-type", User_admin);
    ("declare-public-type", User_admin);
    ("undeclare-public-type", User_admin);
    ("ops/knock", User_admin);
    ("ops/hold", User_admin);
    (* Retention admin *)
    ("retention-policy-set", Retention_admin);
    ("retention-delete-policy", Retention_admin);
    ("retention-policies", Retention_admin);
    ("retention-run", Retention_admin);
    (* Data writes, tree mutations, spaces, media, jobs, sync *)
    ("create", Data_write);
    ("update", Data_write);
    ("update-field", Data_write);
    ("delete", Data_write);
    ("undo", Data_write);
    ("tree/upsert", Data_write);
    ("tree/put", Data_write);
    ("tree/put-if", Data_write);
    ("tree/delete", Data_write);
    ("tree/move", Data_write);
    ("tree/move-before", Data_write);
    ("tree/move-after", Data_write);
    ("tree/reorder", Data_write);
    ("tree/insert-child", Data_write);
    ("link", Data_write);
    ("unlink", Data_write);
    ("space-create", Data_write);
    ("space-add-member", Data_write);
    ("space-admit", Data_write);
    ("space-remove-member", Data_write);
    ("media-put", Data_write);
    ("media-put-raw", Data_write);
    ("media-delete", Data_write);
    ("fork-data", Data_write);
    ("merge-data", Data_write);
    ("abandon-data", Data_write);
    ("lens/fork", Data_write);
    ("sync/push", Data_write);
    ("sync/push2", Data_write);
    ("agent-profile", Data_write);
    ("with-public-write", Data_write);
    ("submit-job", Data_write);
    ("submit-job-at", Data_write);
    ("cancel-job", Data_write);
    ("claim-job", Data_write);
    ("job-release", Data_write);
    ("job-heartbeat", Data_write);
    ("job-finish", Data_write);
    ("schedule", Data_write);
    ("unschedule", Data_write);
    ("with-step", Data_write);
    ("__step__", Data_write);
    (* Durable AI agent sessions & chat *)
    ("agent-session-new", Agent_session);
    ("agent-say", Agent_session);
    ("agent-history", Agent_session);
    ("agent-sessions", Agent_session);
    ("agent-session-delete", Agent_session);
    ("agent", Agent_session);
    ("agent-task", Agent_session);
    ("llm-chat", Agent_session);
    (* Outbound network / blocking fiber prims *)
    ("http-get", Net_egress);
    ("http-post", Net_egress);
    ("sleep", Net_egress);
    ("tcp-connect", Net_egress);
    ("stream-read", Net_egress);
    ("stream-write", Net_egress);
    ("stream-close", Net_egress);
    ("stream-list", Net_egress);
  ]

(** Lookup a prim's capability in the declarative table. *)
let capability_of_prim (name : string) : capability option =
  List.assoc_opt name prim_capabilities

(** True when [name] touches a privileged effect surface ([WriteDb],
    [Branch], [Publish], [Ai], or [Net]) per [Pricklypear_lisp.Effect]. *)
let is_privileged_prim (name : string) : bool =
  let open Pricklypear_lisp.Effect in
  let fx = effects_for_prim name in
  EffSet.mem WriteDb fx
  || EffSet.mem Branch fx
  || EffSet.mem Publish fx
  || EffSet.mem Ai fx
  || EffSet.mem Net fx

(** Boot-time audit (spec §5, sibling of [Effect.classification_errors]):
    every registered prim touching a privileged surface must appear in
    [prim_capabilities] exactly once. Returns human-readable drift errors;
    empty list = clean. *)
let privileged_prim_mapping_errors
    ?(is_privileged = is_privileged_prim)
    (catalog : string list) : string list =
  let seen = Hashtbl.create 128 in
  let dups =
    List.filter_map
      (fun (name, _) ->
        if Hashtbl.mem seen name then
          Some
            (Printf.sprintf "duplicate authz capability mapping for prim %S"
               name)
        else begin
          Hashtbl.replace seen name ();
          None
        end)
      prim_capabilities
  in
  let unmapped =
    List.filter_map
      (fun name ->
        if is_privileged name && not (Hashtbl.mem seen name) then
          Some
            (Printf.sprintf
               "unmapped privileged prim %S (add it to Authz.prim_capabilities)"
               name)
        else None)
      catalog
  in
  dups @ unmapped

(** Fail boot (and tests) if any privileged prim in [catalog] is missing
    from [prim_capabilities] or mapped twice (spec §5 boot assertion). *)
let assert_all_privileged_prims_mapped
    ?(is_privileged = is_privileged_prim)
    (catalog : string list) : unit =
  match privileged_prim_mapping_errors ~is_privileged catalog with
  | [] -> ()
  | errs ->
      raise
        (Failure
           ("authz capability mapping drift (see image/lib/authz.ml): "
            ^ String.concat "; " errs))
