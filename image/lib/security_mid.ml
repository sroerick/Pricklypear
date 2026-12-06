(** Mid-level security controls (pp/borge/security.borg#laws/mid-level):
    - budgets-are-security: eval wall-clock + db_ms caps, provider/wake-storm
      sliding-window rate limits per identity.
    - taint: provenance tracking and effect-boundary refusal via
      Pricklypear_lisp.Effect.
    - lethal-trifecta: structural break between private data, untrusted
      content ingestion, and Net_egress.
    - countermeasure-not-retaliation: explicit Countermeasure vs Retaliation
      policy gate (LAW 2 forbids non-human/agent outbound strikes) plus
      reversible canary markers and bounded tarpits. *)

(* ---- 1. Budgets are security ----------------------------------------- *)

let env_positive_float ~default (name : string) : float option =
  match Sys.getenv_opt name with
  | None -> default
  | Some s -> (
      let s = String.trim s in
      if s = "" then default
      else
        match float_of_string_opt s with
        | Some f when f <= 0.0 -> None
        | Some f -> Some f
        | None -> default)

let env_positive_int ~default (name : string) : int =
  match Sys.getenv_opt name with
  | None -> default
  | Some s -> (
      match int_of_string_opt (String.trim s) with
      | Some n when n >= 0 -> n
      | _ -> default)

(** Default wall-clock cap per session eval in seconds (env
    PP_EVAL_WALL_CAP_S; <= 0 disables). *)
let default_wall_cap_s () : float option =
  env_positive_float ~default:(Some 30.0) "PP_EVAL_WALL_CAP_S"

(** Default accumulated DB time cap per session eval in ms (env
    PP_EVAL_MAX_DB_MS; <= 0 disables). *)
let default_max_db_ms () : float option =
  env_positive_float ~default:(Some 10_000.0) "PP_EVAL_MAX_DB_MS"

(** Explicit PP_TAINT_ENFORCE override if set; [None] means defer to
    session class policy ([Self_agent] / [Delegated] enforce by default). *)
let env_taint_enforce () : bool option =
  match Sys.getenv_opt "PP_TAINT_ENFORCE" with
  | Some s -> (
      match String.lowercase_ascii (String.trim s) with
      | "1" | "true" | "yes" | "on" -> Some true
      | "0" | "false" | "no" | "off" -> Some false
      | _ -> None)
  | None -> None

(** Whether taint enforcement should be armed by default for [t].
    Active by default for [Self_agent] and [Delegated] sessions unless
    explicitly disabled via [PP_TAINT_ENFORCE=0]. *)
let taint_enforce_for_session (t : Session_types.t) : bool =
  match env_taint_enforce () with
  | Some b -> b
  | None -> (
      match Authz.identity_class_of_session t with
      | Authz.Self_agent | Authz.Delegated -> true
      | _ -> false)

(** Fill in default wall-clock and [db_ms] caps on [b] when unset (unless
    [apply_default_caps] is [false], e.g. for [Boot.jobs_runner_loop]), and
    arm [taint_enforce] when requested or forced by [PP_TAINT_ENFORCE]. *)
let apply_eval_caps ?(apply_default_caps = true) ?(wall_cap_s : float option)
    ?(max_db_ms : float option) ?(taint_enforce : bool option)
    (b : Pricklypear_lisp.Budget.budget) : Pricklypear_lisp.Budget.budget =
  let wall_deadline_s =
    match b.wall_deadline_s with
    | Some _ as existing -> existing
    | None -> (
        let cap_opt =
          match wall_cap_s with
          | Some s when s > 0.0 -> Some s
          | Some _ -> None
          | None -> if apply_default_caps then default_wall_cap_s () else None
        in
        match cap_opt with
        | Some cap -> Some (Unix.gettimeofday () +. cap)
        | None -> None)
  in
  let max_db_ms =
    match b.max_db_ms with
    | Some _ as existing -> existing
    | None -> (
        match max_db_ms with
        | Some m when m > 0.0 -> Some m
        | Some _ -> None
        | None -> if apply_default_caps then default_max_db_ms () else None)
  in
  let taint_enforce =
    if b.taint_enforce then true
    else
      match env_taint_enforce () with
      | Some b -> b
      | None -> Option.value taint_enforce ~default:false
  in
  { b with wall_deadline_s; max_db_ms; taint_enforce }

(** Per-identity provider call ceiling per 60s window (0 disables). *)
let default_provider_calls_per_min () : int =
  env_positive_int ~default:60 "PP_PROVIDER_CALLS_PER_MIN"

(** Per-identity wake-storm ceiling per 60s window (0 disables). *)
let default_wake_storm_per_min () : int =
  env_positive_int ~default:30 "PP_WAKE_STORM_PER_MIN"

let rate_window_s = 60.0
let max_rate_actors = 4096

(* Sliding-window timestamps (newest first) keyed by (actor, bucket_kind). *)
let provider_rate_table : (string, float list) Hashtbl.t = Hashtbl.create 64
let provider_cap_override : (int * float) option ref = ref None

let reset_provider_rate () : unit = Hashtbl.reset provider_rate_table

let with_provider_rate_cap ?(limit : int = 5) ?(window_s : float = 60.0)
    (f : unit -> 'a) : 'a =
  let prev = !provider_cap_override in
  provider_cap_override := Some (limit, window_s);
  Fun.protect ~finally:(fun () -> provider_cap_override := prev) f

let effective_cap_for ~(kind : string) ~(limit : int option)
    ~(window_s : float option) : int * float =
  match (limit, window_s) with
  | Some l, Some w -> (l, w)
  | Some l, None -> (l, rate_window_s)
  | None, Some w ->
      let l =
        match kind with
        | "agent-say" | "agent" | "agent-task" -> default_wake_storm_per_min ()
        | _ -> default_provider_calls_per_min ()
      in
      (l, w)
  | None, None -> (
      match !provider_cap_override with
      | Some (l, w) -> (l, w)
      | None ->
          let l =
            match kind with
            | "agent-say" | "agent" | "agent-task" ->
                default_wake_storm_per_min ()
            | _ -> default_provider_calls_per_min ()
          in
          (l, rate_window_s))

(** Record one provider/wake call for [actor] under [kind] and reject with
    [Error msg] when the sliding-window rate ceiling is reached. *)
let record_provider_call ?(limit : int option) ?(window_s : float option)
    ?(now : float = Unix.gettimeofday ()) ~(actor : string) ~(kind : string) ()
    : (unit, string) result =
  let cap, win = effective_cap_for ~kind ~limit ~window_s in
  if cap <= 0 then Ok ()
  else begin
    let key =
      let a = String.lowercase_ascii (String.trim actor) in
      let bucket =
        match kind with
        | "agent-say" | "agent" | "agent-task" -> "wake"
        | _ -> "provider"
      in
      a ^ "|" ^ bucket
    in
    if Hashtbl.length provider_rate_table >= max_rate_actors then
      Hashtbl.reset provider_rate_table;
    let cutoff = now -. win in
    let prev =
      match Hashtbl.find_opt provider_rate_table key with
      | Some ts -> List.filter (fun t -> t > cutoff) ts
      | None -> []
    in
    if List.length prev >= cap then begin
      Hashtbl.replace provider_rate_table key prev;
      Error
        (Printf.sprintf
           "%s: rate cap exceeded for %s (%d calls in %.0fs window)"
           kind actor cap win)
    end else begin
      Hashtbl.replace provider_rate_table key (now :: prev);
      Ok ()
    end
  end

(* ---- 2. Taint tracking & effect boundary ----------------------------- *)

let with_taint_guard = Pricklypear_lisp.Budget.with_taint_guard
let mark_tainted = Pricklypear_lisp.Budget.mark_tainted
let taint_sources = Pricklypear_lisp.Budget.taint_sources
let is_tainted = Pricklypear_lisp.Budget.is_tainted
let taint_enforced = Pricklypear_lisp.Budget.taint_enforced

(** Check whether prim [name] may run under the current taint state,
    consulting [Pricklypear_lisp.Effect.taint_blocked_effects]. *)
let check_taint_for_prim (name : string) : (unit, string) result =
  if taint_enforced () && is_tainted () then
    let blocked = Pricklypear_lisp.Effect.taint_blocked_effects name in
    if Pricklypear_lisp.Effect.EffSet.is_empty blocked then Ok ()
    else
      Error
        (Printf.sprintf
           "refused: eval is tainted (%s); effect %s is blocked"
           (String.concat ", " (taint_sources ()))
           (Pricklypear_lisp.Effect.EffSet.pp blocked))
  else Ok ()

(** True when [owner] is empty, ["system"], [caller] itself, or [caller]'s
    parent tenant when [caller] is a ["<parent>/agent"] identity (mirroring
    [Authz.authorize_owner]). *)
let is_self_or_parent_tenant ~(caller : string) ~(owner : string) : bool =
  let caller = String.trim caller and owner = String.trim owner in
  if owner = "" || owner = "system" || owner = caller
     || owner = Tree_store.path_label caller
  then true
  else if String.ends_with ~suffix:"/agent" caller then
    let n = String.length caller and m = String.length "/agent" in
    if n > m then
      let parent = String.sub caller 0 (n - m) in
      owner = parent || owner = Tree_store.path_label parent
    else false
  else false

(** Mark the active eval tainted when reading a datum/node authored by
    another non-system, non-parent-tenant identity. *)
let note_foreign_author ~(caller : string) ~(author : string) () : unit =
  if not (is_self_or_parent_tenant ~caller ~owner:author) then
    mark_tainted ("foreign-author:" ^ String.trim author)

(** Mark the active eval tainted when reading a tree path owned by another
    non-system, non-parent-tenant identity (works both with and without DB). *)
let check_tree_path_taint ~(caller : string) ~(path : string) : unit =
  let parts = String.split_on_char '.' path in
  let owner_opt =
    match parts with
    | "data" :: "note" :: "u" :: who :: _ -> Some who
    | "data" :: "u" :: enc_who :: _ ->
        Some (Option.value (Tree_store.dec_label enc_who) ~default:enc_who)
    | _ -> None
  in
  match owner_opt with
  | Some owner when not (is_self_or_parent_tenant ~caller ~owner) ->
      mark_tainted ("foreign-path:" ^ owner)
  | _ -> ()

(* ---- 3. Lethal trifecta ---------------------------------------------- *)

let trifecta_check = Authz.check_trifecta
let trifecta_status = Authz.trifecta_legs_of_session

(* ---- 4. Countermeasure not retaliation ------------------------------- *)

type defensive_action =
  | Canary_marker of { target : string; visitor : string }
  | Tarpit_delay of { delay_s : float; payload_bytes : int }
  | Quarantine of { target : string }
  | Token_revoke of { credential_id : string }
  | Throttle of { actor : string; window_s : float }
  | Abuse_report of { target : string; evidence_hash : string }
  | Outbound_strike of { inferred_target : string; reason : string }

type action_class =
  | Countermeasure
  | Retaliation

let action_class_to_string = function
  | Countermeasure -> "countermeasure"
  | Retaliation -> "retaliation"

let classify_defensive_action = function
  | Canary_marker _ | Tarpit_delay _ | Quarantine _ | Token_revoke _
  | Throttle _ | Abuse_report _ ->
      Countermeasure
  | Outbound_strike _ -> Retaliation

(** Policy gate enforcing security.borg#laws/mid-level/countermeasure-not-retaliation
    and LAW 2: non-human/agent callers and automated loops can NEVER authorize
    [Retaliation] (outbound strikes against inferred targets). *)
let gate_defensive_action ?(automated = false)
    (caller_class : Authz.identity_class) (action : defensive_action)
    : (action_class, string) result =
  match classify_defensive_action action with
  | Retaliation ->
      let target =
        match action with
        | Outbound_strike { inferred_target; _ } -> inferred_target
        | _ -> "unknown"
      in
      if automated then
        Error
          (Printf.sprintf
             "retaliation denied: automated defensive loop cannot authorize outbound strike against %s (LAW 2)"
             target)
      else (
        match caller_class with
        | Authz.Self_human | Authz.Admin -> Ok Retaliation
        | Authz.Self_agent | Authz.Delegated | Authz.Factory_build
        | Authz.Factory_review | Authz.Tenant | Authz.Anonymous ->
            Error
              (Printf.sprintf
                 "retaliation denied: %s caller cannot hold outbound-strike trigger against %s (LAW 2)"
                 (Authz.string_of_identity_class caller_class)
                 target))
  | Countermeasure -> (
      match caller_class with
      | Authz.Anonymous -> (
          match action with
          | Canary_marker _ | Tarpit_delay _ -> Ok Countermeasure
          | _ -> Error "countermeasure denied for anonymous")
      | Authz.Factory_build | Authz.Factory_review ->
          Error "factory identities cannot invoke defensive countermeasures"
      | Authz.Admin | Authz.Self_human | Authz.Self_agent | Authz.Delegated
      | Authz.Tenant ->
          Ok Countermeasure)

type canary_record = {
  token : string;
  visitor : string;
  surface : string;
  created_at : float;
}

let canary_store : (string, canary_record) Hashtbl.t = Hashtbl.create 64

let clear_canaries () : unit = Hashtbl.reset canary_store

let canary_counter = ref 0

let make_canary_marker ?(now : float = Unix.gettimeofday ())
    ~(visitor : string) ~(surface : string) () : canary_record =
  incr canary_counter;
  let entropy =
    try Mirage_crypto_rng.generate 16
    with _ ->
      Printf.sprintf "%.9f|%d|%d" now (Unix.getpid ()) !canary_counter
  in
  let hex =
    Digestif.SHA256.(
      to_hex (digest_string (visitor ^ "|" ^ surface ^ "|" ^ entropy)))
  in
  let token = "pp-canary-" ^ String.sub hex 0 16 in
  let rec_ = { token; visitor; surface; created_at = now } in
  if Hashtbl.length canary_store >= 4096 then Hashtbl.reset canary_store;
  Hashtbl.replace canary_store token rec_;
  rec_

let lookup_canary_marker (token : string) : canary_record option =
  Hashtbl.find_opt canary_store token

let list_canary_markers () : canary_record list =
  Hashtbl.fold (fun _ v acc -> v :: acc) canary_store []
  |> List.sort (fun a b -> compare b.created_at a.created_at)

let bounded_tarpit_delay ?(max_delay_s = 5.0) (requested_s : float) : float =
  if requested_s <= 0.0 then 0.0 else min requested_s max_delay_s

let tarpit_response_padding ?(max_bytes = 65_536) (requested_bytes : int) :
    string =
  let n = max 0 (min requested_bytes max_bytes) in
  String.make n ' '
