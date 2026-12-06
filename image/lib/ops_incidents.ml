(** Error fingerprints → ops-incident rows + note/todo work items.

    Detection is deterministic. LLM enrichment is optional later.
    See product-experience.reliability-work-queue. *)
open Pricklypear_lisp.Ast

let type_name = "ops-incident"

(** FIELDS the type DECLARES (2026-10-26).

    THE BUG THIS FIXES. [type_name] was never declared in [type_defs], so
    every [Crud.create] on it was rejected by the one-tree declared-type
    write gate ("undeclared type"), and the result was discarded by a bare
    [let _ =]. Nothing surfaced: the incident row never landed, so
    [find_open_incident] always answered [None], so EVERY occurrence filed a
    fresh [ops] TODO card instead of bumping a count. Evidence: [ops-incident]
    rows stop dead at 2026-09-25 (the day the gate landed) while [ops] todo
    cards start the same day and reach 57; 299 incident rows carry only 12
    distinct fingerprints, one of them 264 deep.

    WHY THIS SET. [Tree_store.validate_fields] rejects a write MISSING a
    declared field but tolerates EXTRA ones, so the declaration is the
    INTERSECTION of what every write path always supplies — the 12 below sit
    in both [record_event] and [file_security_incident]. The extras stay
    undeclared on purpose: [context] is written only by [record_event], and
    [kind]/[actor] only by security, so declaring them would reject the other
    path. Declaring a type is also load-bearing for form UI, so keep this list
    honest if a field becomes universal. *)
let declared_fields =
  [ "fingerprint"; "level"; "severity"; "component"; "count"; "first_seen"
  ; "last_seen"; "status"; "note_slug"; "todo_id"; "sample_msg"
  ; "ai_enriched" ]

(** Declare the incident type if this branch has never seen it. Idempotent:
    a no-op once declared, and an upsert if an ancestor already declared it.
    Self-healing on purpose — the writer here is the IMAGE, not a user
    session, and there is no boot step that seeds this type (unlike
    todo-comment/todo-event, which declare lazily from their own libs).

    Piggybacking on the incident-filing path is what keeps this from
    regressing silently: if the declaration is ever lost by a reseed, the next
    filed incident re-declares it instead of failing invisibly for a month.
    A failure here must never recurse into [record_event] — [Crud.deftype] is
    called directly (no logging prim), and the caller wraps this in [try]. *)
let ensure_type ~(store : Store.t) : unit =
  match Store.lookup_type_fields store ~name:type_name with
  | None ->
      ignore
        (Crud.deftype store ~author:"ops"
           ~args:(VStr type_name :: List.map (fun f -> VStr f) declared_fields))
  | Some _ -> ()

let iso_now () =
  let tm = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ"
    (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

let short_fp (fp : string) : string =
  let open Digestif.SHA256 in
  let hex = to_hex (digest_string fp) in
  String.sub hex 0 (min 10 (String.length hex))

let fields_of_json s =
  try
    match Yojson.Safe.from_string s with
    | `Assoc xs -> xs
    | _ -> []
  with _ -> []

let json_get fields key =
  match List.assoc_opt key fields with
  | Some (`String s) -> s
  | Some (`Int n) -> string_of_int n
  | Some (`Bool b) -> if b then "true" else "false"
  | Some j -> Yojson.Safe.to_string j
  | None -> ""

let json_get_int fields key default =
  match List.assoc_opt key fields with
  | Some (`Int n) -> n
  | Some (`String s) ->
      (match int_of_string_opt s with Some n -> n | None -> default)
  | _ -> default

let find_open_incident (store : Store.t) ~(fingerprint : string)
  : (string * (string * Yojson.Safe.t) list) option =
  let listed =
    Crud.find_rows store ~type_name
      ~filters:[ ("fingerprint", fingerprint) ]
      ~limit:20 ()
  in
  match listed with
  | VList items ->
      let rec go = function
        | [] -> None
        | VPair (VStr id, VStr fj) :: rest ->
            let fields = fields_of_json fj in
            let st = json_get fields "status" in
            if st = "open" || st = "" then Some (id, fields)
            else go rest
        | _ :: rest -> go rest
      in
      go items
  | _ -> None

let escape_lisp_str (s : string) : string =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (function
      | '\\' -> Buffer.add_string buf "\\\\"
      | '"' -> Buffer.add_string buf "\\\""
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let file_todo_and_note (session : Session_types.t) ~(title : string)
    ~(body : string) : string option =
  let title_e = escape_lisp_str title in
  let body_e = escape_lisp_str body in
  let expr =
    Printf.sprintf
      {|(let ((tid (todo/item/add (todo/list/ensure-inbox) "%s")))
          (seq
            (if (null? tid) () (update-field 'todo-item tid "notes" "%s"))
            (notes/capture/add "%s" "%s")
            tid))|}
      title_e body_e title_e body_e
  in
  (try
      let v =
        Control_rim.run ~prims:session.eval_state.prims (fun () ->
            Pricklypear_lisp.Eval.eval_string_direct
              ~prims:Pricklypear_lisp.Eval.empty_prims session.eval_state.env
              ~budget:(Pricklypear_lisp.Eval.make_budget ()) expr)
      in
      match v with
      | VStr s when String.trim s <> "" -> (Some s)
      | _ -> None
    with exn ->
      ignore
        (Ops_log.warn ~component:"ops"
           ("file_todo_and_note failed: " ^ Printexc.to_string exn));
      let fields_json =
        Yojson.Safe.to_string
          (`Assoc
             [ ("list_id", `String "")
             ; ("title", `String title)
             ; ("notes", `String body)
             ; ("state", `String "TODO")
             ; ("due", `String "")
             ; ("position", `String "0")
             ])
      in
      let v =
        Crud.create session.store ~type_name:"todo-item" ~fields_json
          ~author:"ops"
      in
      match v with VStr s -> (Some s) | _ -> None)

(* product-experience §activity-ledger KNOCK SCHEMA: the deterministic
   security-incident filing path. It shares the reliability queue's
   fingerprint dedup (find_open_incident + count bump) but carries
   severity="security" so it sorts apart from reliability work. LAW 1:
   detection never depends on a model noticing; an LLM may later rewrite
   title/body, never the count. No todo is filed here — the operator
   console is the action surface; a knock is a row, not a work item,
   until a human decides. *)
let file_security_incident ~(store : Store.t) ~(fingerprint : string)
    ~(kind : string) ~(actor : string) ~(title : string)
    ~(count0 : int) : string =
  let now = iso_now () in
  (* Same self-heal as record_event: a security knock must dedupe too. *)
  (try ensure_type ~store with _ -> ());
  match find_open_incident store ~fingerprint with
  | Some (id, fields) ->
      let count = json_get_int fields "count" 1 + count0 in
      let fields_json =
        Yojson.Safe.to_string
          (`Assoc
             (fields
             @ [ ("fingerprint", `String fingerprint)
               ; ("level", `String "security")
               ; ("severity", `String "security")
               ; ("kind", `String kind)
               ; ("actor", `String actor)
               ; ("component", `String "security")
               ; ("count", `Int count)
               ; ("last_seen", `String now)
               ; ("status", `String "open") ]))
      in
      let _ = Crud.update store ~type_name ~id ~fields_json in
      id
  | None ->      let sfp = short_fp fingerprint in
      let fields_json =
        Yojson.Safe.to_string
          (`Assoc
             [ ("fingerprint", `String fingerprint)
             ; ("level", `String "security")
             ; ("severity", `String "security")
             ; ("kind", `String kind)
             ; ("actor", `String actor)
             ; ("component", `String "security")
             ; ("count", `Int count0)
             ; ("first_seen", `String now)
             ; ("last_seen", `String now)
             ; ("status", `String "open")
             ; ("note_slug", `String ("ops-knock-" ^ sfp))
             ; ("todo_id", `String "")
             ; ("sample_msg", `String title)
             ; ("ai_enriched", `String "false") ])
      in
      (match Crud.create store ~type_name ~fields_json ~author:"security" with
       | VStr id when String.length id = 36 -> id
       | _ -> sfp)

let record_event (session : Session_types.t) (ev : Ops_log.event)
  : unit =
  match ev.Ops_log.level with
  | Ops_log.Info | Ops_log.Warn -> ()
  | Ops_log.Error | Ops_log.Fatal ->
      Ops_stats.note_error ~fatal:(ev.level = Ops_log.Fatal);
      let store = session.store in
      (* Self-heal the type declaration BEFORE any row write. Wrapped so a
         failure to declare can never turn into a recursive incident. *)
      (try ensure_type ~store with _ -> ());
      let now = iso_now () in
        let ctx_str =
          if ev.context = [] then "(none)"
          else
            String.concat " "
              (List.map (fun (k, v) -> k ^ "=" ^ v) ev.context)
        in
      let existing = find_open_incident store ~fingerprint:ev.fingerprint in
      (match existing with
       | Some (id, fields) ->
           let count = json_get_int fields "count" 1 + 1 in
           let fields_json =
             Yojson.Safe.to_string
               (`Assoc
                  [ ("fingerprint", `String ev.fingerprint)
                  ; ("level", `String (Ops_log.level_to_string ev.level))
                  ; ("severity", `String "reliability")
                  ; ("component", `String ev.component)
                    ; ("context", `String ctx_str)
                  ; ("count", `Int count)
                  ; ("first_seen", `String (json_get fields "first_seen"))
                  ; ("last_seen", `String now)
                  ; ("status", `String "open")
                  ; ("note_slug", `String (json_get fields "note_slug"))
                  ; ("todo_id", `String (json_get fields "todo_id"))
                  ; ("sample_msg", `String ev.msg)
                  ; ("ai_enriched", `String (json_get fields "ai_enriched"))
                  ])
           in
           let _ = Crud.update store ~type_name ~id ~fields_json in
           ()
       | None ->
           let sfp = short_fp ev.fingerprint in
           let title =
             Printf.sprintf "[ops] %s: %s" ev.component
               (let m = ev.msg in
                if String.length m > 72 then String.sub m 0 72 ^ "…" else m)
           in
            let body =
              Printf.sprintf
                "Reliability incident (auto-filed)\n\n\
                 fingerprint: %s\n\
                 component: %s\n\
                 context: %s\n\
                 level: %s\n\
                 first_seen: %s\n\
                 sample: %s\n\n\
                 Filed as a TODO so it can be fixed. Deduped by fingerprint."
                ev.fingerprint ev.component ctx_str
                (Ops_log.level_to_string ev.level)
                now ev.msg
            in
           let todo_id = file_todo_and_note session ~title ~body in
           let fields_json =
             Yojson.Safe.to_string
               (`Assoc
                  [ ("fingerprint", `String ev.fingerprint)
                  ; ("level", `String (Ops_log.level_to_string ev.level))
                  ; ("severity", `String "reliability")
                  ; ("component", `String ev.component)
                    ; ("context", `String ctx_str)
                  ; ("count", `Int 1)
                  ; ("first_seen", `String now)
                  ; ("last_seen", `String now)
                  ; ("status", `String "open")
                  ; ("note_slug", `String ("ops-" ^ sfp))
                  ; ( "todo_id"
                    , `String (Option.value todo_id ~default:"") )
                  ; ("sample_msg", `String ev.msg)
                  ; ("ai_enriched", `String "false")
                  ])
           in
           let created =
             Crud.create store ~type_name ~fields_json ~author:"ops"
           in
           (* NEVER discard this result. The reject used to be swallowed by a
              bare [let _ =], which is why an undeclared-type gate could make
              every incident write a no-op for a MONTH while the [ops] TODO
              cards piled up with no dedupe. warn (not error) so a failure
              here cannot recurse into record_event. *)
           (match created with
            | VStr id when String.length id = 36 -> ()
            | other ->
                ignore
                  (Ops_log.warn ~component:"ops"
                     (Printf.sprintf
                        "incident row NOT stored (fp=%s): %s. The TODO was filed \
                         but its incident row is missing, so the NEXT occurrence \
                         files a duplicate card instead of bumping a count"
                        sfp
                        (match other with
                         | VStr s -> s
                         | _ -> "non-uuid result"))));
           ignore
             (Ops_log.info ~component:"ops"
                ("filed incident " ^ sfp
                ^
                match todo_id with
                | Some t -> " todo=" ^ t
                | None -> ""));
           ())

  (** Classify an exception as an *expected* runtime/user error that
      should be logged but NOT filed as a reliability incident.

      Route-handler eval can raise deterministic [Interp_error] variants
      that are the user's fault (bad input, wrong arity, runaway step
      budget), not a reliability fault in the image. These still get
      emitted to the ops log (stderr + ring) so they're observable, but
      [record_event] is skipped so they don't spawn a TODO/incident row
      for every user mistake.

      The same applies to the client-fault SQLSTATEs (card fb492910): a
      handler passing request input straight into a ::uuid / int / ::ltree
      cast raises 22P02 (invalid_text_representation) or 42601
      (syntax_error). The request is malformed, not the image; http.ml
      answers 400 for both. Filing an ops incident for each probe with a
      bad id buried the real reliability faults.

      Genuine faults — [Not_a_function], [Prim_error], [Unbound_var],
      [Parse_error] (a seeded route shouldn't fail to parse at runtime),
      every other SQLSTATE, and any non-[Interp_error] exception — are
      still filed. *)
  let is_expected_runtime_error (exn : exn) : bool =
    match exn with
    | Interp_error e -> (
        match e with
        | Budget_exceeded -> true
        | User_error (_, _) -> true
        | Arity_mismatch _ -> true
        | Wrong_arg_count _ -> true
        | Type_mismatch _ -> true
        | _ -> false)
    | _ ->
        Store_db.is_invalid_input_syntax exn || Store_db.is_syntax_error exn

let emit_and_maybe_file (session : Session_types.t) ?(context = [])
    ?(file = true) ~(level : Ops_log.level) ~(component : string)
    (msg : string)
  : unit =
  let ev = Ops_log.emit ~context ~level ~component msg in
  if file then record_event session ev else ()

let list_open_incidents (store : Store.t) : Yojson.Safe.t =
  let listed = Crud.list store ~type_name ~limit:100 () in
  let items =
    match listed with
    | VList rows ->
        List.filter_map
          (function
            | VPair (VStr id, VStr fj) ->
                let fields = fields_of_json fj in
                let status = json_get fields "status" in
                if status = "resolved" then None
                else
                  Some
                    (`Assoc
                       [ ("id", `String id)
                       ; ( "fingerprint"
                         , `String (json_get fields "fingerprint") )
                       ; ("component", `String (json_get fields "component"))
                       ; ("count", `Int (json_get_int fields "count" 1))
                       ; ("level", `String (json_get fields "level"))
                       ; ( "severity"
                         , `String
                             (let s = json_get fields "severity" in
                              if s = "" then "reliability" else s) )
                       ; ("kind", `String (json_get fields "kind"))
                       ; ("actor", `String (json_get fields "actor"))
                       ; ("sample_msg", `String (json_get fields "sample_msg"))
                       ; ("todo_id", `String (json_get fields "todo_id"))
                       ; ("last_seen", `String (json_get fields "last_seen"))
                       ])
            | _ -> None)
          rows
    | _ -> []
  in
  (`List items)

let count_logins (store : Store.t) : (int * int) =
  match Io_db.Db.current_conn store with
  | None -> (0, 0)
  | Some conn ->
      let day = Ops_stats.today_str () in
      let count ~success =
        let sql =
          "SELECT COUNT(*)::int FROM auth_log " ^
          "WHERE success = $1 AND kind IN ('password','mint') " ^
          "AND happened_at::date = $2::date"
        in
        (try
      let rows =
              Store_db.exec conn
                ~params:
                  [ Pgx.Value.of_bool success; Pgx.Value.of_string day ]
                sql
            in
            match rows with
            | [ cell ] :: _ ->
                (match Pgx.Value.to_int cell with
                 | Some n -> n
                 | None -> 0)
            | _ -> 0
    with _ ->
      0)
      in
      let ok = count ~success:true in
      let fail = count ~success:false in
      (ok, fail)

(** Gate and record a defensive response under
    security.borg#laws/mid-level/countermeasure-not-retaliation.
    Non-human/agent callers and automated loops are refused [Retaliation]
    with an audited [retaliation.denied] security incident; permitted
    [Countermeasure] actions execute reversibly and emit a ledger row. *)
let apply_countermeasure_or_deny ~(store : Store.t) ?(automated = false)
    ~(caller_class : Authz.identity_class) ~(actor : string)
    (action : Security_mid.defensive_action) : (string, string) result =
  let try_file_security_incident ~fingerprint ~kind ~actor ~title =
    if Io_db.Db.current_conn store <> None then
      try
        ignore
          (file_security_incident ~store ~fingerprint ~kind ~actor ~title
             ~count0:1)
      with _ -> ()
  in
  match Security_mid.gate_defensive_action ~automated caller_class action with
  | Error msg ->
      ignore
        (Activity_ledger.push ~actor ~cls:"admin.hold"
           ~target:(Activity_ledger.path_target "retaliation")
           ~outcome:"denied" ());
      try_file_security_incident
        ~fingerprint:("security|retaliation.denied|" ^ actor)
        ~kind:"retaliation.denied" ~actor ~title:msg;
      Error msg
  | Ok Security_mid.Retaliation ->
      Ok "retaliation:human-authorized"
  | Ok Security_mid.Countermeasure -> (
      match action with
      | Security_mid.Canary_marker { target; visitor } ->
          let rec_ =
            Security_mid.make_canary_marker ~visitor ~surface:target ()
          in
          ignore
            (Activity_ledger.push ~actor ~cls:"admin.knock"
               ~target:(Activity_ledger.path_target ("canary:" ^ target))
               ~outcome:"ok" ());
          try_file_security_incident
            ~fingerprint:("security|canary|" ^ rec_.token)
            ~kind:"canary.marker" ~actor:visitor
            ~title:(Printf.sprintf "canary %s on %s" rec_.token target);
          Ok rec_.token
      | Security_mid.Tarpit_delay { delay_s; payload_bytes } ->
          let d = Security_mid.bounded_tarpit_delay delay_s in
          let pad = Security_mid.tarpit_response_padding payload_bytes in
          ignore
            (Activity_ledger.push ~actor ~cls:"admin.hold"
               ~target:(Activity_ledger.path_target "tarpit")
               ~outcome:"ok" ());
          Ok (Printf.sprintf "tarpit:%.2fs:%d" d (String.length pad))
      | Security_mid.Quarantine { target } ->
          ignore
            (Activity_ledger.push ~actor ~cls:"admin.hold"
               ~target:(Activity_ledger.path_target ("quarantine:" ^ target))
               ~outcome:"ok" ());
          Ok ("ok: quarantined " ^ target)
      | Security_mid.Token_revoke { credential_id } ->
          ignore
            (Activity_ledger.push ~actor ~cls:"admin.hold"
               ~target:(Activity_ledger.path_target ("revoke-token:" ^ credential_id))
               ~outcome:"ok" ());
          Ok ("ok: revoked " ^ credential_id)
      | Security_mid.Throttle { actor = target; window_s } ->
          ignore
            (Activity_ledger.push ~actor ~cls:"admin.hold"
               ~target:(Activity_ledger.path_target ("throttle:" ^ target))
               ~outcome:"ok" ());
          Ok (Printf.sprintf "ok: throttled %s (%.0fs)" target window_s)
      | Security_mid.Abuse_report { target; evidence_hash } ->
          ignore
            (Activity_ledger.push ~actor ~cls:"admin.knock"
               ~target:(Activity_ledger.path_target ("abuse:" ^ target))
               ~outcome:"ok" ());
          try_file_security_incident
            ~fingerprint:("security|abuse|" ^ target ^ "|" ^ evidence_hash)
            ~kind:"abuse.report" ~actor:target
            ~title:(Printf.sprintf "abuse report %s (%s)" target evidence_hash);
          Ok ("ok: reported " ^ target)
      | Security_mid.Outbound_strike _ ->
          Error "retaliation denied")

(** Cactus immune-system response
    (pp/borge/security.borg#laws/high-level/cactus):
    Ed25519-signed sentinel reports -> [Quorum.tally_signed] (drops forged
    votes; 50 copies of one key = 1 opinion) -> reversible countermeasure via
    [apply_countermeasure_or_deny ~automated:true] when corroborated, while
    irreversible/retaliation actions queue for human review (LAW 2). *)
let apply_cactus_response ~(store : Store.t) ~(compromised : int)
    ~(verdict : string) ~(incident_id : string) ~(actor : string)
    ~(caller_class : Authz.identity_class)
    ~(reports : Security_mid.defensive_action Security_high.Cactus.sentinel_report list)
    ~(proposed_action : Security_mid.defensive_action) () :
    ( [ `Dormant of Quorum.outcome * int
      | `Countermeasure_applied of Quorum.outcome * int * string
      | `Queued_for_human of Quorum.outcome * int * string ],
      string )
    result =
  let classify a =
    match Security_mid.classify_defensive_action a with
    | Security_mid.Countermeasure -> `Reversible
    | Security_mid.Retaliation -> `Irreversible
  in
  match
    Security_high.Cactus.evaluate_immune_response ~compromised ~verdict
      ~incident_id ~proposed_action ~classify reports
  with
  | Security_high.Cactus.Dormant_no_quorum { outcome; dropped_forged } ->
      Ok (`Dormant (outcome, dropped_forged))
  | Security_high.Cactus.Reversible_countermeasure
      { outcome; dropped_forged; action } -> (
      match
        apply_countermeasure_or_deny ~store ~automated:true ~caller_class ~actor
          action
      with
      | Ok receipt ->
          Ok (`Countermeasure_applied (outcome, dropped_forged, receipt))
      | Error msg -> Error msg)
  | Security_high.Cactus.Queued_for_human
      { outcome; dropped_forged; action; reason } ->
      let deny_msg =
        match
          apply_countermeasure_or_deny ~store ~automated:true ~caller_class
            ~actor action
        with
        | Error m -> m
        | Ok m -> m
      in
      ignore
        (Activity_ledger.push ~actor ~cls:"admin.knock"
           ~target:(Activity_ledger.path_target ("cactus-human-queue:" ^ incident_id))
           ~outcome:"queued" ());
      Ok
        (`Queued_for_human
          (outcome, dropped_forged, reason ^ " (" ^ deny_msg ^ ")"))
