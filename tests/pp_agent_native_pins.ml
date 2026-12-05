(** Regression pins for borge/agent-native.borg §wake-loop.

    The wake loop lives in a Nopales package (libs/agent/lib.pp), which an
    OCaml test cannot evaluate; the live verification (cron tick, provider
    call counting) needs an image and a provider.  What CAN rot silently, and
    is what the section's two declared tests actually assert, is the SHAPE of
    the loop:

      (a) quiet tick writes no rows and makes no provider call — the quiet /
          replay-quiet / holding branches must be reached BEFORE agent-say,
          so an up-to-date room never pays for a turn;
      (b) one new room row produces exactly one reply on the next tick — the
          reply carries the deterministic wake-id (crash replay dedupes) and
          the cursor advance only happens on the same path as the post;
      (c) the loop brake: the reply writer stores room_id/from/body/
          created_at/wake_id and never turn/to, so an agent's answer is Tier 0
          by construction and cannot wake another reader;
      (d) the addressing gate reads the room's DECLARED protocol and the
          row's turn:/to: fields, never a body scan.

    The files are dune deps of this test, so they are copies in the build
    dir and these reads never touch the source tree. *)

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let contains ~needle hay =
  let n = String.length needle in
  let h = String.length hay in
  let rec go i = i + n <= h && (String.equal (String.sub hay i n) needle || go (i + 1)) in
  n = 0 || go 0

let failures = ref 0

let check name hay needle =
  if not (contains ~needle hay) then begin
    incr failures;
    Printf.eprintf "FAIL %s: missing %S\n" name needle
  end

let check_absent name hay needle =
  if contains ~needle hay then begin
    incr failures;
    Printf.eprintf "FAIL %s: must not contain %S\n" name needle
  end

let find hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i =
    if i + n > h then None
    else if String.equal (String.sub hay i n) needle then Some i
    else go (i + 1)
  in
  go 0

(* The text from NEEDLE onward; "" when absent (a pin then fails loudly). *)
let after hay needle =
  match find hay needle with
  | Some i -> String.sub hay i (String.length hay - i)
  | None -> ""

(* The text from FROM up to the next UNTIL after it (bounded writer window). *)
let window hay ~from_ ~until =
  let rest = after hay from_ in
  match find rest until with
  | Some j -> String.sub rest 0 j
  | None -> rest

(* Ordering pin: the cheap gate must run BEFORE the work it guards. *)
let check_before name hay ~first ~then_ =
  match (find hay first, find hay then_) with
  | Some a, Some b when a < b -> ()
  | Some _, Some _ ->
      incr failures;
      Printf.eprintf "FAIL %s: %S must precede %S\n" name first then_
  | _ ->
      incr failures;
      Printf.eprintf "FAIL %s: missing %S or %S\n" name first then_

let () =
  let agent = read "../libs/agent/lib.pp" in

  (* the loop's entry points, as the chapter's (implements) lines claim. *)
  check "libs/agent/lib.pp" agent "(define agent/wake";
  check "libs/agent/lib.pp" agent "(define agent/wake-all";
  check "libs/agent/lib.pp" agent "(define agent/wake-room";
  check "libs/agent/lib.pp" agent "(define agent/state-for";
  check "libs/agent/lib.pp" agent "(define agent/state-new";

  (* (a) quiet tick: empty room, up-to-date cursor, replay, holding, and
     nothing-to-say all answer without reaching the provider.  The provider
     call is agent-say; every quiet branch must precede it. *)
  check "libs/agent/lib.pp" agent "room \": empty\"";
  check "libs/agent/lib.pp" agent "(string-append room \": quiet\")";
  check "libs/agent/lib.pp" agent "room \": replay-quiet\"";
  check "libs/agent/lib.pp" agent "\": holding \"";
  check "libs/agent/lib.pp" agent "room \": quiet-self\"";
  check_before "wake-room quiet before provider" agent
    ~first:"(string-append room \": quiet\")" ~then_:"(agent-say sid prompt";
  check_before "wake-room empty before provider" agent
    ~first:"room \": empty\"" ~then_:"(agent-say sid prompt";
  check_before "wake-room replay before provider" agent
    ~first:"(agent/find-wake all wid)" ~then_:"(agent-say sid prompt";
  check_before "wake-room holding before provider" agent
    ~first:"unaddressed (tier 0 - recorded, no turn)" ~then_:"(agent-say sid prompt";
  (* the quiet path advances nothing: the cursor writes the loop DOES make
     are the init/replay/no-reply/quarantine/post-target cases, which all
     sit after the gate. *)

  (* (b) exactly one reply per arrival: the deterministic wake-id is stamped
     on the posted row, and a row already carrying it short-circuits. *)
  check "libs/agent/lib.pp" agent "(define agent/wake-id";
  check "libs/agent/lib.pp" agent "(string-append room \"-\" cur)";
  check "libs/agent/lib.pp" agent "(define agent/find-wake";
  check "libs/agent/lib.pp" agent "\"wake_id\"";
  check "libs/agent/lib.pp" agent "replay-quiet";

  (* (c) loop brake: the reply writer is room_id/from/body/created_at/
     wake_id and nothing else — no turn:, no to:. *)
  let writer = window agent ~from_:"(create\n                                    (quote chat-message)"
      ~until:"(update-field" in
  check "reply writer" writer "\"room_id\"";
  check "reply writer" writer "\"from\"";
  check "reply writer" writer "\"body\"";
  check "reply writer" writer "\"created_at\"";
  check "reply writer" writer "\"wake_id\"";
  check_absent "reply writer (tier 0)" writer "\"turn\"";
  check_absent "reply writer (tier 0)" writer "\"to\"";
  (* the stamped value is the wake-id, not a fresh arbitrary one. *)
  check "reply writer" writer "wid";

  (* (d) the gate: addressing is a FIELD on the row plus the room's declared
     protocol — never a body/@name scan. *)
  check "libs/agent/lib.pp" agent "(define agent/addressed?";
  check "libs/agent/lib.pp" agent "(define agent/addressed-to-me";
  check "libs/agent/lib.pp" agent "(define agent/addressed-room?";
  check "libs/agent/lib.pp" agent "(string-eq (chat/room-protocol room) \"addressed\")";
  check "libs/agent/lib.pp" agent "(string-eq (as-str (dict-get f \"turn\")) \"true\")";
  check "libs/agent/lib.pp" agent "(not (blank? (as-str (dict-get f \"to\"))))";
  check_absent "addressing is not a body scan" agent
    "(agent/has? (as-str (dict-get f \"body\"))";

  (* the chapter's own declared sections + kernel seams stay wired, and the book
     still inlines the chapter. *)
  let mig008 = read "../migrations/008_agent_users.sql" in
  check "008_agent_users.sql" mig008 "user_type text NOT NULL DEFAULT 'human'";
  let auth_store = read "../image/lib/auth_store.ml" in
  check "auth_store.ml" auth_store "let create_agent ";
  check "auth_store.ml" auth_store "let set_user_type ";
  check "auth_store.ml" auth_store "let rotate_token ";
  let prims_auth = read "../image/lib/prims_auth.ml" in
  check "prims_auth.ml" prims_auth {|Primitives.register tbl "create-agent"|};
  check "prims_auth.ml" prims_auth {|Primitives.register tbl "rotate-token"|};
  check "prims_auth.ml" prims_auth {|Primitives.register tbl "promote-to-main"|};
  check "prims_auth.ml" prims_auth {|"requires admin", "denied"|};
  let prims_net = read "../image/lib/prims_net.ml" in
  check "prims_net.ml" prims_net "let is_admin_or_agent ()";
  check "prims_net.ml" prims_net {|u.user_type = "agent"|};
  let prims_data = read "../image/lib/prims_data.ml" in
  check "prims_data.ml" prims_data {|register_crud "rows-author"|};
  check "prims_data.ml" prims_data {|register_crud "find-rows-author"|};
  check "prims_data.ml" prims_data {|register_crud "space-create"|};
  check "prims_data.ml" prims_data {|register_crud "space-add-member"|};
  let http_pages = read "../image/lib/http_pages.ml" in
  check "http_pages.ml" http_pages "Prim_refused_server_only";
  check "http_pages.ml" http_pages {|("kind", `String "server_only")|};
  let crud = read "../image/lib/crud.ml" in
  check "crud.ml" crud "find_rows_with_author";
  (* libs/agent/lib.pp covers identities, rooms, tool-loop, push, glochid-pairing *)
  check "libs/agent/lib.pp" agent "(define agent/identity";
  check "libs/agent/lib.pp" agent "(define agent/provision";
  check "libs/agent/lib.pp" agent "(define agent/tool-name";
  check "libs/agent/lib.pp" agent "(define agent/room-scan";
  check "libs/agent/lib.pp" agent "(define agent/rotate-session";
  check "libs/agent/lib.pp" agent "(define agent/propose-tool";
  check "libs/agent/lib.pp" agent "(define agent/notify-flush-retries";
  check "libs/agent/lib.pp" agent "(define agent/glochid-pending";
  check "libs/agent/lib.pp" agent "(define agent/glochid-allowed?";

  let chapter = read "../borge/agent-native.borg" in
  List.iter
    (fun sec -> check "agent-native.borg" chapter ("(section " ^ sec))
    [ "identities"; "rooms"; "wake-loop"; "tool-loop"; "push"; "glochid-pairing" ];
  check "agent-native.borg" chapter
    {|(test "quiet tick on an up-to-date room makes no provider call and writes no rows (idempotent, observed 09-03)")|};
  check "agent-native.borg" chapter
    {|(test "a room row arriving between ticks produces exactly one reply on the next tick")|};
  let req = read "../pricklypear.borg" in
  check "pricklypear.borg" req "(inline borge/agent-native.borg)";

  if !failures > 0 then exit 1
