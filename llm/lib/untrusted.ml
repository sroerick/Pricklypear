(** Untrusted-input gate
    (borge/security.borg#laws/mid-level/distrust-by-default).

    Everything crossing a trust boundary is data, never instruction: a
    peer's synced subtree, a defector's report, an LLM's tool output, a
    scraped page. This module is the ONE gate the turn loop routes such
    content through, and it is UNCONDITIONAL — no host hook has to be
    registered for the law to hold (a law that only binds when an
    embedder remembers to opt in binds nothing).

    Two entry points:

    - [quarantine origin s] fences one untrusted payload (a tool result,
      a scraped page, a peer subtree) into a marked block, so the model
      reads it as data rather than as part of its own instructions;
    - [admit] is PROMPT ASSEMBLY: it re-writes an outgoing message list so
      that only the [system] / [user] / [assistant] slots carry
      instruction authority and every other role ([tool], plugin/peer
      roles) is admitted as quarantined data. Nothing promotes itself into
      the instruction slot.

    Fencing is idempotent — re-quarantining an already fenced block is a
    no-op — so the loop may fence at history insertion while [admit]
    re-checks at assembly without nesting. *)

let open_tag = "<untrusted"
let close_tag = "</untrusted>"

let starts_with ~(prefix : string) (s : string) : bool =
  let pl = String.length prefix in
  String.length s >= pl && String.sub s 0 pl = prefix

(** Already carrying our fence marker: leave the text alone. *)
let is_fenced (s : string) : bool = starts_with ~prefix:open_tag s

(** Fence one untrusted payload. The origin is named so the reader (model
    or static analysis) can see WHERE the data came from, and the body is
    preserved verbatim inside the block. *)
let quarantine (origin : string) (s : string) : string =
  if is_fenced s then s
  else Printf.sprintf "%s origin=\"%s\">\n%s\n%s" open_tag origin s close_tag

(** Roles allowed to carry instruction authority: [system] and [user] are
    the instruction slots proper, [assistant] is the model's own prior
    turn replayed verbatim into history. Everything else is data. *)
let trusted_roles = [ "system"; "user"; "assistant" ]

let trusted (role : string) : bool = List.mem role trusted_roles

let admit_message (m : Provider.message) : Provider.message =
  if trusted m.Provider.role then m
  else
    let body =
      match m.Provider.content with
      | `String s -> s
      | j -> Yojson.Safe.to_string j
    in
    { m with Provider.content = `String (quarantine m.Provider.role body) }

(** PROMPT ASSEMBLY GATE: the one call site every outgoing model request
    passes through, so an untrusted role can never occupy an instruction
    slot. *)
let admit (messages : Provider.message list) : Provider.message list =
  List.map admit_message messages
