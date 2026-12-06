;; package agent -- exported from live branch system/main
;; Sync: scripts/pp-sync.sh status|pull|snapshot

(define agent/after
  (lambda
    (xs marker)
    (if
      (null? xs)
      ()
      (if
        (string-eq (as-str (car (car xs))) marker)
        (cdr xs)
        (agent/after (cdr xs) marker))))
  "Rows strictly after the row whose id is marker (insertion order).")

(define agent/bot
  "agent-prickle")

(define agent/clamp
  (lambda
    (s n)
    (if (> (string-length s) n) (substring s 0 n) s))
  "First n characters of s.")

(define agent/collect
  (lambda
    (xs acc)
    (if
      (null? xs)
      acc
      (agent/collect
        (cdr xs)
        (if
          (string-eq
            (as-str (dict-get (cdr (car xs)) "room_id"))
            agent/room)
          (cons (car xs) acc)
          acc)))))

(define agent/fail?
  (lambda
    (s)
    (if
      (agent/has? s "agent error" 0)
      #t
      (if
        (agent/has? s "max steps exceeded" 0)
        #t
        (agent/has? s "agent-say:" 0))))
  "True when s looks like an agent-say failure (agent error / max steps / no session).")

(define agent/find-room-row
  (lambda
    ()
    (agent/scan (rows (quote chat-room) 50) agent/room)))

(define agent/find-wake
  (lambda
    (rows wid)
    (if
      (null? rows)
      ""
      (if
        (string-eq
          (as-str (dict-get (cdr (car rows)) "wake_id"))
          wid)
        (as-str (car (car rows)))
        (agent/find-wake (cdr rows) wid))))
  "Id of the first row already carrying wake-id wid, else \"\" (crash-replay detector).")

(define agent/has?
  (lambda
    (hay needle i)
    (if
      (> (+ i (string-length needle)) (string-length hay))
      #f
      (if
        (string-eq
          (substring hay i (string-length needle))
          needle)
        #t
        (agent/has? hay needle (+ i 1)))))
  "True when needle occurs in hay at or after index i.")

(define agent/humans
  (list "admin" "gregor"))

(define agent/join
  (lambda
    (xs acc)
    (if
      (null? xs)
      acc
      (agent/join
        (cdr xs)
        (string-append
          acc
          (as-str (dict-get (cdr (car xs)) "from"))
          ": "
          (as-str (dict-get (cdr (car xs)) "body"))
          "\n"))))
  "Join rows as \"from: body\" lines for the transcript.")

(define agent/last-id
  (lambda
    (xs)
    (if
      (null? (cdr xs))
      (as-str (car (car xs)))
      (agent/last-id (cdr xs))))
  "Id of the last row in insertion order (the cursor advance target).")

(define agent/match-names
  (lambda
    (names body)
    (if
      (null? names)
      #f
      (if
        (agent/has? body (car names) 0)
        #t
        (agent/match-names (cdr names) body))))
  "True when any name appears as a substring of body (loose mention check, v1).")

(define agent/max-ts
  (lambda
    (xs acc)
    (if
      (null? xs)
      acc
      (agent/max-ts
        (cdr xs)
        (let
          ((c (as-str (dict-get (cdr (car xs)) "created_at"))))
          (if (string>? c acc) c acc))))))

(define agent/mentioned?
  (lambda (body) (agent/match-names agent/humans body))
  "True when a member human (agent/humans) is mentioned in body.")

(define agent/newer
  (lambda
    (xs cur acc)
    (if
      (null? xs)
      acc
      (agent/newer
        (cdr xs)
        cur
        (if
          (string>?
            (as-str (dict-get (cdr (car xs)) "created_at"))
            cur)
          (cons (car xs) acc)
          acc)))))

(define agent/notbot
  (lambda
    (xs acc)
    (if
      (null? xs)
      acc
      (agent/notbot
        (cdr xs)
        (if
          (string-eq
            (as-str (dict-get (cdr (car xs)) "from"))
            (agent/identity))
          acc
          (cons (car xs) acc)))))
  "Rows not authored by this bot (accumulates reversed).")

(define agent/notify-queue-retry
  (lambda
    (title body err)
    (guard
      (lambda (_e) "")
      (create
        (quote agent-notify-retry)
        (dict-set*
          "{}"
          (list
            "status"
            "pending"
            "title"
            (as-str title)
            "body"
            (as-str body)
            "last_error"
            (as-str err)
            "created_at"
            (chat/timestamp))))))
  "Record a failed outbound ntfy push for next-tick retry; never raises.")

(define agent/notify
  (lambda
    (title body)
    (guard
      (lambda
        (e)
        (let ((msg (as-str (car (cdr e)))))
          (seq
            (agent/notify-queue-retry title body msg)
            (string-append "notify-error " msg))))
      (begin (ntfy/send title body) "")))
  "One ntfy push, guard-wrapped: returns \"\" on success, queues a retry row and returns a bounded notify-error string on failure - never fails the wake.")

(define agent/notify-retry-one
  (lambda
    (row)
    (let*
      ((id (as-str (car row)))
       (f (cdr row))
       (title (as-str (dict-get f "title")))
       (body (as-str (dict-get f "body"))))
      (guard
        (lambda
          (e)
          (seq
            (update-field
              (quote agent-notify-retry)
              id
              "last_error"
              (as-str (car (cdr e))))
            #f))
        (seq
          (ntfy/send title body)
          (update-field (quote agent-notify-retry) id "status" "sent")
          #t))))
  "Retry one pending agent-notify-retry row; marks status=sent on success, updates last_error on failure.")

(define agent/notify-flush-loop
  (lambda
    (rows sent failed)
    (if
      (null? rows)
      (list sent failed)
      (if
        (agent/notify-retry-one (car rows))
        (agent/notify-flush-loop (cdr rows) (+ sent 1) failed)
        (agent/notify-flush-loop (cdr rows) sent (+ failed 1))))))

(define agent/notify-flush-retries
  (lambda
    ()
    (let
      ((pending
         (guard
           (lambda (_e) ())
           (find-rows (quote agent-notify-retry) "status" "pending"))))
      (if
        (null? pending)
        (list 0 0)
        (agent/notify-flush-loop pending 0 0))))
  "Retry pending ntfy pushes from earlier failed ticks; no-op with zero writes when none are pending.")

(define agent/notify-talk
  (lambda
    (room talk)
    (if
      (null? talk)
      ""
      (let
        ((f (cdr (car talk)))
          (rest (agent/notify-talk room (cdr talk))))
        (if
          (agent/mentioned? (as-str (dict-get f "body")))
          (string-append
            (agent/notify
              (string-append room ": " (as-str (dict-get f "from")))
              (agent/clamp (as-str (dict-get f "body")) 200))
            rest)
          rest))))
  "Push an ntfy mention for every new row that mentions a member human; concatenates notify results (\"\" when all quiet).")

(define agent/ntfy-probe
  (lambda
    ()
    (agent/notify
      "jobs-runner gate probe"
      "If this delivers, the jobs runner passes the outbound-http gate.")))

(define agent/ntfy-probe2
  (lambda
    ()
    (agent/notify
      "title-check-XYZ"
      "second probe for title header")))

(define agent/reverse
  (lambda
    (xs acc)
    (if
      (null? xs)
      acc
      (agent/reverse (cdr xs) (cons (car xs) acc))))
  "Reverse xs into accumulator acc.")

(define agent/room
  "agent-lab")

(define agent/room-msgs
  (lambda
    (room)
    (find-rows (quote chat-message) "room_id" room))
  "All chat-message rows for room, insertion order (chronological).")

(define agent/rooms
  (list "lobby"))

(define agent/scan
  (lambda
    (xs want)
    (if
      (null? xs)
      ()
      (if
        (string-eq
          (as-str (dict-get (cdr (car xs)) "room_id"))
          want)
        (car xs)
        (agent/scan (cdr xs) want)))))

(define agent/seed
  "You are agent-prickle, the resident agent of this Pricklypear habitat, reading the room lobby. Voice: dry, warm, brief, plain text, no markdown, no emoji. Answer directly; if you do not know, say so. Keep replies under 300 characters unless asked for detail.")

(define agent/selftest-double
  (lambda (n) (* n 2)))

(define agent/state
  (lambda
    ()
    (let
      ((hits (find-rows (quote agent-state) "kind" "wake")))
      (if
        (null? hits)
        (let
          ((sid
            (agent-session-new
              (ai/seed+verse-range agent/seed "Josh" 24 15 15))))
          (let
            ((nid
              (create
                (quote agent-state)
                (dict-set*
                  "{}"
                  (list
                    "kind"
                    "wake"
                    "sid"
                    sid
                    "cursor"
                    "")))))
            (cons
              nid
              (dict-set*
                "{}"
                (list
                  "kind"
                  "wake"
                  "sid"
                  sid
                  "cursor"
                  "")))))
        (let ((h (car hits))) (cons (car h) (cdr h)))))))

(define agent/state-for
  (lambda
    (room)
    (agent/state-scan
      (find-rows (quote agent-state) "kind" "wake")
      room))
  "This agent's (id . fields) state row for room.")

(define agent/state-new
  (lambda
    (room)
    (let
      ((sid
        (agent-session-new
          (ai/seed+verse-range agent/seed "Josh" 24 15 15))))
      (let
        ((nid
          (create
            (quote agent-state)
            (dict-set*
              "{}"
              (list
                "kind"
                "wake"
                "room"
                room
                "sid"
                sid
                "cursor"
                "")))))
        (cons
          nid
          (dict-set*
            "{}"
            (list
              "kind"
              "wake"
              "room"
              room
              "sid"
              sid
              "cursor"
              ""))))))
  "Create this room's agent-state row (kind=wake, room, sid, cursor) with a fresh tools session (seed closes with Josh 24:15, as-for-me-and-my-house, via ai/seed+verse-range).")

(define agent/state-scan
  (lambda
    (rows room)
    (if
      (null? rows)
      (agent/state-new room)
      (if
        (string-eq
          (as-str (dict-get (cdr (car rows)) "room"))
          room)
        (car rows)
        (agent/state-scan (cdr rows) room))))
  "First wake state row for room, else create one.")

(define agent/strjoin
  (lambda
    (xs acc sep)
    (if
      (null? xs)
      acc
      (agent/strjoin
        (cdr xs)
        (if
          (string-eq acc "")
          (as-str (car xs))
          (string-append acc sep (as-str (car xs))))
        sep)))
  "Join strings with sep.")

(define agent/wake
  (lambda
    ()
    (seq
      (agent/notify-flush-retries)
      (agent/strjoin (agent/wake-all agent/rooms ()) "" "; ")))
  "Heartbeat entry point: flushes any pending notify retries, then wakes every configured room.")

(define agent/wake-all
  (lambda
    (rooms acc)
    (if
      (null? rooms)
      (agent/reverse acc ())
      (agent/wake-all
        (cdr rooms)
        (cons
          (guard
            (lambda
              (e)
              (string-append
                (car rooms)
                ": room-error "
                (as-str (car (cdr e)))))
            (agent/wake-room (car rooms)))
          acc)))))

(define agent/wake-id
  (lambda (room cur) (string-append room "-" cur))
  "Deterministic idempotency key for a reply built at cursor cur: room-cursor.")

(define agent/addressed?
  (lambda
    (row)
    (let
      ((f (cdr row)))
      (and
        (string-eq (as-str (dict-get f "turn")) "true")
        (not (blank? (as-str (dict-get f "to")))))))
  "A row that requests a turn: turn:true plus an explicit to:. Addressing is a
   FIELD, never a substring search for '@name' in the body. Arrival alone is
   Tier 0 (recorded, wakes nobody); this flag is Tier 1 (one deliberate turn).")

(define agent/addressed-to-me
  (lambda
    (xs)
    (let ((me (agent/identity)))
      (filter
        (lambda
          (r)
          (let
            ((f (cdr r))
              (to (as-str (dict-get (cdr r) "to"))))
            (and
              (agent/addressed? r)
              (or (string-eq to me) (string-eq to "room")))))
        xs)))
  "Rows in xs addressed to this agent (or to the whole room).")

(define agent/addressed-room?
  (lambda
    (room)
    (string-eq (chat/room-protocol room) "addressed"))
  "Whether this room speaks the addressing protocol, read from the room's
   DECLARED 'protocol' field via chat/room-protocol.

   This used to scan the room's rows and answer 'has it EVER carried an
   addressed row'. That heuristic reads a quiet room as legacy forever: a
   freshly created DM has no addressed rows yet, so it fell through to
   legacy wake-on-any-message and every DM summoned a turn - the precise
   behaviour we do not want. The declaration lives on the room row instead,
   so a new room is 'addressed' from its first message while the
   grandfathered rooms stay 'legacy' and nobody goes silent on deploy.")

(define agent/wake-room
  (lambda
    (room)
    (let*
      ((st (agent/state-for room))
        (id (as-str (car st)))
        (f (cdr st))
        (sid (as-str (dict-get f "sid")))
        (cur (as-str (dict-get f "cursor")))
        (all (agent/room-msgs room)))
      (if
        (null? all)
        (string-append room ": empty")
        (if
          (string-eq cur "")
          (seq
            (update-field
              (quote agent-state)
              id
              "cursor"
              (agent/last-id all))
            (update-field (quote agent-state) id "fails" "")
            (string-append room ": init-quiet"))
          (let
            ((newm (agent/after all cur)))
            (if
              (null? newm)
              (string-append room ": quiet")
              (let
                ((wid (agent/wake-id room cur)))
                (if
                  (string-eq (agent/find-wake all wid) "")
                  (let*
                    ((talk (agent/notbot newm ()))
                     (trig
                       (if
                         (agent/addressed-room? room)
                         (agent/addressed-to-me newm)
                         talk)))
                    (if
                      (null? trig)
                      (if
                        (null? talk)
                        (seq
                          (update-field
                            (quote agent-state)
                            id
                            "cursor"
                            (agent/last-id all))
                          (update-field (quote agent-state) id "fails" "")
                          (string-append room ": quiet-self"))
                        (seq
                          (update-field (quote agent-state) id "fails" "")
                          (string-append
                            room
                            ": holding "
                            (as-str (length talk))
                            " unaddressed (tier 0 - recorded, no turn)")))
                        (let*
                        ((noted (agent/notify-talk room talk))
                          (transcript (agent/join talk ""))
                          (tl (string-length transcript))
                          (body
                            (if
                              (> tl 3000)
                              (substring transcript (- tl 3000) 3000)
                              transcript))
                          (prompt
                            (string-append
                              "You are "
                              (agent/identity)
                              ", resident agent of room "
                              room
                              " in this Pricklypear habitat. Messages since you last looked:\n"
                              body
                              "\nReply with ONE short plain-text room message addressed to the people in it. You have tools if you need to check facts, but keep it to one reply. If nothing needs a reply, reply exactly NO-REPLY.")))
                        (let
                          ((reply (as-str (agent-say sid prompt 4))))
                          (if
                            (agent/fail? reply)
                            (let
                              ((fails
                                (string-append (as-str (dict-get f "fails")) "x")))
                              (if
                                (> (string-length fails) 2)
                                (seq
                                  (update-field (quote agent-state) id "fails" "")
                                  (update-field
                                    (quote agent-state)
                                    id
                                    "cursor"
                                    (agent/last-id all))
                                  (guard
                                    (lambda (_e) "")
                                    (let
                                      ((fresh
                                         (agent-session-new
                                           (ai/seed+verse-range agent/seed "Josh" 24 15 15))))
                                      (update-field (quote agent-state) id "sid" fresh)))
                                  (string-append
                                    (agent/notify
                                      (string-append room ": wake quarantined")
                                      (string-append
                                        "3 consecutive failures; skipping to "
                                        (agent/last-id all)
                                        " - last: "
                                        (agent/clamp reply 160)))
                                    room
                                    ": quarantined after 3 failures"))
                                (seq
                                  (update-field (quote agent-state) id "fails" fails)
                                  (string-append
                                    (agent/notify
                                      (string-append room ": wake failed")
                                      (agent/clamp reply 200))
                                    room
                                    ": provider failed - "
                                    (agent/clamp reply 160)))))
                            (if
                              (agent/has? reply "NO-REPLY" 0)
                              (seq
                                (update-field
                                  (quote agent-state)
                                  id
                                  "cursor"
                                  (agent/last-id all))
                                (update-field (quote agent-state) id "fails" "")
                                (string-append room ": nothing to say"))
                              (let
                                ((nid
                                  (create
                                    (quote chat-message)
                                    (dict-set*
                                      "{}"
                                      (list
                                        "room_id"
                                        room
                                        "from"
                                        (agent/identity)
                                        "body"
                                        (agent/clamp reply 3900)
                                        "created_at"
                                        (chat/timestamp)
                                        "wake_id"
                                        wid)))))
                                (seq
                                  (update-field
                                    (quote agent-state)
                                    id
                                    "cursor"
                                    (agent/last-id all))
                                  (update-field (quote agent-state) id "fails" "")
                                  (string-append
                                    room
                                    ": posted"
                                    (if
                                      (string-eq noted "")
                                      ""
                                      (string-append " [" noted "]")))))))))))
                  (seq
                    (update-field
                      (quote agent-state)
                      id
                      "cursor"
                      (agent/last-id all))
                    (update-field (quote agent-state) id "fails" "")
                    (string-append room ": replay-quiet")))))))))))

;; ---------- identities: parameterization, provisioning, tool namespace ----------

(define agent/identity
  (lambda
    ()
    (let
      ((me
         (guard
           (lambda (_e) "")
           (as-str (whoami)))))
      (if (or (blank? me) (string-eq me "anonymous"))
        agent/bot
        me)))
  "Active agent identity: (whoami) when authenticated, falling back to agent/bot.")

(define agent/tool-name
  (lambda
    (bot tool)
    (let ((b (string-trim (as-str bot)))
          (t (string-trim (as-str tool))))
      (if (or (blank? b) (blank? t))
        (error "agent/tool-name: bot and tool must be non-blank")
        (if (string-contains? t "/")
          (error "agent/tool-name: tool name must not contain /")
          (string-append b "/" t)))))
  "Canonical per-agent tool namespace <bot>/<tool> on the agent's personal branch.")

(define agent/provision
  (lambda
    (parent label)
    (let ((p (string-trim (as-str parent)))
          (lbl (if (blank? (as-str label)) "agent" (string-trim (as-str label)))))
      (if (blank? p)
        (error "agent/provision: parent username required")
        (let ((uid (as-str (create-agent p))))
          (if (or (blank? uid) (string-starts-with? uid "create-agent:"))
            (error "failed" uid)
            (let* ((tok (as-str (issue-token uid lbl)))
                   (uname (string-append p "/agent"))
                   (branch (string-append uname "/personal")))
              (dict-set*
                "{}"
                (list
                  "user_id" uid
                  "username" uname
                  "branch" branch
                  "label" lbl
                  "token" tok))))))))
  "One-step bot provisioning (admin only via create-agent + issue-token): creates <parent>/agent, validates create-agent return string before issuing a token, and names its personal branch.")

(define agent/rotate-token
  (lambda
    (credential-id)
    (let ((cid (string-trim (as-str credential-id))))
      (if (blank? cid)
        (error "agent/rotate-token: credential-id required")
        (rotate-token cid))))
  "Rotate an agent API token by credential id (returns new raw token once).")

;; ---------- rooms: space membership + author-verified scan ----------

(define agent/room-space
  (lambda
    (room)
    (let ((r (string-trim (as-str room))))
      (if (string-eq r "lobby")
        "chat-lobby"
        (string-append "room-" r))))
  "Canonical shared data space name for a room.")

(define agent/room-ensure-space
  (lambda
    (room open?)
    (let ((sp (agent/room-space room)))
      (seq
        (if (not (space-exists? sp))
          (if open?
            (space-create sp "open")
            (space-create sp))
          "")
        (space-admit (quote chat-message) sp)
        sp)))
  "Ensure a room's shared data space exists (member-gated or open) and admits chat-message.")

(define agent/room-add-member
  (lambda (room user)
    (space-add-member (agent/room-space room) (as-str user)))
  "Add a user or bot to a member-gated room space.")

(define agent/room-remove-member
  (lambda (room user)
    (space-remove-member (agent/room-space room) (as-str user)))
  "Remove a user or bot from a member-gated room space.")

(define agent/room-members
  (lambda (room)
    (space-members (agent/room-space room)))
  "List members of a room's shared data space.")

(define agent/room-msgs-author
  (lambda
    (room)
    (find-rows-author (quote chat-message) "room_id" room))
  "All chat-message rows for room as [id author fields] triples with verified DB author (fail-closed: never falls back to caller-written from).")

(define agent/after-author
  (lambda
    (xs marker)
    (if (blank? (as-str marker))
      xs
      (if (null? xs)
        ()
        (if (string-eq (as-str (car (car xs))) (as-str marker))
          (cdr xs)
          (agent/after-author (cdr xs) marker)))))
  "Author-triples strictly after marker (all rows when marker is blank).")

(define agent/room-scan
  (lambda
    (room cursor)
    (let* ((all (agent/room-msgs-author room))
           (fresh (agent/after-author all cursor))
           (records
             (list/map
               (lambda (t)
                 (let ((id (as-str (car t)))
                       (author (as-str (nth t 1)))
                       (fields (nth t 2)))
                   (list id author (as-str (dict-get fields "wake_id")) fields)))
               fresh)))
      (agent/reverse records ())))
  "Scan room since cursor; returns rows newest-first as (id author wake-id fields) with verified DB author and wake_id intact.")

;; ---------- tool-loop: session rotation + tool proposal push trigger ----------

(define agent/rotate-session
  (lambda
    (room)
    (let* ((st (agent/state-for room))
           (id (as-str (car st)))
           (fresh
             (agent-session-new
               (ai/seed+verse-range agent/seed "Josh" 24 15 15))))
      (seq
        (update-field (quote agent-state) id "sid" fresh)
        (update-field (quote agent-state) id "fails" "")
        fresh)))
  "Mint a fresh ai_store session for room and clear its failure counter (recovers from context overflow).")

(define agent/propose-tool
  (lambda
    (name branch summary)
    (let ((nm (string-trim (as-str name)))
          (br (string-trim (as-str branch)))
          (sum (string-trim (as-str summary))))
      (if (or (blank? nm) (blank? br))
        (error "agent/propose-tool: name and branch required")
        (let* ((pid
                 (create
                   (quote tool-proposal)
                   (dict-set*
                     "{}"
                     (list
                       "name" nm
                       "branch" br
                       "summary" sum
                       "author" (agent/identity)
                       "status" "pending"
                       "created_at" (chat/timestamp)))))
               (noted
                 (agent/notify
                   (string-append "tool proposal: " nm)
                   (string-append br " — " sum))))
          (list pid noted)))))
  "Propose an agent-authored tool on the agent's branch for human promote review and push an ntfy notification; never promotes to system/main.")

;; ---------- glochid-pairing: shared transcript + verified-author call/result ----------

(define agent/post-message
  (lambda
    (room body turn to)
    (let* ((base
             (dict-set*
               "{}"
               (list
                 "room_id" (as-str room)
                 "from" (agent/identity)
                 "body" (agent/clamp (as-str body) 3900)
                 "created_at" (chat/timestamp))))
           (fields
             (if (and (or (equal? turn #t) (string-eq (as-str turn) "true"))
                      (not (blank? (as-str to))))
               (dict-set* base (list "turn" "true" "to" (as-str to)))
               base)))
      (create (quote chat-message) fields)))
  "Shared room post helper for either residence (native or glochid); stamps turn/to only when explicitly requested.")

(define agent/glochid-call
  (lambda
    (node tool args-json)
    (create
      (quote glochid-call)
      (dict-set*
        "{}"
        (list
          "node" (as-str node)
          "tool" (as-str tool)
          "args" (as-str args-json)
          "from" (agent/identity)
          "created_at" (chat/timestamp)))))
  "Append one glochid-call row targeting node (append-only, idempotent by call id).")

(define agent/glochid-result-for
  (lambda
    (call-id)
    (let ((hits
            (find-rows-author (quote glochid-result) "call_id" (as-str call-id))))
      (if (null? hits) () (car hits))))
  "First verified-author glochid-result triple [id author fields] for call-id, or ().")

(define agent/glochid-pending
  (lambda
    (node)
    (let ((calls (find-rows-author (quote glochid-call) "node" (as-str node))))
      (list/filter
        (lambda (c) (null? (agent/glochid-result-for (car c))))
        calls)))
  "Unanswered glochid-call triples [id verified-author fields] for node; skips any call that already has a result row.")

(define agent/glochid-answer
  (lambda
    (call-id ok? exit-code output)
    (let ((existing (agent/glochid-result-for call-id)))
      (if (not (null? existing))
        (as-str (car existing))
        (create
          (quote glochid-result)
          (dict-set*
            "{}"
            (list
              "call_id" (as-str call-id)
              "ok" (if ok? "true" "false")
              "exit_code" (as-str exit-code)
              "output" (agent/clamp (as-str output) 8192)
              "created_at" (chat/timestamp)))))))
  "Idempotently append one glochid-result row keyed by call_id; returns existing result id if already answered.")

(define agent/glochid-secret-path?
  (lambda
    (path)
    (let ((p (string-downcase (string-trim (as-str path)))))
      (or (blank? p)
          (string-contains? p "..")
          (string-contains? p "env-")
          (string-contains? p ".env")
          (string-contains? p "secret")
          (string-contains? p "id_rsa")
          (string-contains? p "id_ed25519")
          (string-contains? p ".ssh/")
          (string-contains? p "/etc/shadow")
          (string-contains? p "credentials"))))
  "True when a path looks secret or traverses parent directories (denied on fs.read).")

(define agent/shell-metachar?
  (lambda
    (cmd)
    (let ((s (as-str cmd)))
      (or (string-contains? s ";")
          (string-contains? s "&")
          (string-contains? s "|")
          (string-contains? s "$")
          (string-contains? s "`")
          (string-contains? s ">")
          (string-contains? s "<")
          (string-contains? s "(")
          (string-contains? s ")")
          (string-contains? s "\n")
          (string-contains? s "\r"))))
  "True when cmd contains any shell metacharacter or newline injection.")

(define agent/prefix-match-loop
  (lambda
    (cmd prefixes)
    (cond
      ((null? prefixes) #f)
      ((let ((p (string-trim (as-str (car prefixes)))))
         (and (not (blank? p))
              (or (string-eq cmd p)
                  (string-starts-with? cmd (string-append p " ")))))
       #t)
      (else (agent/prefix-match-loop cmd (cdr prefixes)))))
  "Exact command match or word-boundary prefix match against allowlist.")

(define agent/prefix-match?
  (lambda
    (cmd prefixes)
    (let ((c (string-trim (as-str cmd))))
      (if (or (blank? c) (agent/shell-metachar? c))
        #f
        (agent/prefix-match-loop c prefixes))))
  "True when cmd contains no shell metacharacters and matches an allowlisted command exactly or on a space boundary.")

(define agent/glochid-allowed?
  (lambda
    (verified-author tool target owners agents shell-prefixes)
    (let ((a (string-trim (as-str verified-author)))
          (t (string-trim (as-str tool)))
          (arg (string-trim (as-str target))))
      (cond
        ((blank? a) #f)
        ((member a owners) #t)
        ((not (member a agents)) #f)
        ((string-eq t "fs.read") (not (agent/glochid-secret-path? arg)))
        ((string-eq t "shell") (agent/prefix-match? arg shell-prefixes))
        (else #f))))
  "Strictly default-deny glochid ACL bound to the VERIFIED DB author (never caller-written from): owners full; listed agents restricted to non-secret fs.read and metacharacter-free allowlisted shell prefixes; any unlisted caller denied.")
