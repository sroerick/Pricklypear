;; package triage -- work triage: the read-plan-act pass over the board.
;; Spec: borge/work-triage.borg (triage-pass, issue-board-bridge,
;; shared-ledger, unification-handoff).
;;
;; The pass is a PURE planner plus a reply/act layer:
;;   triage/plan        -> four-slot plan (placements, flags, links, closes)
;;   triage/stream-for  -> stream placement rule (AUTO < KERNEL < FACES)
;;   triage/report-line -> ONE lobby line listing every entry with its ref
;;   triage/mutations   -> writes derived strictly from plan entries
;;   triage/apply-with  -> execute mutations through plan-only handlers
;;   triage/apply       -> live ACT step wired to kanban/link/notes
;;
;; A stuck card (open >3 days since newest data-history version) is FLAGGED
;; on the report and keeps its column; the planner never parks it to hide
;; staleness, and PARKED cards are deliberately not moving.
;;
;; The issue-board bridge is an EDGE (kind tracks) from the issue node to
;; the card node. triage/bridge-ref renders linked:<card> for a reader who
;; can resolve the edge and literal unlinked for a dangling to-path, never
;; an error. shared-ledger names the ONE live ledger convention (the Board's
;; kind-tagged issue cards) and records the per-garden notes/issues outline
;; as retired. unification-handoff reads ONE source for cards and issue
;; nodes alike: the effective pipeline (the list's columns, else the global
;; default).

(package triage
  (requires std todo notes kanban)
  (export
    triage/terminal-states
    triage/parked-states
    triage/pipeline-default
    triage/mem?
    triage/join
    triage/len
    triage/get
    triage/get-str
    triage/truthy?
    triage/date-prefix
    triage/card-state
    triage/open?
    triage/parked?
    triage/last-activity
    triage/stale?
    triage/placed?
    triage/placement
    triage/stream-for
    triage/entry
    triage/entry-text
    triage/collect
    triage/place-entries
    triage/flag-entries
    triage/bridge-edge
    triage/edge?
    triage/edge-from
    triage/edge-matches-issue?
    triage/edge-target
    triage/card-by-id
    triage/bridge-ref
    triage/linked?
    triage/link-entries
    triage/close-entries
    triage/plan
    triage/plan-part
    triage/plan-entries
    triage/entries-with-op
    triage/mutations
    triage/report-line
    triage/apply-with
    triage/apply
    triage/pipeline
    triage/columns-for-list
    triage/ids-in
    triage/off-pipeline
    triage/board
    triage/column-ids
    triage/ledger-conventions
    triage/ledger-live
    triage/ledger-retired
    triage/ledger-ok?
    triage/ledger-line
    triage/path-id
    triage/normalize-row
    triage/card-row
    triage/with-history
    triage/all-cards
    triage/cards
    triage/issue-cards
    triage/out-links
    triage/bridge-edges
    triage/edges-of
    triage/pass-plan))

(define triage/terminal-states
  (lambda ()
    "Card states that are closed: never placed, never flagged, never moved."
    (list "DONE" "CANCELLED" "ARCHIVED")))

(define triage/parked-states
  (lambda ()
    "States deliberately not flowing: placed on the pipeline, never flagged stuck."
    (list "PARKED")))

(define triage/pipeline-default
  (lambda ()
    "The global default pipeline: the 09-03 board triage convention."
    (list
      "SPEC" "CODE" "LOGIC-REVIEW" "UI-REVIEW" "HUMAN-REVIEW" "DONE" "PARKED")))

(define triage/mem?
  (lambda (x l)
    "Is x (stringified) a member of the string list l."
    (if (null? l)
      #f
      (if (string-eq (as-str x) (as-str (car l)))
        #t
        (triage/mem? x (cdr l))))))

(define triage/join
  (lambda (sep parts)
    "Join the stringified parts with sep."
    (if (null? parts)
      ""
      (if (null? (cdr parts))
        (as-str (car parts))
        (string-append
          (as-str (car parts))
          sep
          (triage/join sep (cdr parts)))))))

(define triage/len
  (lambda (l)
    "Length of list l."
    (count l)))

(define triage/get
  (lambda (obj k)
    "Safe dict-get that returns () when obj is null."
    (if (null? obj) () (dict-get obj k))))

(define triage/get-str
  (lambda (obj k)
    "Safe string field lookup: missing or null yields empty string."
    (let ((v (triage/get obj k)))
      (if (null? v) "" (as-str v)))))

(define triage/truthy?
  (lambda (v)
    "True when v represents boolean true (#t, true, yes, 1)."
    (if (null? v)
      #f
      (let ((s (string-downcase (string-trim (as-str v)))))
        (or (string-eq s "true")
            (string-eq s "#t")
            (string-eq s "yes")
            (string-eq s "1"))))))

(define triage/date-prefix
  (lambda (s)
    "The YYYY-MM-DD prefix of a timestamp (uniform dates compare lexicographically)."
    (let ((t (as-str s)))
      (if (>= (string-length t) 10) (substring t 0 10) t))))

(define triage/card-state
  (lambda (card)
    "The row's state name (empty when it names no pipeline column)."
    (triage/get-str card "state")))

(define triage/open?
  (lambda (card)
    "Open row? Anything outside the terminal set still flows."
    (not (triage/mem? (triage/card-state card) (triage/terminal-states)))))

(define triage/parked?
  (lambda (card)
    "Parked row? Deliberately not moving, so never flagged as stuck."
    (triage/mem? (triage/card-state card) (triage/parked-states))))

(define triage/last-activity
  (lambda (card)
    "Newest activity timestamp for card: newest data-history version first,
     then updated_at, then created_at."
    (let ((ha (triage/get-str card "history_at")))
      (if (not (string-eq ha ""))
        ha
        (let ((raw-h (triage/get card "history")))
          (let ((hist (if (null? raw-h)
                        ()
                        (if (string? raw-h)
                          (if (string-eq (string-trim raw-h) "")
                            ()
                            (json-parse raw-h))
                          raw-h))))
            (let ((hts (if (and (not (null? hist)) (pair? hist))
                         (triage/get-str (car hist) "created_at")
                         "")))
              (if (not (string-eq hts ""))
                hts
                (let ((ua (triage/get-str card "updated_at")))
                  (if (not (string-eq ua ""))
                    ua
                    (triage/get-str card "created_at")))))))))))

(define triage/stale?
  (lambda (card threshold)
    "Stuck: open, not parked, and newest activity is at or before threshold."
    (if (or (not (triage/open? card)) (triage/parked? card))
      #f
      (let ((ts (triage/last-activity card)))
        (if (string-eq ts "")
          #f
          (string<=? (triage/date-prefix ts) (triage/date-prefix threshold)))))))

(define triage/placed?
  (lambda (cols card)
    "Does the row already name a column of the effective pipeline?"
    (triage/mem? (triage/card-state card) cols)))

(define triage/placement
  (lambda (cols card)
    "The column an unplaced row lands in (the pipeline head), or () when it
     already names a pipeline column."
    (if (triage/placed? cols card) () (car cols))))

(define triage/stream-for
  (lambda (card)
    "STREAM PLACEMENT RULE (workstreams.borg stream-pipelines):
     AUTO when kind in {BUG, CLEANUP, SMELL, DOCS}, no UI surface,
     machine-checkable acceptance, and no schema migration;
     KERNEL when non-UI high-blast-radius (migrations, auth, store, promote);
     FACES whenever routes/rendering/interaction change or when in doubt
     (AUTO < KERNEL < FACES)."
    (let ((surface (string-downcase (triage/get-str card "surface")))
          (blast (string-downcase (triage/get-str card "blast")))
          (area (string-downcase (triage/get-str card "area")))
          (kind (string-upcase (triage/get-str card "kind")))
          (ui? (triage/truthy? (triage/get card "ui")))
          (mig? (triage/truthy? (triage/get card "migration")))
          (checkable? (triage/truthy? (triage/get card "machine_checkable"))))
      (if (or ui?
              (triage/mem? surface (list "ui" "faces" "routes" "render" "rendering" "interaction")))
        "FACES"
        (if (or mig?
                (triage/mem? blast (list "migration" "migrations" "auth" "store" "promote" "kernel"))
                (triage/mem? area (list "migration" "migrations" "auth" "store" "promote" "kernel")))
          "KERNEL"
          (if (and checkable?
                   (triage/mem? kind (list "BUG" "CLEANUP" "SMELL" "DOCS")))
            "AUTO"
            "FACES"))))))

(define triage/entry
  (lambda (op ref detail)
    "One plan entry: op (move | flag | link | close), the ref it acts on,
     and the human detail the report prints."
    (dict-set*
      "{}"
      (list "op" (as-str op) "ref" (as-str ref) "detail" (as-str detail)))))

(define triage/entry-text
  (lambda (e)
    "One entry as 'move c1 (TODO->SPEC)' -- the lobby-line unit."
    (string-append
      (triage/get-str e "op")
      " "
      (triage/get-str e "ref")
      " ("
      (triage/get-str e "detail")
      ")")))

(define triage/collect
  (lambda (f l)
    "The non-empty results of f over l, preserving input order."
    (reverse
      (list/foldl
        (lambda (acc x)
          (let ((r (f x)))
            (if (null? r) acc (cons r acc))))
        (list)
        l))))

(define triage/place-entries
  (lambda (cols cards)
    "One move entry per open, non-parked row that names no pipeline column."
    (if (null? cols)
      (list)
      (triage/collect
        (lambda (c)
          (if (and (triage/open? c) (not (triage/parked? c)))
            (let ((to (triage/placement cols c)))
              (if (null? to)
                ()
                (let ((from (triage/card-state c))
                      (stream (triage/stream-for c)))
                  (dict-set*
                    (triage/entry
                      "move"
                      (triage/get-str c "id")
                      (string-append
                        (if (string-eq from "") "intake" from)
                        "->"
                        (as-str to)))
                    (list "col" (as-str to) "stream" stream)))))
            ()))
        cards))))

(define triage/flag-entries
  (lambda (cards threshold)
    "One flag entry per open, non-parked row older than threshold.
     A flag is not a write: the stuck card keeps its column."
    (triage/collect
      (lambda (c)
        (if (triage/stale? c threshold)
          (triage/entry "flag" (triage/get-str c "id") "stale")
          ()))
      cards)))

(define triage/bridge-edge
  (lambda (issue-id card-id)
    "The triager-owned edge that joins an issue to its card."
    (dict-set*
      "{}"
      (list "from" (as-str issue-id) "to" (as-str card-id) "kind" "tracks"))))

(define triage/edge?
  (lambda (e)
    "Is e a tracks edge?"
    (string-eq (triage/get-str e "kind") "tracks")))

(define triage/edge-from
  (lambda (e)
    "The source issue id/path of an edge: explicit from, else prefix before .lnk. in path."
    (let ((f (triage/get-str e "from")))
      (if (not (string-eq f ""))
        f
        (let ((p (triage/get-str e "path")))
          (if (string-eq p "")
            ""
            (let ((parts (string-split p ".lnk.")))
              (if (> (count parts) 1) (car parts) ""))))))))

(define triage/edge-matches-issue?
  (lambda (e issue-or-id)
    "True when edge e is a tracks edge originating at issue-or-id (matching
     explicit from, path prefix before .lnk., or normalized path tail)."
    (if (not (triage/edge? e))
      #f
      (let ((ef (triage/edge-from e)))
        (if (string-eq ef "")
          #f
          (let ((did (triage/get-str issue-or-id "id"))
                (dpath (triage/get-str issue-or-id "path")))
            (let ((id (if (not (string-eq did ""))
                        did
                        (if (not (string-eq dpath ""))
                          (triage/path-id dpath)
                          (as-str issue-or-id))))
                  (ipath dpath))
              (or (and (not (string-eq id "")) (string-eq ef id))
                  (and (not (string-eq ipath "")) (string-eq ef ipath))
                  (and (not (string-eq id ""))
                       (string-contains? ef ".")
                       (string-eq (triage/path-id ef) (triage/path-id id)))))))))))

(define triage/edge-target
  (lambda (e)
    "The to-path/id of an edge (empty when the body carries none)."
    (triage/get-str e "to")))

(define triage/card-by-id
  (lambda (cards id)
    "The row matching id, path, or path-tail id, or () -- a miss is a value, not an error."
    (let ((needle (as-str id)))
      (if (string-eq needle "")
        ()
        (let ((tail (if (string-contains? needle ".") (triage/path-id needle) needle)))
          (let ((hit
                  (list/filter
                    (lambda (c)
                      (or (string-eq (triage/get-str c "id") needle)
                          (and (not (string-eq tail ""))
                               (string-eq (triage/get-str c "id") tail))
                          (let ((p (triage/get-str c "path")))
                            (and (not (string-eq p "")) (string-eq p needle)))))
                    cards)))
            (if (null? hit) () (car hit))))))))

(define triage/bridge-ref
  (lambda (e cards)
    "How an edge renders for its owner: linked:<card> when the to-path
     resolves, the literal unlinked when it dangles. Never errors -- a
     deleted card or dangling out-links edge leaves unlinked."
    (if (null? e)
      "unlinked"
      (let ((status (triage/get-str e "status"))
            (target (triage/edge-target e)))
        (if (string-eq status "dangling")
          "unlinked"
          (let ((hit (triage/card-by-id cards target)))
            (if (not (null? hit))
              (string-append "linked:" (triage/get-str hit "id"))
              (if (and (string-eq status "resolved") (not (string-eq target "")))
                (string-append "linked:" target)
                "unlinked"))))))))

(define triage/linked?
  (lambda (edges issue-or-id)
    "Does a tracks edge already join this issue (by id or path)?"
    (if (null? edges)
      #f
      (if (triage/edge-matches-issue? (car edges) issue-or-id)
        #t
        (triage/linked? (cdr edges) issue-or-id)))))

(define triage/link-entries
  (lambda (edges cards issues)
    "One link entry per OPEN issue that names a live card (field card_id) and
     has no tracks edge yet -- the join the pass writes."
    (triage/collect
      (lambda (i)
        (if (triage/open? i)
          (let ((id (triage/get-str i "id"))
                (cid (triage/get-str i "card_id")))
            (if (or (string-eq id "")
                    (string-eq cid "")
                    (null? (triage/card-by-id cards cid))
                    (triage/linked? edges i))
              ()
              (dict-set*
                (triage/entry "link" id (string-append "to " cid))
                (list "to" cid))))
          ()))
      issues)))

(define triage/close-entries
  (lambda (edges cards issues)
    "One close entry per OPEN issue whose tracks edge points at a DONE card:
     a DONE card plus a tracks edge resolves the issue in the SAME pass."
    (triage/collect
      (lambda (i)
        (let ((id (triage/get-str i "id")))
          (if (triage/open? i)
            (let ((from
                    (list/filter
                      (lambda (e) (triage/edge-matches-issue? e i))
                      edges)))
              (let ((done
                      (list/filter
                        (lambda (e)
                          (let ((hit (triage/card-by-id cards (triage/edge-target e))))
                            (if (null? hit)
                              #f
                              (string-eq (triage/card-state hit) "DONE"))))
                        from)))
                (if (null? done)
                  ()
                  (let ((hit (triage/card-by-id cards (triage/edge-target (car done)))))
                    (let ((cid (triage/get-str hit "id")))
                      (dict-set*
                        (triage/entry
                          "close"
                          id
                          (string-append "card " cid " DONE"))
                        (list "card_id" cid)))))))
            ())))
      issues)))

(define triage/plan
  (lambda (cards cols issues edges threshold)
    "The PURE planner: placements + flags + links + closes as a four-slot plan
     (the act order). Each entry names its op, its ref and its detail.
     Reads only -- the act step follows the plan entry, never off-plan."
    (list
      (triage/place-entries cols cards)
      (triage/flag-entries cards threshold)
      (triage/link-entries edges cards issues)
      (triage/close-entries edges cards issues))))

(define triage/plan-part
  (lambda (plan k)
    "One plan group by name: placements | flags | links | closes."
    (if (string-eq (as-str k) "placements")
      (car plan)
      (let ((rest (cdr plan)))
        (if (string-eq (as-str k) "flags")
          (car rest)
          (let ((rest2 (cdr rest)))
            (if (string-eq (as-str k) "links") (car rest2) (car (cdr rest2)))))))))

(define triage/plan-entries
  (lambda (plan)
    "Every plan entry in act order: placements, flags, links, closes."
    (append
      (triage/plan-part plan "placements")
      (append
        (triage/plan-part plan "flags")
        (append
          (triage/plan-part plan "links")
          (triage/plan-part plan "closes"))))))

(define triage/entries-with-op
  (lambda (plan op)
    "The plan entries carrying one op (move | flag | link | close)."
    (list/filter
      (lambda (e) (string-eq (triage/get-str e "op") (as-str op)))
      (triage/plan-entries plan))))

(define triage/mutations
  (lambda (plan)
    "The writes the act step may perform: every plan entry except a flag, one
     mutation per entry, in plan order. No card moves without a plan entry."
    (list/filter
      (lambda (e) (not (string-eq (triage/get-str e "op") "flag")))
      (triage/plan-entries plan))))

(define triage/report-line
  (lambda (plan)
    "ONE consolidated lobby line listing every move, flag, link and close
     with its ref -- the worklog convention of spec_standup_v2."
    (let ((entries (triage/plan-entries plan)))
      (if (null? entries)
        "triage: nothing to do -- board placed, nothing stuck, no closed links"
        (string-append
          "triage: "
          (triage/join " · " (list/map triage/entry-text entries)))))))

(define triage/apply-with
  (lambda (plan move-fn link-fn close-fn)
    "Execute mutations derived strictly from plan entries (never flags, never
     off-plan) via caller-supplied move/link/close handlers."
    (list/map
      (lambda (e)
        (let ((op (triage/get-str e "op"))
              (ref (triage/get-str e "ref")))
          (if (string-eq op "move")
            (move-fn ref (triage/get-str e "col") e)
            (if (string-eq op "link")
              (link-fn ref (triage/get-str e "to") e)
              (if (string-eq op "close")
                (close-fn ref e)
                ())))))
      (triage/mutations plan))))

(define triage/apply
  (lambda (plan)
    "Live ACT step: kanban/move-card for placements, link for new edges,
     notes/issues/resolve (or card-resolve) for closes. Flags never write."
    (triage/apply-with
      plan
      (lambda (id col _e) (kanban/move-card id col 0))
      (lambda (from-id to-id _e)
        (link
          (if (string-contains? from-id ".") from-id (node-path (quote todo-item) from-id))
          (if (string-contains? to-id ".") to-id (node-path (quote todo-item) to-id))
          "tracks"
          "tracks"))
      (lambda (id _e)
        (if (null? (todo/item/get id))
          (notes/issues/resolve id)
          (notes/issues/card-resolve id))))))

(define triage/pipeline
  (lambda (cols)
    "The EFFECTIVE pipeline for a work item: the list's own placed columns
     (excluding blank and unplaced intake 'TODO' slots), else the global
     default. One source for cards and issue nodes alike."
    (let ((clean (list/filter
                   (lambda (c)
                     (let ((s (string-trim (as-str c))))
                       (and (not (string-eq s ""))
                            (not (string-eq (string-upcase s) "TODO")))))
                   cols)))
      (if (null? clean) (triage/pipeline-default) clean))))

(define triage/columns-for-list
  (lambda (list-id)
    "Effective pipeline for list-id from todo/state/columns-for-list."
    (triage/pipeline (todo/state/columns-for-list (as-str list-id)))))

(define triage/ids-in
  (lambda (items col)
    "Ids of the rows whose state names column col (cards AND issue nodes)."
    (list/map
      (lambda (i) (triage/get-str i "id"))
      (list/filter
        (lambda (i) (string-eq (triage/card-state i) (as-str col)))
        items))))

(define triage/off-pipeline
  (lambda (cols items)
    "Ids that name no pipeline column: the other bucket, never hidden."
    (let ((eff (triage/pipeline cols)))
      (list/map
        (lambda (i) (triage/get-str i "id"))
        (list/filter
          (lambda (i) (not (triage/placed? eff i)))
          items)))))

(define triage/board
  (lambda (cols items)
    "The board projection: one (column . ids) row per pipeline column, empty
     columns dropped. An issue node that references the pipeline renders in
     its column like any card."
    (list/filter
      (lambda (row) (not (null? (cdr row))))
      (list/map
        (lambda (c) (cons (as-str c) (triage/ids-in items c)))
        (triage/pipeline cols)))))

(define triage/column-ids
  (lambda (board col)
    "The ids in one board column (() when the column is empty)."
    (let ((hit
            (list/filter
              (lambda (row) (string-eq (as-str (car row)) (as-str col)))
              board)))
      (if (null? hit) () (cdr (car hit))))))

(define triage/ledger-conventions
  (lambda ()
    "The ledger-convention census after the shared-ledger decision: the
     Board's kind-tagged issue cards are the ONE live ledger; the per-garden
     notes/issues outline is the retired archive -- still readable, never a
     second write target."
    (list
      (list "board-issue-cards" "live")
      (list "notes/issues-archive" "retired"))))

(define triage/ledger-live
  (lambda ()
    "The conventions recorded live (must be exactly one)."
    (list/filter
      (lambda (row) (string-eq (as-str (car (cdr row))) "live"))
      (triage/ledger-conventions))))

(define triage/ledger-retired
  (lambda ()
    "The conventions recorded as retired."
    (list/filter
      (lambda (row) (string-eq (as-str (car (cdr row))) "retired"))
      (triage/ledger-conventions))))

(define triage/ledger-ok?
  (lambda ()
    "Exactly one live ledger convention and at least one recorded retired."
    (and
      (= (count (triage/ledger-live)) 1)
      (>= (count (triage/ledger-retired)) 1))))

(define triage/ledger-line
  (lambda ()
    "One line naming every ledger convention and its status."
    (triage/join
      " · "
      (list/map
        (lambda (row)
          (string-append (as-str (car row)) "=" (as-str (car (cdr row)))))
        (triage/ledger-conventions)))))

(define triage/path-id
  (lambda (p)
    "Extract logical item id from a stored node path: last dot segment,
     redashing 32-char undashed UUIDs (mirrors todo/tree/path-id)."
    (let ((s (as-str p)))
      (if (string-eq s "")
        ""
        (let ((parts (string-split s ".")))
          (let ((tail (car (reverse parts))))
            (if (= (string-length tail) 32)
              (string-append
                (substring tail 0 8) "-"
                (substring tail 8 4) "-"
                (substring tail 12 4) "-"
                (substring tail 16 4) "-"
                (substring tail 20 12))
              tail)))))))

(define triage/normalize-row
  (lambda (id b path ca ua)
    "Build normalized planner row dict from id, body fields b, path, created_at, updated_at."
    (dict-set*
      "{}"
      (list
        "id" id
        "state" (triage/get-str b "state")
        "kind" (triage/get-str b "kind")
        "list_id" (triage/get-str b "list_id")
        "card_id" (triage/get-str b "card_id")
        "path" path
        "created_at" ca
        "updated_at" ua
        "history_at" (triage/get-str b "history_at")
        "ui" (triage/get-str b "ui")
        "surface" (triage/get-str b "surface")
        "migration" (triage/get-str b "migration")
        "blast" (triage/get-str b "blast")
        "area" (triage/get-str b "area")
        "machine_checkable" (triage/get-str b "machine_checkable")))))

(define triage/card-row
  (lambda (n)
    "Normalize a todo-item row ((id . fields) pair, tree/list node JSON, or
     flat dict) into the planner row. Never assumes find-rows fields carry id."
    (if (and (pair? n) (not (pair? (car n))))
      (let ((id (as-str (car n)))
            (b (cdr n)))
        (triage/normalize-row
          id b
          (triage/get-str b "path")
          (triage/get-str b "created_at")
          (triage/get-str b "updated_at")))
      (let ((has-body (not (null? (triage/get n "body")))))
        (let ((b (if has-body (triage/get n "body") n))
              (path (triage/get-str n "path")))
          (let ((id (if has-body
                      (if (not (string-eq path ""))
                        (triage/path-id path)
                        (let ((bi (triage/get-str b "id")))
                          (if (not (string-eq bi "")) bi (triage/get-str n "id"))))
                      (triage/get-str n "id")))
                (ca (let ((nc (triage/get-str n "created_at")))
                      (if (not (string-eq nc "")) nc (triage/get-str b "created_at"))))
                (ua (let ((nu (triage/get-str n "updated_at")))
                      (if (not (string-eq nu "")) nu (triage/get-str b "updated_at")))))
            (triage/normalize-row id b path ca ua)))))))

(define triage/with-history
  (lambda (card)
    "Attach newest data-history version timestamp onto card when available."
    (let ((id (triage/get-str card "id")))
      (if (string-eq id "")
        card
        (let ((raw (data-history (quote todo-item) id)))
          (let ((hist (if (or (null? raw) (string-eq (string-trim (as-str raw)) ""))
                        ()
                        (json-parse (as-str raw)))))
            (if (and (not (null? hist)) (pair? hist))
              (let ((ts (triage/get-str (car hist) "created_at")))
                (if (string-eq ts "")
                  card
                  (dict-set card "history_at" ts)))
              card)))))))

(define triage/all-cards
  (lambda ()
    "All card rows across own garden and shared Board (via todo/item/all),
     including DONE cards so bridge closes can resolve them."
    (list/map
      (lambda (r) (triage/with-history (triage/card-row r)))
      (todo/item/all))))

(define triage/cards
  (lambda ()
    "Open card rows across own garden and shared Board (via todo/item/all)."
    (list/filter triage/open? (triage/all-cards))))

(define triage/issue-cards
  (lambda ()
    "Open ISSUE rows: kind-tagged Board/garden issue cards (notes/issues/cards)
     -- the ONE live ledger (notes/issues outline is the retired archive)."
    (list/filter
      triage/open?
      (list/map
        (lambda (r) (triage/with-history (triage/card-row r)))
        (notes/issues/cards)))))

(define triage/out-links
  (lambda (path)
    "Read outgoing edges of path via the kernel out-links primitive."
    (out-links (as-str path))))

(define triage/bridge-edges
  (lambda (issue-or-id)
    "The tracks edges out of one issue node, read through out-links for the
     edge owner (an edge resolves per-reader; a dangling to-path is fine)."
    (let ((did (triage/get-str issue-or-id "id"))
          (dp (triage/get-str issue-or-id "path")))
      (let ((id (if (not (string-eq did ""))
                  did
                  (if (not (string-eq dp "")) (triage/path-id dp) (as-str issue-or-id))))
            (path (if (not (string-eq dp ""))
                    dp
                    (if (string-contains? (if (not (string-eq did "")) did (as-str issue-or-id)) ".")
                      (if (not (string-eq did "")) did (as-str issue-or-id))
                      (node-path (quote todo-item) (if (not (string-eq did "")) did (as-str issue-or-id)))))))
        (list/map
          (lambda (e) (dict-set e "from" id))
          (list/filter triage/edge? (triage/out-links path)))))))

(define triage/edges-of
  (lambda (issues)
    "Every tracks edge out of every issue, concatenated."
    (list/foldl
      (lambda (acc i)
        (append acc (triage/bridge-edges i)))
      (list)
      issues)))

(define triage/pass-plan
  (lambda (list-or-cols threshold)
    "The live planner in one call: list-id or column list + threshold in,
     one four-slot plan out. Keeps DONE cards so tracks-linked issues close
     in the same pass; when given a list-id, filters cards carrying list_id
     to that list. Reads only -- act after eyeballing the plan."
    (let ((is-list (string? list-or-cols))
          (all (triage/all-cards))
          (issues (triage/issue-cards)))
      (let ((cols (if is-list
                    (if (string-eq list-or-cols "")
                      (triage/pipeline-default)
                      (triage/columns-for-list list-or-cols))
                    (triage/pipeline list-or-cols)))
            (cards (if (and is-list (not (string-eq list-or-cols "")))
                     (list/filter
                       (lambda (c)
                         (let ((lid (triage/get-str c "list_id")))
                           (or (string-eq lid "")
                               (string-eq lid list-or-cols))))
                       all)
                     all)))
        (triage/plan
          cards
          cols
          issues
          (triage/edges-of issues)
          threshold)))))
