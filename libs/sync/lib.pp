;; package sync -- Nopales product surface for local-first lens sync
;; Spec: borge/local-first.borg#local-first/client-packages
;; Sync: scripts/pp-sync.sh status|pull|snapshot
;;
;; Wraps the kernel sync prims (sync/plan, sync/push, sync/plan2,
;; sync/push2, sync/commit2) and provides pure offline helpers for
;; conflict arbitration (LWW v0), obituary formatting, and round
;; report summarization.

(define sync/plan-two-way
  (lambda (client-manifest)
    "Classify a client (path hash) manifest against the server without a base."
    (sync/plan client-manifest)))

(define sync/plan-three-way
  (lambda (client-manifest base-manifest)
    "Compute a three-way sync plan against base-manifest (last-synced state)."
    (sync/plan client-manifest base-manifest)))

(define sync/push-two-way
  (lambda (client-manifest client-bodies)
    "Run a v1 two-way sync/push round (initial lens bootstrap without a base)."
    (sync/push client-manifest client-bodies)))

(define sync/push-three-way
  (lambda (client-manifest client-bodies base-manifest)
    "Run a v1 three-way sync/push round against base-manifest."
    (sync/push client-manifest client-bodies base-manifest)))

(define sync/delta-plan
  (lambda (lens delta-manifest deleted-paths)
    "Read-only delta negotiation against the server-stored base for lens."
    (sync/plan2 lens delta-manifest deleted-paths)))

(define sync/delta-push
  (lambda (lens chunk-bodies deleted-paths)
    "Push one body chunk against the server-stored base for lens."
    (sync/push2 lens chunk-bodies deleted-paths)))

(define sync/delta-commit
  (lambda (lens)
    "Advance the server-stored merge base for lens after a clean round."
    (sync/commit2 lens)))

(define sync/lww-winner
  (lambda (client-updated server-updated)
    "LWW v0 arbitration: client wins iff strictly newer than server; ties keep server."
    (if (> client-updated server-updated) "client" "server")))

(define sync/conflict-obituary
  (lambda (path winner ours-hash theirs-hash)
    "Format a non-silent conflict obituary line (habitat-workflow obituary rule)."
    (string-append
      "CONFLICT " (as-str path)
      " winner=" (as-str winner)
      " server=" (as-str ours-hash)
      " client=" (as-str theirs-hash))))

(define sync/report-count
  (lambda (report-json key)
    "Read an integer count field from a sync report JSON string, defaulting to 0."
    (let ((v (dict-get report-json key)))
      (if v
        (let ((n (parse-int (as-str v))))
          (if n n 0))
        0))))

(define sync/quiet?
  (lambda (report-json)
    "True when a sync report JSON indicates a quiet round (no transfers, no conflicts)."
    (let ((applied (sync/report-count report-json "applied"))
          (server-only (sync/report-count report-json "server_only"))
          (diverge (sync/report-count report-json "diverge")))
      (if (= applied 0)
        (if (= server-only 0)
          (= diverge 0)
          #f)
        #f))))

(define sync/summarize-report
  (lambda (report-json)
    "Render a concise human-readable status summary for a sync/push JSON report."
    (let ((mode (dict-get report-json "mode"))
          (applied (sync/report-count report-json "applied"))
          (server-only (sync/report-count report-json "server_only"))
          (diverge (sync/report-count report-json "diverge"))
          (gen (dict-get report-json "generation")))
      (if (sync/quiet? report-json)
        (string-append "sync quiet (gen=" (as-str (if gen gen "0")) ")")
        (string-append
          "sync " (as-str (if mode mode "round"))
          ": applied=" (as-str applied)
          " pull=" (as-str server-only)
          " diverge=" (as-str diverge)
          " gen=" (as-str (if gen gen "0")))))))
