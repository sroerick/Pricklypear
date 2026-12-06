;; package replication -- Nopales product surface for local-first replication units
;; Spec: borge/local-first.borg#local-first/client-packages
;; Sync: scripts/pp-sync.sh status|pull|snapshot
;;
;; Wraps the kernel lens/replication prims (lens/fork, replication/unit)
;; and provides pure path-compartment classifiers matching the server's
;; replication boundary (data.u.<user>.* writable; data.shared.* and
;; data.s.<space>.* pull-only).

(define replication/unit-manifest
  (lambda ()
    "Query the server for this identity's authorized replication-unit manifest."
    (replication/unit)))

(define replication/fork-lens
  (lambda (device)
    "Fork a named child lens branch for device (<owner>/lens-<device>)."
    (lens/fork device)))

(define replication/fork-lens-dated
  (lambda (device date)
    "Fork a date-stamped child lens branch (<owner>/lens-<device>-<date>)."
    (lens/fork device date)))

(define replication/lens-name
  (lambda (owner device date)
    "Canonical lens branch name matching Lens_store.fork_lens_name."
    (let ((base (string-append (as-str owner) "/lens-" (as-str device))))
      (if (if date (not (string-eq (as-str date) "")) #f)
        (string-append base "-" (as-str date))
        base))))

(define replication/has-prefix?
  (lambda (s prefix)
    "True when string s begins with prefix."
    (let ((s-str (as-str s))
          (p-str (as-str prefix)))
      (let ((slen (string-length s-str))
            (plen (string-length p-str)))
        (if (< slen plen)
          #f
          (string-eq (substring s-str 0 plen) p-str))))))

(define replication/user-path?
  (lambda (path)
    "True for a user-owned datum path (data.u.<user>.*)."
    (replication/has-prefix? path "data.u.")))

(define replication/space-path?
  (lambda (path)
    "True for a shared-space datum path (data.s.<space>.* — pull-only)."
    (replication/has-prefix? path "data.s.")))

(define replication/shared-path?
  (lambda (path)
    "True for a shared seed datum path (data.shared.* — pull-only)."
    (replication/has-prefix? path "data.shared.")))

(define replication/code-path?
  (lambda (path)
    "True for a branch-lensed code path (b.<branch>.* — synced via promote/merge)."
    (replication/has-prefix? path "b.")))

(define replication/pushable-path?
  (lambda (path)
    "True when path is inside a lens's data write scope (data.u.*, never data.s.* or data.shared.*)."
    (replication/user-path? path)))

(define replication/filter-pushable
  (lambda (manifest)
    "Filter a ((path hash) ...) manifest down to pushable data.u.* entries."
    (let ((walk
           (lambda (self xs acc)
             (if (null? xs)
               (reverse acc)
               (let ((entry (car xs))
                     (rest (cdr xs)))
                 (if (replication/pushable-path? (car entry))
                   (self self rest (cons entry acc))
                   (self self rest acc)))))))
      (walk walk manifest (list)))))

(define replication/summarize-unit
  (lambda (unit-json)
    "Format a concise summary string from a (replication/unit) JSON payload."
    (let ((user (dict-get unit-json "user"))
          (branch (dict-get unit-json "branch"))
          (gen (dict-get unit-json "generation")))
      (string-append
        "unit user=" (as-str (if user user "unknown"))
        " branch=" (as-str (if branch branch ""))
        " gen=" (as-str (if gen gen "0"))))))
