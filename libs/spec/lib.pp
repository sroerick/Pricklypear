

(define spec/append
  (lambda (a b)
    (if (null? a) b (cons (car a) (spec/append (cdr a) b))))
  "Concatenate two lists.")

(define spec/assoc-get
  (lambda (report key)
    (let ((hit
            (list/filter
              (lambda (pair) (string-eq (as-str (car pair)) (as-str key)))
              report)))
      (if (null? hit) () (car (cdr (car hit))))))
  "Lookup key in (spec/lint) alist report.")

(define spec/binding-inline-html
  (lambda (name)
    (let ((n (as-str name))
          (src (function-source (as-str name)))
          (doc (function-doc (as-str name))))
      (if (null? src)
          (spec/hole-html n)
          (html/tag
            "div"
            (html/attr "class" "spec-binding")
            (html/join
              (list
                (html/tag "h3" ""
                  (html/a
                    (string-append "/binding/" n)
                    (html-escape n)))
                (if (null? doc)
                    (html/p* (html/attr "class" "muted") "(no function-doc)")
                    (html/p (html-escape (as-str doc))))
                (html/pre (html-escape (as-str src)))))))))
  "Inline one binding's doc + source, or a hole.")

(define spec/binding-resolves?
  (lambda (name)
    (not (null? (function-source (as-str name)))))
  "True when function-source returns a body.")

(define spec/book-index
  (lambda ()
    (html/page
      (list
        (html/h1 "Package book")
        (html/p* (html/attr "class" "muted")
                 "Spec docs as chapters. Drift shows as holes.")
        (html/ul
          ""
          (html/join
            (list/map
              (lambda (p)
                (html/li
                  ""
                  (html/a
                    (string-append "/book/" (as-str p))
                    (as-str p))))
              (spec/packages-with-docs))))
        (html/p*
          (html/attr "class" "muted")
          (html/a "/spec" "← /spec health")))))
  "GET /book index of packages with spec docs.")

(define spec/book-page
  (lambda ()
    (let ((path (request-path))
          (pkg (spec/path-pkg (request-path)))
          (view (request-param "view")))
      (if (string-eq (as-str pkg) "")
          (spec/book-index)
          (let ((d (spec/doc pkg)))
            (if (null? d)
                (html/page
                  (list
                    (html/h1 (string-append "/book/" (as-str pkg)))
                    (html/p* (html/attr "class" "muted")
                             "No spec doc — create notes slug spec/<pkg>.")
                    (html/tag "p" "" (html/a "/book" "← book index"))
                    (html/tag "p" "" (html/a "/spec" "/spec health"))))
                (let ((ol (car (cdr (cdr (cdr d)))))
                      (title (as-str (car (cdr (cdr d)))))
                      (is-log (string-eq (string-downcase (as-str view)) "log")))
                  (html/page
                    (list
                      (html/p*
                        (html/attr "class" "muted")
                        (html/join
                          (list
                            (html/a "/book" "book")
                            " · "
                            (html/a "/spec" "spec health")
                            " · "
                            (html/a
                              (string-append "/notes?slug=spec/" (as-str pkg))
                              (string-append "spec/" (as-str pkg)))
                            " · "
                            (if is-log
                                (html/a
                                  (string-append "/book/" (html-escape (as-str pkg)))
                                  "chapter view")
                                (html/a
                                  (string-append "/book/" (html-escape (as-str pkg)) "?view=log")
                                  "temporal log")))))
                      (if is-log
                          (spec/book-log-html-for pkg ol)
                          (spec/outline-chapter-html ol 0))))))))))
  "Private GET /book/<pkg> — declarative chapter (omits log/ children) or ?view=log temporal log in ascending gen order.")

(define spec/doc
  (lambda (pkg)
    (notes/doc/get (spec/doc-slug pkg)))
  "notes/doc/get for spec/<pkg>, or ().")

(define spec/doc-coverage
  (lambda (pkg)
    (list/filter
      (lambda (n) (null? (function-doc (as-str n))))
      (spec/public-names pkg)))
  "Public bindings with empty function-doc.");; package spec — habitat-workflow lint queries over notes docs + bindings.
;; Spec: borge/habitat-workflow.borg (spec-checks / session-ritual).
;; Load: (load-library "spec") after vault/seed, or load-string this file.
;; Depends on notes, outline, list (and string-split / string-downcase prims).
;;
;; Note: (package …) form is omitted so load-string works on images whose
;; eval path already has package intercept only via load-library; exports
;; are prefix-convention (spec/*). Re-add (package spec (export …)) when
;; seeding via load-library on a current image.


(define spec/doc-slug
  (lambda (pkg)
    (string-append "spec/" (as-str pkg)))
  "Slug of the package intent notes doc.")

(define spec/doc-text
  (lambda (pkg)
    (let ((d (spec/doc pkg)))
      (if (null? d)
          ""
          (spec/outline-text (car (cdr (cdr (cdr d))))))))
  "Full searchable text of the package spec doc.")

(define spec/find-section
  (lambda (ol needle)
    (let ((want (string-downcase (as-str needle))))
      (car
        (list/filter
          (lambda (k)
            (or (string-eq (string-downcase (as-str (outline/id k))) want)
                (string-eq (string-downcase (as-str (outline/title k))) want)
                (string-contains?
                  (string-downcase (as-str (outline/title k)))
                  want)))
          (outline/kids ol)))))
  "First child of outline whose id/title matches needle (case-insensitive).")

(define spec/flow-entries
  (lambda (pkg)
    (let ((d (spec/doc pkg)))
      (if (null? d)
          (list)
          (let ((ol (car (cdr (cdr (cdr d)))))
                (sec (spec/find-section
                       (car (cdr (cdr (cdr d))))
                       "flows")))
            (if (null? sec)
                (list)
                ;; temporal-log: exclude log/ child text from FLOWS binding counts.
                (list/map
                  (lambda (c)
                    (list
                      (as-str (outline/title c))
                      (as-str (outline/body c))
                      (spec/unique
                        (spec/append
                          (spec/tokens-from-text (outline/title c))
                          (spec/tokens-from-text (outline/body c))))))
                  (list/filter
                    (lambda (c) (not (spec/log-node? c)))
                    (outline/kids sec))))))))
  "List of (flow-title flow-body binding-tokens) from FLOWS section (excluding log/ children).")

(define spec/flows-missing-count
  (lambda (rows)
    (list/foldl
      (lambda (n row)
        (+ n (count (car (cdr (cdr (cdr row)))))))
      0
      rows))
  "Count missing bindings across flows-resolve rows.")

(define spec/flows-resolve
  (lambda (pkg)
    (let ((entries (spec/flow-entries pkg)))
      (if (null? (spec/doc pkg))
          (list
            (list "ERROR" (string-append "missing notes doc " (spec/doc-slug pkg)) (list)))
          (list/map
            (lambda (e)
              (let ((title (car e))
                    (body (car (cdr e)))
                    (toks (car (cdr (cdr e)))))
                (let ((missing
                        (list/filter
                          (lambda (n) (not (spec/binding-resolves? n)))
                          toks))
                      (ok
                        (list/filter spec/binding-resolves? toks)))
                  (list title body ok missing))))
            entries))))
  "Parse spec/<pkg> FLOWS; each entry → (title body resolved missing).")

(define spec/drift-counts
  (lambda (pkg)
    (let ((d (spec/drift (as-str pkg))))
      (if (null? d)
          (list 0 0)
          (let ((u-code (spec/assoc-get d "unreviewed-count"))
                (u-intent (spec/assoc-get d "unimplemented-count")))
            (list
              (if (null? u-code) 0 u-code)
              (if (null? u-intent) 0 u-intent))))))
  "(unreviewed-code-count unimplemented-intent-count) from (spec/drift pkg).")

(define spec/drift-cell
  (lambda (label n)
    (if (> n 0)
        (string-append label " (" (as-str n) ")")
        "0"))
  "Render a gen-drift /spec cell label when count > 0.")

(define spec/health-row-html
  (lambda (sum)
    (let ((pkg (car sum))
          (miss (car (cdr sum)))
          (undoc (car (cdr (cdr sum))))
          (unack (car (cdr (cdr (cdr sum)))))
          (rest (cdr (cdr (cdr (cdr sum))))))
      (let ((unrev (if (null? rest) 0 (car rest)))
            (unimp (if (or (null? rest) (null? (cdr rest))) 0 (car (cdr rest)))))
        (spec/tr
          (list
            (spec/td pkg)
            (spec/td (spec/health-status miss undoc unack unrev unimp))
            (spec/td miss)
            (spec/td undoc)
            (spec/td unack)
            (spec/td (spec/drift-cell "unreviewed-code" unrev))
            (spec/td (spec/drift-cell "unimplemented-intent" unimp))
            (html/tag
              "td" ""
              (html/a
                (string-append "/notes?slug=spec/" (as-str pkg))
                (string-append "spec/" (as-str pkg)))))))))
  "One health table row including gen-drift (unreviewed-code / unimplemented-intent).")

(define spec/health-table
  (lambda (branch)
    (let ((pkgs (spec/packages-with-docs))
          (br (as-str branch)))
      (if (null? pkgs)
          (html/p* (html/attr "class" "muted")
                   "No spec/<pkg> notes docs yet. Seed with B1 ritual.")
          (html/tag
            "table"
            (html/attr "class" "spec-health")
            (html/join
              (cons
                (spec/tr
                  (list
                    (spec/th "pkg")
                    (spec/th "status")
                    (spec/th "flow holes")
                    (spec/th "undoc")
                    (spec/th "unack")
                    (spec/th "unreviewed-code")
                    (spec/th "unimplemented-intent")
                    (spec/th "spec")))
                (list/map
                  (lambda (p)
                    (spec/health-row-html (spec/row-summary p br)))
                  pkgs)))))))
  "Full health table HTML for packages with spec docs.")

(define spec/hole-html
  (lambda (name)
    (html/tag
      "div"
      (html/attrs
        (list
          (html/attr "class" "spec-hole")
          (html/attr "style"
            "border:2px dashed #c44;padding:.5rem;margin:.4rem 0;background:#2a1515;color:#f88;")))
      (string-append
        "∅ unresolved binding: "
        (html-escape (as-str name))
        " — drift-as-rendering")))
  "Visible styled hole for missing binding refs.")

(define spec/lint
  (lambda (pkg branch)
    (let ((flows (spec/flows-resolve pkg))
          (undoc (spec/doc-coverage pkg))
          (unack (spec/unacknowledged pkg branch))
          (miss (spec/flows-missing-count (spec/flows-resolve pkg)))
          (dc (spec/drift-counts pkg)))
      (list
        (list "pkg" (as-str pkg))
        (list "branch" (as-str branch))
        (list "spec-doc" (spec/doc-slug pkg))
        (list "flows" flows)
        (list "flow-missing-count" miss)
        (list "doc-coverage-empty" undoc)
        (list "doc-coverage-count" (count undoc))
        (list "unacknowledged" unack)
        (list "unacknowledged-count" (count unack))
        (list "unreviewed-code-count" (car dc))
        (list "unimplemented-intent-count" (car (cdr dc))))))
  "Aggregate lint report for pkg on branch (soft warnings shape for promote).")

(define spec/lint-summary
  (lambda (pkg branch)
    (if (null? (spec/doc pkg))
        (string-append (as-str pkg) ": (no spec doc)")
        (let ((r (spec/lint pkg branch)))
          (string-append
            (as-str pkg) ": flow-holes="
            (as-str (spec/assoc-get r "flow-missing-count"))
            " undoc="
            (as-str (spec/assoc-get r "doc-coverage-count"))
            " unack="
            (as-str (spec/assoc-get r "unacknowledged-count"))))))
  "One-line soft warning string for promote checklist / UI.")

(define spec/member?
  (lambda (x xs)
    (if (null? xs)
        #f
        (if (string-eq (as-str (car xs)) (as-str x))
            #t
            (spec/member? x (cdr xs)))))
  "Membership test on a list of strings.")

(define spec/mentioned?
  (lambda (name text)
    (string-contains? (as-str text) (as-str name)))
  "True if name appears as substring in text.")

(define spec/names-redefined
  (lambda (pkg branch)
    ;; Compare public binding sources on BRANCH vs system/main.
    ;; Restores the prior current-branch afterward.
    (let ((prev (current-branch))
          (names (spec/public-names pkg))
          (br (as-str branch)))
      (let ((main-pairs
              (begin
                (checkout "system/main")
                (list/map
                  (lambda (n) (list n (spec/source-sig n)))
                  names)))
            (branch-pairs
              (begin
                (checkout br)
                (list/map
                  (lambda (n) (list n (spec/source-sig n)))
                  names))))
        (begin
          (if (string-eq (as-str prev) "")
              #t
              (checkout prev))
          (list/filter
            (lambda (n)
              (let ((m
                      (car
                        (list/filter
                          (lambda (p) (string-eq (car p) n))
                          main-pairs)))
                    (b
                      (car
                        (list/filter
                          (lambda (p) (string-eq (car p) n))
                          branch-pairs))))
                (and (not (null? m))
                     (not (null? b))
                     (not (string-eq (car (cdr m)) ""))
                     (not (string-eq (car (cdr b)) ""))
                     (not (string-eq (car (cdr m)) (car (cdr b)))))))
            names)))))
  "Public names whose function-source differs between system/main and branch.")

(define spec/node-bindings-html
  (lambda (n)
    ;; Body only — titles like "spec/todo" would false-positive as bindings.
    (let ((toks (spec/unique (spec/tokens-from-text (outline/body n)))))
      (if (null? toks)
          ""
          (html/join (list/map spec/binding-inline-html toks)))))
  "Render binding inlines for tokens found in a node body.")

;; ---- temporal-log (habitat-workflow.temporal-log) ----
;; Child outline nodes named log-* / log/ or tagged todo="log" are temporal
;; annotations: omitted from /book declarative chapters and excluded from
;; /spec health binding counts/coverage; rendered in ascending gen order on
;; the temporal log view (?view=log).

(define spec/log-prefix?
  (lambda (s)
    (let ((lc (string-downcase (as-str s))))
      (or (spec/starts-with? lc "log-")
          (spec/starts-with? lc "log/")
          (string-eq lc "log"))))
  "True if string starts with log- or log/ or equals log.")

(define spec/log-node?
  (lambda (n)
    (or (string-eq (string-downcase (as-str (outline/todo n))) "log")
        (spec/log-prefix? (outline/id n))
        (spec/log-prefix? (outline/title n))))
  "True when outline node is a temporal-log annotation child (log-*, log/, or kind log).")

(define spec/node-gen-from
  (lambda (n gens-alist)
    ;; Priority: (1) real tree_versions gen from (spec/log-gens pkg) alist for
    ;; 5-slot notes/doc/get outline nodes; (2) optional 6th slot on the node;
    ;; (3) numeric suffix from log-<gen> id (e.g. "log-42" -> 42); else 0.
    (let ((hit (if (null? gens-alist) () (spec/assoc-get gens-alist (outline/id n)))))
      (if (not (null? hit))
          (parse-int hit)
          (let ((tail (cdr (cdr (cdr (cdr (cdr n)))))))
            (if (not (null? tail))
                (parse-int (car tail))
                (let ((id (string-downcase (as-str (outline/id n)))))
                  (if (spec/starts-with? id "log-")
                      (let ((rest (substring id 4 (- (string-length id) 4))))
                        (parse-int (car (string-split rest "-"))))
                      0)))))))
  "Resolve integer gen coordinate for a temporal-log node using tree_versions gens map first.")

(define spec/node-gen
  (lambda (n)
    (spec/node-gen-from n (list)))
  "Extract integer gen coordinate for a temporal-log node (offline fallback).")

(define spec/insert-log-entry
  (lambda (entry sorted)
    (if (null? sorted)
        (list entry)
        (let ((g1 (car (cdr (cdr (cdr (cdr entry))))))
              (g2 (car (cdr (cdr (cdr (cdr (car sorted))))))))
          (if (<= g1 g2)
              (cons entry sorted)
              (cons (car sorted) (spec/insert-log-entry entry (cdr sorted)))))))
  "Insert a log entry into an ascending-gen sorted list (stable).")

(define spec/sort-log-entries
  (lambda (entries)
    (list/foldl
      (lambda (acc e) (spec/insert-log-entry e acc))
      (list)
      entries))
  "Sort temporal-log entries in ascending gen order.")

(define spec/collect-logs-under-with
  (lambda (n section gens-alist)
    (list/foldl
      (lambda (acc k)
        (if (spec/log-node? k)
            (spec/append
              acc
              (list
                (list
                  (as-str section)
                  (as-str (outline/id k))
                  (as-str (outline/title k))
                  (as-str (outline/body k))
                  (spec/node-gen-from k gens-alist))))
            (spec/append acc (spec/collect-logs-under-with k (outline/title k) gens-alist))))
      (list)
      (outline/kids n)))
  "Walk outline collecting (section id title body gen) for all log/ children using gens-alist.")

(define spec/collect-logs-under
  (lambda (n section)
    (spec/collect-logs-under-with n section (list)))
  "Walk outline collecting (section id title body gen) for all log/ children.")

(define spec/log-entries-for
  (lambda (pkg ol)
    (let ((gens (spec/log-gens (as-str pkg))))
      (spec/sort-log-entries
        (spec/collect-logs-under-with ol (outline/title ol) gens))))
  "All temporal-log children in ol sorted in ascending tree_versions gen order via (spec/log-gens pkg).")

(define spec/log-entries
  (lambda (ol)
    (spec/sort-log-entries (spec/collect-logs-under ol (outline/title ol))))
  "All temporal-log children in ol sorted in ascending gen order.")

(define spec/render-log-entries-html
  (lambda (title entries)
    (html/tag
      "div"
      (html/attr "class" "spec-temporal-log")
      (html/join
        (list
          (html/h1 (string-append (html-escape (as-str title)) " — temporal log"))
          (if (null? entries)
              (html/p*
                (html/attr "class" "muted")
                "No log/ child annotations yet — tree-time still answers as-of reads via (tree/get path :gen N).")
              (html/tag
                "ol"
                (html/attr "class" "spec-log-list")
                (html/join
                  (list/map
                    (lambda (e)
                      (let ((sec (car e))
                            (id (car (cdr e)))
                            (lt (car (cdr (cdr e))))
                            (body (car (cdr (cdr (cdr e)))))
                            (gen (car (cdr (cdr (cdr (cdr e)))))))
                        (html/li
                          (html/attr "class" "spec-log-entry")
                          (html/join
                            (list
                              (html/tag "strong" ""
                                (string-append "gen " (as-str gen) " · " (html-escape sec) " · " (html-escape lt)))
                              (if (string-eq body "")
                                  ""
                                  (html/p (html-escape body))))))))
                    entries))))))))
  "Render temporal log HTML from already-sorted entries.")

(define spec/book-log-html-for
  (lambda (pkg ol)
    (spec/render-log-entries-html (outline/title ol) (spec/log-entries-for pkg ol)))
  "Temporal log rendering of spec/<pkg> using live tree_versions gens via (spec/log-gens pkg).")

(define spec/book-log-html
  (lambda (ol)
    (spec/render-log-entries-html (outline/title ol) (spec/log-entries ol)))
  "Temporal log rendering of spec/<pkg>: log/ children in ascending gen order.")

(define spec/outline-chapter-html
  (lambda (n depth)
    (if (spec/log-node? n)
        ""
        (let ((title (html-escape (as-str (outline/title n))))
              (body (html-escape (as-str (outline/body n))))
              (tag
                (if (= depth 0) "h1"
                    (if (= depth 1) "h2"
                        (if (= depth 2) "h3" "h4"))))
              ;; temporal-log: declarative chapter view omits log/ children.
              (kids (list/filter (lambda (k) (not (spec/log-node? k))) (outline/kids n)))
              (bind-html (spec/node-bindings-html n)))
          (html/tag
            "section"
            (html/attr "class" "spec-chapter-node")
            (html/join
              (list
                (html/tag tag "" title)
                (if (string-eq body "")
                    ""
                    (html/p body))
                bind-html
                (html/join
                  (list/map
                    (lambda (k) (spec/outline-chapter-html k (+ depth 1)))
                    kids))))))))
  "Walk outline; inline binding refs under each node (omits log/ children).")

(define spec/outline-text
  (lambda (n)
    (if (spec/log-node? n)
        ""
        (let ((here
                (string-append
                  (as-str (outline/title n))
                  " "
                  (as-str (outline/body n))
                  " "))
              ;; temporal-log: exclude log/ child text from spec-health counts/coverage.
              (kids (list/filter (lambda (k) (not (spec/log-node? k))) (outline/kids n))))
          (list/foldl
            (lambda (acc k) (string-append acc (spec/outline-text k)))
            here
            kids))))
  "Flatten declarative outline titles+bodies into one searchable string (excludes log/ children).")

(define spec/packages-with-docs
  (lambda ()
    (list/map
      (lambda (row)
        ;; notes/list row: (id . fields-json-str)
        (let ((slug (as-str (dict-get (cdr row) "slug"))))
          (substring slug 5 (- (string-length slug) 5))))
      (list/filter
        (lambda (row)
          (spec/starts-with?
            (as-str (dict-get (cdr row) "slug"))
            "spec/"))
        (notes/list))))
  "Package names that have a notes doc slug spec/<pkg>.")

(define spec/page
  (lambda ()
    (let ((br (current-branch)))
      (html/page
        (list
          (html/h1 "/spec health")
          (html/p*
            (html/attr "class" "muted")
            (string-append
              "Package intent lint (soft). Branch: "
              (as-str br)
              ". flow holes = unresolved FLOWS bindings; undoc = public "
              "bindings missing function-doc; unack = public names not "
              "mentioned in spec doc (or redefined vs main when branch set)."))
          (spec/health-table "")
          (html/p*
            (html/attr "class" "muted")
            "API: (spec/lint \"todo\" \"\") · (spec/flows-resolve \"todo\") · (spec/drift \"todo\")")))))
  "Private GET /spec handler — phone-readable package health.")

;; ---- /book/<pkg> (habitat-workflow.book-view) ----
;; Kernel routes GET /book/<pkg> → (spec/book-page); pkg from request-path.

(define spec/path-pkg
  (lambda (path)
    (let ((p (as-str path))
          (prefix "/book/"))
      (if (spec/starts-with? p prefix)
          (substring p 6 (- (string-length p) 6))
          "")))
  "Extract package name from /book/<pkg> path.")

(define spec/promote-checklist
  (lambda (branch names)
    ;; Soft warnings for packages touched by the promote name set.
    (let ((pkgs
            (spec/unique
              (list/map
                (lambda (n)
                  (let ((s (as-str n)))
                    (if (string-contains? s "/")
                        (car (string-split s "/"))
                        "")))
                names))))
      (list/map
        (lambda (p)
          (if (string-eq (as-str p) "")
              "(root): skipped"
              (spec/lint-summary p branch)))
        (list/filter (lambda (p) (not (string-eq (as-str p) ""))) pkgs))))
  "List of soft-warning lines for promote of names on branch.")

(define spec/public-names
  (lambda (pkg)
    (let ((exports
            (package-exports (as-str pkg)))
          (all
            (package-bindings (as-str pkg))))
      ;; Prefer declared exports; fall back to all package bindings.
      (if (null? exports) all exports)))
  "Public surface: package-exports, else package-bindings.")

(define spec/row-summary
  (lambda (pkg branch)
    (let ((r (spec/lint pkg branch)))
      (list
        (as-str pkg)
        (spec/assoc-get r "flow-missing-count")
        (spec/assoc-get r "doc-coverage-count")
        (spec/assoc-get r "unacknowledged-count")
        (spec/assoc-get r "unreviewed-code-count")
        (spec/assoc-get r "unimplemented-intent-count"))))
  "(pkg flow-missing doc-empty unack unreviewed-code unimplemented-intent) for one package.")

(define spec/source-sig
  (lambda (name)
    (let ((s (function-source (as-str name))))
      (if (null? s) "" (as-str s))))
  "function-source text or empty.")

;; ---- /spec health page (habitat-workflow.spec-health) ----

(define spec/starts-with?
  (lambda (s p)
    (let ((ss (as-str s)) (pp (as-str p))
          (n (string-length (as-str p))))
      (and (>= (string-length ss) n)
           (string-eq (substring ss 0 n) pp))))
  "Prefix test.")

(define spec/status-emoji
  (lambda (miss undoc unack)
    (if (and (= miss 0) (= undoc 0) (= unack 0))
        "ok"
        (if (> miss 0) "flows!" "warn")))
  "Coarse phone-readable status label.")

(define spec/health-status
  (lambda (miss undoc unack unrev unimp)
    (if (> miss 0)
        "flows!"
        (if (or (> unrev 0) (> unimp 0))
            "drift"
            (if (or (> undoc 0) (> unack 0))
                "warn"
                "ok"))))
  "Phone-readable status label including gen-drift.")

(define spec/strip-punct
  (lambda (tok)
    (let ((s0 (as-str tok)))
      (if (= (string-length s0) 0)
          ""
          (let ((n0 (string-length s0))
                (a (substring s0 0 1)))
            (let ((s1
                    (if (or (string-eq a "(")
                            (string-eq a "[")
                            (string-eq a "'")
                            (string-eq a ","))
                        (substring s0 1 (- n0 1))
                        s0)))
              (let ((n1 (string-length s1)))
                (if (= n1 0)
                    ""
                    (let ((z1 (substring s1 (- n1 1) 1)))
                      (if (or (string-eq z1 ")")
                              (string-eq z1 "]")
                              (string-eq z1 ",")
                              (string-eq z1 ".")
                              (string-eq z1 ";")
                              (string-eq z1 ":"))
                          (substring s1 0 (- n1 1))
                          s1)))))))))
  "Trim one layer of common punctuation from a token.")

(define spec/td
  (lambda (s)
    (html/tag "td" "" (html-escape (as-str s))))
  "Table cell.")

(define spec/th
  (lambda (s)
    (html/tag "th" "" (html-escape (as-str s))))
  "Header cell.")

(define spec/token-binding?
  (lambda (tok)
    (let ((s (as-str tok)))
      (and (> (string-length s) 2)
           (string-contains? s "/")
           (not (string-eq s "->"))
           (not (string-eq s "/"))
           (not (string-contains? s " "))
           (not (string-eq (substring s 0 1) "/")))))
  "Heuristic: tokens that look like pkg/name bindings.")

(define spec/tokens-from-text
  (lambda (text)
    (list/filter
      spec/token-binding?
      (list/map
        spec/strip-punct
        (string-split (as-str text) " "))))
  "Split text on spaces; strip punct; keep pkg/name-looking tokens.")

(define spec/tr
  (lambda (cells)
    (html/tag "tr" "" (html/join cells)))
  "Table row from cell html list.")

(define spec/unacknowledged
  (lambda (pkg branch)
    (let ((text (spec/doc-text pkg))
          (br (as-str branch))
          (redef
            (if (or (string-eq (as-str branch) "")
                    (string-eq (as-str branch) "system/main"))
                ;; No branch lens: treat all public names as candidates
                ;; that must at least be mentioned in the spec doc.
                (spec/public-names pkg)
                (spec/names-redefined pkg branch))))
      (list/filter
        (lambda (n) (not (spec/mentioned? n text)))
        redef)))
  "Public bindings redefined on branch (vs main) with no mention in spec/<pkg> text. If branch is empty/main, all unmentioned public names.")

(define spec/unique
  (lambda (xs)
    (list/foldl
      (lambda (acc x)
        (if (spec/member? x acc) acc (cons (as-str x) acc)))
      (list)
      xs))
  "Dedup preserving reverse encounter order.")
