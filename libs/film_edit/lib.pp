;; package film_edit -- the studio UI (borge/film-edit.borg, subsection ui).
;;
;; ROUTES: /studio (the studio index), /studio/project?slug=<slug> (one
;; project: cast/library panel, shot table with its take picker, cut
;; timeline, render state, spend panel), /studio/shot (one shot + its cast
;; bindings and takes) and /studio/export (the rendered outputs). The
;; kernel function editor already owns /edit and /edit/<name>, so the
;; studio serves under /studio (BORGE-1785714837). All four paths are
;; WHOLE paths, so they are plain route declarations -- no kernel prefix
;; table entry is needed.
;;
;; ROW SHAPES LIVE IN THE MODEL. libs/film_edit/film_edit.ml is the
;; authoritative row definition (asset / project / shot / shot_cast /
;; shot_ref / take / edl_entry / render_job, plus the cost queries over
;; take rows). The pages below read the SAME field names as plain dicts and
;; declare NO types of their own: a second deftype here would be a second
;; schema, and the model leaf already owns those names.
;;
;; PURE READERS. Every page here only reads this branch's rows: no create,
;; no branch write, no HTTP. Media stays pointers (a content hash plus a
;; path relative to a media root), so the pages print pointers, never
;; bytes, and never an absolute path.
;;
;; SCOPE THE CUT BY PROJECT. A cut label is unique only INSIDE a project
;; ("cut-a" can exist in every project), so every edl query below filters
;; on project AND cut: one project's timeline never shows another
;; project's rows and never sums another project's spend.

(package film_edit
  (export
    studio/page
    studio/project-page
    studio/shot-page
    studio/export-page
    studio/library-panel
    studio/shot-table
    studio/cut-timeline
    studio/render-state
    studio/spend-panel
    studio/cut-rows
    studio/cut-labels
    studio/cut
    studio/cut-print
    studio/take-id
    studio/chosen-take
    studio/spend-by-backend
    agent/loops
    agent/entries
    agent/loop-doc
    agent/doc))

;; ---------- row reads (branch order, generic dicts) ----------

(define studio/rows-of
  (lambda (type limit)
    "The field dicts of every row of TYPE, up to LIMIT, in branch order."
    (list/map
      (lambda (r) (cdr r))
      (rows type limit))))

(define studio/field
  (lambda (row k)
    "ONE field of a row dict as a string (the model stores every field as a
string; an absent field reads as the empty string)."
    (let ((v (dict-get row (as-str k))))
      (if (null? v) "" (as-str v)))))

(define studio/name-in?
  (lambda (name names)
    "True when NAME sits in NAMES (string compare on both sides)."
    (not
      (null? (list/filter (lambda (n) (string-eq (as-str n) (as-str name))) names)))))

(define studio/param
  (lambda (name)
    "A ?name= request param as a string, or the empty string when absent."
    (let ((v (request-param (as-str name))))
      (if (null? v) "" (as-str v)))))

;; ---------- projects, assets, shots ----------

(define studio/projects
  (lambda ()
    "Every project row on this branch, up to 500, in branch order."
    (studio/rows-of (quote project) 500)))

(define studio/project-of
  (lambda (slug)
    "The project row with this slug, or an empty dict when the branch holds
none (the pages then print the empty state, never a null field)."
    (let
      ((hit
        (list/filter
          (lambda (p) (string-eq (studio/field p "slug") (as-str slug)))
          (studio/projects))))
      (if (null? hit) (dict-set* "{}" (list)) (car hit)))))

(define studio/assets
  (lambda ()
    "Every asset row on this branch, up to 2000, in branch order."
    (studio/rows-of (quote asset) 2000)))

(define studio/asset-in-project?
  (lambda (project a)
    "True when the asset row belongs to PROJECT or is studio-wide (its
project field is the empty string)."
    (let ((p (studio/field a "project")))
      (if (string-eq p "")
        (string-eq p "")
        (string-eq p (as-str project))))))

(define studio/shots
  (lambda (project)
    "Every shot row of ONE project, in branch order (the shot table puts
them in ord order below)."
    (list/filter
      (lambda (s) (string-eq (studio/field s "project") (as-str project)))
      (studio/rows-of (quote shot) 2000))))

(define studio/shot-of
  (lambda (project shot)
    "The shot row with this slug inside PROJECT, or an empty dict."
    (let
      ((hit
        (list/filter
          (lambda (s) (string-eq (studio/field s "slug") (as-str shot)))
          (studio/shots project))))
      (if (null? hit) (dict-set* "{}" (list)) (car hit)))))

(define studio/cast-of-shot
  (lambda (shot)
    "The shot-cast rows of ONE shot: the typed cast binding (asset + role +
wardrobe) a shot row shows instead of a JSON bag."
    (list/filter
      (lambda (c) (string-eq (studio/field c "shot") (as-str shot)))
      (studio/rows-of (quote shot-cast) 4000))))

;; ---------- takes ----------

(define studio/take-id
  (lambda (t)
    "A take row's id: <shot>-<n>, the id an edl row names and the model's
take_id prints."
    (string-append
      (studio/field t "shot")
      "-"
      (studio/field t "n"))))

(define studio/takes-of-shot
  (lambda (shot)
    "Every take row of ONE shot, in branch order (take 1 first)."
    (list/filter
      (lambda (t) (string-eq (studio/field t "shot") (as-str shot)))
      (studio/rows-of (quote take) 4000))))

(define studio/takes-of-project
  (lambda (project)
    "Every take row whose shot belongs to PROJECT: takes carry the shot
slug, so a project's ledger is the takes of its shots."
    (let
      ((slugs
        (list/map (lambda (s) (studio/field s "slug")) (studio/shots project))))
      (list/filter
        (lambda (t) (studio/name-in? (studio/field t "shot") slugs))
        (studio/rows-of (quote take) 4000)))))

;; ---------- the cut (edl-entry rows) ----------

(define studio/edl
  (lambda (project)
    "Every edl-entry row of ONE project, all cuts, in branch order."
    (list/filter
      (lambda (e) (string-eq (studio/field e "project") (as-str project)))
      (studio/rows-of (quote edl-entry) 4000))))

(define studio/cut-rows
  (lambda (project cut)
    "ONE project's ONE cut: edl-entry rows filtered on project AND cut. The
project filter is load-bearing -- a cut label names a cut only inside a
project, so a cut-only filter would splice another project's timeline in."
    (list/filter
      (lambda (e)
        (and
          (string-eq (studio/field e "project") (as-str project))
          (string-eq (studio/field e "cut") (as-str cut))))
      (studio/rows-of (quote edl-entry) 4000))))

(define studio/cut-labels
  (lambda (rows acc)
    "The distinct cut labels these edl rows name, in branch order."
    (if
      (null? rows)
      (reverse acc)
      (let ((c (studio/field (car rows) "cut")))
        (if
          (studio/name-in? c acc)
          (studio/cut-labels (cdr rows) acc)
          (studio/cut-labels (cdr rows) (cons c acc)))))))

(define studio/cut
  (lambda (rows)
    "The cut the studio shows: ?cut=<label> when it names a cut of these
rows, else the FIRST label the rows name (empty when the project has no
edl row yet)."
    (let ((labels (studio/cut-labels rows (list))))
      (let ((want (studio/param "cut")))
        (if
          (and (not (string-eq want "")) (studio/name-in? want labels))
          want
          (if (null? labels) "" (as-str (car labels))))))))

(define studio/find-ord
  (lambda (rows ord)
    "The row whose ord is ORD, or the empty list -- the timeline walk below
reads ord as the cut position."
    (let
      ((hit
        (list/filter
          (lambda (r) (string-eq (studio/field r "ord") (as-str ord)))
          rows)))
      (if (null? hit) (list) (car hit)))))

(define studio/by-ord
  (lambda (rows n acc)
    "ROWS in ord order, walking ord N, N+1, …: the first ord no row names
ends the walk, so a cut that landed out of branch order still prints in
timeline order."
    (let ((hit (studio/find-ord rows n)))
      (if
        (null? hit)
        (reverse acc)
        (studio/by-ord rows (+ n 1) (cons hit acc))))))

(define studio/print-line
  (lambda (e)
    "One edl row as the model's canonical line: project|cut|ord|take|tc_in|
dur|transition|audio, so the page prints exactly the text edl_hash keys on."
    (string-append
      (studio/field e "project")
      "|"
      (studio/field e "cut")
      "|"
      (studio/field e "ord")
      "|"
      (studio/field e "take")
      "|"
      (studio/field e "tc_in")
      "|"
      (studio/field e "dur")
      "|"
      (studio/field e "transition")
      "|"
      (studio/field e "audio"))))

(define studio/print-lines
  (lambda (rows acc)
    "The canonical print of ROWS accumulated: one line per row, ord order."
    (if
      (null? rows)
      acc
      (studio/print-lines
        (cdr rows)
        (string-append
          acc
          (if (string-eq acc "") "" "\n")
          (studio/print-line (car rows)))))))

(define studio/cut-print
  (lambda (rows)
    "The canonical print of a cut (the model's canonical_edl shape) in ord
order. The render cache key is this text's sha256 (libs/film_edit
edl_hash), so the page compares print-to-print: a render job that records
the print it was made from is fresh exactly when the two prints are equal."
    (studio/print-lines (studio/by-ord rows 1 (list)) "")))

(define studio/chosen-take
  (lambda (cut-rows shot)
    "The take id the cut chose for ONE shot: the edl row whose take id
starts with <shot>- (take ids are <shot>-<n>), or the empty string."
    (let
      ((hit
        (list/filter
          (lambda (e)
            (string-starts-with?
              (studio/field e "take")
              (string-append (as-str shot) "-")))
          cut-rows)))
      (if (null? hit) "" (studio/field (car hit) "take")))))

;; ---------- render state (the memoized cut) ----------

(define studio/render-jobs
  (lambda (project)
    "Every render-job row of ONE project, all cuts, in branch order."
    (list/filter
      (lambda (j) (string-eq (studio/field j "project") (as-str project)))
      (studio/rows-of (quote render-job) 1000))))

(define studio/render-fresh?
  (lambda (j sig)
    "True when this render job was made from exactly this cut print -- the
job records the print (edl_sig) beside the cache hash, so a page need not
re-hash to see the cut is unchanged."
    (string-eq (studio/field j "edl_sig") (as-str sig))))

(define studio/fresh-jobs
  (lambda (jobs sig)
    "True when some render job of the cut records exactly this cut print --
choosing a take rewrites an edl row, so the print moves and this reads
false until a render is queued again."
    (not
      (null? (list/filter (lambda (j) (studio/render-fresh? j sig)) jobs)))))

(define studio/render-row
  (lambda (j sig)
    "ONE render job as a table row: state, cache hash, output pointer and
whether the live cut still prints the same text."
    (html/tag
      "tr"
      ""
      (html/join
        (list
          (studio/td (studio/field j "state"))
          (studio/td
            (if
              (studio/render-fresh? j sig)
              "fresh"
              "stale — the cut changed since this render"))
          (studio/td (studio/field j "edl_hash"))
          (studio/td (studio/field j "out_path")))))))

(define studio/render-state
  (lambda (project cut)
    "The render state of ONE project and cut: every render job of the cut
with the cache hash and output pointer, plus whether the cut's canonical
print still matches a cached render. Choosing a take rewrites an edl row, so
the print changes and every older job reads STALE here -- the cache
invalidation is visible, not implicit."
    (let ((sig (studio/cut-print (studio/cut-rows project cut))))
      (let
        ((jobs
          (list/filter
            (lambda (j) (string-eq (studio/field j "cut") (as-str cut)))
            (studio/render-jobs project))))
        (if
          (null? jobs)
          (html/p*
            (html/attr "class" "muted")
            (html/text
              "No render yet — nothing is cached for this cut."))
          (html/tag
            "div"
            (html/attr "class" "studio-render")
            (html/join
              (list
                (html/p*
                  (html/attr
                    "class"
                    (if (studio/fresh-jobs jobs sig) "" "stale"))
                  (html/text
                    (string-append
                      "render cache: "
                      (if
                        (studio/fresh-jobs jobs sig)
                        "fresh — a cached render matches this cut"
                        "stale — the cut changed since the last render"))))
                (html/tag
                  "table"
                  (html/attr "class" "studio-render-rows")
                  (html/join
                    (list
                      (html/tag
                        "thead"
                        ""
                        (html/tag
                          "tr"
                          ""
                          (html/join
                            (list
                              (studio/th "state")
                              (studio/th "cache")
                              (studio/th "cache key")
                              (studio/th "output")))))
                      (html/tag
                        "tbody"
                        ""
                        (html/join
                          (list/map
                            (lambda (j) (studio/render-row j sig))
                            jobs))))))))))))))

;; ---------- spend (the take rows are the ledger) ----------

(define studio/sum-cents
  (lambda (ts)
    "Total spend over these take rows, in cents."
    (if
      (null? ts)
      0
      (+
        (parse-int (studio/field (car ts) "cost_cents"))
        (studio/sum-cents (cdr ts))))))

(define studio/backends
  (lambda (ts acc)
    "The distinct backend names these take rows name, in branch order."
    (if
      (null? ts)
      (reverse acc)
      (let ((b (studio/field (car ts) "backend")))
        (if
          (studio/name-in? b acc)
          (studio/backends (cdr ts) acc)
          (studio/backends (cdr ts) (cons b acc)))))))

(define studio/takes-on
  (lambda (backend ts)
    "The take rows one backend produced."
    (list/filter
      (lambda (t) (string-eq (studio/field t "backend") (as-str backend)))
      ts)))

(define studio/spend-by-backend
  (lambda (backend ts)
    "What ONE backend has cost over these take rows, in cents."
    (studio/sum-cents (studio/takes-on backend ts))))

(define studio/takes-of-cut
  (lambda (project cut)
    "The take rows the cut chose: the project's takes looked up by the take
id each edl row of the cut names."
    (let
      ((ids
        (list/map
          (lambda (e) (studio/field e "take"))
          (studio/cut-rows project cut))))
      (list/filter
        (lambda (t) (studio/name-in? (studio/take-id t) ids))
        (studio/takes-of-project project)))))

(define studio/count-on
  (lambda (backend ts acc)
    "How many take rows one backend produced."
    (if
      (null? ts)
      acc
      (studio/count-on
        backend
        (cdr ts)
        (if
          (string-eq (studio/field (car ts) "backend") (as-str backend))
          (+ acc 1)
          acc)))))

(define studio/spend-row
  (lambda (backend ts)
    "ONE backend as a spend row: its name, its cents and its take count."
    (html/tag
      "tr"
      ""
      (html/join
        (list
          (studio/td backend)
          (studio/td (as-str (studio/spend-by-backend backend ts)))
          (studio/td (as-str (studio/count-on backend ts 0))))))))

(define studio/spend-panel
  (lambda (project cut)
    "The spend panel: the project row's cap, what every take of the project
has cost (totals per backend) and what the shown cut costs. The ledger is
the take rows -- cost_cents on each take -- so there is no second table to
disagree with."
    (let ((ts (studio/takes-of-project project)))
      (let
        ((cap (studio/field (studio/project-of project) "budget_cents"))
          (backends (studio/backends ts (list))))
        (html/tag
          "div"
          (html/attr "class" "studio-spend")
          (html/join
            (list
              (html/p*
                (html/attr "class" "muted")
                (html/text
                  (string-append
                    "spend "
                    (as-str (studio/sum-cents ts))
                    " of "
                    cap
                    " cents cap · on cut "
                    (as-str cut)
                    ": "
                    (as-str (studio/sum-cents (studio/takes-of-cut project cut)))
                    " cents")))
              (if
                (null? backends)
                (html/p*
                  (html/attr "class" "muted")
                  (html/text "No take yet — nothing spent."))
                (html/tag
                  "table"
                  (html/attr "class" "studio-spend-rows")
                  (html/join
                    (list
                      (html/tag
                        "thead"
                        ""
                        (html/tag
                          "tr"
                          ""
                          (html/join
                            (list
                              (studio/th "backend")
                              (studio/th "spend (cents)")
                              (studio/th "takes")))))
                      (html/tag
                        "tbody"
                        ""
                        (html/join
                          (list/map
                            (lambda (b) (studio/spend-row b ts))
                            backends))))))))))))))

;; ---------- html helpers ----------

(define studio/td
  (lambda (body)
    "One table cell with HTML-escaped text."
    (html/tag "td" "" (html/text (as-str body)))))

(define studio/th
  (lambda (body)
    "One table header cell with HTML-escaped text."
    (html/tag "th" "" (html/text (as-str body)))))

(define studio/cell
  (lambda (body)
    "One table cell holding markup (a link or a picker), not plain text."
    (html/tag "td" "" body)))

(define studio/style
  (lambda ()
    "Small style block for the studio pages."
    (html/tag
      "style"
      ""
      (html/join
        (list
          ".studio-rows{width:100%;border-collapse:collapse}"
          ".studio-rows td,.studio-rows th{padding:.35rem .5rem;text-align:left;border-bottom:1px solid var(--border,#ddd)}"
          ".studio-render-rows,.studio-spend-rows{width:100%;border-collapse:collapse}"
          ".stale{color:#b00}")))))

(define studio/nav
  (lambda ()
    "The studio nav: the four routes, on every page."
    (html/p*
      (html/attr "class" "muted")
      (html/join
        (list
          (html/a "/studio" (html/text "studio"))
          (html/text " · ")
          (html/a "/studio/shot" (html/text "shot"))
          (html/text " · ")
          (html/a "/studio/export" (html/text "export")))))))

(define studio/project-link
  (lambda (slug body)
    "A link to one project's studio page."
    (html/a
      (string-append "/studio/project?slug=" (as-str slug))
      (html/text (as-str body)))))

(define studio/cast-line
  (lambda (shot)
    "The cast bound to ONE shot as text: asset (role), … — the binding shows
ON the shot row, so who appears in a shot is readable without opening it."
    (let ((rows (studio/cast-of-shot shot)))
      (if (null? rows) "—" (studio/cast-text rows)))))

(define studio/cast-text
  (lambda (rows)
    "The cast rows as asset (role) joined by commas."
    (if
      (null? rows)
      ""
      (string-append
        (studio/field (car rows) "asset")
        " ("
        (studio/field (car rows) "role")
        ")"
        (if
          (null? (cdr rows))
          ""
          (string-append ", " (studio/cast-text (cdr rows))))))))

(define studio/asset-ref-line
  (lambda (a)
    "One asset's media pointer as text: content hash · path relative to a
media root. Never bytes, never an absolute path."
    (string-append
      (studio/field a "primary_hash")
      " · "
      (studio/field a "primary_path"))))

;; ---------- the cast/library panel ----------

(define studio/asset-row
  (lambda (a)
    "ONE asset as a library row: kind, slug, summary and its media pointer."
    (html/tag
      "tr"
      ""
      (html/join
        (list
          (studio/td (studio/field a "kind"))
          (studio/cell
            (studio/project-link
              (studio/field a "project")
              (studio/field a "slug")))
          (studio/td (studio/field a "summary"))
          (studio/td (studio/asset-ref-line a)))))))

(define studio/library-panel
  (lambda (project)
    "The cast/library panel: every asset row of PROJECT plus the
studio-wide ones (project \"\") as kind, slug, summary and media pointer.
Media is a pointer here too -- a still or a sheet is a content hash + a
relative path."
    (let
      ((rows
        (list/filter
          (lambda (a) (studio/asset-in-project? project a))
          (studio/assets))))
      (if
        (null? rows)
        (html/p*
          (html/attr "class" "muted")
          (html/text "No asset yet — add one with the library writers."))
        (html/tag
          "table"
          (html/attr "class" "studio-rows")
          (html/join
            (list
              (html/tag
                "thead"
                ""
                (html/tag
                  "tr"
                  ""
                  (html/join
                    (list
                      (studio/th "kind")
                      (studio/th "slug")
                      (studio/th "summary")
                      (studio/th "pointer")))))
              (html/tag
                "tbody"
                ""
                (html/join (list/map studio/asset-row rows))))))))))

;; ---------- the take picker and the shot table ----------

(define studio/take-mark
  (lambda (id chosen)
    "The marker a take link carries when the cut already chose it."
    (if (string-eq (as-str id) (as-str chosen)) " · chosen" "")))

(define studio/take-link
  (lambda (project cut shot t chosen)
    "ONE take of a shot as a picker link: ?take=<shot>-<n> on the project
page, the take the cut already chose marked. The LINK names the take;
binding it is a writer's job (line_choose / the edl writers) through
pp_eval -- the page itself stays pure."
    (let ((id (studio/take-id t)))
      (html/join
        (list
          (html/a
            (string-append
              "/studio/project?slug="
              (as-str project)
              "&cut="
              (as-str cut)
              "&take="
              id)
            (html/text
              (string-append
                "take "
                (studio/field t "n")
                (studio/take-mark id chosen)
                " ("
                (studio/field t "state")
                ")")))
          (html/text " "))))))

(define studio/take-picker
  (lambda (project cut shot)
    "The take picker of ONE shot: every take row of the shot as a link, the
one the cut chose marked, so taking a different take is visible on the row
and rewrites the cut."
    (let ((ts (studio/takes-of-shot shot)))
      (let ((chosen (studio/chosen-take (studio/cut-rows project cut) shot)))
        (if
          (null? ts)
          (html/text "no take yet")
          (html/join
            (list/map
              (lambda (t) (studio/take-link project cut shot t chosen))
              ts)))))))

(define studio/shot-row
  (lambda (project cut s)
    "ONE shot as a table row: ord, slug, summary, planned duration in
frames, the cast bound to it and the take picker of the cut."
    (let ((slug (studio/field s "slug")))
      (html/tag
        "tr"
        ""
        (html/join
          (list
            (studio/td (studio/field s "ord"))
            (studio/cell
              (html/a
                (string-append
                  "/studio/shot?project="
                  (as-str project)
                  "&shot="
                  slug)
                (html/text slug)))
            (studio/td (studio/field s "summary"))
            (studio/td (studio/field s "dur_target"))
            (studio/td (studio/cast-line slug))
            (studio/cell (studio/take-picker project cut slug))))))))

(define studio/shot-table
  (lambda (project cut)
    "The shot table of ONE project and cut: every shot row in ord order with
its cast binding and its take picker, so the shot row answers who is in it
and which take the cut uses."
    (let ((rows (studio/shots project)))
      (if
        (null? rows)
        (html/p*
          (html/attr "class" "muted")
          (html/text "No shot yet — plan one with the shot writers."))
        (html/tag
          "table"
          (html/attr "class" "studio-rows")
          (html/join
            (list
              (html/tag
                "thead"
                ""
                (html/tag
                  "tr"
                  ""
                  (html/join
                    (list
                      (studio/th "ord")
                      (studio/th "shot")
                      (studio/th "summary")
                      (studio/th "dur (frames)")
                      (studio/th "cast")
                      (studio/th "take")))))
              (html/tag
                "tbody"
                ""
                (html/join
                  (list/map
                    (lambda (s) (studio/shot-row project cut s))
                    (studio/by-ord rows 1 (list))))))))))))

;; ---------- the cut timeline ----------

(define studio/timeline-row
  (lambda (e)
    "ONE edl row as a timeline row: ord, take, source in-point, duration in
frames, transition and the audio take (when the segment carries one)."
    (html/tag
      "tr"
      ""
      (html/join
        (list
          (studio/td (studio/field e "ord"))
          (studio/td (studio/field e "take"))
          (studio/td (studio/field e "tc_in"))
          (studio/td (studio/field e "dur"))
          (studio/td (studio/field e "transition"))
          (studio/td (studio/field e "audio")))))))

(define studio/cut-timeline
  (lambda (project cut)
    "The cut timeline of ONE project and cut: the edl rows in ord order with
their take, source in-point, duration in frames, transition and audio -- the
cut as it stands, plus its canonical print (the render cache key)."
    (let ((rows (studio/cut-rows project cut)))
      (if
        (null? rows)
        (html/p*
          (html/attr "class" "muted")
          (html/text
            "This cut has no edl row yet — bind a take to a shot first."))
        (html/join
          (list
            (html/tag
              "table"
              (html/attr "class" "studio-rows")
              (html/join
                (list
                  (html/tag
                    "thead"
                    ""
                    (html/tag
                      "tr"
                      ""
                      (html/join
                        (list
                          (studio/th "ord")
                          (studio/th "take")
                          (studio/th "tc_in")
                          (studio/th "dur (frames)")
                          (studio/th "transition")
                          (studio/th "audio")))))
                  (html/tag
                    "tbody"
                    ""
                    (html/join
                      (list/map
                        studio/timeline-row
                        (studio/by-ord rows 1 (list))))))))
            (html/p*
              (html/attr "class" "muted")
              (html/text
                (string-append
                  "canonical print (render cache key): "
                  (studio/cut-print rows))))))))))

;; ---------- the studio index ----------

(define studio/page
  (lambda ()
    "GET /studio -- the studio index: one link per project row on this
branch, plus the shot and export pages. PURE: it reads rows and creates
none."
    (let ((projects (studio/projects)))
      (html/page
        (list
          (studio/style)
          (studio/nav)
          (html/h1 "Studio")
          (html/p*
            (html/attr "class" "muted")
            (html/text
              "The studio reads the film_edit rows: cast/library, shots with their takes, the cut timeline, the render state and the spend ledger. The pages only read; curate through pp_eval."))
          (if
            (null? projects)
            (html/p*
              (html/attr "class" "muted")
              (html/text
                "No project row yet — create one, then plan shots and takes."))
            (html/ul
              ""
              (html/join
                (list/map
                  (lambda (p)
                    (html/li
                      ""
                      (html/join
                        (list
                          (studio/project-link
                            (studio/field p "slug")
                            (studio/field p "slug"))
                          (html/text " ")
                          (html/text (studio/field p "title"))))))
                  projects)))))))))

;; ---------- one project ----------

(define studio/cut-links
  (lambda (project labels cut)
    "One link per cut label of a project, the shown cut marked, so switching
a recut is one click."
    (if
      (null? labels)
      (html/text "no cut yet")
      (html/join
        (list/map
          (lambda (l)
            (html/join
              (list
                (html/a
                  (string-append
                    "/studio/project?slug="
                    (as-str project)
                    "&cut="
                    (as-str l))
                  (html/text
                    (string-append
                      (as-str l)
                      (if (string-eq (as-str l) (as-str cut)) " · shown" ""))))
                (html/text " "))))
          labels)))))

(define studio/project-page
  (lambda ()
    "GET /studio/project?slug=<slug> -- ONE project's studio page: the
cast/library panel, the shot table with its take picker, the cut timeline,
the render state and the spend panel. ?cut= picks the cut (default: the
first label the project's edl rows name). PURE: it reads this branch's rows
and creates none."
    (let ((slug (studio/param "slug")))
      (if
        (string-eq slug "")
        (studio/page)
        (let
          ((hit
            (list/filter
              (lambda (p) (string-eq (studio/field p "slug") slug))
              (studio/projects))))
          (if
            (null? hit)
            (status-response
              404
              (string-append
                "<h1>not found</h1><p>No project "
                (html-escape slug)
                " on this branch.</p><p><a href=\"/studio\">back to /studio</a></p>"))
            (let ((edl (studio/edl slug)))
              (let ((cut (studio/cut edl)))
                (html/page
                  (list
                    (studio/style)
                    (studio/nav)
                    (html/h1 (html/text (studio/field (car hit) "title")))
                    (html/p*
                      (html/attr "class" "muted")
                      (html/text
                        (string-append
                          "project "
                          slug
                          " · "
                          (studio/field (car hit) "fps")
                          " fps · "
                          (studio/field (car hit) "resolution"))))
                    (html/p*
                      (html/attr "class" "muted")
                      (html/join
                        (list
                          (html/text "cuts: ")
                          (studio/cut-links
                            slug
                            (studio/cut-labels edl (list))
                            cut))))
                    (html/h2 "Cast / library")
                    (studio/library-panel slug)
                    (html/h2 "Shots")
                    (studio/shot-table slug cut)
                    (html/h2 "Cut timeline")
                    (studio/cut-timeline slug cut)
                    (html/h2 "Render state")
                    (studio/render-state slug cut)
                    (html/h2 "Spend")
                    (studio/spend-panel slug cut))))))))))))

;; ---------- one shot ----------

(define studio/take-by-id
  (lambda (shot id)
    "The take row of SHOT whose id is ID (<shot>-<n>, the id an edl row
names), or an empty dict."
    (let
      ((hit
        (list/filter
          (lambda (t) (string-eq (studio/take-id t) (as-str id)))
          (studio/takes-of-shot shot))))
      (if (null? hit) (dict-set* "{}" (list)) (car hit)))))

(define studio/take-pointer
  (lambda (t)
    "A take's media pointer as text: content hash · path relative to a media
root. Never bytes, never an absolute path."
    (string-append
      (studio/field t "media_hash")
      " · "
      (studio/field t "media_path"))))

(define studio/chosen-take-line
  (lambda (project cut shot)
    "The take the cut chose for ONE shot as text: its id and its media
pointer (the file the shot row's chosen take stands for), or a dash when the
cut names no take of this shot."
    (let ((id (studio/chosen-take (studio/cut-rows project cut) shot)))
      (if
        (string-eq id "")
        "chosen take: —"
        (string-append
          "chosen take: "
          id
          " · "
          (studio/take-pointer (studio/take-by-id shot id)))))))

(define studio/cast-row
  (lambda (c)
    "ONE cast binding as a row: asset, role, wardrobe."
    (html/tag
      "tr"
      ""
      (html/join
        (list
          (studio/td (studio/field c "asset"))
          (studio/td (studio/field c "role"))
          (studio/td (studio/field c "wardrobe")))))))

(define studio/shot-page
  (lambda ()
    "GET /studio/shot?project=<slug>&shot=<slug> -- ONE shot: its cast
bindings (who appears, in which role), every take of the shot with the take
the cut chose marked, and the pointer of the chosen take. PURE: it reads
this branch's rows and creates none."
    (let ((project (studio/param "project")))
      (let ((shot (studio/param "shot")))
        (if
          (or (string-eq project "") (string-eq shot ""))
          (studio/page)
          (let ((s (studio/shot-of project shot)))
            (if
              (string-eq (studio/field s "slug") "")
              (status-response
                404
                (string-append
                  "<h1>not found</h1><p>No shot "
                  (html-escape shot)
                  " in project "
                  (html-escape project)
                  ".</p><p><a href=\"/studio\">back to /studio</a></p>"))
              (let ((edl (studio/edl project)))
                (let ((cut (studio/cut edl)))
                  (html/page
                    (list
                      (studio/style)
                      (studio/nav)
                      (html/p*
                        (html/attr "class" "muted")
                        (html/join
                          (list
                            (studio/project-link project project)
                            (html/text " · shot "))))
                      (html/h1 (html/text shot))
                      (html/p*
                        (html/attr "class" "muted")
                        (html/text
                          (string-append
                            "ord "
                            (studio/field s "ord")
                            " · "
                            (studio/field s "dur_target")
                            " frames planned · cut "
                            cut)))
                      (html/p*
                        (html/text (studio/field s "summary")))
                      (html/h2 "Cast")
                      (studio/cast-table shot)
                      (html/h2 "Takes")
                      (studio/take-picker project cut shot)
                      (html/p*
                        (html/attr "class" "muted")
                        (html/text
                          (studio/chosen-take-line project cut shot)))))))))))))

(define studio/cast-table
  (lambda (shot)
    "The cast bindings of ONE shot as a table, with an empty state."
    (let ((rows (studio/cast-of-shot shot)))
      (if
        (null? rows)
        (html/p*
          (html/attr "class" "muted")
          (html/text
            "No character bound to this shot yet — bind one with the shot-cast writer."))
        (html/tag
          "table"
          (html/attr "class" "studio-rows")
          (html/join
            (list
              (html/tag
                "thead"
                ""
                (html/tag
                  "tr"
                  ""
                  (html/join
                    (list
                      (studio/th "asset")
                      (studio/th "role")
                      (studio/th "wardrobe")))))
              (html/tag
                "tbody"
                ""
                (html/join (list/map studio/cast-row rows))))))))))

;; ---------- exports ----------

(define studio/export-row
  (lambda (j)
    "ONE finished render as an export row: the cut, its cache hash and the
output pointer (content hash + relative path)."
    (html/tag
      "tr"
      ""
      (html/join
        (list
          (studio/td (studio/field j "cut"))
          (studio/td (studio/field j "edl_hash"))
          (studio/td (studio/field j "out_hash"))
          (studio/td (studio/field j "out_path")))))))

(define studio/export-page
  (lambda ()
    "GET /studio/export -- the studio's rendered outputs: every finished
render job (cut, cache key, output pointer), or one project's when
?project=<slug> is given. PURE: it reads rows and creates none."
    (let ((project (studio/param "project")))
      (let
        ((jobs
          (list/filter
            (lambda (j)
              (and
                (string-eq (studio/field j "state") "done")
                (if
                  (string-eq project "")
                  (string-eq project "")
                  (string-eq (studio/field j "project") project))))
            (studio/rows-of (quote render-job) 1000))))
        (html/page
          (list
            (studio/style)
            (studio/nav)
            (html/h1 "Export")
            (html/p*
              (html/attr "class" "muted")
              (html/text
                "Rendered cuts: the render job is a memoized pure function of the cut, and its output is a pointer (content hash + path relative to a media root)."))
            (html/p*
              (html/attr "class" "muted")
              (html/join
                (list
                  (html/a "/studio/export" (html/text "all projects"))
                  (html/text " · ")
                  (html/a
                    (string-append "/studio/export?project=" project)
                    (html/text "this project")))))
            (if
              (null? jobs)
              (html/p*
                (html/attr "class" "muted")
                (html/text "Nothing rendered yet — queue a render of a cut."))
              (html/tag
                "table"
                (html/attr "class" "studio-render-rows")
                (html/join
                  (list
                    (html/tag
                      "thead"
                      ""
                      (html/tag
                        "tr"
                        ""
                        (html/join
                          (list
                            (studio/th "cut")
                            (studio/th "cache key")
                            (studio/th "output hash")
                            (studio/th "path")))))
                    (html/tag
                      "tbody"
                      ""
                      (html/join (list/map studio/export-row jobs)))))))))))))

;; ---------- agent-access: pp_eval edit/… as the API ----------
;;
;; The /studio pages above are the HUMAN view. An AGENT drives the same rows
;; through pp_eval: one small, named set of calls per loop — library, cast,
;; gen, cut — so a session is a few documented calls and not a bespoke
;; script. Every name listed here is either a writer in libs/edit (edit/…)
;; or a pure rule of libs/film_edit/film_edit.ml, and the agent test pins
;; each one against its definition: a name that drifts is a broken loop, not
;; a doc typo.
;;
;; PURE: this section prints the contract and creates nothing.

(define agent/loops
  (lambda ()
    "The four loops an agent drives through pp_eval: library, cast, gen and
cut."
    (list "library" "cast" "gen" "cut")))

(define agent/entries
  (lambda (loop)
    "The named pp_eval calls ONE loop drives, in the order an agent makes
them: edit/… writers from libs/edit and the pure rules of
libs/film_edit/film_edit.ml. A name listed here must be defined there — a
loop that names a call nobody defined is a broken loop."
    (if
      (string-eq loop "library")
      (list "edit/asset-upsert" "edit/asset-get" "edit/assets")
      (if
        (string-eq loop "cast")
        (list
          "edit/shot-cast"
          "edit/shot-ref"
          "edit/expand"
          "edit/promote-take")
        (if
          (string-eq loop "gen")
          (list "gen_submit" "gen_submit_http" "gen_poll" "gen_land")
          (if
            (string-eq loop "cut")
            (list
              "edit/choose"
              "edit/edl-add"
              "edit/line-choose"
              "edit/cue-add"
              "edit/export-mlt"
              "render")
            (list)))))))

(define agent/join
  (lambda (names acc)
    "NAMES joined by \", \" on top of ACC."
    (if
      (null? names)
      acc
      (agent/join
        (cdr names)
        (string-append
          acc
          (if (string-eq acc "") "" ", ")
          (as-str (car names)))))))

(define agent/loop-doc
  (lambda (loop)
    "ONE loop as a contract line: its name, then its calls in order."
    (string-append loop ": " (agent/join (agent/entries loop) ""))))

(define agent/doc
  (lambda ()
    "The pp_eval contract an agent reads before driving the studio: the four
loops and their calls, the media-pointer rule, the project-AND-cut scoping of
a cut and the smokes an operator runs. PURE: it prints text, creates no rows."
    (string-append
      "pp_eval edit/… is the studio API; the /studio pages are a human view of the same rows.\n"
      "library — an asset row (slug, kind, appearance lock); its media is a content hash plus a path relative to a media root, never bytes and never an absolute path.\n"
      (agent/loop-doc "library")
      "\n"
      "cast — a typed cast/ref row per shot and expand reads those bindings; promote a take into a character primary ref.\n"
      (agent/loop-doc "cast")
      "\n"
      "gen — a pending take snapshots its expanded inputs before any HTTP leaves, and landing freezes that snapshot.\n"
      (agent/loop-doc "gen")
      "\n"
      "cut — fork a cut branch, retarget the cast, swap a take, render; edl rows are scoped by project AND cut and a render is a memoized pure function of them.\n"
      (agent/loop-doc "cut"))))

;; ---------------------------------------------------------------------------
;; Routes (vault-declared; ride the lib body via the MIRROR boot seed)
;; ---------------------------------------------------------------------------
;; All four studio paths are WHOLE paths, so the pp route table matches them
;; directly: the index, one project (slug in the query string), one shot and
;; the export list.
(route "/studio" "studio/page" "private")
(route "/studio/project" "studio/project-page" "private")
(route "/studio/shot" "studio/shot-page" "private")
(route "/studio/export" "studio/export-page" "private"))
