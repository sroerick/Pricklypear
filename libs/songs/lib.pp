

(define songs/acc-str
  (lambda (a)
    "Render an alteration as accidentals."
    (cond
      ((= a 0) "")
      ((= a 1) "#")
      ((= a -1) "b")
      ((= a 2) "##")
      ((= a -2) "bb")
      (else ""))))

;; ---------- model ----------

(define songs/all
  (lambda ()
    "All chordsong rows, up to 200."
    (rows (quote chordsong) 200)))

(define songs/all-digits-loop
  (lambda (s i)
    "Digit-scan helper."
    (if (>= i (string-length s))
      #t
      (if (string-contains? "0123456789" (songs/char-at s i))
        (songs/all-digits-loop s (+ i 1))
        #f))))

(define songs/all-digits?
  (lambda (s)
    "True when s is non-empty and all ASCII digits."
    (if (string-eq s "") #f (songs/all-digits-loop s 0))))

(define songs/alter-for
  (lambda (base target)
    "Shortest alteration making base+alter = target mod 12."
    (let ((d (songs/fmod (- target base) 12)))
      (if (> d 6) (- d 12) d))))

(define songs/bar-group-html
  (lambda (group target roman? skey)
    "Render one bar-group (events sharing one bar) as cells."
    (html/div (html/attr "class" "song-bars")
      (html/join
        (list/map
          (lambda (ev)
            (let ((shown (if (null? target) (car ev) (songs/transpose-chord (car ev) skey target))))
              (songs/cell-html ev shown roman? skey)))
          group)))))

(define songs/bar-ticks
  (lambda (meter)
    "Ticks per bar (12 per beat)."
    (* (car meter) 12)))

(define songs/bars-html
  (lambda (bars target roman? skey)
    "Render a section's bar list, one bar group per row."
    (if (null? bars)
      ""
      (html/div (html/attr "class" "song-chart")
        (html/join
          (list/map (lambda (bg) (songs/bar-group-html bg target roman? skey))
                    (songs/group-bars bars)))))))

(define songs/bars-len
  (lambda (bars)
    "Total ticks spanned by a list of events (max end)."
    (songs/bars-len-acc bars 0)))

(define songs/bars-len-acc
  (lambda (bars acc)
    "Accumulator for bars-len."
    (if (null? bars)
      acc
      (let ((e (+ (nth (car bars) 1) (nth (car bars) 2))))
        (songs/bars-len-acc (cdr bars) (if (> e acc) e acc))))))

(define songs/best-spelling
  (lambda (midi)
    "Spell a semitone 0..11 with the simplest letter+accidental."
    (let ((best (songs/best-spelling-i midi 0 () 9)))
      (car (cdr best)))))

(define songs/best-spelling-i
  (lambda (midi i best bestcost)
    "Pick the letter/alteration with the fewest accidentals."
    (if (>= i 7)
      (list () best)
      (let* ((base (nth songs/letter-semis i))
             (a (songs/alter-for base midi))
             (cost (if (< a 0) (- 0 a) a)))
        (if (and (< cost bestcost) (>= a -2) (<= a 2))
          (songs/best-spelling-i midi (+ i 1) (list i a) cost)
          (songs/best-spelling-i midi (+ i 1) best bestcost))))));; package songs -- chord charts and the layered music representation
;; (borge/songs.borg M1). Work branch admin/dev; promote to system/main
;; once the Kadosh acceptance test passes.
;;
;; L0 algebra: spelled pitch classes, the finite chord-quality table,
;; keys/modes, roman numerals, key-fit. L1: the chart DSL parser/printer.
;; Faces: /songs index + chart + transpose(?key=) + roman(?roman=1) +
;; uke diagrams(?inst=uke) + editor(?edit=1).
;;
;; Values are lists (no records). pitch-class = (letter-index alter).
;; chord = (root bass quality degrees), degrees = list of the proper
;; 2-list (degree semitones). Improper/dotted pairs are NOT used: the
;; reader rejects dotted notation, so the IR is proper lists only
;; (borge/songs.borg representation invariant 3).
;; key = (tonic mode) with mode "major"/"minor".
;; song AST = (meta sections); meta = (key meter tempo).
;;
;; Kernel semantics this package relies on (verified live, admin/dev):
;;   substring is (s start LENGTH) — NOT (start end);
;;   mod is truncated (negative stays negative) -> songs/fmod floors;
;;   only #f is falsy (0 "" () are all truthy);
;;   data rows need EVERY declared field on create AND update.

;; ---------- string helpers ----------

(define songs/blank?
  (lambda (s)
    "True when s is null or an empty string."
    (if (null? s) #t (string-eq (as-str s) ""))))

(define songs/by-slug
  (lambda (slug)
    "Row (id . fields) by slug, or ()."
    (songs/find-by-slug (songs/all) (as-str slug))))

(define songs/canonical
  (lambda (score)
    "Canonical score value: JSON-normalized (dotted pairs -> proper lists)."
    (json-parse (json-emit score))))

(define songs/cell-html
  (lambda (ev shown roman? sec-key)
    "One chord cell; roman computed on the ORIGINAL chord."
    (let* ((chord (car ev))
           (num (if roman? (songs/roman chord sec-key) ""))
           (fit (if roman? (songs/fit chord sec-key) "")))
      (html/tag "span"
        (html/attrs
          (list (html/attr "class" (string-append "song-cell" (if (string-eq fit "") "" (string-append " fit-" fit))))))
        (html/join
          (list
            (html/tag "span" (html/attr "class" "glyph") (html/text (songs/chord-str shown)))
            (if (string-eq num "")
              ""
              (html/tag "span" (html/attr "class" "rom") (html/text num)))))))))

(define songs/char-at
  (lambda (s i)
    "One-character substring at index i."
    (substring s i 1)))

(define songs/chart-body
  (lambda (sections target roman? errs)
    "The chart proper, plus any parse errors."
    (html/join
      (list
        (if (null? errs)
          ""
          (html/div (html/attr "class" "song-errors")
            (html/join
              (list/map (lambda (e) (html/p* "" (html/text (string-append "line " (as-str (car e)) ": " (nth e 2))))) errs))))
        (html/join (list/map (lambda (s) (songs/section-html s target roman?)) sections))))))

(define songs/chart-page
  (lambda (slug)
    "GET /songs?slug=... : the chart view with transpose/roman/uke faces."
    (let ((row (songs/by-slug slug)))
      (if (null? row)
        (html/page (list (html/h1 "Songs") (html/p* (html/attr "class" "muted") (html/text (string-append "No song: " slug)))))
        (let* ((f (cdr row))
               (body (as-str (dict-get f "body")))
               (title (as-str (dict-get f "title")))
               (prog? (string-eq (songs/form body) "program"))
               (scored (if prog? (songs/score-or-error body) (songs/parse body)))
               (prog-err (if (and prog? (pair? scored) (string? (car scored)) (string-eq (car scored) "error"))
                           (list (list 1 "program" (string-append "could not run: " (nth scored 1))))
                           (list)))
               (parsed (if (null? prog-err) scored (list (list (songs/parse-key "C") (list 4 4) 100) (list))))
               (sections (car (cdr parsed)))
               (errs (if prog? prog-err (songs/validate body)))
               (qkey (as-str (request-param "key")))
               (key-arg (if (songs/blank? qkey) () (songs/parse-key qkey)))
               (roman? (string-eq (as-str (request-param "roman")) "1"))
               (inst (as-str (request-param "inst")))
               (edit? (string-eq (as-str (request-param "edit")) "1")))
          (html/page
            (list
              (songs/css)
              (html/h1 (html/text title))
              (html/div (html/attr "class" "song-hdr")
                (html/join
                  (list
                    (html/span "" (html/text (string-append "slug " slug)))
                    (html/span "" (html/text (string-append "key " (songs/key-str (car (car parsed))))))
                    (html/a (string-append "/songs?slug=" slug "&edit=1") (html/text "edit"))
                    (html/a (string-append "/songs?slug=" slug "&roman=1") (html/text "roman"))
                    (html/a (string-append "/songs?slug=" slug "&inst=uke") (html/text "uke")))))
              (songs/key-links slug)
              (if edit?
                (songs/editor-html slug title body)
                (songs/chart-body sections key-arg roman? errs))
              (if (string-eq inst "uke")
                (songs/diagrams-html sections)
                ""))))))))

(define songs/chord-key
  (lambda (chord)
    "Voicing/analysis key: root pc + quality, bass dropped."
    (string-append (songs/pc-str (car chord)) (nth chord 2))))

(define songs/chord-str
  (lambda (chord)
    "Canonical string of a parsed chord."
    (let ((root (car chord)) (bass (car (cdr chord))) (q (nth chord 2)))
      (string-append
        (songs/pc-str root)
        q
        (if (null? bass) "" (string-append "/" (songs/pc-str bass)))))))

(define songs/chord-tones
  (lambda (chord)
    "Semitone pitch classes of all chord tones."
    (let ((root-midi (songs/pc-midi (car chord))) (degs (nth chord 3)))
      (cons root-midi
            (list/map (lambda (d) (songs/fmod (+ root-midi (nth d 1)) 12)) degs)))))

(define songs/count-bars
  (lambda (sections)
    "Total bars across sections."
    (list/foldl (lambda (acc s) (+ acc (count (nth s 4)))) 0 sections)))

;; ---------- rendering ----------

(define songs/css
  (lambda
    ()
    (html/tag
      "style"
      ""
      (html/join
        (list
          ".song-chart{margin:1.25rem 0}"
          ".song-sec{margin:1rem 0}"
          ".song-sec h3{margin:.2rem 0;font-size:1rem;letter-spacing:.02em}"
          ".song-bars{display:flex;flex-wrap:wrap;gap:.4rem;margin:.2rem 0}"
          ".song-cell{border:1px solid #cfc9bf;border-radius:6px;padding:.35rem .6rem;min-width:3.2rem;text-align:center;background:#fffdf8}"
          ".song-cell .glyph{font-weight:600;font-size:1.05rem}"
          ".song-cell .rom{display:block;font-size:.72rem;color:#7a6f60;margin-top:.15rem}"
          ".song-cell.fit-borrowed{border-color:#c9a227;background:#fdf6e3}"
          ".song-cell.fit-chromatic{border-color:#b4553f;background:#fbeeea}"
          ".song-cell.fit-pivot{border-color:#6b5ca5;background:#f1eefb}"
          ".song-lyrics{color:#6a6258;font-style:italic;margin:.3rem 0 .6rem;white-space:pre-wrap}"
          ".song-melody{font-family:ui-monospace,monospace;color:#3f5d4a;margin:.25rem 0 .4rem;white-space:pre-wrap}"
          ".song-hdr{display:flex;flex-wrap:wrap;gap:.8rem;align-items:baseline;color:#6a6258}"
          ".song-keylinks a{margin-right:.4rem}"
          ".song-diagrams{display:flex;flex-wrap:wrap;gap:.8rem;margin:1rem 0}"
          ".song-diag{border:1px solid #cfc9bf;border-radius:6px;padding:.5rem .6rem;text-align:center;background:#fffdf8}"
          ".song-diag .name{font-weight:600}"
          ".song-diag pre{margin:.35rem 0 0;font-size:.78rem;line-height:1.25}"
          ".song-errors{color:#b4553f;margin:.6rem 0}"))))
  "The /songs stylesheet block.")

(define songs/degree-of
  (lambda (pc key)
    "0-based scale degree + accidental prefix, matched by LETTER."
    (let* ((tonic (car key))
           (d (songs/fmod (- (car pc) (car tonic)) 7))
           (scale (songs/scale key))
           (dm (songs/pc-midi (nth scale d)))
           (pm (songs/pc-midi pc))
           (diff (songs/fmod (- pm dm) 12)))
      (list d (songs/degree-prefix diff)))))

(define songs/degree-prefix
  (lambda (diff)
    "Accidental prefix for a scale-degree offset in semitones."
    (cond
      ((= diff 0) "")
      ((= diff 1) "#")
      ((= diff 2) "##")
      ((= diff 11) "b")
      ((= diff 10) "bb")
      ((< diff 6) "#")
      (else "b"))))

(define songs/diagram-html
  (lambda (chord)
    "One ukulele diagram card."
    (let ((frets (songs/uke-voicing chord)))
      (html/div (html/attr "class" "song-diag")
        (html/join
          (list
            (html/div (html/attr "class" "name") (html/text (songs/chord-str chord)))
            (html/tag "pre" "" (html/text
              (if (null? frets)
                "no voicing"
                (songs/fret-table frets))))))))))

(define songs/diagrams-html
  (lambda (sections)
    "The ukulele diagram strip for a song."
    (html/div (html/attr "class" "song-diagrams")
      (html/join (list/map songs/diagram-html (songs/distinct-chords sections))))))

(define songs/diatonic-quality
  (lambda (key degree)
    "Expected triad class on a scale degree (natural minor / major)."
    (let ((mode (car (cdr key))))
      (if (string-eq mode "minor")
        (nth (list "minor" "dim" "major" "minor" "minor" "major" "major") degree)
        (nth (list "major" "minor" "minor" "major" "major" "minor" "dim") degree)))))

(define songs/dir-get
  (lambda (dirs k d)
    "Directive k from dirs, else d."
    (let ((e (assoc k dirs)))
      (if (null? e) d (nth e 1)))))

;; ---------- program front end (program-authority, borge/songs.borg) ----------
;;
;; A composition body is SOURCE with a front-end directive: `form chart`
;; (default) parses the L1 DSL; `form program` evaluates Nopales source in
;; the read-only example-eval sandbox and decodes its canonical form.
;;
;; The score IR is PROPER LISTS ONLY (representation invariant 3), so the
;; native reader is the round-trip authority: (read-string (str score))
;; equals the score. The sandbox returns a printed value, so the bridge is
;; (example-eval BODY) -> (as-str) -> (json-parse); JSON is the WIRE
;; serialization used by engines/manifests, and canonicalizing both front
;; ends through it makes the honesty test parse(chart(p)) == eval(p)
;; decidable with (equal?). (2026-10-03: dots removed from the model, which
;; is what made the native reader able to round-trip a score at all.)

(define songs/directive-index
  (lambda (lines i)
    "Index of the first non-blank, non-comment line, or ()."
    (cond
      ((null? lines) ())
      (else
        (let ((l (string-trim (car lines))))
          (if (or (string-eq l "") (songs/starts-with? l ";"))
            (songs/directive-index (cdr lines) (+ i 1))
            i))))))

;; ---------- L4 ground floor: performance + manifest ----------
;;
;; score -> PERFORMANCE (pure function of score + DIRECTIVES; directives
;; are data) -> MANIFEST (the control-plane/data-plane contract every
;; renderer consumes). Proper lists only (invariant 3); JSON objects are
;; (cons "key" value) alists, which (json-emit) emits as objects.

(define songs/directives-default
  (lambda ()
    "Default performance directives (data, seeded); proper-list entries.
The nested strum value is a cons-cell alist so (json-emit) writes a JSON
object (the wire idiom; the score IR itself stays dots-free)."
    (list
      (list "seed" 1)
      (list "tempo" ())
      (list "tempo_scale" 1.0)
      (list "dyn" 0.8)
      (list "artic" "")
      (list "strum" (list (cons "dir" "down") (cons "spread_ms" 18)))
      (list "microtime" 0)
      (list "patch" "uke/default")
      (list "bake" (list)))))

(define songs/distinct-acc
  (lambda (sections acc)
    "Accumulate distinct chords."
    (if (null? sections)
      (reverse acc)
      (songs/distinct-acc (cdr sections)
        (songs/distinct-bars (nth (car sections) 4) acc)))))

(define songs/distinct-bars
  (lambda (bars acc)
    "Accumulate distinct chords over one section's bars."
    (if (null? bars)
      acc
      (let ((c (car (car bars))))
        (if (songs/has-key? acc (songs/chord-key c))
          (songs/distinct-bars (cdr bars) acc)
          (songs/distinct-bars (cdr bars) (cons c acc)))))))

(define songs/distinct-chords
  (lambda (sections)
    "Distinct chords across sections, first-seen order."
    (songs/distinct-acc sections (list))))

(define songs/drop-n
  (lambda (xs n)
    "Drop the first n elements."
    (if (or (<= n 0) (null? xs)) xs (songs/drop-n (cdr xs) (- n 1)))))

(define songs/editor-html
  (lambda (slug title body)
    "The chart editor form."
    (html/div (html/attr "class" "song-editor")
      (html/form "POST" "/songs"
        (html/attrs (list (html/attr "style" "display:flex;flex-direction:column;gap:.5rem;max-width:52rem")))
        (html/join
          (list
            (html/hidden "action" "save")
            (html/hidden "slug" slug)
            (html/label "" (html/join (list (html/text "Title ")
              (html/input (html/attrs (list (html/attr "type" "text") (html/attr "name" "title") (html/attr "value" title)))))))
            (html/tag "textarea" (html/attrs (list (html/attr "name" "body") (html/attr "rows" "18") (html/attr "style" "font-family:monospace;width:100%"))) (html/text body))
            (html/button (html/attr "type" "submit") "Save")))))))

(define songs/eval-program
  (lambda (body)
    "Evaluate a form program body in the read-only sandbox -> score value."
    (songs/eval-program-window body () ())))

(define songs/eval-program-raw
  (lambda (body win-start win-end)
    "Evaluate a form program body in the read-only sandbox -> materialized
score value (preserving any __bake__ tags for the bake planner)."
    (songs/json-value
      (as-str (example-eval
                (string-append "(json-emit (songs/score-materialize (begin "
                               (songs/program-source body)
                               ") "
                               (if (null? win-start) "()" (as-str win-start))
                               " "
                               (if (null? win-end) "()" (as-str win-end))
                               "))"))))))

(define songs/eval-program-window
  (lambda (body win-start win-end)
    "Evaluate a form program body over an optional finite bar window [win-start, win-end)."
    (songs/strip-score-bakes (songs/eval-program-raw body win-start win-end))))

(define songs/events-bars
  (lambda (chords start ticks)
    "Events for chords each taking one full bar."
    (if (null? chords)
      (list)
      (let ((c (songs/parse-chord (car chords))))
        (if (null? c)
          (songs/events-bars (cdr chords) start ticks)
          (cons (list c start ticks)
                (songs/events-bars (cdr chords) (+ start ticks) ticks)))))))

(define songs/events-even
  (lambda (chords start part)
    "Events for chords sharing one bar, each part ticks."
    (if (null? chords)
      (list)
      (let ((c (songs/parse-chord (car chords))))
        (if (null? c)
          (songs/events-even (cdr chords) start part)
          (cons (list c start part)
                (songs/events-even (cdr chords) (+ start part) part)))))))

(define songs/events-from-group
  (lambda (inner meter start)
    "Events for a | ... | group starting at tick start."
    (let ((toks (songs/tokens inner)))
      (if (songs/index-of toks "/" 0)
        (let ((chords (list/filter (lambda (t) (not (string-eq t "/"))) toks)))
          (let ((k (count chords)))
            (if (= k 0)
              (list)
              (songs/events-even chords start (quotient (songs/bar-ticks meter) k)))))
        (songs/events-bars toks start (songs/bar-ticks meter))))))

(define songs/fields
  (lambda (slug title body)
    "Build chordsong fields JSON."
    (dict-set* "{}" (list "slug" (as-str slug) "title" (as-str title)
                          "body" (as-str body) "tags" "" "day" (date-today)))))

(define songs/find-by-slug
  (lambda (rs s)
    "Row (id . fields) whose slug = s, or ()."
    (cond
      ((null? rs) ())
      ((string-eq (as-str (dict-get (cdr (car rs)) "slug")) s) (car rs))
      (else (songs/find-by-slug (cdr rs) s)))))

(define songs/find-char
  (lambda (s ch i)
    "Index of first ch at or after i, or ()."
    (cond
      ((>= i (string-length s)) ())
      ((string-eq (songs/char-at s i) ch) i)
      (else (songs/find-char s ch (+ i 1))))))

(define songs/find-midi
  (lambda (scale midi i)
    "Index of first scale pc whose semitone = midi, or ()."
    (cond
      ((>= i 7) ())
      ((= (songs/pc-midi (nth scale i)) midi) i)
      (else (songs/find-midi scale midi (+ i 1))))))

(define songs/fit
  (lambda (chord key)
    "diatonic | borrowed | chromatic | pivot classification of a chord in a key."
    (let ((tones (songs/chord-tones chord))
          (set (list/map songs/pc-midi (songs/scale key))))
      (cond
        ((songs/subset? tones set)
         (let ((d (songs/degree-of (car chord) key)))
           (if (and (string-eq (car (cdr d)) "")
                    (string-eq (songs/triad-class (nth chord 2))
                               (songs/diatonic-quality key (car d))))
             "diatonic"
             "borrowed")))
        ((songs/pivot? chord key) "pivot")
        ((songs/subset? tones (songs/parallel-scale key)) "borrowed")
        (else "chromatic")))))

(define songs/flush-section
  (lambda (sec-name key meter tempo bars texts melody sections)
    "Cons the current section onto the accumulator when non-empty."
    (if (and (songs/blank? sec-name) (null? bars) (null? texts) (null? melody))
      sections
      (cons (list sec-name key meter tempo bars (reverse texts) melody) sections))))

(define songs/fmod
  (lambda (n m)
    "Floor modulo (mod is truncated): result always in 0..m-1."
    (let ((r (mod n m)))
      (if (< r 0) (+ r m) r))))

(define songs/form
  (lambda (body)
    "Front-end directive of a composition body: program | chart (default)."
    (let* ((lines (string-split (as-str body) "\n"))
           (i (songs/directive-index lines 0)))
      (if (null? i)
        "chart"
        (let* ((first (string-trim (nth lines i)))
               (toks (songs/tokens first)))
          (if (and (songs/starts-with? first "form ") (>= (count toks) 2))
            (nth toks 1)
            "chart"))))))

(define songs/fret-table
  (lambda (frets)
    "A plain-text uke grid for a 4-digit frets string."
    (let ((f (songs/frets-list frets 0)))
      (string-append
        "G " (songs/mark-loop 1 (nth f 0)) "\n"
        "C " (songs/mark-loop 1 (nth f 1)) "\n"
        "E " (songs/mark-loop 1 (nth f 2)) "\n"
        "A " (songs/mark-loop 1 (nth f 3))))))

(define songs/frets-list
  (lambda (s i)
    "Digits of a frets string as ints."
    (if (>= i (string-length s))
      (list)
      (cons (songs/safe-int (songs/char-at s i)) (songs/frets-list s (+ i 1))))))

(define songs/group-bars
  (lambda (bars)
    "Group events by bar start tick (one group per bar)."
    (songs/group-bars-acc bars (list) (list) ())))

(define songs/group-bars-acc
  (lambda (bars cur cur-start groups)
    "Grouping accumulator."
    (cond
      ((null? bars)
       (reverse (if (null? cur) groups (cons (reverse cur) groups))))
      ((null? cur) (songs/group-bars-acc (cdr bars) (list (car bars)) (nth (car bars) 1) groups))
      ((= (nth (car bars) 1) cur-start) (songs/group-bars-acc (cdr bars) (cons (car bars) cur) cur-start groups))
      (else (songs/group-bars-acc (cdr bars) (list (car bars)) (nth (car bars) 1) (cons (reverse cur) groups))))))

(define songs/handle-post
  (lambda ()
    "POST /songs: save or delete a chart."
    (let ((action (as-str (request-param "action"))))
      (cond
        ((string-eq action "delete")
         (let ((row (songs/by-slug (as-str (request-param "slug")))))
           (if (null? row)
             (redirect "/songs")
             (seq (delete (quote chordsong) (car row)) (redirect "/songs")))))
        (else
          (seq
            (songs/save (as-str (request-param "slug"))
                        (as-str (request-param "title"))
                        (as-str (request-param "body")))
            (redirect (string-append "/songs?slug=" (as-str (request-param "slug"))))))))))

(define songs/has-key?
  (lambda (acc k)
    "True when a chord with key k is already in acc."
    (cond ((null? acc) #f)
          ((string-eq (songs/chord-key (car acc)) k) #t)
          (else (songs/has-key? (cdr acc) k)))))

(define songs/index-of
  (lambda (xs x i)
    "Index of string x in xs at or after i, or ()."
    (cond
      ((null? xs) ())
      ((string-eq (car xs) x) i)
      (else (songs/index-of (cdr xs) x (+ i 1))))))

(define songs/index-page
  (lambda ()
    "GET /songs with no slug: the songbook index."
    (html/page
      (list
        (songs/css)
        (html/h1 "Songs")
        (html/p* (html/attr "class" "muted")
          (html/text "Chord charts on data_rows (type chordsong). One chart DSL per song; transpose, roman analysis, uke diagrams."))
        (songs/index-table (songs/all))))))

(define songs/index-row
  (lambda (row)
    "One index row."
    (let* ((f (cdr row))
           (slug (as-str (dict-get f "slug")))
           (title (as-str (dict-get f "title")))
           (body (as-str (dict-get f "body")))
           (prog? (string-eq (songs/form body) "program"))
           (scored (if prog? (songs/score-or-error body) (songs/parse body)))
           (err? (and prog? (pair? scored) (string? (car scored)) (string-eq (car scored) "error")))
           (meta (if err? () (car scored)))
           (key-txt (if err? "error" (songs/key-str (car meta))))
           (bar-txt (if err? 0 (songs/count-bars (car (cdr scored))))))
      (html/tag "tr" ""
        (html/join
          (list
            (html/tag "td" "" (html/a (string-append "/songs?slug=" slug) (html/text title)))
            (html/tag "td" "" (html/text key-txt))
            (html/tag "td" "" (html/text bar-txt))))))))

(define songs/index-table
  (lambda (rs)
    "Index table of songs."
    (if (null? rs)
      (html/p* (html/attr "class" "muted") (html/text "No songs yet."))
      (html/tag "table" (html/attr "class" "song-index")
        (html/join
          (list
            (html/tag "thead" ""
              (html/tag "tr" ""
                (html/join (list (html/tag "th" "" (html/text "Title"))
                                 (html/tag "th" "" (html/text "Key"))
                                 (html/tag "th" "" (html/text "Bars"))))))
            (html/tag "tbody" ""
              (html/join (list/map songs/index-row rs)))))))))

(define songs/json-value
  (lambda (s)
    "Decode a JSON string, unwrapping quoted-string layers."
    (let ((v (json-parse (as-str s))))
      (if (string? v)
        (let ((sv (as-str v)))
          (if (and (> (string-length sv) 1)
                   (or (string-eq (songs/char-at sv 0) "[")
                       (string-eq (songs/char-at sv 0) "{")))
            (songs/json-value sv)
            v))
        v))))

;; ---------- L0: transposition ----------

(define songs/key-interval
  (lambda (from to)
    "Ascending semitones from one key's tonic to another's."
    (songs/fmod (- (songs/pc-midi (car to)) (songs/pc-midi (car from))) 12)))

(define songs/key-links
  (lambda (slug)
    "Circle-of-fifths transpose links for a song."
    (html/div (html/attr "class" "song-keylinks")
      (html/join
        (list/map
          (lambda (k)
            (html/a (string-append "/songs?slug=" slug "&key=" k) (html/text k)))
          (list "C" "G" "D" "A" "E" "B" "F#" "Db" "Ab" "Eb" "Bb" "F"))))))

;; ---------- pages ----------

(define songs/key-str
  (lambda (key)
    "Display string of a key."
    (string-append (songs/pc-str (car key)) (if (string-eq (car (cdr key)) "minor") "m" ""))))

(define songs/last-char
  (lambda (s)
    "Final character of s (empty when s is empty)."
    (if (string-eq s "") "" (songs/char-at s (- (string-length s) 1)))))



(define songs/letter-index
  (lambda (s)
    "Index of a letter name in c..b, or ()."
    (songs/index-of songs/letters-lc (string-downcase (as-str s)) 0)))

;; ---------- L0: spelled pitch algebra ----------

(define songs/letter-semis
  (list 0 2 4 5 7 9 11)
  "Semitone offset of letters C D E F G A B.")
(define songs/letters-lc
  (list "c" "d" "e" "f" "g" "a" "b")
  "Lowercase letter names C D E F G A B.")
(define songs/letters-uc
  (list "C" "D" "E" "F" "G" "A" "B")
  "Uppercase letter names C D E F G A B.")

(define songs/lyrics-html
  (lambda (texts)
    "The annotation lines of a section, or the empty string."
    (if (null? texts)
      ""
      (html/div (html/attr "class" "song-lyrics") (html/text (string-join texts "\n"))))))

(define songs/manifest
  (lambda (body)
    "A composition body -> manifest value (with default directives)."
    (songs/manifest-value body (songs/directives-default))))

(define songs/manifest-json
  (lambda (body)
    "A composition body -> manifest JSON string."
    (json-emit (songs/manifest-value body (songs/directives-default)))))

(define songs/manifest-response
  (lambda (body)
    "A composition body -> an application/json response; a refused or failing program answers an error object, never a hang."
    (guard
      (lambda (e)
        (bytes-response "application/json" "0"
          (json-emit (list (cons "ok" #f) (cons "error" (nth e 1))))))
      (bytes-response "application/json" "0" (songs/manifest-json body)))))

(define songs/manifest-value
  (lambda (body dirs)
    "A composition body -> the renderer manifest value (JSON-ready); deterministic for a seeded body."
    (car (songs/manifest-cached body dirs "{}"))))

(define songs/manifest-window
  (lambda (body dirs win-start win-end)
    "A composition body -> manifest value over an explicit finite bar window [win-start, win-end)."
    (let ((wdirs (cons (list "window" (list win-start win-end)) dirs)))
      (car (songs/manifest-cached body wdirs "{}")))))

(define songs/manifest-cached
  (lambda (body dirs cache)
    "A composition body + directives + sha256 bake cache -> (manifest next-cache stats)."
    (let* ((form (songs/form body))
           (nondet? (songs/nondet? body))
           (nondet-reason (songs/nondet-reason body))
           (seed (songs/dir-get dirs "seed" 1))
           (win (songs/dir-get dirs "window" ()))
           (win-start (if (null? win) () (car win)))
           (win-end (if (null? win) () (car (cdr win))))
           (raw (if (string-eq form "program")
                  (songs/eval-program-raw body win-start win-end)
                  (if (string-eq form "chart")
                    (songs/chart-window (songs/parse body) win-start win-end)
                    (songs/parse-unknown-form form))))
           (prog-bakes (if (string-eq form "program") (songs/extract-program-bakes raw) (list)))
           (chart-bakes (if (string-eq form "chart") (songs/parse-bakes body) (list)))
           (dir-bakes (songs/normalize-bake-targets (songs/dir-get dirs "bake" (list))))
           (bake-targets (append prog-bakes (append chart-bakes dir-bakes)))
           (score (songs/canonical (songs/strip-score-bakes raw)))
           (perf (songs/perform score dirs))
           (planned (songs/plan-bakes perf bake-targets cache))
           (bakes (nth planned 0))
           (next-cache (nth planned 1))
           (stats (nth planned 2))
           (patch-id (songs/dir-get dirs "patch" "uke/default"))
           (patch (songs/patch-get patch-id))
           (has-mel? (songs/perf-has-melody? perf))
           (chords-prog
             (if (null? patch)
               (list (cons "voice" "chords") (cons "patch" patch-id))
               (list (cons "voice" "chords") (cons "patch" patch-id)
                     (cons "descriptor" (songs/patch-wire patch)))))
           (programs
             (if has-mel?
               (list chords-prog (list (cons "voice" "melody") (cons "patch" "voice/melody")))
               (list chords-prog)))
           (total-bars (songs/count-bars (car (cdr score))))
           (win-obj
             (if (null? win)
               (list (cons "start" 0) (cons "end" total-bars))
               (list (cons "start" win-start) (cons "end" win-end))))
           (manifest
             (list
               (cons "form" form)
               (cons "nondet" nondet?)
               (cons "nondet_reason" nondet-reason)
               (cons "seed" seed)
               (cons "window" win-obj)
               (cons "performance" perf)
               (cons "bakes" bakes)
               (cons "bake_stats" stats)
               (cons "programs" programs)
               (cons "video" (list (cons "cues" (list)) (cons "curves" (list))
                                    (cons "program" ""))))))
      (list manifest next-cache stats))))

(define songs/mark-loop
  (lambda (i fret)
    "A fret marker: open ring, fretted dot, or empty."
    (if (> i 4)
      ""
      (string-append
        (if (= i fret) "● " (if (= fret 0) (if (= i 1) "○ " "· ") "· "))
        (songs/mark-loop (+ i 1) fret)))))

(define songs/melody-html
  (lambda (mel target skey)
    "Render a section's melody line as spelled pitches, transposed when a
target key is set (the display projection of the melody voice)."
    (if (null? mel)
      ""
      (let ((shown (if (null? target) mel (songs/melody-transpose mel skey target))))
        (html/div (html/attr "class" "song-melody")
          (html/text (string-join (list/map (lambda (n) (songs/pitch-str (car n))) shown) " ")))))))

(define songs/melody-key-names
  (lambda (mel key)
    "Spell each melody note in the section key (reuse spell-in-key), so a
melody transposed/analyzed behaves like chord tones. Returns the note list
with the pitch replaced by its key-spelled pitch."
    (list/map
      (lambda (n)
        (let* ((p (car n)) (midi (songs/pitch-midi p))
               (sp (songs/spell-in-key key (songs/fmod midi 12))))
          (list (if (null? sp) p (list sp (car (cdr p)))) (nth n 1) (nth n 2))))
      mel)))

(define songs/melody-len
  (lambda (mel)
    "End tick of a melody note list (max start+dur)."
    (if (null? mel)
      0
      (let ((e (+ (nth (car mel) 1) (nth (car mel) 2))))
        (let ((rest (songs/melody-len (cdr mel))))
          (if (> e rest) e rest))))))

;; ---------- melody (m: lines) ----------

(define songs/melody-midi
  (lambda (p)
    "Semitone number of a spelled melody pitch; the melody counterpart of
songs/pitch-midi (spec borge/songs.borg section melody)."
    (songs/pitch-midi p)))

(define songs/melody-note
  (lambda (tok)
    "Parse a melody token -> (pitch start-tick dur-ticks) at cursor 0, or
() for a rest. Pitch is a SPELLED pitch-class + octave: ((letter alter) oct),
e.g. Bb4 -> ((6 -1) 4). Optional :N suffix = N BEATS (default 1 beat = 12
ticks). r/- is a rest of the same duration."
    (let* ((parts (string-split (as-str tok) ":"))
           (head (string-trim (car parts)))
           (beats (if (>= (count parts) 2)
                    (let ((b (songs/safe-int (nth parts 1)))) (if (null? b) 1 b))
                    1))
           (dur (* beats 12)))
      (if (or (string-eq head "r") (string-eq head "-") (string-eq head "_"))
        (list () 0 dur)
        (let ((n (string-length head)))
          (if (< n 2)
            ()
            ;; last char is the octave digit; the rest is the pitch class
            (let* ((oct-s (substring head (- n 1) 1))
                   (oct (songs/safe-int oct-s))
                   (pc (songs/parse-pc (substring head 0 (- n 1)))))
              (if (or (null? oct) (null? pc))
                ()
                (list (list pc oct) 0 dur)))))))))

(define songs/melody-parse
  (lambda (tokens start)
    "Parse whitespace-separated melody tokens -> a note list, each placed at
running start tick + accumulated durations. Rests are dropped from the
NOTE list but still advance time (a rest is absence, which the tick grid
already carries). `|` is a readable bar marker and is skipped. Returns
(notes next-tick); notes = (pitch start dur)."
    (if (null? tokens)
      (list () start)
      (let ((tok (car tokens)))
        (if (string-eq tok "|")
          (songs/melody-parse (cdr tokens) start)
          (let ((m (songs/melody-note tok)))
            (if (null? m)
              (songs/melody-parse (cdr tokens) start)
              (let* ((pitch (car m)) (dur (nth m 2))
                     (rest (songs/melody-parse (cdr tokens) (+ start dur))))
                (if (null? pitch)
                  rest
                  (list (cons (list pitch start dur) (car rest)) (nth rest 1)))))))))))

(define songs/melody-transpose
  (lambda (mel from to)
    "Transpose a melody note list from one key into another, respelling each
pitch through the target key (same rule as chord events)."
    (list/map
      (lambda (n)
        (let* ((p (car n))
               (new-pc (songs/transpose-pc (car p) from to)))
          (list (list new-pc (car (cdr p))) (nth n 1) (nth n 2))))
      mel)))

(define songs/minorish?
  (lambda (chord)
    "True when the chord's triad is minor or diminished."
    (let ((tc (songs/triad-class (nth chord 2))))
      (or (string-eq tc "minor") (string-eq tc "dim")))))

(define songs/nondet?
  (lambda (body)
    "True when the body's directive marks the program :nondet."
    (let* ((lines (string-split (as-str body) "\n"))
           (i (songs/directive-index lines 0)))
      (if (null? i)
        #f
        (string-contains? (string-trim (nth lines i)) ":nondet")))))

(define songs/nondet-reason
  (lambda (body)
    "Recorded reason when a body's directive marks :nondet, else empty string."
    (let* ((lines (string-split (as-str body) "\n"))
           (i (songs/directive-index lines 0)))
      (if (null? i)
        ""
        (let ((l (string-trim (nth lines i))))
          (if (not (string-contains? l ":nondet"))
            ""
            (let ((parts (string-split l ":nondet")))
              (let ((tail (if (>= (length parts) 2) (string-trim (nth parts 1)) "")))
                (if (string-eq tail "") "explicitly marked :nondet" tail)))))))))

(define songs/page
  (lambda ()
    "GET/POST /songs — chart index, chart view, editor, manifest JSON, MIDI export.
?fmt=show&slug=... serves the renderer manifest as application/json;
?fmt=midi&slug=... serves Standard MIDI File bytes (audio/midi);
?fmt=midi-report&slug=... serves the MIDI loss report as application/json."
    (if (string-eq (request-method) "POST")
      (songs/handle-post)
      (let ((slug (as-str (request-param "slug")))
            (fmt (as-str (request-param "fmt"))))
        (cond
          ((and (string-eq fmt "show") (not (songs/blank? slug)))
           (let ((row (songs/by-slug slug)))
             (if (null? row)
               (bytes-response "application/json" "0" (json-emit (list (cons "ok" #f) (cons "error" (string-append "no song: " slug)))))
               (songs/manifest-response (as-str (dict-get (cdr row) "body"))))))
          ((and (string-eq fmt "midi") (not (songs/blank? slug)))
           (let ((row (songs/by-slug slug)))
             (if (null? row)
               (bytes-response "application/json" "0" (json-emit (list (cons "ok" #f) (cons "error" (string-append "no song: " slug)))))
               (guard
                 (lambda (e)
                   (bytes-response "application/json" "0"
                     (json-emit (list (cons "ok" #f) (cons "error" (nth e 1))))))
                 (let ((exp (songs/midi-export-default (as-str (dict-get (cdr row) "body")))))
                   (bytes-response "audio/midi" "0" (cdr (assoc "bytes" exp))))))))
          ((and (string-eq fmt "midi-report") (not (songs/blank? slug)))
           (let ((row (songs/by-slug slug)))
             (if (null? row)
               (bytes-response "application/json" "0" (json-emit (list (cons "ok" #f) (cons "error" (string-append "no song: " slug)))))
               (guard
                 (lambda (e)
                   (bytes-response "application/json" "0"
                     (json-emit (list (cons "ok" #f) (cons "error" (nth e 1))))))
                 (let ((exp (songs/midi-export-default (as-str (dict-get (cdr row) "body")))))
                   (bytes-response "application/json" "0"
                     (json-emit
                       (list
                         (cons "ok" #t)
                         (cons "slug" slug)
                         (cons "format" (cdr (assoc "format" exp)))
                         (cons "ppqn" (cdr (assoc "ppqn" exp)))
                         (cons "tracks" (cdr (assoc "tracks" exp)))
                         (cons "byte_length" (cdr (assoc "byte_length" exp)))
                         (cons "loss_report" (cdr (assoc "loss_report" exp)))
                         (cons "loss_report_text" (cdr (assoc "loss_report_text" exp)))))))))))
          ((songs/blank? slug)
           (songs/index-page))
          (else
            (songs/chart-page slug)))))))

(define songs/parallel-key
  (lambda (key)
    "The parallel mode's key (major<->natural minor)."
    (list (car key) (if (string-eq (car (cdr key)) "minor") "major" "minor"))))

(define songs/parallel-scale
  (lambda (key)
    "Semitone set of the parallel mode (major<->natural minor)."
    (list/map songs/pc-midi (songs/scale (songs/parallel-key key)))))

(define songs/parse
  (lambda (body)
    "Parse chart DSL text into (meta sections)."
    (songs/parse-lines
      (string-split (as-str body) "\n")
      (songs/parse-key "C")
      (list 4 4)
      100
      ()
      (list)
      (list)
      (list)
      (list)
      1)))

(define songs/parse-acc
  (lambda (s)
    "Alteration semitones of an accidental suffix, or () when unknown."
    (cond
      ((string-eq s "") 0)
      ((string-eq s "#") 1)
      ((string-eq s "b") -1)
      ((string-eq s "##") 2)
      ((string-eq s "bb") -2)
      (else ()))))

(define songs/parse-chord
  (lambda (glyph)
    "Parse a chord glyph (Esus/A, Dm, C#m7b5) into (root bass quality degrees), or ()."
    (let* ((parts (songs/split-first (string-trim (as-str glyph)) "/"))
           (head (string-trim (car parts)))
           (bass-s (car (cdr parts)))
           (rs (songs/split-root head)))
      (if (null? rs)
        ()
        (let ((root (songs/parse-pc (car rs))) (q (car (cdr rs))))
          (if (null? root)
            ()
            (let ((degs (assoc q songs/qualities)))
              (if (null? degs)
                ()
                (let ((bass (if (null? bass-s) () (songs/parse-pc (string-trim bass-s)))))
                  (if (and (not (null? bass-s)) (null? bass))
                    ()
                    (list root bass q (cdr degs))))))))))))

;; ---------- L0: keys, scales, roman, fit ----------

(define songs/parse-key
  (lambda (s)
    "Parse a key (Am, C, F#m) into (tonic mode), or ()."
    (let ((str (string-trim (as-str s))))
      (if (< (string-length str) 1)
        ()
        (let ((mode (if (string-eq (songs/last-char str) "m") "minor" "major")))
          (let ((head (if (string-eq mode "minor")
                        (substring str 0 (- (string-length str) 1))
                        str)))
            (let ((pc (songs/parse-pc head)))
              (if (null? pc) () (list pc mode)))))))))

(define songs/parse-lines
  (lambda
    (lines
      key
      meter
      tempo
      sec-name
      bars
      texts
      melody
      sections
      n)
    (cond
      ((null? lines)
        (list
          (list key meter tempo)
          (reverse
            (songs/flush-section
              sec-name
              key
              meter
              tempo
              bars
              texts
              melody
              sections))))
      (else
        (let
          ((line (string-trim (car lines))))
          (cond
            ((string-eq line "")
              (songs/parse-lines (cdr lines) key meter tempo sec-name bars texts melody sections (+ n 1)))
            ((songs/starts-with? line ";")
              (songs/parse-lines (cdr lines) key meter tempo sec-name bars texts melody sections (+ n 1)))
            ((songs/starts-with? line "form ")
              (songs/parse-lines (cdr lines) key meter tempo sec-name bars texts melody sections (+ n 1)))
            ((songs/starts-with? line "bake ")
              (songs/parse-lines (cdr lines) key meter tempo sec-name bars texts melody sections (+ n 1)))
            ((songs/starts-with? line "key ")
              (let ((k (songs/parse-key (substring line 4 (- (string-length line) 4)))))
                (songs/parse-lines (cdr lines) (if (null? k) key k) meter tempo sec-name bars texts melody sections (+ n 1))))
            ((songs/starts-with? line "meter ")
              (let ((m (songs/parse-meter (substring line 6 (- (string-length line) 6)))))
                (songs/parse-lines (cdr lines) key (if (null? m) meter m) tempo sec-name bars texts melody sections (+ n 1))))
            ((songs/starts-with? line "tempo ")
              (let ((t (songs/safe-int (substring line 6 (- (string-length line) 6)))))
                (songs/parse-lines (cdr lines) key meter (if (null? t) tempo t) sec-name bars texts melody sections (+ n 1))))
            ((songs/starts-with? line "[")
              (let* ((sections2 (songs/flush-section sec-name key meter tempo bars texts melody sections))
                     (sh (songs/parse-section-header line key meter tempo)))
                (songs/parse-lines
                  (cdr lines) (nth sh 1) (nth sh 2) (nth sh 3)
                  (nth sh 0) (list) (list) (list) sections2 (+ n 1))))
            ((songs/starts-with? line "m:")
              (let ((mp (songs/melody-parse
                          (songs/tokens (substring line 2 (- (string-length line) 2)))
                          (songs/melody-len melody))))
                (songs/parse-lines (cdr lines) key meter tempo sec-name bars texts (append melody (car mp)) sections (+ n 1))))
            ((songs/starts-with? line "|")
              (let ((evs (songs/events-from-group
                           (songs/strip-pipes line)
                           meter
                           (songs/bars-len bars))))
                (songs/parse-lines (cdr lines) key meter tempo sec-name (append bars evs) texts melody sections (+ n 1))))
            (else
              (songs/parse-lines (cdr lines) key meter tempo sec-name bars (cons line texts) melody sections (+ n 1))))))))
  "Fold chart lines into (meta sections).")

;; ---------- L1: chart DSL ----------

(define songs/parse-meter
  (lambda (s)
    "Parse meter N/D into (N D), or ()."
    (let ((parts (list/filter (lambda (p) (not (string-eq p "")))
                              (string-split (string-trim (as-str s)) "/"))))
      (if (not (= (count parts) 2))
        ()
        (let ((a (songs/safe-int (car parts))) (b (songs/safe-int (nth parts 1))))
          (if (or (null? a) (null? b)) () (list a b)))))))

(define songs/parse-pc
  (lambda (s)
    "Parse a pitch class (C, F#, Bb, Ab) into (letter-index alter), or ()."
    (let ((str (string-trim (as-str s))))
      (if (< (string-length str) 1)
        ()
        (let ((li (songs/letter-index (songs/char-at str 0))))
          (if (null? li)
            ()
            (let ((a (songs/parse-acc (substring str 1 (- (string-length str) 1)))))
              (if (null? a) () (list li a)))))))))

(define songs/parse-section-header
  (lambda (line key meter tempo)
    "Parse [Label] or [Label key X] [bake] -> (name key meter tempo)."
    (let* ((n (string-length line))
           (inner (substring line 1 (if (> n 1) (- n 2) 0)))
           (raw-parts (songs/tokens inner))
           (parts (list/filter (lambda (t) (not (string-eq t "bake"))) raw-parts)))
      (if (null? parts)
        (list "" key meter tempo)
        (let ((kw (songs/index-of parts "key" 0)))
          (if (null? kw)
            (list (string-join parts " ") key meter tempo)
            (let ((k (songs/parse-key (if (< (+ kw 1) (count parts)) (nth parts (+ kw 1)) ""))))
              (list (string-join (songs/take parts kw) " ")
                    (if (null? k) key k) meter tempo))))))))

(define songs/pc-midi
  (lambda (pc)
    "Semitone 0-11 of a pitch class."
    (songs/fmod (+ (nth songs/letter-semis (car pc)) (car (cdr pc))) 12)))

(define songs/pc-str
  (lambda (pc)
    "Canonical string of a pitch class."
    (string-append (nth songs/letters-uc (car pc)) (songs/acc-str (car (cdr pc))))))

(define songs/perform
  (lambda (score dirs)
    "Score + directives -> performance value; one-way enrichment, never mutates the score.
Sections are SEQUENTIAL on one song timeline (cumulative tick offset)."
    (let* ((meta (car score))
           (sections (car (cdr score)))
           (base-tempo (let ((t (songs/dir-get dirs "tempo" ()))) (if (null? t) (nth meta 2) t)))
           (sc (songs/dir-get dirs "tempo_scale" 1.0))
           (eff-tempo (if (= sc 1.0) base-tempo (* base-tempo sc))))
      (list
        (cons "key" (songs/key-str (car meta)))
        (cons "meter" (nth meta 1))
        (cons "tempo" eff-tempo)
        (cons "sections" (songs/perform-sections sections dirs 0 0))))))

(define songs/perform-events
  (lambda (bars key dirs offset idx)
    "Map chord events to performed events with deterministic event index."
    (if (null? bars)
      (list)
      (cons (songs/performed-event-at (car bars) key dirs offset idx)
            (songs/perform-events (cdr bars) key dirs offset (+ idx 1))))))

(define songs/perform-notes
  (lambda (notes key dirs offset idx)
    "Map melody notes to performed notes with deterministic note index."
    (if (null? notes)
      (list)
      (cons (songs/performed-note-at (car notes) key dirs offset idx)
            (songs/perform-notes (cdr notes) key dirs offset (+ idx 1))))))

(define songs/perform-section
  (lambda (sec dirs offset)
    "One section -> performed section (JSON alist) at tick offset."
    (songs/perform-section-idx sec dirs offset 0)))

(define songs/perform-section-idx
  (lambda (sec dirs offset sec-idx)
    "One section + tick offset + section index -> performed section (JSON alist)."
    (let* ((name (car sec))
           (skey (nth sec 1))
           (meter (nth sec 2))
           (raw-tempo (nth sec 3))
           (bars (nth sec 4))
           (melody (if (>= (length sec) 7) (nth sec 6) (list)))
           (t-map (songs/dir-get dirs "tempo_map" (list)))
           (t-hit (assoc name t-map))
           (base-t (if (not (null? t-hit))
                     (nth t-hit 1)
                     (let ((to (songs/dir-get dirs "tempo" ()))) (if (null? to) raw-tempo to))))
           (sc (songs/dir-get dirs "tempo_scale" 1.0))
           (sec-tempo (if (= sc 1.0) base-t (* base-t sc)))
           (d-map (songs/dir-get dirs "dyn_map" (list)))
           (d-hit (assoc name d-map))
           (dirs1 (if (null? d-hit) dirs (cons (list "dyn" (nth d-hit 1)) dirs)))
           (a-map (songs/dir-get dirs "artic_map" (list)))
           (a-hit (assoc name a-map))
           (dirs2 (if (null? a-hit) dirs1 (cons (list "artic" (nth a-hit 1)) dirs1)))
           (base-idx (* sec-idx 1000)))
      (list
        (cons "name" name)
        (cons "key" (songs/key-str skey))
        (cons "meter" meter)
        (cons "tempo" sec-tempo)
        (cons "start" offset)
        (cons "events" (songs/perform-events bars skey dirs2 offset base-idx))
        (cons "melody" (songs/perform-notes (songs/melody-key-names melody skey) skey dirs2 offset base-idx))))))

(define songs/perform-sections
  (lambda (sections dirs offset sec-idx)
    "Fold sections into performed sections, advancing the tick offset by each
section's length so the timeline is contiguous."
    (if (null? sections)
      (list)
      (cons (songs/perform-section-idx (car sections) dirs offset sec-idx)
            (songs/perform-sections (cdr sections) dirs
                                    (+ offset (songs/section-end (car sections)))
                                    (+ sec-idx 1))))))

(define songs/performed-event
  (lambda (ev key dirs offset)
    "One score event (chord start dur) -> performed event (JSON alist)."
    (songs/performed-event-at ev key dirs offset 0)))

(define songs/performed-event-at
  (lambda (ev key dirs offset idx)
    "One score event (chord start dur) + event index -> performed event (JSON alist);
carries continuous dyn, artic, microtime_ms, spelled tones, and strum model."
    (let* ((chord (car ev))
           (start (+ (nth ev 1) offset))
           (dur (nth ev 2))
           (bass (car (cdr chord)))
           (raw-dyn (songs/dir-get dirs "dyn" 0.8))
           (dyn (if (< raw-dyn 0.0) 0.0 (if (> raw-dyn 1.0) 1.0 raw-dyn)))
           (artic (songs/dir-get dirs "artic" ""))
           (strum (songs/dir-get dirs "strum" (list)))
           (seed (songs/dir-get dirs "seed" 1))
           (micro-amp (songs/dir-get dirs "microtime" 0))
           (micro-ms (songs/seeded-offset seed idx micro-amp)))
      (list
        (cons "chord" (songs/chord-str chord))
        (cons "start" start)
        (cons "dur" dur)
        (cons "tones" (list/map (lambda (m) (songs/spell-tone key m)) (songs/chord-tones chord)))
        (cons "bass" (if (null? bass) "" (songs/pc-str bass)))
        (cons "dyn" dyn)
        (cons "artic" artic)
        (cons "strum" strum)
        (cons "microtime_ms" micro-ms)))))

(define songs/performed-note
  (lambda (n key dirs offset)
    "One melody note (pitch start dur) -> performed note (JSON alist)."
    (songs/performed-note-at n key dirs offset 0)))

(define songs/performed-note-at
  (lambda (n key dirs offset idx)
    "One melody note (pitch start dur) + index -> performed note (JSON alist);
carries continuous dyn, artic, microtime_ms, and section offset."
    (let* ((raw-dyn (songs/dir-get dirs "dyn" 0.8))
           (dyn (if (< raw-dyn 0.0) 0.0 (if (> raw-dyn 1.0) 1.0 raw-dyn)))
           (artic (songs/dir-get dirs "artic" ""))
           (seed (songs/dir-get dirs "seed" 1))
           (micro-amp (songs/dir-get dirs "microtime" 0))
           (micro-ms (songs/seeded-offset seed (+ idx 500) micro-amp)))
      (list
        (cons "pitch" (songs/pitch-str (car n)))
        (cons "start" (+ (nth n 1) offset))
        (cons "dur" (nth n 2))
        (cons "voice" "melody")
        (cons "dyn" dyn)
        (cons "artic" artic)
        (cons "microtime_ms" micro-ms)))))

(define songs/pitch-midi
  (lambda (p)
    "Semitone number of a spelled pitch ((letter alter) octave)."
    (let ((pc (car p)) (oct (car (cdr p))))
      (+ (* (+ oct 1) 12) (songs/pc-midi pc)))))

(define songs/pitch-str
  (lambda (p)
    "String of a spelled pitch: (pc octave) -> e.g. Bb4."
    (string-append (songs/pc-str (car p)) (as-str (car (cdr p))))))

(define songs/pivot?
  (lambda (chord key)
    "True when a non-diatonic chord's root is the parallel mode's tonic."
    (let ((pt (car (songs/parallel-key key))))
      (= (songs/pc-midi (car chord)) (songs/pc-midi pt)))))

(define songs/program-source
  (lambda (body)
    "The body minus its leading form-directive line, when one is present."
    (let* ((lines (string-split (as-str body) "\n"))
           (i (songs/directive-index lines 0)))
      (if (or (null? i) (not (songs/starts-with? (string-trim (nth lines i)) "form ")))
        (as-str body)
        (string-join (songs/drop-n lines (+ i 1)) "\n")))))

;; ---------- L0: chords ----------

(define songs/qualities
  (list
    (list "" (list 3 4) (list 5 7))
    (list "m" (list 3 3) (list 5 7))
    (list "7" (list 3 4) (list 5 7) (list 7 10))
    (list "maj7" (list 3 4) (list 5 7) (list 7 11))
    (list "m7" (list 3 3) (list 5 7) (list 7 10))
    (list "6" (list 3 4) (list 5 7) (list 6 9))
    (list "9" (list 3 4) (list 5 7) (list 7 10) (list 9 14))
    (list "dim" (list 3 3) (list 5 6))
    (list "m7b5" (list 3 3) (list 5 6) (list 7 10))
    (list "aug" (list 3 4) (list 5 8))
    (list "sus2" (list 2 2) (list 5 7))
    (list "sus4" (list 4 5) (list 5 7))
    (list "sus" (list 4 5) (list 5 7))
    (list "add9" (list 3 4) (list 5 7) (list 9 14))
    (list "dim7" (list 3 3) (list 5 6) (list 7 9))
    (list "m6" (list 3 3) (list 5 7) (list 6 9))
    (list "mMaj7" (list 3 3) (list 5 7) (list 7 11))
    (list "maj9" (list 3 4) (list 5 7) (list 7 11) (list 9 14))
    (list "m9" (list 3 3) (list 5 7) (list 7 10) (list 9 14))
    (list "11" (list 3 4) (list 5 7) (list 7 10) (list 9 14) (list 11 17))
    (list "13" (list 3 4) (list 5 7) (list 7 10) (list 9 14) (list 13 21))
    (list "7sus4" (list 4 5) (list 5 7) (list 7 10))
    (list "7b5" (list 3 4) (list 5 6) (list 7 10))
    (list "7#5" (list 3 4) (list 5 8) (list 7 10))
    (list "7b9" (list 3 4) (list 5 7) (list 7 10) (list 9 13))
    (list "7#9" (list 3 4) (list 5 7) (list 7 10) (list 9 15))
    (list "6/9" (list 3 4) (list 5 7) (list 6 9) (list 9 14))
    (list "add11" (list 3 4) (list 5 7) (list 11 17)))
  "The finite chord-quality table: suffix -> degree/semitone pairs.
Each pair is the proper 2-list (degree semitones) -- dots are not
supported by the reader (representation invariant 3).")
(define songs/quality-names
  (list "" "m" "7" "maj7" "m7" "6" "9" "dim" "m7b5" "aug" "sus2" "sus4" "sus" "add9" "dim7"
        "m6" "mMaj7" "maj9" "m9" "11" "13" "7sus4" "7b5" "7#5" "7b9" "7#9" "6/9" "add11")
  "Accepted quality suffixes, for error messages.")

(define songs/roman
  (lambda (chord key)
    "Roman numeral for a chord in a key (borrowed degrees get b/#)."
    (let ((d (songs/degree-of (car chord) key)))
      (if (null? d)
        (string-append "?" (songs/pc-str (car chord)))
        (let ((base (nth songs/romans (car d)))
              (prefix (car (cdr d)))
              (q (nth chord 2)))
          (string-append
            prefix
            (if (songs/minorish? chord) (string-downcase base) base)
            (songs/roman-detail q)))))))

(define songs/roman-detail
  (lambda (q)
    "Figured-bass/inversion-style suffix for a quality."
    (cond
      ((string-eq q "7") "7")
      ((string-eq q "maj7") "maj7")
      ((string-eq q "m7") "7")
      ((string-eq q "m7b5") "ø7")
      ((string-eq q "dim7") "°7")
      ((string-eq q "9") "9")
      ((string-eq q "6") "6")
      ((string-eq q "add9") "add9")
      ((string-eq q "sus") "sus")
      ((string-eq q "sus4") "sus4")
      ((string-eq q "sus2") "sus2")
      ((string-eq q "dim") "°")
      ((string-eq q "aug") "+")
      ((string-eq q "m6") "6")
      ((string-eq q "mMaj7") "maj7")
      ((string-eq q "maj9") "maj9")
      ((string-eq q "m9") "9")
      ((string-eq q "11") "11")
      ((string-eq q "13") "13")
      ((string-eq q "7sus4") "7sus4")
      ((string-eq q "7b5") "7b5")
      ((string-eq q "7#5") "7#5")
      ((string-eq q "7b9") "7b9")
      ((string-eq q "7#9") "7#9")
      ((string-eq q "6/9") "6/9")
      ((string-eq q "add11") "add11")
      (else ""))))

(define songs/romans
  (list "I" "II" "III" "IV" "V" "VI" "VII")
  "Roman numeral degrees.")

(define songs/safe-int
  (lambda (s)
    "Parse an integer string, or () when not all digits."
    (if (songs/all-digits? (as-str s)) (parse-int (as-str s)) ())))

(define songs/save
  (lambda (slug title body)
    "Upsert a chordsong by slug; returns the row id."
    (let ((row (songs/by-slug slug)))
      (if (null? row)
        (create (quote chordsong) (songs/fields slug title body))
        (update (quote chordsong) (car row) (songs/fields slug title body))))))

(define songs/scale
  (lambda (key)
    "Seven spelled pitch classes of the key's scale."
    (let ((tonic (car key)) (mode (car (cdr key))))
      (let ((semis (if (string-eq mode "minor")
                     (list 0 2 3 5 7 8 10)
                     (list 0 2 4 5 7 9 11))))
        (songs/scale-build tonic semis 0)))))

(define songs/scale-build
  (lambda (tonic semis i)
    "Scale builder."
    (if (>= i 7)
      (list)
      (let ((letter (songs/fmod (+ (car tonic) i) 7))
            (target (songs/fmod (+ (songs/pc-midi tonic) (nth semis i)) 12)))
        (cons (list letter (songs/alter-for (nth songs/letter-semis letter) target))
              (songs/scale-build tonic semis (+ i 1)))))))

(define songs/score
  (lambda (body)
    "A composition body -> canonical score value.
chart (default) parses the DSL; program evaluates in the sandbox."
    (songs/score-window body () ())))

(define songs/score-window
  (lambda (body win-start win-end)
    "A composition body + finite bar window -> canonical score value."
    (let ((form (songs/form body)))
      (songs/canonical
        (cond
          ((string-eq form "program")
           (songs/eval-program-window body win-start win-end))
          ((string-eq form "chart")
           (songs/chart-window (songs/parse body) win-start win-end))
          (else (songs/parse-unknown-form form)))))))

(define songs/score-or-error
  (lambda (body)
    "songs/score, or (\"error\" message) when a program is refused or fails."
    (guard
      (lambda (e) (list "error" (nth e 1)))
      (songs/score body))))

(define songs/section-end
  (lambda (sec)
    "End tick of one section: the later of its chord bars and its melody."
    (let ((b (songs/bars-len (nth sec 4)))
          (m (if (>= (length sec) 7) (songs/melody-len (nth sec 6)) 0)))
      (if (> b m) b m))))

(define songs/section-html
  (lambda (sec target roman?)
    "HTML for one section; transposes chord display and melody when target key is set."
    (let* ((name (car sec))
           (skey (nth sec 1))
           (bars (nth sec 4))
           (texts (nth sec 5))
           (melody (if (>= (length sec) 7) (nth sec 6) (list))))
      (html/div
        (html/attr "class" "song-sec")
        (html/join
          (list
            (if (songs/blank? name)
              ""
              (html/h3
                (html/text
                  (string-append
                    name
                    (if (null? target) "" (string-append "  ·  in " (songs/key-str target)))))))
            (songs/bars-html bars target roman? skey)
            (songs/melody-html melody target skey)
            (songs/lyrics-html texts)))))))

(define songs/simple-acc?
  (lambda (p)
    "True when a pitch class's alteration is at most one accidental."
    (let ((a (car (cdr p)))) (and (>= a -1) (<= a 1)))))

(define songs/spell-in-key
  (lambda (key midi)
    "Spell a semitone using the key's scale; () when absent."
    (let ((scale (songs/scale key)))
      (let ((i (songs/find-midi scale midi 0)))
        (if (null? i) () (nth scale i))))))

(define songs/spell-tone
  (lambda (key midi)
    "Spell a semitone in the key, falling back to best spelling."
    (let ((sp (songs/spell-in-key key midi)))
      (if (null? sp) (songs/pc-str (songs/best-spelling midi)) (songs/pc-str sp)))))

(define songs/split-first
  (lambda (s ch)
    "Split s on the first ch into (before after); after is () when absent."
    (let ((i (songs/find-char s ch 0)))
      (if (null? i)
        (list (as-str s) ())
        (list (substring s 0 i) (substring s (+ i 1) (- (string-length s) (+ i 1))))))))

(define songs/split-root
  (lambda (head)
    "Split a chord head into (root-string quality-string)."
    (let ((n (string-length head)))
      (if (< n 1)
        ()
        (let ((acc (if (>= n 2)
                     (let ((c1 (songs/char-at head 1)))
                       (if (or (string-eq c1 "#") (string-eq c1 "b")) c1 ""))
                     "")))
          (list (string-append (songs/char-at head 0) acc)
                (substring head (+ 1 (string-length acc)) (- (string-length head) (+ 1 (string-length acc))))))))))

(define songs/starts-with?
  (lambda (s p)
    "True when s begins with p."
    (let ((ls (string-length s)) (lp (string-length p)))
      (if (> lp ls) #f (string-eq (substring s 0 lp) p)))))

(define songs/strip-pipes
  (lambda (s)
    "Inner text of a | ... | group."
    (let* ((n (string-length s))
           (start (if (and (> n 0) (string-eq (songs/char-at s 0) "|")) 1 0))
           (end (if (and (> n start) (string-eq (songs/char-at s (- n 1)) "|")) (- n 1) n)))
      (string-trim (substring s start (- end start))))))

(define songs/subset?
  (lambda (xs ys)
    "True when every element of xs is in ys."
    (cond
      ((null? xs) #t)
      ((member (car xs) ys) (songs/subset? (cdr xs) ys))
      (else #f))))

(define songs/take
  (lambda (xs n)
    "First n elements of xs."
    (if (or (<= n 0) (null? xs)) (list) (cons (car xs) (songs/take (cdr xs) (- n 1))))))

(define songs/tokens
  (lambda (s)
    "Whitespace-separated non-empty tokens of s."
    (list/filter (lambda (t) (not (string-eq t ""))) (string-split (as-str s) " "))))

(define songs/transpose-chord
  (lambda (chord from to)
    "Transpose and respell a chord from one key into another."
    (let ((bass (car (cdr chord))))
      (list (songs/transpose-pc (car chord) from to)
            (if (null? bass) () (songs/transpose-pc bass from to))
            (nth chord 2)
            (nth chord 3)))))

(define songs/transpose-pc
  (lambda (pc from to)
    "Respell a pitch class into the target key, avoiding double accidentals."
    (let* ((delta (songs/key-interval from to))
           (midi (songs/fmod (+ (songs/pc-midi pc) delta) 12)))
      (let ((spelled (songs/spell-in-key to midi)))
        (if (and (not (null? spelled)) (songs/simple-acc? spelled))
          spelled
          (songs/best-spelling midi))))))

(define songs/triad-class
  (lambda (q)
    "Triad family of a quality suffix."
    (cond
      ((or (string-eq q "m") (string-eq q "m7")
           (string-eq q "m6") (string-eq q "mMaj7") (string-eq q "m9")) "minor")
      ((or (string-eq q "dim") (string-eq q "m7b5") (string-eq q "dim7")) "dim")
      ((or (string-eq q "aug") (string-eq q "7#5")) "aug")
      ((or (string-eq q "sus") (string-eq q "sus2") (string-eq q "sus4")
           (string-eq q "7sus4")) "sus")
      (else "major"))))

(define songs/uke-voicing
  (lambda (chord)
    "Frets string for a chord key via the uke/default patch, or ()."
    (songs/patch-voicing (songs/patch-get "uke/default") chord)))

;; ---------- voicings & patch registry ----------

(define songs/uke-voicings
  (list
    (list "Am" "2000") (list "A" "2100") (list "A7" "0100")
    (list "Dm" "2210") (list "D" "2220") (list "D7" "2223")
    (list "Em" "0432") (list "E" "4442") (list "E7" "1202")
    (list "G" "0232") (list "G7" "0212") (list "C" "0003")
    (list "C7" "0001") (list "F" "2010") (list "Bb" "3211")
    (list "Bm" "4222") (list "B" "4322") (list "Gm" "0231")
    (list "Cm" "0333") (list "F#m" "2120") (list "Esus" "4400")
    (list "Esus4" "4400") (list "Asus4" "2200"))
  "Seed ukulele voicings (gCEA), chord-key -> 4 fret digits.
Proper-list pairs; dots unsupported (representation invariant 3).")

(define songs/validate
  (lambda (body)
    "List of (line kind message) parse/program problems."
    (let ((form (songs/form body)))
      (cond
        ((string-eq form "chart")
         (songs/validate-lines (string-split (as-str body) "\n") (list) 1))
        ((string-eq form "program")
         (let ((res (songs/score-or-error body)))
           (if (and (pair? res) (string? (car res)) (string-eq (car res) "error"))
             (list (list 1 "program" (nth res 1)))
             (list))))
        (else
         (list (list 1 "form" (string-append "unknown form: " form " (expected chart or program)"))))))))

(define songs/validate-bar
  (lambda (toks errs n)
    "Validate chord tokens on one bar line."
    (cond
      ((null? toks) errs)
      ((string-eq (car toks) "/") (songs/validate-bar (cdr toks) errs n))
      (else
        (let ((c (songs/parse-chord (car toks))))
          (songs/validate-bar (cdr toks)
            (if (null? c)
              (cons (list n "chord" (string-append "unknown chord: " (car toks))) errs)
              errs)
            n))))))

(define songs/validate-lines
  (lambda
    (lines errs n)
    (cond
      ((null? lines) (reverse errs))
      (else
        (let
          ((line (string-trim (car lines))))
          (cond
            ((songs/starts-with? line "key ")
              (let
                ((k
                  (songs/parse-key
                    (substring line 4 (- (string-length line) 4)))))
                (songs/validate-lines
                  (cdr lines)
                  (if
                    (null? k)
                    (cons
                      (list
                        n
                        "key"
                        (string-append
                          "unknown key: "
                          (substring line 4 (- (string-length line) 4))))
                      errs)
                    errs)
                  (+ n 1))))
            ((songs/starts-with? line "meter ")
              (let
                ((m
                  (songs/parse-meter
                    (substring line 6 (- (string-length line) 6)))))
                (songs/validate-lines
                  (cdr lines)
                  (if
                    (null? m)
                    (cons
                      (list
                        n
                        "meter"
                        (string-append
                          "bad meter: "
                          (substring line 6 (- (string-length line) 6))))
                      errs)
                    errs)
                  (+ n 1))))
            ((songs/starts-with? line "m:")
              (songs/validate-lines
                (cdr lines)
                (songs/validate-melody
                  (songs/tokens (substring line 2 (- (string-length line) 2)))
                  errs
                  n)
                (+ n 1)))
            ((songs/starts-with? line "|")
              (songs/validate-lines
                (cdr lines)
                (songs/validate-bar
                  (songs/tokens (songs/strip-pipes line))
                  errs
                  n)
                (+ n 1)))
            (else (songs/validate-lines (cdr lines) errs (+ n 1))))))))
  "Collect (line kind message) problems.")

(define songs/validate-melody
  (lambda (toks errs n)
    "Report unrecognised melody tokens (bar markers and rests are fine)."
    (cond
      ((null? toks) errs)
      ((string-eq (car toks) "|") (songs/validate-melody (cdr toks) errs n))
      (else
        (let ((m (songs/melody-note (car toks))))
          (songs/validate-melody (cdr toks)
            (if (null? m)
              (cons (list n "melody" (string-append "unknown note: " (car toks))) errs)
              errs)
            n))))))


;; ---------- program-authority: lazy streams, windowing, bake tags ----------

(define songs/parse-unknown-form
  (lambda (form)
    "Raise a structured error for an unrecognised front-end form."
    (error (string-append "unknown form: " (as-str form) " (expected chart or program)") (quote bad-form))))

(define songs/seeded-offset
  (lambda (seed idx amp)
    "Deterministic signed millisecond microtiming offset in [-amp, +amp] from (seed, idx)."
    (if (<= amp 0)
      0
      (let* ((s (songs/fmod (abs seed) 65536))
             (h (songs/fmod (+ (* (+ s 1) 1103515245) (* (+ idx 1) 12345)) 2147483647))
             (span (+ (* 2 amp) 1)))
        (- (songs/fmod h span) amp)))))

;; Construct a lazy bar/event stream cell without forcing tail-thunk via Env.lookup.
(defmacro songs/stream-cons (head tail-thunk)
  (list (quote list) "__stream__" head tail-thunk))

(define songs/stream?
  (lambda (x)
    "True when x is a lazy __stream__ cell."
    (and (pair? x) (string? (car x)) (string-eq (car x) "__stream__"))))

(define songs/lazy-bars-from
  (lambda (gen i)
    "Infinite lazy bar stream generated by (gen bar-index) using delay."
    (list "__stream__" (gen i) (delay (songs/lazy-bars-from gen (+ i 1))))))

(define songs/lazy-bars
  (lambda (gen)
    "Infinite lazy bar stream starting at bar 0."
    (songs/lazy-bars-from gen 0)))

(define songs/stream-drop
  (lambda (st n)
    "Drop the first n elements from a lazy stream or list."
    (if (or (<= n 0) (null? st))
      st
      (if (songs/stream? st)
        (songs/stream-drop (force (nth st 2)) (- n 1))
        (songs/drop-n st n)))))

(define songs/stream-take
  (lambda (st n)
    "Materialize at most n elements from a lazy stream or list."
    (if (or (<= n 0) (null? st))
      (list)
      (if (songs/stream? st)
        (cons (nth st 1) (songs/stream-take (force (nth st 2)) (- n 1)))
        (songs/take st n)))))

(define songs/stream-window
  (lambda (st start end)
    "Pull only the finite window [start, end) from a lazy stream or list."
    (let* ((s (if (null? start) 0 start))
           (e (if (null? end) 16 end))
           (len (if (> e s) (- e s) 0)))
      (songs/stream-take (songs/stream-drop st s) len))))

(define songs/bake
  (lambda (id val)
    "Tag a score subtree (section or expression) for offline/hash-addressed baking."
    (list "__bake__" (as-str id) val)))

(define songs/bake?
  (lambda (x)
    "True when x is a __bake__ tagged subtree."
    (and (pair? x) (string? (car x)) (string-eq (car x) "__bake__"))))

(define songs/unwrap-bake
  (lambda (x)
    "Unwrap any __bake__ tag around a score subtree."
    (if (songs/bake? x) (songs/unwrap-bake (nth x 2)) x)))

(define songs/strip-score-bakes
  (lambda (raw)
    "Strip __bake__ tags from a raw score so canonical score IR stays uniform."
    (list (car raw) (list/map songs/unwrap-bake (car (cdr raw))))))

(define songs/normalize-section
  (lambda (sec)
    "Ensure a section tuple has all 7 elements (trailing melody list)."
    (if (< (length sec) 7) (append sec (list (list))) sec)))

(define songs/materialize-section
  (lambda (sec win-start win-end)
    "Force lazy bar streams over [win-start, win-end) while preserving __bake__ tags."
    (if (songs/bake? sec)
      (songs/bake (nth sec 1) (songs/materialize-section (nth sec 2) win-start win-end))
      (let* ((s (songs/normalize-section sec))
             (bars (nth s 4)))
        (if (or (songs/stream? bars) (not (null? win-end)))
          (list (nth s 0) (nth s 1) (nth s 2) (nth s 3)
                (songs/stream-window bars win-start win-end)
                (nth s 5) (nth s 6))
          s)))))

(define songs/score-materialize
  (lambda (raw win-start win-end)
    "Materialize a program result (lambda window generator, lazy stream, or literal score)."
    (let* ((ws (if (null? win-start) 0 win-start))
           (we (if (null? win-end) 16 win-end))
           (score (if (string-eq (type-of raw) "lambda") (raw ws we) raw)))
      (list (car score)
            (list/map (lambda (s) (songs/materialize-section s win-start win-end))
                      (car (cdr score)))))))

(define songs/slice-sections-window
  (lambda (secs start end idx)
    "Slice chart sections' bar lists to global bar range [start, end)."
    (if (null? secs)
      (list)
      (let* ((sec (songs/normalize-section (car secs)))
             (bars (nth sec 4))
             (n (count bars))
             (local-start (if (> start idx) (- start idx) 0))
             (local-end (if (< end (+ idx n)) (- end idx) n))
             (kept (if (>= local-start local-end)
                     (list)
                     (songs/take (songs/drop-n bars local-start) (- local-end local-start))))
             (rest (songs/slice-sections-window (cdr secs) start end (+ idx n))))
        (if (null? kept)
          rest
          (cons (list (nth sec 0) (nth sec 1) (nth sec 2) (nth sec 3)
                      kept (nth sec 5) (nth sec 6))
                rest))))))

(define songs/chart-window
  (lambda (parsed win-start win-end)
    "Slice a parsed chart score to [win-start, win-end) when bounds are provided."
    (if (and (null? win-start) (null? win-end))
      parsed
      (let ((s (if (null? win-start) 0 win-start))
            (e (if (null? win-end) 16 win-end)))
        (list (car parsed) (songs/slice-sections-window (car (cdr parsed)) s e 0))))))

;; ---------- L4: bake planner & patch registry ----------

(define songs/extract-program-bakes
  (lambda (raw)
    "Extract (bake-id section-name) targets from __bake__ wrappers in a program score."
    (let ((secs (car (cdr raw))))
      (list/foldl
        (lambda (acc s)
          (if (songs/bake? s)
            (append acc (list (list (nth s 1) (as-str (car (songs/unwrap-bake s))))))
            acc))
        (list)
        secs))))

(define songs/parse-bakes
  (lambda (body)
    "Extract (bake-id section-name) targets from chart `bake <name>` or `[Name ... bake]`."
    (let ((lines (string-split (as-str body) "\n")))
      (list/foldl
        (lambda (acc raw-line)
          (let ((line (string-trim raw-line)))
            (cond
              ((songs/starts-with? line "bake ")
               (let ((t (string-trim (substring line 5 (- (string-length line) 5)))))
                 (if (string-eq t "") acc (append acc (list (list t t))))))
              ((songs/starts-with? line "[")
               (let* ((n (string-length line))
                      (inner (substring line 1 (if (> n 1) (- n 2) 0)))
                      (toks (songs/tokens inner)))
                 (if (member "bake" toks)
                   (let ((sh (songs/parse-section-header line (songs/parse-key "C") (list 4 4) 100)))
                     (append acc (list (list (car sh) (car sh)))))
                   acc)))
              (else acc))))
        (list)
        lines))))

(define songs/normalize-bake-targets
  (lambda (xs)
    "Normalize directive bake specs (string or (id target)) into (id target) pairs."
    (cond
      ((null? xs) (list))
      ((string? xs) (list (list xs xs)))
      (else
        (list/map
          (lambda (x)
            (if (pair? x)
              (list (as-str (nth x 0)) (as-str (nth x 1)))
              (list (as-str x) (as-str x))))
          xs)))))

(define songs/section-relative-events
  (lambda (evs offset)
    "Rebase performed chord events to section-relative ticks for content hashing."
    (list/map
      (lambda (ev)
        (list
          (cons "chord" (cdr (assoc "chord" ev)))
          (cons "start" (- (cdr (assoc "start" ev)) offset))
          (cons "dur" (cdr (assoc "dur" ev)))
          (cons "tones" (cdr (assoc "tones" ev)))
          (cons "bass" (cdr (assoc "bass" ev)))
          (cons "dyn" (cdr (assoc "dyn" ev)))
          (cons "artic" (cdr (assoc "artic" ev)))
          (cons "strum" (cdr (assoc "strum" ev)))
          (cons "microtime_ms" (cdr (assoc "microtime_ms" ev)))))
      evs)))

(define songs/section-relative-melody
  (lambda (mel offset)
    "Rebase performed melody notes to section-relative ticks for content hashing."
    (list/map
      (lambda (n)
        (list
          (cons "pitch" (cdr (assoc "pitch" n)))
          (cons "start" (- (cdr (assoc "start" n)) offset))
          (cons "dur" (cdr (assoc "dur" n)))
          (cons "voice" (cdr (assoc "voice" n)))
          (cons "dyn" (cdr (assoc "dyn" n)))
          (cons "artic" (cdr (assoc "artic" n)))
          (cons "microtime_ms" (cdr (assoc "microtime_ms" n)))))
      mel)))

(define songs/perf-section-dur
  (lambda (psec)
    "Duration in ticks of a performed section."
    (let* ((offset (cdr (assoc "start" psec)))
           (evs (cdr (assoc "events" psec)))
           (mel (cdr (assoc "melody" psec)))
           (e1 (list/foldl (lambda (acc ev)
                             (let ((end (- (+ (cdr (assoc "start" ev)) (cdr (assoc "dur" ev))) offset)))
                               (if (> end acc) end acc)))
                           0 evs))
           (e2 (list/foldl (lambda (acc n)
                             (let ((end (- (+ (cdr (assoc "start" n)) (cdr (assoc "dur" n))) offset)))
                               (if (> end acc) end acc)))
                           e1 mel)))
      e2)))

(define songs/bake-render
  (lambda (bake-id psec cache)
    "Render one tagged performed subtree into a sha256 content-addressed bake entry
against cache; returns (entry next-cache hit?)."
    (let* ((sec-name (cdr (assoc "name" psec)))
           (sec-start (cdr (assoc "start" psec)))
           (sec-dur (songs/perf-section-dur psec))
           (rel-evs (songs/section-relative-events (cdr (assoc "events" psec)) sec-start))
           (rel-mel (songs/section-relative-melody (cdr (assoc "melody" psec)) sec-start))
           (subtree
             (list
               (cons "name" sec-name)
               (cons "key" (cdr (assoc "key" psec)))
               (cons "meter" (cdr (assoc "meter" psec)))
               (cons "tempo" (cdr (assoc "tempo" psec)))
               (cons "events" rel-evs)
               (cons "melody" rel-mel)))
           (payload (json-emit subtree))
           (digest (sha256 payload))
           (cached (dict-get cache digest))
           (hit? (not (songs/blank? cached)))
           (next-cache (if hit? cache (dict-set cache digest bake-id)))
           (entry
             (list
               (cons "id" bake-id)
               (cons "target" sec-name)
               (cons "sha256" digest)
               (cons "ref" (string-append "sha256:" digest))
               (cons "byte_size" (string-length payload))
               (cons "cache_hit" hit?)
               (cons "start" sec-start)
               (cons "dur" sec-dur)
               (cons "event_count" (+ (length rel-evs) (length rel-mel)))
               (cons "subtree" subtree))))
      (list entry next-cache hit?))))

(define songs/find-bake-match
  (lambda (sec-name targets)
    "Matching bake id if sec-name is tagged in targets, else ()."
    (cond
      ((null? targets) ())
      ((or (string-eq (nth (car targets) 1) "*")
           (string-eq (nth (car targets) 1) sec-name))
       (nth (car targets) 0))
      (else (songs/find-bake-match sec-name (cdr targets))))))

(define songs/plan-bakes
  (lambda (perf targets cache)
    "Bake only the tagged subtrees in perf against cache; returns (bakes next-cache stats)."
    (if (null? targets)
      (list (list) cache (list (cons "hits" 0) (cons "misses" 0)))
      (let* ((secs (cdr (assoc "sections" perf)))
             (acc (list/foldl
                    (lambda (st psec)
                      (let* ((bakes (nth st 0))
                             (cur-cache (nth st 1))
                             (hits (nth st 2))
                             (misses (nth st 3))
                             (bid (songs/find-bake-match (cdr (assoc "name" psec)) targets)))
                        (if (null? bid)
                          st
                          (let ((res (songs/bake-render bid psec cur-cache)))
                            (list (append bakes (list (nth res 0)))
                                  (nth res 1)
                                  (if (nth res 2) (+ hits 1) hits)
                                  (if (nth res 2) misses (+ misses 1)))))))
                    (list (list) cache 0 0)
                    secs)))
        (list (nth acc 0)
              (nth acc 1)
              (list (cons "hits" (nth acc 2)) (cons "misses" (nth acc 3))))))))

(define songs/perf-has-melody?
  (lambda (perf)
    "True when any performed section carries melody notes."
    (let ((secs (cdr (assoc "sections" perf))))
      (list/foldl
        (lambda (acc psec)
          (if acc #t (not (null? (cdr (assoc "melody" psec))))))
        #f
        secs))))

(define songs/patch-registry
  (list
    (list
      (list "id" "uke/default")
      (list "instrument" "uke")
      (list "family" "plucked-string")
      (list "tuning" (list "G4" "C4" "E4" "A4"))
      (list "strings" 4)
      (list "envelope" (list (list "attack_ms" 8) (list "decay_ms" 1100) (list "sustain" 0.22) (list "release_ms" 60)))
      (list "voicings" songs/uke-voicings))
    (list
      (list "id" "guitar/default")
      (list "instrument" "guitar")
      (list "family" "plucked-string")
      (list "tuning" (list "E2" "A2" "D3" "G3" "B3" "E4"))
      (list "strings" 6)
      (list "envelope" (list (list "attack_ms" 10) (list "decay_ms" 1300) (list "sustain" 0.25) (list "release_ms" 80)))
      (list "voicings" (list
        (list "Am" "x02210") (list "A" "x02220") (list "Dm" "xx0231")
        (list "D" "xx0232") (list "Em" "022000") (list "E" "022100")
        (list "G" "320003") (list "C" "x32010") (list "Esus" "022200")
        (list "Esus4" "022200"))))
    (list
      (list "id" "piano/default")
      (list "instrument" "piano")
      (list "family" "keyboard")
      (list "tuning" (list "C3" "C4" "E4" "G4"))
      (list "strings" 0)
      (list "envelope" (list (list "attack_ms" 5) (list "decay_ms" 1400) (list "sustain" 0.35) (list "release_ms" 120)))
      (list "voicings" (list))))
  "Seed patch-registry generalizing chordsvoicing into capability descriptors
(family, tuning, envelope, voicings) without engine-specific node graphs.")

(define songs/patches
  (lambda ()
    "All seeded patches in the patch registry."
    songs/patch-registry))

(define songs/patch-get-in
  (lambda (reg id)
    "Look up a patch descriptor by id in reg, or ()."
    (cond
      ((null? reg) ())
      ((string-eq (songs/dir-get (car reg) "id" "") (as-str id)) (car reg))
      (else (songs/patch-get-in (cdr reg) id)))))

(define songs/patch-get
  (lambda (id)
    "Look up a patch descriptor by id in the default patch registry, or ()."
    (songs/patch-get-in songs/patch-registry id)))

(define songs/patch-register
  (lambda (reg patch)
    "Return a new patch registry with patch registered (replacing any matching id)."
    (let ((pid (songs/dir-get patch "id" "")))
      (cons patch
            (list/filter
              (lambda (p) (not (string-eq (songs/dir-get p "id" "") pid)))
              reg)))))

(define songs/patch-from-voicings
  (lambda (id instrument family tuning env rows)
    "Construct a patch capability descriptor from chordsvoicing (chord frets) rows."
    (list
      (list "id" (as-str id))
      (list "instrument" (as-str instrument))
      (list "family" (as-str family))
      (list "tuning" tuning)
      (list "strings" (length tuning))
      (list "envelope" env)
      (list "voicings" rows))))

(define songs/patch-voicing
  (lambda (patch chord)
    "Look up voicing string for chord in a patch descriptor (generalizing chordsvoicing)."
    (if (null? patch)
      ()
      (let* ((voicings (songs/dir-get patch "voicings" (list)))
             (e (assoc (songs/chord-key chord) voicings)))
        (if (null? e) () (nth e 1))))))

(define songs/patch-wire
  (lambda (patch)
    "Convert a patch capability descriptor into a JSON-ready cons-alist wire object."
    (let ((env (songs/dir-get patch "envelope" (list))))
      (list
        (cons "id" (songs/dir-get patch "id" ""))
        (cons "instrument" (songs/dir-get patch "instrument" ""))
        (cons "family" (songs/dir-get patch "family" ""))
        (cons "tuning" (songs/dir-get patch "tuning" (list)))
        (cons "strings" (songs/dir-get patch "strings" 0))
        (cons "envelope"
              (list
                (cons "attack_ms" (songs/dir-get env "attack_ms" 8))
                (cons "decay_ms" (songs/dir-get env "decay_ms" 1100))
                (cons "sustain" (songs/dir-get env "sustain" 0.22))
                (cons "release_ms" (songs/dir-get env "release_ms" 60))))
        (cons "voicing_count" (length (songs/dir-get patch "voicings" (list))))))))

;; ---------- SMF / MIDI export + written loss report ----------

(define songs/hex-digits
  (list "0" "1" "2" "3" "4" "5" "6" "7" "8" "9" "A" "B" "C" "D" "E" "F")
  "Uppercase hex digits.")

(define songs/hex-byte
  (lambda (n)
    "Two-digit uppercase hex of byte n (mod 256)."
    (let* ((b (songs/fmod n 256))
           (hi (quotient b 16))
           (lo (songs/fmod b 16)))
      (string-append (nth songs/hex-digits hi) (nth songs/hex-digits lo)))))

(define songs/pct-byte
  (lambda (n)
    "Percent-encoded single byte %XX."
    (string-append "%" (songs/hex-byte n))))

(define songs/pct-u16
  (lambda (n)
    "Big-endian uint16 as %XX%XX."
    (string-append (songs/pct-byte (quotient n 256)) (songs/pct-byte (songs/fmod n 256)))))

(define songs/pct-u24
  (lambda (n)
    "Big-endian uint24 as %XX%XX%XX."
    (string-append
      (songs/pct-byte (quotient n 65536))
      (songs/pct-byte (songs/fmod (quotient n 256) 256))
      (songs/pct-byte (songs/fmod n 256)))))

(define songs/pct-u32
  (lambda (n)
    "Big-endian uint32 as %XX%XX%XX%XX."
    (string-append
      (songs/pct-byte (quotient n 16777216))
      (songs/pct-byte (songs/fmod (quotient n 65536) 256))
      (songs/pct-byte (songs/fmod (quotient n 256) 256))
      (songs/pct-byte (songs/fmod n 256)))))

(define songs/pad10-loop
  (lambda (s)
    "Left-pad s with zeros to 10 characters."
    (if (>= (string-length s) 10)
      s
      (songs/pad10-loop (string-append "0" s)))))

(define songs/pad10
  (lambda (n)
    "10-digit zero-padded string for sortable MIDI ticks."
    (songs/pad10-loop (as-str n))))

(define songs/midi-vlq-loop
  (lambda (n acc)
    "Encode non-negative integer n as big-endian 7-bit VLQ byte list."
    (let* ((lo (songs/fmod n 128))
           (hi (quotient n 128))
           (b (if (null? acc) lo (+ lo 128))))
      (if (= hi 0)
        (cons b acc)
        (songs/midi-vlq-loop hi (cons b acc))))))

(define songs/midi-vlq
  (lambda (n)
    "SMF Variable-Length Quantity byte list for non-negative int n."
    (songs/midi-vlq-loop (if (< n 0) 0 n) (list))))

(define songs/midi-vlq-pct
  (lambda (n)
    "SMF VLQ bytes as %XX string + byte count: (pct-str byte-count)."
    (let ((bs (songs/midi-vlq n)))
      (list (string-join (list/map songs/pct-byte bs) "") (length bs)))))

(define songs/midi-log2
  (lambda (d)
    "Log2 for SMF time-signature denominator (1->0, 2->1, 4->2, 8->3, 16->4)."
    (cond
      ((<= d 1) 0)
      ((= d 2) 1)
      ((= d 4) 2)
      ((= d 8) 3)
      ((= d 16) 4)
      (else 2))))

(define songs/midi-vel
  (lambda (dyn)
    "Lossy mapping from continuous 0..1 dyn to 7-bit MIDI velocity 1..127."
    (let ((v (round (* dyn 127))))
      (if (< v 1) 1 (if (> v 127) 127 v)))))

(define songs/midi-note-num
  (lambda (pitch-str)
    "Parse spelled pitch with octave digit (e.g. Bb4, G4) to MIDI note 0..127."
    (let* ((s (string-trim (as-str pitch-str)))
           (n (string-length s)))
      (if (< n 2)
        ()
        (let* ((oct (songs/safe-int (substring s (- n 1) 1)))
               (pc (songs/parse-pc (substring s 0 (- n 1)))))
          (if (or (null? oct) (null? pc))
            ()
            (songs/pitch-midi (list pc oct))))))))

(define songs/midi-rec
  (lambda (tick kind blen pct)
    "Sortable SMF event record: <pad10-tick>|<kind>|<byte-len>|<pct-bytes>."
    (string-append (songs/pad10 tick) "|" (as-str kind) "|" (as-str blen) "|" pct)))

(define songs/midi-meta-recs
  (lambda (perf)
    "Build conductor track records (tempo + time-signature meta events per section)."
    (let ((secs (cdr (assoc "sections" perf))))
      (list/foldl
        (lambda (acc sec)
          (let* ((t (* (cdr (assoc "start" sec)) 40))
                 (tempo (cdr (assoc "tempo" sec)))
                 (us (round (/ 60000000.0 (if (<= tempo 0) 100 tempo))))
                 (meter (cdr (assoc "meter" sec)))
                 (num (car meter))
                 (dd (songs/midi-log2 (car (cdr meter))))
                 (t-rec (songs/midi-rec t 0 6 (string-append "%FF%51%03" (songs/pct-u24 us))))
                 (m-rec (songs/midi-rec t 1 7
                          (string-append "%FF%58%04" (songs/pct-byte num) (songs/pct-byte dd) "%18%08"))))
            (append acc (list t-rec m-rec))))
        (list)
        secs))))

(define songs/midi-chord-recs
  (lambda (perf)
    "Build Note On / Note Off records on MIDI channel 0 for all chord tones and slash bass."
    (let ((secs (cdr (assoc "sections" perf))))
      (list/foldl
        (lambda (acc sec)
          (let ((evs (cdr (assoc "events" sec))))
            (list/foldl
              (lambda (acc2 ev)
                (let* ((s-tick (* (cdr (assoc "start" ev)) 40))
                       (raw-d (* (cdr (assoc "dur" ev)) 40))
                       (d-tick (if (< raw-d 40) 40 raw-d))
                       (e-tick (+ s-tick d-tick))
                       (vel (songs/midi-vel (cdr (assoc "dyn" ev))))
                       (tones (cdr (assoc "tones" ev)))
                       (bass (cdr (assoc "bass" ev)))
                       (tone-recs
                         (list/foldl
                           (lambda (racc tname)
                             (let ((pc (songs/parse-pc tname)))
                               (if (null? pc)
                                 racc
                                 (let ((mn (+ 60 (songs/pc-midi pc))))
                                   (append racc
                                     (list
                                       (songs/midi-rec s-tick 1 3 (string-append "%90" (songs/pct-byte mn) (songs/pct-byte vel)))
                                       (songs/midi-rec e-tick 0 3 (string-append "%80" (songs/pct-byte mn) "%00"))))))))
                           (list)
                           tones))
                       (bass-recs
                         (if (songs/blank? bass)
                           (list)
                           (let ((bpc (songs/parse-pc bass)))
                             (if (null? bpc)
                               (list)
                               (let ((bn (+ 48 (songs/pc-midi bpc))))
                                 (list
                                   (songs/midi-rec s-tick 1 3 (string-append "%90" (songs/pct-byte bn) (songs/pct-byte vel)))
                                   (songs/midi-rec e-tick 0 3 (string-append "%80" (songs/pct-byte bn) "%00")))))))))
                  (append acc2 (append tone-recs bass-recs))))
              acc
              evs)))
        (list)
        secs))))

(define songs/midi-melody-recs
  (lambda (perf)
    "Build Note On / Note Off records on MIDI channel 1 for all melody notes."
    (let ((secs (cdr (assoc "sections" perf))))
      (list/foldl
        (lambda (acc sec)
          (let ((mel (cdr (assoc "melody" sec))))
            (list/foldl
              (lambda (acc2 n)
                (let ((mn (songs/midi-note-num (cdr (assoc "pitch" n)))))
                  (if (null? mn)
                    acc2
                    (let* ((s-tick (* (cdr (assoc "start" n)) 40))
                           (raw-d (* (cdr (assoc "dur" n)) 40))
                           (d-tick (if (< raw-d 40) 40 raw-d))
                           (e-tick (+ s-tick d-tick))
                           (vel (songs/midi-vel (cdr (assoc "dyn" n)))))
                      (append acc2
                        (list
                          (songs/midi-rec s-tick 1 3 (string-append "%91" (songs/pct-byte mn) (songs/pct-byte vel)))
                          (songs/midi-rec e-tick 0 3 (string-append "%81" (songs/pct-byte mn) "%00"))))))))
              acc
              mel)))
        (list)
        secs))))

(define songs/midi-encode-recs
  (lambda (recs)
    "Sort records and encode delta-times + End-of-Track -> (pct-body byte-len)."
    (let* ((sorted (if (null? recs) (list) (sort recs)))
           (st (list/foldl
                 (lambda (acc rec)
                   (let* ((prev-tick (nth acc 0))
                          (chunks (nth acc 1))
                          (blen (nth acc 2))
                          (parts (string-split rec "|"))
                          (tick (parse-int (nth parts 0)))
                          (ev-len (parse-int (nth parts 2)))
                          (ev-pct (nth parts 3))
                          (delta (if (> tick prev-tick) (- tick prev-tick) 0))
                          (vlq (songs/midi-vlq-pct delta)))
                     (list tick
                           (cons ev-pct (cons (nth vlq 0) chunks))
                           (+ blen (+ (nth vlq 1) ev-len)))))
                 (list 0 (list) 0)
                 sorted))
           ;; Append 00 FF 2F 00 (End of Track, 4 bytes)
           (body-pct (string-append (string-join (reverse (nth st 1)) "") "%00%FF%2F%00"))
           (total-len (+ (nth st 2) 4)))
      (list body-pct total-len))))

(define songs/midi-chunk
  (lambda (recs)
    "Encode one MTrk chunk as %XX string."
    (let ((enc (songs/midi-encode-recs recs)))
      (string-append "%4D%54%72%6B" (songs/pct-u32 (nth enc 1)) (nth enc 0)))))

(define songs/midi-loss-report
  (lambda (perf dirs)
    "Explicit written loss report naming every dropped or quantized feature in SMF export."
    (let* ((secs (cdr (assoc "sections" perf)))
           (counts
             (list/foldl
               (lambda (acc sec)
                 (let ((evs (cdr (assoc "events" sec)))
                       (mel (cdr (assoc "melody" sec))))
                   (let ((acc1
                           (list/foldl
                             (lambda (a ev)
                               (let* ((n-ev (+ (nth a 0) 1))
                                      (st (cdr (assoc "strum" ev)))
                                      (spread (if (null? st) 0 (let ((sp (assoc "spread_ms" st))) (if (null? sp) 0 (cdr sp)))))
                                      (n-strum (if (> spread 0) (+ (nth a 1) 1) (nth a 1)))
                                      (art (cdr (assoc "artic" ev)))
                                      (n-artic (if (songs/blank? art) (nth a 2) (+ (nth a 2) 1)))
                                      (mt (cdr (assoc "microtime_ms" ev)))
                                      (n-micro (if (= mt 0) (nth a 3) (+ (nth a 3) 1))))
                                 (list n-ev n-strum n-artic n-micro (nth a 4))))
                             acc
                             evs)))
                     (list (nth acc1 0) (nth acc1 1) (nth acc1 2) (nth acc1 3)
                           (+ (nth acc1 4) (length mel))))))
               (list 0 0 0 0 0)
               secs))
           (n-chords (nth counts 0))
           (n-strum (nth counts 1))
           (n-artic (nth counts 2))
           (n-micro (nth counts 3))
           (n-mel (nth counts 4))
           (total-notes (+ n-chords n-mel))
           (patch-id (songs/dir-get dirs "patch" "uke/default"))
           (report
             (list
               (cons "articulation"
                     (list
                       (cons "status" "dropped")
                       (cons "affected_events" n-artic)
                       (cons "detail" "SMF has no portable articulation tag; phrasing/articulation metadata dropped.")))
               (cons "strum"
                     (list
                       (cons "status" "dropped")
                       (cons "affected_events" n-strum)
                       (cons "detail" "Strum direction and spread_ms flattened to simultaneous block-chord Note On ticks.")))
               (cons "microtime"
                     (list
                       (cons "status" "dropped")
                       (cons "affected_events" n-micro)
                       (cons "detail" "Continuous millisecond microtime_ms offsets dropped; snapped to integer MIDI ticks.")))
               (cons "dynamics"
                     (list
                       (cons "status" "lossy_mapping")
                       (cons "affected_events" total-notes)
                       (cons "detail" "Continuous 0.0..1.0 dyn float quantized to 7-bit integer MIDI velocity 1..127.")))
               (cons "spelled_pitch"
                     (list
                       (cons "status" "dropped")
                       (cons "affected_events" total-notes)
                       (cons "detail" "Enharmonic spelling and key-fit classification erased by integer MIDI note numbers 0..127.")))
               (cons "patch_capability"
                     (list
                       (cons "status" "dropped")
                       (cons "patch" patch-id)
                       (cons "detail" "Patch family, tuning, envelope, and ukulele voicing shapes omitted from SMF.")))))
           (text
             (string-join
               (list
                 "SMF/MIDI Loss Report (one-way lossy projection from performance IR):"
                 (string-append "- articulation: DROPPED (" (as-str n-artic) " tagged event(s); SMF carries no articulation tags)")
                 (string-append "- strum: DROPPED (" (as-str n-strum) " strummed chord event(s) flattened to block-chord ticks; dir/spread_ms lost)")
                 (string-append "- microtime: DROPPED (" (as-str n-micro) " event(s) with microtime_ms snapped to integer PPQN=480 ticks)")
                 (string-append "- dynamics: LOSSY MAPPING (" (as-str total-notes) " event(s) quantized from continuous 0..1 dyn to 7-bit MIDI velocity 1..127)")
                 (string-append "- spelled_pitch: DROPPED (enharmonic spelling & key-fit erased into MIDI note numbers 0..127)")
                 (string-append "- patch_capability: DROPPED (patch " (as-str patch-id) " family/tuning/envelope/voicings omitted)"))
               "\n")))
      (list report text))))

(define songs/midi-export
  (lambda (body dirs)
    "Export a composition body as Standard MIDI File (SMF Format 1, PPQN=480)
plus an explicit written loss report."
    (let* ((score (songs/score body))
           (perf (songs/perform score dirs))
           (meta-recs (songs/midi-meta-recs perf))
           (chord-recs (songs/midi-chord-recs perf))
           (mel-recs (songs/midi-melody-recs perf))
           (has-mel? (not (null? mel-recs)))
           (ntrks (if has-mel? 3 2))
           ;; MThd: "MThd", length=6, format=1, ntrks, division=480 (0x01E0)
           (mthd (string-append "%4D%54%68%64%00%00%00%06%00%01" (songs/pct-u16 ntrks) "%01%E0"))
           (trk0 (songs/midi-chunk meta-recs))
           (trk1 (songs/midi-chunk chord-recs))
           (trk2 (if has-mel? (songs/midi-chunk mel-recs) ""))
           (smf-bytes (url-decode (string-append mthd trk0 trk1 trk2)))
           (lr (songs/midi-loss-report perf dirs)))
      (list
        (cons "format" "smf-type-1")
        (cons "ppqn" 480)
        (cons "tracks" ntrks)
        (cons "byte_length" (string-length smf-bytes))
        (cons "bytes" smf-bytes)
        (cons "loss_report" (nth lr 0))
        (cons "loss_report_text" (nth lr 1))))))

(define songs/midi-export-default
  (lambda (body)
    "SMF/MIDI export with default directives."
    (songs/midi-export body (songs/directives-default))))

(define songs/midi-bytes
  (lambda (body)
    "Raw SMF/MIDI bytes for a composition body."
    (cdr (assoc "bytes" (songs/midi-export-default body)))))
