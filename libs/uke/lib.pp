;; package uke -- the ukulele theory mechanism (borge/ukulele.borg M1)
;;
;; Pure Nopales over songs L0. No DB, no request, no session, no clock:
;; every function takes values and returns values, so the whole core runs
;; under pp-local. No kernel prims and no data rows are added.
;;
;; Values are proper lists (the reader rejects dotted pairs).
;;   frets   = (f0 f1 f2 f3) in PHYSICAL string order G C E A
;;   shape   = (frets midis pcs lowest-pc span fretted)
;;   pc      = integer 0..11 in this file (songs uses (letter alter))
;;   entry   = (pcs root-midi root-str suffix order degrees symmetric?)
;;   record  = (name kind root-str suffix pcs omitted added symmetric?)
;;
;; M1 scope: tuning geometry, exact shape enumeration, reverse naming,
;; chord voicings. Moves, proximity, solo arrangement, and drills are M2+.

(define uke/gcea
  (list 67 60 64 69)
  "Standard tuning in physical string order G C E A (MIDI, reentrant).")

(define uke/tunings
  (list (list "gCEA" (list 67 60 64 69)))
  "Tuning name -> four MIDI open strings. Data, not a code branch. The gCEA\nrow repeats uke/gcea's MIDI values instead of calling it: a value define\nmay not read a file-local sibling at define time (S8 boot-seed skip), and\nthis table must stay a data value for its consumers.")

(define uke/window
  12
  "Highest fret enumerated by default.")

(define uke/max-span
  4
  "Playability: max fretted fret minus min fretted fret.")

;; ---------- small list helpers ----------

(define uke/min-list
  (lambda (xs)
    "Smallest number in a non-empty list."
    (list/foldl (lambda (a x) (if (< x a) x a)) (car xs) xs)))

(define uke/max-list
  (lambda (xs)
    "Largest number in a non-empty list."
    (list/foldl (lambda (a x) (if (> x a) x a)) (car xs) xs)))

(define uke/insert
  (lambda (x xs)
    "Insert x into an ascending list."
    (cond
      ((null? xs) (list x))
      ((<= x (car xs)) (cons x xs))
      (else (cons (car xs) (uke/insert x (cdr xs)))))))

(define uke/sort
  (lambda (xs)
    "Ascending insertion sort (lists here are tiny)."
    (list/foldl (lambda (acc x) (uke/insert x acc)) (list) xs)))

(define uke/uniq
  (lambda (xs)
    "Drop adjacent duplicates from an ascending list."
    (if (null? xs)
      (list)
      (uke/uniq-acc (cdr xs) (list (car xs))))))

(define uke/uniq-acc
  (lambda (xs acc)
    "Accumulator for uke/uniq; acc is reversed."
    (cond
      ((null? xs) (reverse acc))
      ((= (car xs) (car acc)) (uke/uniq-acc (cdr xs) acc))
      (else (uke/uniq-acc (cdr xs) (cons (car xs) acc))))))

(define uke/diff
  (lambda (xs ys)
    "Elements of xs not in ys."
    (list/filter (lambda (x) (not (member x ys))) xs)))

(define uke/subset?
  (lambda (xs ys)
    "True when every element of xs is in ys."
    (cond
      ((null? xs) #t)
      ((member (car xs) ys) (uke/subset? (cdr xs) ys))
      (else #f))))

(define uke/index-of
  (lambda (x xs)
    "Index of x in xs, or 99 when absent."
    (uke/index-of-i x xs 0)))

(define uke/index-of-i
  (lambda (x xs i)
    "Index accumulator."
    (cond
      ((null? xs) 99)
      ((equal? x (car xs)) i)
      (else (uke/index-of-i x (cdr xs) (+ i 1))))))

;; ---------- frets and shapes ----------

(define uke/parse-frets
  (lambda (x)
    "Accept a four-digit string, a comma string, or a proper list."
    (cond
      ((string? x)
       (if (null? (songs/find-char x "," 0))
         (songs/frets-list x 0)
         (list/map parse-int (string-split x ","))))
      ((number? x) (list x))
      (else x))))

(define uke/midis
  (lambda (frets)
    "MIDI note per string for a four-fret vector."
    (uke/midis-i (uke/parse-frets frets) uke/gcea 0)))

(define uke/midis-i
  (lambda (frets base i)
    "MIDI accumulator."
    (if (null? frets)
      (list)
      (cons (+ (nth base i) (car frets))
            (uke/midis-i (cdr frets) base (+ i 1))))))

(define uke/pcs
  (lambda (midis)
    "Sorted distinct pitch classes of a MIDI list."
    (uke/uniq (uke/sort (list/map (lambda (m) (songs/fmod m 12)) midis)))))

(define uke/lowest
  (lambda (midis)
    "Lowest sounding MIDI note."
    (uke/min-list midis)))

(define uke/lowest-pc
  (lambda (frets)
    "Pitch class of the actual lowest sounding note."
    (songs/fmod (uke/lowest (uke/midis frets)) 12)))

(define uke/span
  (lambda (frets)
    "Max fretted fret minus min fretted fret; opens ignored."
    (let ((fs (list/filter (lambda (f) (> f 0)) (uke/parse-frets frets))))
      (if (null? fs) 0 (- (uke/max-list fs) (uke/min-list fs))))))

(define uke/fretted
  (lambda (frets)
    "Number of strings stopped by a finger."
    (length (list/filter (lambda (f) (> f 0)) (uke/parse-frets frets)))))

(define uke/shape
  (lambda (frets)
    "Derive the full shape value from a four-fret list."
    (let* ((midis (uke/midis frets))
           (pcs (uke/pcs midis))
           (low (uke/lowest midis))
           (span (uke/span frets))
           (fretted (uke/fretted frets)))
      (list frets midis pcs (songs/fmod low 12) span fretted))))

(define uke/frets-for-pcs
  (lambda (base pcs)
    "Frets on one string that sound any pitch class in pcs."
    (list/filter
      (lambda (f) (member (songs/fmod (+ base f) 12) pcs))
      (list/range (+ uke/window 1)))))

(define uke/extend-partials
  (lambda (fs partials)
    "Extend each reversed partial with one allowed fret, pruning span."
    (list/foldl
      (lambda (acc p)
        (append acc
          (list/map
            (lambda (f) (cons f p))
            (list/filter
              (lambda (f) (<= (uke/span (cons f p)) uke/max-span))
              fs))))
      (list)
      partials)))

(define uke/partials
  (lambda (choices partials)
    "Breadth-first partial vectors, one string per pass."
    (if (null? choices)
      partials
      (uke/partials (cdr choices)
                    (uke/extend-partials (car choices) partials)))))

(define uke/shapes-for-pcs
  (lambda (pcs)
    "Every playable shape whose sounded set is exactly pcs.
Target-driven and span-pruned: each string only visits frets that
sound a wanted pc, and partial vectors die as soon as their fretted
span exceeds the budget, so the search is tens of vectors, not the neck."
    (let* ((target (uke/uniq (uke/sort pcs)))
           (choices
             (list/map (lambda (base) (uke/frets-for-pcs base target)) uke/gcea))
           (partials (uke/partials choices (list (list)))))
      (list/map
        reverse
        (list/filter
          (lambda (p)
            (equal? (uke/pcs (uke/midis (reverse p))) target))
          partials)))))

;; ---------- the name index ----------

(define uke/quality-order
  (lambda (suffix)
    "Commonness order, taken from the songs quality table."
    (uke/index-of suffix songs/quality-names)))

(define uke/symmetric?
  (lambda (suffix)
    "True for the symmetric qualities (four names per dim7 shape)."
    (or (string-eq suffix "dim7") (string-eq suffix "aug"))))

(define uke/roots
  (lambda ()
    "The twelve roots once: (midi spelled-string)."
    (list/map
      (lambda (r) (list r (songs/pc-str (songs/best-spelling r))))
      (list/range 12))))

(define uke/qualities-table
  (lambda ()
    "Quality rows once: (suffix order degrees symmetric?)."
    (list/map
      (lambda (q)
        (list (car q) (uke/quality-order (car q)) (cdr q) (uke/symmetric? (car q))))
      songs/qualities)))

(define uke/entry*
  (lambda (root-midi root-str q)
    "One index entry from precomputed root and quality rows."
    (let* ((suffix (car q))
           (order (nth q 1))
           (degrees (nth q 2))
           (symmetric (nth q 3))
           (raw (cons root-midi
                      (list/map
                        (lambda (d) (songs/fmod (+ root-midi (nth d 1)) 12))
                        degrees)))
           (pcs (uke/uniq (uke/sort raw))))
      (list pcs root-midi root-str suffix order degrees symmetric))))

(define uke/entry
  (lambda (root-midi q)
    "One index entry for a root and raw quality row (test/debug path)."
    (uke/entry* root-midi
                (songs/pc-str (songs/best-spelling root-midi))
                (list (car q) (uke/quality-order (car q))
                      (cdr q) (uke/symmetric? (car q))))))

(define uke/build-name-index
  (lambda ()
    "Every quality on every root, as a flat entry list."
    (let ((roots (uke/roots))
          (qs (uke/qualities-table)))
      (list/foldl
        (lambda (acc q)
          (append
            acc
            (list/map
              (lambda (root) (uke/entry* (car root) (nth root 1) q))
              roots)))
        (list)
        qs))))

(define uke/name-index-cache
  (delay (uke/build-name-index))
  "Memoized exact-name index; forced by uke/name-index.")

(define uke/name-index
  (lambda ()
    "The exact-name index (built once per session)."
    (force uke/name-index-cache)))

(define uke/chord-value
  (lambda (entry)
    "Rebuild a songs chord value from an index entry (for fit/roman)."
    (list (songs/best-spelling (nth entry 1))
          ()
          (nth entry 3)
          (nth entry 5))))

(define uke/fit-score
  (lambda (entry key)
    "diatonic 3, borrowed 2, pivot 1, chromatic 0."
    (let ((fit (songs/fit (uke/chord-value entry) key)))
      (cond
        ((string-eq fit "diatonic") 3)
        ((string-eq fit "borrowed") 2)
        ((string-eq fit "pivot") 1)
        (else 0)))))

(define uke/exact-score
  (lambda (entry key lowest)
    "Canonical-name rank: key fit, tonic, actual bass, commonness."
    (let* ((root (nth entry 1))
           (fit (if (null? key) 0 (uke/fit-score entry key)))
           (tonic (if (and (not (null? key))
                           (= root (songs/pc-midi (car key))))
                    8
                    0))
           (bass (if (= root lowest) 2 0))
           (common (- 40 (nth entry 4))))
      (+ fit tonic bass common))))

(define uke/best-exact
  (lambda (entries key lowest)
    "The highest-scoring exact entry, or ()."
    (let ((best
            (list/foldl
              (lambda (acc e)
                (let ((s (uke/exact-score e key lowest)))
                  (if (or (null? acc) (> s (car acc)))
                    (list s e)
                    acc)))
              (list)
              entries)))
      (if (null? best) () (car (cdr best))))))

;; ---------- reverse naming ----------

(define uke/pc-list-str
  (lambda (pcs)
    "Spell a pitch-class list with simple accidentals."
    (string-join
      (list/map (lambda (pc) (songs/pc-str (songs/best-spelling pc))) pcs)
      " ")))

(define uke/name-str
  (lambda (entry kind omitted added)
    "Render one interpretation with its provenance."
    (let ((base (string-append (nth entry 2) (nth entry 3))))
      (cond
        ((string-eq kind "exact") base)
        ((string-eq kind "omit")
         (string-append base " (omit " (uke/pc-list-str omitted) ")"))
        ((string-eq kind "add")
         (string-append base " (add " (uke/pc-list-str added) ")"))
        (else
         (string-append base " ~ " (uke/pc-list-str added)))))))

(define uke/record
  (lambda (entry kind omitted added)
    "One result record."
    (list (uke/name-str entry kind omitted added)
          kind
          (nth entry 2)
          (nth entry 3)
          (nth entry 0)
          omitted
          added
          (nth entry 6))))

(define uke/exact-entries
  (lambda (pcs)
    "Index entries whose set equals pcs."
    (list/filter (lambda (e) (equal? pcs (nth e 0))) (uke/name-index))))

(define uke/classify
  (lambda (frets key)
    "All interpretations of a fret vector: exact, omit, add, then near."
    (let* ((midis (uke/midis frets))
           (pcs (uke/pcs midis))
           (lowest (songs/fmod (uke/lowest midis) 12))
           (idx (uke/name-index))
           (exact (list/filter (lambda (e) (equal? pcs (nth e 0))) idx))
           (subs
             (list/filter
               (lambda (e)
                 (and (< (length pcs) (length (nth e 0)))
                      (uke/subset? pcs (nth e 0))))
               idx))
           (sups
             (list/filter
               (lambda (e)
                 (and (> (length pcs) (length (nth e 0)))
                      (uke/subset? (nth e 0) pcs)))
               idx))
           (exact-records
             (list/map (lambda (e) (uke/record e "exact" () ())) exact))
           (sub-records
             (list/map
               (lambda (e) (uke/record e "omit" (uke/diff (nth e 0) pcs) ()))
               subs))
           (sup-records
             (list/map
               (lambda (e) (uke/record e "add" () (uke/diff pcs (nth e 0))))
               sups)))
      (cond
        ((not (null? exact)) exact-records)
        ((not (null? subs)) sub-records)
        ((not (null? sups)) sup-records)
        (else (uke/near-records pcs))))))

(define uke/near-records
  (lambda (pcs)
    "Nearest named sets, one pitch class away."
    (let ((near
            (list/filter
              (lambda (e)
                (<= (length (append (uke/diff pcs (nth e 0))
                                   (uke/diff (nth e 0) pcs)))
                    1))
              (uke/name-index))))
      (list/map
        (lambda (e)
          (uke/record e "near"
                      (uke/diff (nth e 0) pcs)
                      (append (uke/diff pcs (nth e 0))
                              (uke/diff (nth e 0) pcs))))
        near))))

(define uke/names
  (lambda (frets)
    "All interpretations of a fret vector, no key context."
    (uke/classify frets ())))

(define uke/names-in
  (lambda (frets key)
    "All interpretations, ranked with key context."
    (uke/classify frets key)))

(define uke/names-text
  (lambda (frets)
    "Just the names, in classification order."
    (list/map car (uke/names frets))))

(define uke/name-in
  (lambda (frets key)
    "The canonical name under key context, or the best available."
    (let* ((midis (uke/midis frets))
           (pcs (uke/pcs midis))
           (lowest (songs/fmod (uke/lowest midis) 12))
           (exact (uke/exact-entries pcs))
           (best (uke/best-exact exact key lowest)))
      (if (null? best)
        (let ((rs (uke/classify frets key)))
          (if (null? rs) "?" (car (car rs))))
        (uke/name-str best "exact" () ())))))

(define uke/name
  (lambda (frets)
    "The canonical name with no key context."
    (uke/name-in frets ())))

;; ---------- chord voicings ----------

(define uke/chord-pcs
  (lambda (chord)
    "Sorted distinct pitch classes of a songs chord value."
    (uke/uniq (uke/sort (songs/chord-tones chord)))))

(define uke/voicings
  (lambda (chord)
    "Every playable shape for the chord, cover mode when it has >4 pcs."
    (car (uke/voicings-full chord))))

(define uke/voicings-in
  (lambda (chord near)
    "Voicings ordered by distance from a reference fret vector."
    (uke/sort-frets (uke/voicings chord) (uke/parse-frets near))))

(define uke/sort-frets
  (lambda (frets ref)
    "Insertion sort by fret-distance from ref."
    (list/foldl
      (lambda (acc f) (uke/ins-fret f acc ref))
      (list)
      frets)))

(define uke/ins-fret
  (lambda (f xs ref)
    "Insert fret vector f into an ascending distance list."
    (cond
      ((null? xs) (list f))
      ((<= (uke/fret-distance f ref) (uke/fret-distance (car xs) ref)) (cons f xs))
      (else (cons (car xs) (uke/ins-fret f (cdr xs) ref))))))

(define uke/fret-distance
  (lambda (a b)
    "Sum of per-string fret differences."
    (uke/distance-i a b 0)))

(define uke/distance-i
  (lambda (a b i)
    "Distance accumulator."
    (if (or (null? a) (null? b))
      0
      (let ((d (- (car a) (car b))))
        (+ (if (< d 0) (- 0 d) d)
           (uke/distance-i (cdr a) (cdr b) (+ i 1)))))))

;; ---------- M2: the move grammar ----------
;;
;; A move is a pure operator over (chord, key). Every candidate carries
;; its move name and a one-line reason; ranking is a score, never a
;; hidden model. Proximity and style weights arrive in M3/M6.

(define uke/glyph
  (lambda (key pc quality)
    "Spell a root in the key and append the quality suffix."
    (string-append (songs/spell-tone key pc) quality)))

(define uke/spell-flat
  (lambda (pc)
    "Spell a pitch class with flats (tritone-sub convention)."
    (cond
      ((= pc 0) "C") ((= pc 1) "Db") ((= pc 2) "D") ((= pc 3) "Eb")
      ((= pc 4) "E") ((= pc 5) "F") ((= pc 6) "Gb") ((= pc 7) "G")
      ((= pc 8) "Ab") ((= pc 9) "A") ((= pc 10) "Bb") (else "B"))))

(define uke/chord-key-of
  (lambda (chord)
    "Sounding pitch-class set of a parsed chord, as a string key."
    (string-join
      (list/map as-str (uke/uniq (uke/sort (songs/chord-tones chord))))
      ",")))

(define uke/candidate-str
  (lambda (key root quality move why strength)
    "A parsed candidate record from an already-spelled root, or ()."
    (let* ((glyph (string-append root quality))
           (chord (songs/parse-chord glyph)))
      (if (null? chord)
        ()
        (list glyph move why strength
              (uke/chord-key-of chord)
              (songs/roman chord key))))))

(define uke/candidate
  (lambda (key pc quality move why strength)
    "A parsed candidate record, or () when the glyph is not a chord."
    (uke/candidate-str key (songs/spell-tone key pc) quality move why strength)))

(define uke/candidates
  (lambda (xs)
    "Drop empty candidate slots."
    (list/filter (lambda (x) (not (null? x))) xs)))

(define uke/major-succ
  (list
    (list (list 3 3) (list 4 3) (list 5 2))
    (list (list 4 3) (list 6 1))
    (list (list 5 2) (list 0 1))
    (list (list 0 3) (list 4 2) (list 1 1))
    (list (list 0 3) (list 5 2))
    (list (list 1 2) (list 3 2))
    (list (list 0 3)))
  "Major-key degree -> (degree weight) successors.")

(define uke/minor-succ
  (list
    (list (list 3 3) (list 4 3) (list 5 2))
    (list (list 4 2) (list 6 1))
    (list (list 5 2) (list 0 1))
    (list (list 0 3) (list 4 2) (list 1 1))
    (list (list 0 3) (list 5 2))
    (list (list 1 2) (list 3 2))
    (list (list 0 3)))
  "Natural-minor degree -> (degree weight) successors.")

(define uke/successors
  (lambda (key degree)
    "Successor list for a degree in the key's mode."
    (if (string-eq (car (cdr key)) "minor")
      (nth uke/minor-succ degree)
      (nth uke/major-succ degree))))

(define uke/quality-of-class
  (lambda (class)
    "Diatonic triad class -> glyph suffix."
    (cond
      ((string-eq class "minor") "m")
      ((string-eq class "dim") "dim")
      ((string-eq class "aug") "aug")
      ((string-eq class "sus") "sus4")
      (else ""))))

(define uke/diatonic-moves
  (lambda (chord key)
    "Weighted functional successors, plus every remaining diatonic chord."
    (let* ((d (songs/degree-of (car chord) key))
           (deg (if (null? d) 0 (car d)))
           (succ (uke/successors key deg))
           (scale (songs/scale key))
           (succ-records
             (uke/candidates
               (list/map
                 (lambda (s)
                   (let* ((target (car s))
                          (weight (nth s 1))
                          (pc (songs/pc-midi (nth scale target)))
                          (q (uke/quality-of-class (songs/diatonic-quality key target))))
                     (uke/candidate key pc q "diatonic"
                       (string-append "degree " (as-str (+ target 1)))
                       weight)))
                 succ)))
           (extra-records
             (uke/candidates
               (list/map
                 (lambda (target)
                   (let ((pc (songs/pc-midi (nth scale target)))
                         (q (uke/quality-of-class (songs/diatonic-quality key target))))
                     (uke/candidate key pc q "diatonic"
                       (string-append "diatonic degree " (as-str (+ target 1)))
                       1.0)))
                 (list/range 7)))))
      (append succ-records extra-records))))

(define uke/secondary-moves
  (lambda (key)
    "V7 of every scale degree."
    (let ((scale (songs/scale key)))
      (uke/candidates
        (list/map
          (lambda (i)
            (let* ((target (songs/pc-midi (nth scale i)))
                   (root (songs/fmod (+ target 7) 12))
                   (str (if (= i 0) 3 1.6)))
              (uke/candidate key root "7" "secondary-dominant"
                (string-append "V7 of degree " (as-str (+ i 1)))
                str)))
          (list/range 7))))))

(define uke/tritone-moves
  (lambda (key)
    "Tritone substitution for every secondary dominant."
    (let ((scale (songs/scale key)))
      (uke/candidates
        (list/map
          (lambda (i)
            (let* ((target (songs/pc-midi (nth scale i)))
                   (root (songs/fmod (+ target 1) 12)))
              (uke/candidate-str key (uke/spell-flat root) "7" "tritone-sub"
                (string-append "tritone sub for V7 of degree " (as-str (+ i 1)))
                1.8)))
          (list/range 7))))))

(define uke/dim-moves
  (lambda (key)
    "Leading-tone and upper dim7 approaches to every degree."
    (let ((scale (songs/scale key)))
      (uke/candidates
        (append
          (list/map
            (lambda (i)
              (let ((target (songs/pc-midi (nth scale i))))
                (uke/candidate key (songs/fmod (- target 1) 12) "dim7"
                  "dim-approach"
                  (string-append "leading-tone dim7 to degree " (as-str (+ i 1)))
                  2.2)))
            (list/range 7))
          (list/map
            (lambda (i)
              (let ((target (songs/pc-midi (nth scale i))))
                (uke/candidate key (songs/fmod (+ target 1) 12) "dim7"
                  "dim-approach"
                  (string-append "upper dim7 to degree " (as-str (+ i 1)))
                  1.6)))
            (list/range 7)))))))

(define uke/interchange-moves
  (lambda (key)
    "Same degree in the parallel mode (modal interchange)."
    (let* ((pkey (songs/parallel-key key))
           (scale (songs/scale pkey)))
      (uke/candidates
        (list/map
          (lambda (i)
            (let* ((pc (songs/pc-midi (nth scale i)))
                   (q (uke/quality-of-class (songs/diatonic-quality pkey i))))
              (uke/candidate key pc q "modal-interchange"
                (string-append "parallel-mode degree " (as-str (+ i 1)))
                1.4)))
          (list/range 7))))))

(define uke/shape-moves
  (lambda (chord key)
    "Chromatic mediants and planing: the same quality on a shifted root."
    (let* ((root (songs/pc-midi (car chord)))
           (q (nth chord 2)))
      (uke/candidates
        (append
          (list/map
            (lambda (s)
              (uke/candidate key (songs/fmod (+ root s) 12) q
                "chromatic-mediant"
                (string-append "same quality, root " (uke/signed-str s))
                1.3))
            (list -4 -3 3 4))
          (list/map
            (lambda (s)
              (uke/candidate key (songs/fmod (+ root s) 12) q
                "planing"
                (string-append "same shape slid " (uke/signed-str s))
                1.0))
            (list -2 -1 1 2)))))))

(define uke/signed-str
  (lambda (n)
    "Signed semitone interval for explanations."
    (if (< n 0)
      (string-append "-" (as-str (- 0 n)))
      (string-append "+" (as-str n)))))

(define uke/color-moves
  (lambda (chord key)
    "Quality recolors on the same root."
    (let* ((root (songs/pc-midi (car chord)))
           (q (nth chord 2))
           (class (songs/triad-class q))
           (options
             (cond
               ((string-eq q "7") (list "9" "7sus4" "7b9"))
               ((string-eq class "minor") (list "m7" "m6" "m9"))
               ((string-eq class "sus") (list "" "m"))
               ((string-eq class "dim") (list "m7b5" "dim7"))
               (else (list "sus4" "sus2" "add9" "maj7")))))
      (uke/candidates
        (list/map
          (lambda (oq)
            (uke/candidate key root oq "color"
              (string-append "recolor " q " -> " oq)
              1.4))
          options)))))

(define uke/cadence-move
  (lambda (history key)
    "A detected ii-V gets an explicit tonic resolution."
    (if (< (length history) 2)
      (list)
      (let* ((n (length history))
             (a (songs/degree-of (car (nth history (- n 2))) key))
             (b (songs/degree-of (car (nth history (- n 1))) key))
             (da (if (null? a) 99 (car a)))
             (db (if (null? b) 99 (car b))))
        (if (and (= da 1) (= db 4))
          (list (uke/candidate key (songs/pc-midi (car key)) ""
                  "cadence" "ii-V resolves to the tonic" 4.0))
          (list))))))

(define uke/ins-record
  (lambda (r rs)
    "Insert a candidate into a descending score list."
    (cond
      ((null? rs) (list r))
      ((>= (nth r 3) (nth (car rs) 3)) (cons r rs))
      (else (cons (car rs) (uke/ins-record r (cdr rs)))))))

(define uke/sort-records
  (lambda (rs)
    "Sort candidates by descending score."
    (list/foldl (lambda (acc r) (uke/ins-record r acc)) (list) rs)))

(define uke/record-key
  (lambda (r)
    "Identity of a candidate by its sounding pitch-class set."
    (nth r 4)))

(define uke/same-key?
  (lambda (k acc)
    "True when acc already holds a record with key k."
    (cond
      ((null? acc) #f)
      ((string-eq k (uke/record-key (car acc))) #t)
      (else (uke/same-key? k (cdr acc))))))

(define uke/dedupe-records
  (lambda (rs)
    "Keep the highest-scoring record per sounding set (input sorted)."
    (uke/dedupe-acc rs (list))))

(define uke/dedupe-acc
  (lambda (rs acc)
    "Dedupe accumulator."
    (cond
      ((null? rs) (reverse acc))
      ((uke/same-key? (uke/record-key (car rs)) acc)
       (uke/dedupe-acc (cdr rs) acc))
      (else (uke/dedupe-acc (cdr rs) (cons (car rs) acc))))))

(define uke/next
  (lambda (history key)
    "Ranked next-chord candidates from the current chord and key."
    (if (null? history)
      (list)
      (let* ((chord (nth history (- (length history) 1)))
             (all
               (append
                 (uke/diatonic-moves chord key)
                 (uke/secondary-moves key)
                 (uke/tritone-moves key)
                 (uke/dim-moves key)
                 (uke/interchange-moves key)
                 (uke/shape-moves chord key)
                 (uke/color-moves chord key)
                 (uke/cadence-move history key))))
        (uke/dedupe-records (uke/sort-records all))))))

(define uke/next-text
  (lambda (history key)
    "Candidate lines for the REPL."
    (string-join
      (list/map
        (lambda (r)
          (string-append (car r) "  [" (nth r 1) "]  " (nth r 5)
                         "  " (nth r 2) "  " (as-str (nth r 3))))
        (uke/next history key))
      "\n")))



;; ---------- M3: cover voicings + proximity arrangement ----------

(define uke/degree-list
  (lambda (chord)
    "A chord's (degree pc) pairs, root included at degree 0."
    (let ((root (songs/pc-midi (car chord))))
      (cons (list 0 root)
            (list/map
              (lambda (d) (list (car d) (songs/fmod (+ root (nth d 1)) 12)))
              (nth chord 3))))))

(define uke/pick-degree
  (lambda (deg dl)
    "Pitch class for a degree, or ()."
    (let ((e (assoc deg dl)))
      (if (null? e) () (nth e 1)))))

(define uke/cover-priority
  (list 3 7 6 9 13 11 5 2 4)
  "Tone priority when a chord has more than four pitch classes.
Root first, then guide tones, then common extensions; the fifth is the
first tone a jazz voicing drops, so it sits late.")

(define uke/cover-pick
  (lambda (priority dl acc picked)
    "Accumulate up to four pcs by degree priority."
    (cond
      ((null? priority) (list acc picked))
      ((>= (length acc) 4) (list acc picked))
      (else
        (let ((pc (uke/pick-degree (car priority) dl)))
          (if (or (null? pc) (member pc acc))
            (uke/cover-pick (cdr priority) dl acc picked)
            (uke/cover-pick (cdr priority) dl
                            (cons pc acc)
                            (cons (car priority) picked))))))))

(define uke/cover-pcs
  (lambda (chord)
    "Choose up to four tones; return (pcs omitted-degrees)."
    (let* ((root (songs/pc-midi (car chord)))
           (dl (uke/degree-list chord))
           (picked (uke/cover-pick uke/cover-priority dl (list root) (list 0)))
           (pcs (uke/uniq (uke/sort (car picked))))
           (degrees (nth picked 1))
           (omitted
             (list/map car
               (list/filter
                 (lambda (d) (not (member (car d) degrees)))
                 dl))))
      (list pcs omitted))))

(define uke/voicings-full
  (lambda (chord)
    "Return (shapes omitted-degrees). Exact for <=4 pcs, cover otherwise."
    (let ((pcs (uke/chord-pcs chord)))
      (if (<= (length pcs) 4)
        (list (uke/shapes-for-pcs pcs) (list))
        (let ((cover (uke/cover-pcs chord)))
          (list (uke/shapes-for-pcs (car cover)) (nth cover 1)))))))

(define uke/omitted
  (lambda (chord)
    "Degrees a cover voicing leaves out."
    (nth (uke/voicings-full chord) 1)))

(define uke/arrange-window
  7
  "Highest fret considered by the arrangement search (a playability knob).")

(define uke/voicings-window
  (lambda (chord maxfret)
    "Voicings whose highest fret is at most maxfret."
    (list/filter
      (lambda (f) (<= (uke/max-list f) maxfret))
      (uke/voicings chord))))

(define uke/progression-sets-at
  (lambda (progression maxfret)
    "Voicing sets, one per chord, inside a fret window."
    (if (null? progression)
      (list)
      (cons (uke/voicings-window (car progression) maxfret)
            (uke/progression-sets-at (cdr progression) maxfret)))))

(define uke/progression-sets
  (lambda (progression)
    "Voicing sets, one per chord, inside the arrangement window."
    (uke/progression-sets-at progression uke/arrange-window)))

(define uke/any-empty?
  (lambda (sets)
    "True when any voicing set is empty (a gap)."
    (cond
      ((null? sets) #f)
      ((null? (car sets)) #t)
      (else (uke/any-empty? (cdr sets))))))

(define uke/position-cost
  (lambda (shape)
    "Prefer open positions: sum of frets."
    (list/foldl (lambda (a f) (+ a f)) 0 shape)))

(define uke/dp-init
  (lambda (shapes)
    "First DP layer: (cost shape prev-shape)."
    (list/map (lambda (s) (list (uke/position-cost s) s ())) shapes)))

(define uke/best-prev
  (lambda (shape prev)
    "Cheapest (cost prev-shape) transition into shape."
    (list/foldl
      (lambda (acc p)
        (let ((c (+ (nth p 0) (uke/fret-distance (nth p 1) shape))))
          (if (or (null? acc) (< c (car acc)))
            (list c (nth p 1))
            acc)))
      (list)
      prev)))

(define uke/dp-step
  (lambda (shapes prev)
    "Next DP layer."
    (list/map
      (lambda (s)
        (let ((bp (uke/best-prev s prev)))
          (list (car bp) s (nth bp 1))))
      shapes)))

(define uke/viterbi-acc
  (lambda (sets acc)
    "Accumulate DP layers, newest first."
    (if (null? sets)
      (reverse acc)
      (uke/viterbi-acc (cdr sets)
                       (cons (uke/dp-step (car sets) (car acc)) acc)))))

(define uke/viterbi
  (lambda (sets)
    "All DP layers, first to last."
    (if (null? sets)
      (list)
      (uke/viterbi-acc (cdr sets) (list (uke/dp-init (car sets)))))))

(define uke/best-state
  (lambda (layer)
    "Lowest-cost state in a layer."
    (list/foldl
      (lambda (acc s)
        (if (or (null? acc) (< (nth s 0) (nth acc 0))) s acc))
      (list)
      layer)))

(define uke/find-state
  (lambda (layer shape)
    "State in layer whose shape equals shape, or ()."
    (cond
      ((null? layer) ())
      ((equal? (nth (car layer) 1) shape) (car layer))
      (else (uke/find-state (cdr layer) shape)))))

(define uke/backtrace
  (lambda (layers shape acc)
    "Walk prev-shape links; layers are reversed (last first)."
    (if (null? layers)
      acc
      (let ((state (uke/find-state (car layers) shape)))
        (if (null? state)
          acc
          (uke/backtrace (cdr layers) (nth state 2) (cons shape acc)))))))

(define uke/arrange-shapes
  (lambda (sets)
    "The globally cheapest shape sequence."
    (let* ((layers (uke/viterbi sets))
           (last (nth layers (- (length layers) 1)))
           (best (uke/best-state last)))
      (uke/backtrace (reverse layers) (nth best 1) (list)))))

(define uke/arrange-windowed
  (lambda (progression maxfret)
    "Arrange within a window, retrying wider when a chord has no shape."
    (let ((sets (uke/progression-sets-at progression maxfret)))
      (if (uke/any-empty? sets)
        (if (< maxfret uke/window)
          (uke/arrange-windowed
            progression
            (if (> (+ maxfret 2) uke/window) uke/window (+ maxfret 2)))
          (list))
        (uke/pair-chords progression (uke/arrange-shapes sets) (list))))))

(define uke/arrange
  (lambda (progression)
    "One shape per chord minimizing total hand movement, or () on a gap."
    (uke/arrange-windowed progression uke/arrange-window)))

(define uke/pair-chords
  (lambda (chords shapes prev)
    "Attach chord names and per-step movement to a shape path."
    (if (or (null? chords) (null? shapes))
      (list)
      (let ((d (if (null? prev) 0 (uke/fret-distance prev (car shapes)))))
        (cons (list (songs/chord-str (car chords)) (car shapes) d)
              (uke/pair-chords (cdr chords) (cdr shapes) (car shapes)))))))

(define uke/arrange-cost
  (lambda (progression)
    "Total hand movement of the arrangement."
    (list/foldl (lambda (a r) (+ a (nth r 2))) 0 (uke/arrange progression))))

(define uke/arrange-text
  (lambda (progression)
    "Arrangement lines for the REPL."
    (string-join
      (list/map
        (lambda (r)
          (string-append (nth r 0) "  " (uke/frets-str (nth r 1))
                         "  +" (as-str (nth r 2))))
        (uke/arrange progression))
      "\n")))

;; ---------- M4: key ranking, reconciliation, solo arrangement, tab ----------

(define uke/all-keys
  (lambda ()
    "All 24 major/minor keys as key values."
    (append
      (list/map (lambda (r) (list (songs/best-spelling r) "major")) (list/range 12))
      (list/map (lambda (r) (list (songs/best-spelling r) "minor")) (list/range 12)))))

(define uke/melody-duration
  (lambda (melody)
    "Total sounding duration of a melody note list."
    (list/foldl (lambda (a n) (+ a (nth n 2))) 0 melody)))

(define uke/key-hit
  (lambda (melody key)
    "Duration of melody notes whose pc is in the key's scale."
    (let ((pcs (list/map songs/pc-midi (songs/scale key))))
      (list/foldl
        (lambda (acc n)
          (if (member (songs/fmod (songs/pitch-midi (car n)) 12) pcs)
            (+ acc (nth n 2))
            acc))
        0
        melody))))

(define uke/relation
  (lambda (ref key)
    "Human relationship of key to a reference key."
    (if (null? ref)
      ""
      (let* ((d (songs/key-interval ref key))
             (same-tonic (= d 0))
             (same-mode (string-eq (car (cdr ref)) (car (cdr key)))))
        (cond
          ((and same-tonic same-mode) "same")
          (same-tonic "parallel")
          ((and (string-eq (car (cdr ref)) "major")
                (string-eq (car (cdr key)) "minor")
                (= d 9)) "relative minor")
          ((and (string-eq (car (cdr ref)) "minor")
                (string-eq (car (cdr key)) "major")
                (= d 3)) "relative major")
          ((<= d 6) (string-append "+" (as-str d)))
          (else (string-append "-" (as-str (- 12 d)))))))))

(define uke/key-tonic-hit
  (lambda (melody key)
    "Duration of melody notes on the key's tonic (tie-break)."
    (let ((tonic (songs/pc-midi (car key))))
      (list/foldl
        (lambda (acc n)
          (if (= (songs/fmod (songs/pitch-midi (car n)) 12) tonic)
            (+ acc (nth n 2))
            acc))
        0
        melody))))

(define uke/key-record
  (lambda (melody ref key)
    "One key candidate: (key-str hit total relation key tonic-hit)."
    (list (songs/key-str key)
          (uke/key-hit melody key)
          (uke/melody-duration melody)
          (uke/relation ref key)
          key
          (uke/key-tonic-hit melody key))))

(define uke/ins-key
  (lambda (r rs)
    "Insert a key record: hit, then tonic-hit, then original order."
    (cond
      ((null? rs) (list r))
      ((or (> (nth r 1) (nth (car rs) 1))
           (and (= (nth r 1) (nth (car rs) 1))
                (> (nth r 5) (nth (car rs) 5))))
       (cons r rs))
      (else (cons (car rs) (uke/ins-key r (cdr rs)))))))

(define uke/sort-keys
  (lambda (rs)
    "Sort key records by descending hit duration."
    (list/foldl (lambda (a r) (uke/ins-key r a)) (list) rs)))

(define uke/keys-in
  (lambda (melody ref)
    "All 24 keys ranked by fit to the melody."
    (uke/sort-keys
      (list/map (lambda (k) (uke/key-record melody ref k)) (uke/all-keys)))))

(define uke/keys
  (lambda (melody)
    "All 24 keys ranked, no reference context."
    (uke/keys-in melody ())))

(define uke/keys-text
  (lambda (melody)
    "Top key candidates for the REPL."
    (string-join
      (list/map
        (lambda (r)
          (string-append (car r) "  " (as-str (nth r 1)) "/"
                         (as-str (nth r 2)) "  " (nth r 3)))
        (list/take (uke/keys melody) 8))
      "\n")))

(define uke/active-chord
  (lambda (events tick)
    "The chord event covering tick, or ()."
    (cond
      ((null? events) ())
      ((and (<= (nth (car events) 1) tick)
            (< tick (+ (nth (car events) 1) (nth (car events) 2))))
       (car events))
      (else (uke/active-chord (cdr events) tick)))))

(define uke/coverage
  (lambda (melody events)
    "Return (hit-duration total-duration) for melody notes over chord events."
    (list/foldl
      (lambda (acc n)
        (let ((ev (uke/active-chord events (nth n 1))))
          (if (null? ev)
            acc
            (let* ((cpcs (uke/uniq (uke/sort (songs/chord-tones (car ev)))))
                   (hit (member (songs/fmod (songs/pitch-midi (car n)) 12) cpcs))
                   (dur (nth n 2)))
              (list (+ (car acc) (if hit dur 0))
                    (+ (nth acc 1) dur))))))
      (list 0 0)
      melody)))

(define uke/transpose-events
  (lambda (events from to)
    "Transpose every chord event from one key to another."
    (list/map
      (lambda (e)
        (list (songs/transpose-chord (car e) from to)
              (nth e 1)
              (nth e 2)))
      events)))

(define uke/uniq-str
  (lambda (xs)
    "Distinct strings, first-seen order."
    (if (null? xs)
      (list)
      (let ((rest (uke/uniq-str (cdr xs))))
        (if (member (car xs) rest) rest (cons (car xs) rest))))))

(define uke/event-names
  (lambda (events)
    "Distinct chord names in an event list."
    (uke/uniq-str
      (list/map (lambda (e) (songs/chord-str (car e))) events))))

(define uke/invented
  (lambda (original transposed)
    "Names in the transposed chart that the original chart never names."
    (list/filter
      (lambda (n) (not (member n original)))
      transposed)))

(define uke/reconcile-record
  (lambda (melody events from-key k)
    "One alignment: as-written vs transposed, whichever covers more melody."
    (let* ((to (nth k 4))
           (as (uke/coverage melody events))
           (te (uke/transpose-events events from-key to))
           (tr (uke/coverage melody te))
           (use-tr (> (car tr) (car as)))
           (cov (if use-tr tr as))
           (evs (if use-tr te events))
           (names (uke/event-names evs)))
      (list (car k)
            (car cov)
            (nth cov 1)
            (nth k 3)
            (if use-tr "transposed" "as-written")
            evs
            (if use-tr (uke/invented (uke/event-names events) names) (list))
            (nth k 5)))))

(define uke/ins-reconcile
  (lambda (r rs)
    "Insert by coverage, then tonic-hit, then original order."
    (cond
      ((null? rs) (list r))
      ((or (> (nth r 1) (nth (car rs) 1))
           (and (= (nth r 1) (nth (car rs) 1))
                (> (nth r 7) (nth (car rs) 7))))
       (cons r rs))
      (else (cons (car rs) (uke/ins-reconcile r (cdr rs)))))))

(define uke/sort-reconcile
  (lambda (rs)
    "Sort reconciliation records by descending covered duration."
    (list/foldl (lambda (a r) (uke/ins-reconcile r a)) (list) rs)))

(define uke/reconcile
  (lambda (melody events from-key)
    "Rank key alignments of a chart to a melody; top 6."
    (uke/sort-reconcile
      (list/map
        (lambda (k) (uke/reconcile-record melody events from-key k))
        (list/take (uke/keys-in melody from-key) 6)))))

(define uke/reconcile-text
  (lambda (melody events from-key)
    "Reconciliation lines for the REPL."
    (string-join
      (list/map
        (lambda (r)
          (string-append (car r) "  " (as-str (nth r 1)) "/"
                         (as-str (nth r 2)) "  " (nth r 3)
                         "  [" (nth r 4) "]"
                         (if (null? (nth r 6))
                           ""
                           (string-append "  new: "
                                          (string-join (nth r 6) " ")))))
        (uke/reconcile melody events from-key))
      "\n")))

;; ---------- solo: melody as the top voice ----------

(define uke/melody-string
  (lambda (midis midi)
    "Index of the highest string sounding exactly midi, or ()."
    (uke/melody-string-i midis midi 0 -1 -1)))

(define uke/melody-string-i
  (lambda (midis midi i best best-midi)
    "Accumulator for uke/melody-string."
    (cond
      ((null? midis) best)
      ((and (= (car midis) midi) (> (car midis) best-midi))
       (uke/melody-string-i (cdr midis) midi (+ i 1) i (car midis)))
      (else (uke/melody-string-i (cdr midis) midi (+ i 1) best best-midi)))))

(define uke/melody-string-top
  (lambda (shape midi)
    "String index when midi is the shape's highest voice, else ()."
    (if (= midi (uke/max-list (nth shape 1)))
      (uke/melody-string (nth shape 1) midi)
      ())))

(define uke/candidates-from-shapes
  (lambda (shapes midi label)
    "Candidates (frets string-index label) with midi on top."
    (if (null? shapes)
      (list)
      (let ((idx (uke/melody-string-top (uke/shape (car shapes)) midi)))
        (if (null? idx)
          (uke/candidates-from-shapes (cdr shapes) midi label)
          (cons (list (car shapes) idx label)
                (uke/candidates-from-shapes (cdr shapes) midi label)))))))

(define uke/solo-candidates
  (lambda (chord midi)
    "Chord shapes with midi on top, then tension shapes, then ()."
    (let ((exact (uke/candidates-from-shapes (uke/voicings chord) midi "chord-tone")))
      (if (not (null? exact))
        exact
        (let* ((root (songs/pc-midi (car chord)))
               (pcs (uke/chord-pcs chord))
               (mpc (songs/fmod midi 12))
               (add (uke/uniq (uke/sort (cons mpc pcs)))))
          (if (<= (length add) 4)
            (uke/candidates-from-shapes
              (uke/shapes-for-pcs add) midi "tension")
            ;; five pcs: drop the fifth, keep root/3/7 + melody
            (let* ((fifth (songs/fmod (+ root 7) 12))
                   (drop (list/filter (lambda (p) (not (= p fifth))) pcs))
                   (add2 (uke/uniq (uke/sort (cons mpc drop)))))
              (if (<= (length add2) 4)
                (uke/candidates-from-shapes
                  (uke/shapes-for-pcs add2) midi "tension")
                (list)))))))))

(define uke/solo-step
  (lambda (note events)
    "Candidate states for one melody note."
    (let ((ev (uke/active-chord events (nth note 1))))
      (if (null? ev)
        (list)
        (uke/solo-candidates (car ev) (songs/pitch-midi (car note)))))))

(define uke/solo-init
  (lambda (cands)
    "First DP layer: (cost shape prev-shape idx note label)."
    (list/map
      (lambda (c)
        (list (uke/position-cost (car c)) (car c) ()
              (nth c 1) () (nth c 2)))
      cands)))

(define uke/solo-layer
  (lambda (cands prev)
    "Next solo DP layer."
    (list/map
      (lambda (c)
        (let ((bp (uke/best-prev (car c) prev)))
          (list (car bp) (car c) (nth bp 1)
                (nth c 1) () (nth c 2))))
      cands)))

(define uke/solo-acc
  (lambda (steps acc)
    "Accumulate solo DP layers, newest first."
    (if (null? steps)
      (reverse acc)
      (uke/solo-acc (cdr steps)
                    (cons (uke/solo-layer (car steps) (car acc)) acc)))))

(define uke/solo-layers
  (lambda (steps)
    "All solo DP layers, first to last."
    (if (null? steps)
      (list)
      (uke/solo-acc (cdr steps) (list (uke/solo-init (car steps)))))))

(define uke/solo-path
  (lambda (melody events)
    "Viterbi chord-melody path, or (gap tick) when a note has no shape."
    (if (null? melody)
      (list)
      (let ((steps (list/map (lambda (n) (uke/solo-step n events)) melody)))
        (if (uke/any-empty? steps)
          (list (list "gap" (uke/first-gap-tick melody steps)))
          (let* ((layers (uke/solo-layers steps))
                 (last (nth layers (- (length layers) 1)))
                 (best (uke/best-state last))
                 (shapes (uke/backtrace (reverse layers) (nth best 1) (list))))
            (uke/zip-solo melody events shapes)))))))

(define uke/first-gap-tick
  (lambda (melody steps)
    "Tick of the first melody note with no candidates."
    (cond
      ((null? steps) 0)
      ((null? (car steps)) (nth (car melody) 1))
      (else (uke/first-gap-tick (cdr melody) (cdr steps))))))

(define uke/zip-solo
  (lambda (melody events shapes)
    "Attach notes and chord names to the chosen shape path."
    (if (or (null? melody) (null? shapes))
      (list)
      (let* ((note (car melody))
             (ev (uke/active-chord events (nth note 1)))
             (midi (songs/pitch-midi (car note)))
             (shape (uke/shape (car shapes)))
             (idx (uke/melody-string-top shape midi))
             (label (if (null? idx) "gap"
                      (if (member (songs/fmod midi 12)
                                  (uke/chord-pcs (car ev)))
                        "chord-tone" "tension"))))
        (cons
          (list (nth note 1)
                (if (null? ev) "?" (songs/chord-str (car ev)))
                (car shapes)
                (if (null? idx) 0 idx)
                label
                (songs/pitch-str (car note)))
          (uke/zip-solo (cdr melody) events (cdr shapes)))))))

(define uke/gap-record?
  (lambda (r)
    "True for the (gap tick) record."
    (and (string? (car r)) (string-eq (car r) "gap"))))

(define uke/solo-text
  (lambda (melody events)
    "Solo path lines for the REPL."
    (string-join
      (list/map
        (lambda (r)
          (if (uke/gap-record? r)
            (string-append "gap at tick " (as-str (nth r 1)))
            (string-append (as-str (nth r 0)) "  " (nth r 1) "  "
                           (nth r 5) "  " (uke/frets-str (nth r 2))
                           "  string " (as-str (nth r 3))
                           "  [" (nth r 4) "]")))
        (uke/solo-path melody events))
      "\n")))

;; ---------- tab rendering ----------

(define uke/spaces
  (lambda (n)
    "n spaces."
    (if (<= n 0) "" (string-append " " (uke/spaces (- n 1))))))

(define uke/pad-cell
  (lambda (s)
    "Pad a fret or chord cell to six characters."
    (let ((n (string-length s)))
      (if (>= n 6) s (string-append s (uke/spaces (- 6 n)))))))

(define uke/tab-line
  (lambda (path i prefix)
    "One string's tab line."
    (string-append
      prefix
      (string-join
        (list/map (lambda (r) (uke/pad-cell (as-str (nth (nth r 2) i)))) path)
        " "))))

(define uke/tab
  (lambda (path)
    "Four-line tab with chord names above the columns."
    (cond
      ((null? path) "")
      ((uke/gap-record? (car path))
       (string-append "no solo path: gap at tick " (as-str (nth (car path) 1))))
      (else
        (string-append
          "   "
          (string-join
            (list/map (lambda (r) (uke/pad-cell (nth r 1))) path)
            " ")
          "\n"
          (uke/tab-line path 0 "G| ")
          "\n"
          (uke/tab-line path 1 "C| ")
          "\n"
          (uke/tab-line path 2 "E| ")
          "\n"
          (uke/tab-line path 3 "A| "))))))

(define uke/exact-name
  (lambda (frets)
    "Cheap drill label: exact match only, else the fret vector."
    (let* ((pcs (uke/pcs (uke/midis frets)))
           (exact (uke/exact-entries pcs)))
      (if (null? exact)
        (uke/frets-str frets)
        (uke/name-str (car exact) "exact" () ())))))

;; ---------- M5: generated drills ----------

(define uke/lcg
  (lambda (seed)
    "Deterministic LCG state (pure; same seed, same drill)."
    (songs/fmod (+ (* 1103515245 seed) 12345) 2147483648)))

(define uke/seed-list
  (lambda (seed n acc)
    "Deterministic seed states."
    (if (<= n 0)
      (reverse acc)
      (let ((s (uke/lcg seed)))
        (uke/seed-list s (- n 1) (cons s acc))))))

(define uke/pick
  (lambda (seed xs)
    "Pick one element deterministically."
    (if (null? xs) () (nth xs (songs/fmod seed (length xs))))))

(define uke/repeat
  (lambda (x n)
    "n copies of x."
    (if (<= n 0) (list) (cons x (uke/repeat x (- n 1))))))

(define uke/step
  (lambda (tick chord frets active label note)
    "One drill column: (tick chord frets active-string label note)."
    (list tick chord frets active label note)))

(define uke/tempo-ladder
  (lambda (start target step)
    "Practice tempos from start to target."
    (if (> start target)
      (list)
      (cons start (uke/tempo-ladder (+ start step) target step)))))

(define uke/steps-from-shapes
  (lambda (chords shapes tick step)
    "One full-strum column per chord/shape pair."
    (if (or (null? chords) (null? shapes))
      (list)
      (cons (uke/step tick (songs/chord-str (car chords)) (car shapes) () "strum" "")
            (uke/steps-from-shapes (cdr chords) (cdr shapes) (+ tick step) step)))))

(define uke/steps-from-arrange
  (lambda (rs tick)
    "Columns from (uke/arrange) records."
    (if (null? rs)
      (list)
      (cons (uke/step tick (nth (car rs) 0) (nth (car rs) 1) () "strum" "")
            (uke/steps-from-arrange (cdr rs) (+ tick 12))))))

(define uke/tab-step-line
  (lambda (steps i prefix)
    "One drill tab line; a fingerstyle step only lights its active string."
    (string-append
      prefix
      (string-join
        (list/map
          (lambda (r)
            (if (or (null? (nth r 3)) (= i (nth r 3)))
              (uke/pad-cell (as-str (nth (nth r 2) i)))
              (uke/pad-cell "-")))
          steps)
        " "))))

(define uke/drill-tab
  (lambda (drill)
    "Chord/label lines plus four string lines for a drill."
    (let ((steps (nth drill 2)))
      (if (null? steps)
        ""
        (string-append
          "   " (string-join
                  (list/map (lambda (r) (uke/pad-cell (nth r 1))) steps) " ")
          "\n   " (string-join
                     (list/map (lambda (r) (uke/pad-cell (nth r 4))) steps) " ")
          "\n" (uke/tab-step-line steps 0 "G| ")
          "\n" (uke/tab-step-line steps 1 "C| ")
          "\n" (uke/tab-step-line steps 2 "E| ")
          "\n" (uke/tab-step-line steps 3 "A| "))))))

(define uke/drill-record
  (lambda (family title steps meter start target pattern)
    "The one drill value all families return."
    (list family title steps meter start target pattern)))

(define uke/drill-text
  (lambda (drill)
    "Drill card for the REPL."
    (string-append
      (nth drill 1) "  [" (nth drill 0) " " (nth drill 3) "]"
      "\ntempo " (as-str (nth drill 4)) " -> " (as-str (nth drill 5))
      "  (" (string-join
              (list/map as-str
                (uke/tempo-ladder (nth drill 4) (nth drill 5) 10))
              " ") ")"
      "\n" (nth drill 6)
      "\n" (uke/drill-tab drill))))

;; ---------- inversions: one chord, every shape ----------

(define uke/drill-inversions
  (lambda (chord window)
    "Every playable shape of one chord, nearest to open first."
    (let* ((shapes (uke/sort-frets (uke/voicings-window chord window) (list 0 0 0 0)))
           (steps (uke/steps-from-shapes
                    (uke/repeat chord (length shapes)) shapes 0 12)))
      (uke/drill-record
        "inversions"
        (string-append (songs/chord-str chord) " inversions")
        steps "4/4" 60 120
        "each shape once, nearest hand position first"))))

;; ---------- legato: one string, 1-2 frets, no pluck ----------

(define uke/mutate-fret
  (lambda (frets i delta)
    "Change one string's fret."
    (uke/mutate-i frets i delta 0)))

(define uke/mutate-i
  (lambda (frets i delta j)
    "Accumulator for uke/mutate-fret."
    (if (null? frets)
      (list)
      (cons (if (= j i) (+ (car frets) delta) (car frets))
            (uke/mutate-i (cdr frets) i delta (+ j 1))))))

(define uke/legato-deltas
  (lambda (frets i ds)
    "Candidate one-string moves for one string."
    (if (null? ds)
      (list)
      (let* ((d (car ds))
             (nf (+ (nth frets i) d))
             (newf (uke/mutate-fret frets i d))
             (sh (uke/shape newf)))
        (append
          (if (and (>= nf 0) (<= nf 12) (<= (nth sh 4) uke/max-span))
            (list (list newf i d (if (> d 0) "h" "p")))
            (list))
          (uke/legato-deltas frets i (cdr ds)))))))

(define uke/legato-candidates
  (lambda (frets)
    "All legal hammer/pull moves from a fret vector."
    (uke/legato-strings frets 0)))

(define uke/legato-strings
  (lambda (frets i)
    "Accumulator over the four strings."
    (if (>= i 4)
      (list)
      (append (uke/legato-deltas frets i (list -2 -1 1 2))
              (uke/legato-strings frets (+ i 1))))))

(define uke/legato-walk
  (lambda (seeds frets n tick acc key)
    "Walk one-string moves, recording each column."
    (if (or (<= n 0) (null? seeds))
      (reverse acc)
      (let ((cands (uke/legato-candidates frets)))
        (if (null? cands)
          (reverse acc)
          (let* ((pick (uke/pick (car seeds) cands))
                 (newf (car pick))
                 (i (nth pick 1))
                 (dir (nth pick 3))
                 (step (uke/step tick (uke/exact-name newf) newf ()
                                 (string-append dir "@" (as-str i)) "")))
            (uke/legato-walk (cdr seeds) newf (- n 1) (+ tick 12)
                             (cons step acc) key)))))))

(define uke/drill-legato
  (lambda (seed n meter key)
    "Math-rock legato: n one-string 1-2 fret moves, no picking."
    (let* ((tonic (songs/parse-chord (songs/key-str key)))
           (voicings (uke/voicings-window tonic 7))
           (start (if (null? voicings) (list 0 0 0 0) (car voicings)))
           (seeds (uke/seed-list seed (+ n 8) (list)))
           (first (uke/step 0 (songs/chord-str tonic) start () "start" ""))
           (steps (uke/legato-walk seeds start n 12 (list first) key)))
      (uke/drill-record
        "legato"
        (string-append "Legato walk in " (songs/key-str key))
        steps meter 60 140
        "h = hammer-on, p = pull-off, @N = string (0=G 1=C 2=E 3=A); no picking"))))

;; ---------- formby: split-stroke over a seeded change table ----------

(define uke/split-patterns
  (list "T i T i  T i i T"
        "T i i T  T i T i"
        "T T i i  T i i T")
  "Split-stroke templates: T = thumb, i = index.")

(define uke/major-formby
  (list (list 0 5 3 4)   ; I vi IV V
        (list 0 4 5 3)   ; I V vi IV
        (list 0 3 5 4)   ; I IV vi V
        (list 0 2 3 4))  ; I iii IV V
  "Seeded major-key change tables (0-based degrees).")

(define uke/minor-formby
  (list (list 0 3 4 0)   ; i iv v i
        (list 0 5 2 6)   ; i VI III VII
        (list 0 3 6 2))  ; i iv VII III
  "Seeded minor-key change tables (0-based degrees).")

(define uke/progression-from-degrees
  (lambda (key degrees)
    "Diatonic chords on 0-based scale degrees."
    (let ((scale (songs/scale key)))
      (list/filter
        (lambda (c) (not (null? c)))
        (list/map
          (lambda (d)
            (let ((pc (songs/pc-midi (nth scale d)))
                  (q (uke/quality-of-class (songs/diatonic-quality key d))))
              (songs/parse-chord (uke/glyph key pc q))))
          degrees)))))

(define uke/insert-at
  (lambda (xs i x)
    "Insert x before index i."
    (cond
      ((null? xs) (list x))
      ((<= i 0) (cons x xs))
      (else (cons (car xs) (uke/insert-at (cdr xs) (- i 1) x))))))

(define uke/with-dim-connector
  (lambda (chords seed key)
    "Insert a leading-tone dim7 before a seeded interior chord."
    (if (< (length chords) 2)
      chords
      (let* ((i (+ 1 (songs/fmod seed (- (length chords) 1))))
             (target (nth chords i))
             (root (songs/pc-midi (car target)))
             (conn (songs/parse-chord
                     (uke/glyph key (songs/fmod (- root 1) 12) "dim7"))))
        (if (null? conn) chords (uke/insert-at chords i conn))))))

(define uke/first-shape
  (lambda (chord maxfret)
    "The nearest-to-open playable shape, or ()."
    (let ((shapes (uke/sort-frets (uke/voicings-window chord maxfret) (list 0 0 0 0))))
      (if (null? shapes) () (car shapes)))))

(define uke/steps-from-chords
  (lambda (chords tick)
    "One strum column per chord using its open shape."
    (if (null? chords)
      (list)
      (let ((frets (uke/first-shape (car chords) 7)))
        (if (null? frets)
          (uke/steps-from-chords (cdr chords) (+ tick 12))
          (cons (uke/step tick (songs/chord-str (car chords)) frets () "strum" "")
                (uke/steps-from-chords (cdr chords) (+ tick 12))))))))

(define uke/drill-formby
  (lambda (seed key changes)
    "Split-stroke drill over a seeded diatonic table plus a dim7 connector."
    (let* ((seeds (uke/seed-list seed 8 (list)))
           (table (if (string-eq (car (cdr key)) "minor")
                    uke/minor-formby
                    uke/major-formby))
           (degrees (list/take (uke/pick (car seeds) table) changes))
           (prog0 (uke/progression-from-degrees key degrees))
           (progression (uke/with-dim-connector prog0 (car (cdr seeds)) key))
           (steps (uke/steps-from-chords progression 0))
           (pattern (uke/pick (car (cdr (cdr seeds))) uke/split-patterns)))
      (uke/drill-record
        "formby"
        (string-append "Formby split-stroke in " (songs/key-str key))
        steps "4/4" 60 130
        (string-append pattern
                       "  (changes: "
                       (string-join
                         (list/map (lambda (c) (songs/chord-str c)) progression)
                         " ")
                       ")")))))

;; ---------- fingerstyle: arpeggios over one shape ----------

(define uke/arpeggio-patterns
  (list (list 3 2 1 0 1 2 3 2)
        (list 0 1 2 3 2 1 0 1)
        (list 3 1 2 0 2 1 3 2))
  "String orders (0=G 1=C 2=E 3=A).")

(define uke/finger-name
  (lambda (i)
    "Right-hand finger for a string index."
    (cond ((= i 0) "p") ((= i 1) "i") ((= i 2) "m") (else "a"))))

(define uke/finger-pass
  (lambda (chord frets pattern tick)
    "One arpeggio pass."
    (if (null? pattern)
      (list)
      (let ((i (car pattern)))
        (cons (uke/step tick (songs/chord-str chord) frets i
                        (uke/finger-name i) "")
              (uke/finger-pass chord frets (cdr pattern) (+ tick 6)))))))

(define uke/finger-reps
  (lambda (chord frets pattern tick reps)
    "Repeat the pattern over one chord."
    (if (<= reps 0)
      (list)
      (append
        (uke/finger-pass chord frets pattern tick)
        (uke/finger-reps chord frets pattern
                         (+ tick (* 6 (length pattern)))
                         (- reps 1))))))

(define uke/drill-fingerstyle
  (lambda (seed chord reps)
    "Fingerstyle arpeggio over the open shape of one chord."
    (let* ((seeds (uke/seed-list seed 8 (list)))
           (shapes (uke/sort-frets (uke/voicings-window chord 7) (list 0 0 0 0)))
           (frets (if (null? shapes) (list 0 0 0 0) (car shapes)))
           (pattern (uke/pick (car seeds) uke/arpeggio-patterns))
           (steps (uke/finger-reps chord frets pattern 0 reps)))
      (uke/drill-record
        "fingerstyle"
        (string-append "Fingerstyle arpeggio: " (songs/chord-str chord))
        steps "4/4" 50 110
        (string-append "p-i-m-a over "
                       (string-join (list/map uke/finger-name pattern) " ")
                       "  (shape " (uke/frets-str frets) ")")))))

;; ---------- diagnostics ----------

(define uke/describe
  (lambda (frets)
    "Human-readable shape + interpretations, for the REPL."
    (let* ((s (uke/shape (uke/parse-frets frets)))
           (midis (nth s 1))
           (pcs (nth s 2)))
      (string-append
        "frets " (uke/frets-str (nth s 0))
        " | midi " (uke/nums-str midis)
        " | pcs " (uke/pc-list-str pcs)
        " | lowest " (songs/pc-str (songs/best-spelling (nth s 3)))
        " | span " (as-str (nth s 4))
        " | names " (string-join (uke/names-text frets) ", ")))))

(define uke/frets-str
  (lambda (frets)
    "Comma-joined fret vector."
    (string-join (list/map as-str frets) ",")))

(define uke/nums-str
  (lambda (xs)
    "Space-joined numbers."
    (string-join (list/map as-str xs) " ")))

;; ---------- M6: the neighborhood graph (move a shape, ask what it became) ----------

(define uke/all-in?
  (lambda (frets)
    "True when every fret is inside the enumerated window."
    (cond
      ((null? frets) #t)
      ((or (< (car frets) 0) (> (car frets) uke/window)) #f)
      (else (uke/all-in? (cdr frets))))))

(define uke/playable?
  (lambda (frets)
    "Neighborhood legality: inside the window and within the span budget."
    (and (uke/all-in? frets) (<= (uke/span frets) uke/max-span))))

(define uke/pcs-str
  (lambda (frets)
    "The pitch-class set a fret vector sounds, as text."
    (uke/pc-list-str (uke/pcs (uke/midis frets)))))

(define uke/edge
  (lambda (kind label frets)
    "One graph edge: (kind label frets span name-set pcs)."
    (list kind label frets (uke/span frets) (uke/names-text frets)
          (uke/pcs-str frets))))

(define uke/single-edges
  (lambda (frets i ds acc)
    "Single-finger moves: one string changes fret by -2..+2, others fixed."
    (cond
      ((>= i 4) (reverse acc))
      ((null? ds) (uke/single-edges frets (+ i 1) (list -2 -1 1 2) acc))
      (else
        (let ((nf (uke/mutate-fret frets i (car ds))))
          (uke/single-edges frets i (cdr ds)
            (if (uke/playable? nf)
              (cons (uke/edge "finger"
                              (string-append "string " (as-str i) " "
                                             (uke/signed-str (car ds)))
                              nf)
                    acc)
              acc)))))))

(define uke/slide-deltas
  (list -4 -3 -2 -1 1 2 3 4)
  "Slide amounts the graph tries. -2..+2 are the physical hand moves; +/-3
and +/-4 are included because the symmetric sets repeat under exactly those
intervals (dim7 under 3, augmented under 4), so the self-loop edges the
neighborhood section promises are reachable instead of theorized.")

(define uke/slide-frets
  (lambda (frets s)
    "Shift every fretted string by s; an open string stays open."
    (cond
      ((null? frets) (list))
      ((= (car frets) 0) (cons 0 (uke/slide-frets (cdr frets) s)))
      (else (cons (+ (car frets) s) (uke/slide-frets (cdr frets) s))))))

(define uke/slide-edges
  (lambda (frets ss acc)
    "Slide edges: every fretted string shifts by the same amount."
    (if (null? ss)
      (reverse acc)
      (let ((nf (uke/slide-frets frets (car ss))))
        (uke/slide-edges frets (cdr ss)
          (if (and (uke/playable? nf) (not (equal? nf frets)))
            (cons (uke/edge "slide"
                            (string-append "slide " (uke/signed-str (car ss)))
                            nf)
                  acc)
            acc))))))

(define uke/pedal-frets
  (lambda (frets i s j)
    "String i returns to open while the other fretted strings shift by s."
    (cond
      ((null? frets) (list))
      ((= j i) (cons 0 (uke/pedal-frets (cdr frets) i s (+ j 1))))
      ((= (car frets) 0) (cons 0 (uke/pedal-frets (cdr frets) i s (+ j 1))))
      (else (cons (+ (car frets) s)
                  (uke/pedal-frets (cdr frets) i s (+ j 1)))))))

(define uke/pedal-string
  (lambda (frets i ds acc)
    "Pedal edges for one string."
    (if (null? ds)
      acc
      (let ((nf (uke/pedal-frets frets i (car ds) 0)))
        (uke/pedal-string frets i (cdr ds)
          (if (and (uke/playable? nf) (not (equal? nf frets)))
            (cons (uke/edge "pedal"
                            (string-append "open string " (as-str i)
                                           ", others " (uke/signed-str (car ds)))
                            nf)
                  acc)
            acc))))))

(define uke/pedal-edges
  (lambda (frets i acc)
    "Pedal edges: one sounding string returns to open."
    (cond
      ((>= i 4) (reverse acc))
      ((= (nth frets i) 0) (uke/pedal-edges frets (+ i 1) acc))
      (else (uke/pedal-edges frets (+ i 1)
              (uke/pedal-string frets i (list -2 -1 1 2) acc))))))

(define uke/neighbors
  (lambda (frets)
    "Every one-move edge out of a shape: (kind label frets span names pcs).
Proximity is an edge in a finite, inspectable graph, not a vibe."
    (let ((f (uke/parse-frets frets)))
      (append (uke/single-edges f 0 (list -2 -1 1 2) (list))
              (uke/slide-edges f uke/slide-deltas (list))
              (uke/pedal-edges f 0 (list))))))

(define uke/self-loop?
  (lambda (frets edge)
    "True when an edge returns the same pitch-class set under a new spelling."
    (equal? (uke/pcs (uke/midis frets)) (uke/pcs (uke/midis (nth edge 2))))))

(define uke/graph-self-loops
  (lambda (frets acc)
    "Edges of a shape whose slide keeps the sounding set (dim7 by 3, aug by 4)."
    (cond
      ((null? acc) (list))
      ((uke/self-loop? frets (car acc)) (cons (car acc)
                                              (uke/graph-self-loops frets (cdr acc))))
      (else (uke/graph-self-loops frets (cdr acc))))))

(define uke/neighbors-text
  (lambda (frets)
    "Neighborhood lines for the REPL."
    (string-join
      (list/map
        (lambda (e)
          (string-append (nth e 0) "  " (nth e 1) "  ->  "
                         (uke/frets-str (nth e 2))
                         "  pcs " (nth e 5)
                         (if (uke/self-loop? frets e) "  [self-loop]" "")
                         "  " (string-join (nth e 4) ", ")))
        (uke/neighbors frets))
      "\n")))
