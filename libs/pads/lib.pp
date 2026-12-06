;; package pads -- platform-agnostic UI tree contract (borge/pads.borg)
;; Pure Nopales: three-tier vocabulary, text-runs, 3-layer constructors
;; with structed handshake, 4 edit verbs as data + backend lowerings,
;; layers/modality + ephemeral state + event router, three renderer
;; dialects (html / ansi / scene), and drift-as-rendering verification.
;; Sync: scripts/pp-sync.sh status|pull|snapshot

;; ====================================================================
;; 1. Vocabulary tiers & quarantine (pads.borg#pads-contract/vocabulary-tiers)
;; ====================================================================

(define pads/tier-1-tags
  (quote (heading para link list item code table table-row table-head table-cell image emphasis badge text-run text))
  "Tier 1 universal document semantics (markdown/HTML/man/LaTeX agree).
HTML h1..h6 fossils are deliberately excluded: a heading IS its level.")

(define pads/tier-2-tags
  (quote (row column flow float))
  "Tier 2 box/layout vocabulary: row, column, flow(+wrap), and float.")

(define pads/tier-of
  (lambda
    (tag)
    (cond
      ((member tag pads/tier-1-tags) (quote tier-1))
      ((member tag pads/tier-2-tags) (quote tier-2))
      ((equal? tag (quote raw)) (quote escape-hatch))
      ((equal? tag (quote fragment)) (quote interop))
      (else (quote unknown))))
  "Classify a pad tag into tier-1, tier-2, escape-hatch (raw),
interop (fragment), or unknown.")

(define pads/semantic-attr-keys
  (quote (href level value label src alt id ordered lang strong block title name type width height tone))
  "Portable semantic attribute keys honored across renderers.")

(define pads/layout-attr-keys
  (quote (size gap padding align wrap layer anchor offset capture modal dismiss-on-outside))
  "Tier 2 layout & layer attribute keys (Clay sizing + float/z-band).")

(define pads/presentation-attr-keys
  (quote (class sel dim))
  "Presentation attribute keys (theme-owned paint + display hints).")

(define pads/transport-attr-keys
  (quote (on html))
  "Tier 3 namespaced transport attribute keys: (on . (...)) event
semantics first, (html . (...)) web encoding second.")

(define pads/pixel-geometry-keys
  (quote (px-width px-height width-px height-px measured-w measured-h client-rect bbox))
  "Forbidden pixel-geometry attribute keys: the renderer measures text
and boxes; the pad tree never carries pixel geometry.")

(define pads/ephemeral-keys
  (quote (open focus scroll caret hover menu-open))
  "Ephemeral UI state keys that belong in transient workspace state
keyed by stable node id, NEVER in the pad tree.")

(define pads/html-heading-fossils
  (quote (h1 h2 h3 h4 h5 h6))
  "HTML six-tag heading fossils rejected by Tier 1 quarantine.")

(define pads/attr-namespace
  (lambda
    (k)
    (cond
      ((member k pads/semantic-attr-keys) (quote semantic))
      ((member k pads/layout-attr-keys) (quote layout))
      ((member k pads/presentation-attr-keys) (quote presentation))
      ((member k pads/transport-attr-keys) (quote transport))
      (else (quote unknown))))
  "Classify an attribute key into semantic, layout, presentation,
transport, or unknown.")

(define pads/attr
  (lambda
    (k attrs)
    (let ((hit (assoc k attrs))) (if hit (cdr hit) #f)))
  "Value of symbol key k in a symbol-keyed attrs alist, or #f when
absent. MUST be #f, not (list): Nopales truthiness is #f/nil-falsy
but (list) is an EMPTY LIST VALUE, which is truthy (lisp/lib/eval.ml
truthy) — using (list) as the missing marker made every attr lookup
look present (class=\"\" padding:px bugs).")

(define pads/attr-ns
  (lambda
    (ns attrs)
    (let ((sub (pads/attr ns attrs)))
      (if (and sub (pair? sub)) sub (list))))
  "Extract a Tier 3 transport sub-alist (e.g. 'html or 'on) from attrs,
returning () when absent.")

(define pads/size-valid?
  (lambda
    (size)
    (cond
      ((not size) #t)
      ((equal? size (quote fit)) #t)
      ((and (pair? size) (null? (cdr size)) (equal? (car size) (quote fit))) #t)
      ((and
         (pair? size)
         (pair? (cdr size))
         (null? (cdr (cdr size)))
         (or (equal? (car size) (quote grow))
             (equal? (car size) (quote fixed)))
         (number? (car (cdr size)))
         (>= (car (cdr size)) 0))
       #t)
      (else #f)))
  "Validate Clay sizing algebra: fit | (fit) | (grow n) | (fixed n)
with non-negative n.")

(define pads/attr-string
  (lambda
    (v)
    (cond
      ((equal? v (quote fit)) "fit")
      ((and (pair? v) (pair? (cdr v)))
        (cond
          ((equal? (car v) (quote fixed))
            (string-append "fixed:" (as-str (car (cdr v)))))
          ((equal? (car v) (quote grow))
            (string-append "grow:" (as-str (car (cdr v)))))
          (else (as-str v))))
      ((and
          (pair? v)
          (null? (cdr v))
          (equal? (car v) (quote fit)))
        "fit")
      (else (as-str v))))
  "Normalize an attr value to its string form. Size values use the
scene size grammar (W4): (fixed n) -> fixed:N, (grow n) -> grow:N,
fit/(fit) -> fit. Everything else goes through as-str.")

(define pads/size-css
  (lambda
    (size)
    (cond
      ((and
          (pair? size)
          (pair? (cdr size))
          (equal? (car size) (quote fixed)))
        (string-append
          "flex:0 0 "
          (as-str (car (cdr size)))
          "px"))
      ((and
          (pair? size)
          (pair? (cdr size))
          (equal? (car size) (quote grow)))
        (string-append "flex:" (as-str (car (cdr size)))))
      (else "")))
  "Size value -> one flex style declaration WITHOUT a leading
semicolon (empty when fit or absent): (fixed n) -> flex:0 0 npx —
direction-independent main-axis basis; (grow n) -> flex:n. Box style
joins it with ';' separators; standalone text boxes use it bare, so
the legacy oracle's style=\"flex:0 0 240px\" matches byte-for-byte.")

(define pads/align-css
  (lambda
    (align)
    (let ((s (if align (as-str align) "")))
      (cond
        ((string-eq s "") "")
        ((string-eq s "start") "flex-start")
        ((string-eq s "end") "flex-end")
        ((string-eq s "center") "center")
        ((string-eq s "stretch") "stretch")
        ((string-eq s "baseline") "baseline")
        (else s))))
  "Map portable align value (start|center|end|stretch|baseline) to CSS
align-items.")

(define pads/box-style
  (lambda
    (kind attrs)
    (let
      ((is-flow (equal? kind (quote flow)))
       (wrap-attr (pads/attr (quote wrap) attrs))
       (gap (pads/attr (quote gap) attrs))
       (padding (pads/attr (quote padding) attrs))
       (align (pads/align-css (pads/attr (quote align) attrs)))
       (f (pads/size-css (pads/attr (quote size) attrs))))
      (string-append
        "display:flex;flex-direction:"
        (if (or (equal? kind (quote row)) is-flow) "row" "column")
        (if is-flow
          (if (equal? wrap-attr #f)
            (if (assoc (quote wrap) attrs) ";flex-wrap:nowrap" ";flex-wrap:wrap")
            ";flex-wrap:wrap")
          (if wrap-attr ";flex-wrap:wrap" ""))
        (if gap (string-append ";gap:" (as-str gap) "px") "")
        (if padding (string-append ";padding:" (as-str padding) "px") "")
        (if (string-eq align "") "" (string-append ";align-items:" align))
        (if (string-eq f "") "" (string-append ";" f)))))
  "Canonical flex style for a row/column/flow box, in byte-stable order:
display, flex-direction, flex-wrap (for flow or explicit wrap), gap,
padding, align-items, then flex from size. Each optional part is joined
with ';' only when present, preserving exact byte-identity for
row/column boxes without align/wrap.")

(define pads/transport-leak?
  (lambda
    (k)
    (let ((s (as-str k)))
      (or (string-starts-with? s "hx-")
          (string-starts-with? s "on-"))))
  "True when an attr key leaks web/event transport syntax (hx-*, on-*)
directly at the top level instead of inside (html . ...) / (on . ...).")

(define pads/check-attrs-quarantine
  (lambda
    (tag attrs)
    (if (null? attrs)
      (list)
      (let
        ((entry (car attrs))
         (rest (pads/check-attrs-quarantine tag (cdr attrs))))
        (if (not (pair? entry))
          (cons "malformed-attr-entry" rest)
          (let ((k (car entry)) (v (cdr entry)))
            (let
              ((errs
                 (append
                   (if (and (not (equal? tag (quote raw))) (pads/transport-leak? k))
                     (list (string-append "transport-leak:" (as-str k)))
                     (list))
                   (if (member k pads/pixel-geometry-keys)
                     (list (string-append "pixel-geometry:" (as-str k)))
                     (list))
                   (if (and (not (equal? tag (quote raw))) (member k pads/ephemeral-keys))
                     (list (string-append "ephemeral-in-tree:" (as-str k)))
                     (list))
                   (if (and (equal? k (quote size)) (not (pads/size-valid? v)))
                     (list (string-append "invalid-size:" (as-str v)))
                     (list))
                   (if (and (equal? k (quote anchor)) (not (pads/anchor-valid? v)))
                     (list (string-append "invalid-anchor:" (as-str v)))
                     (list)))))
              (append errs rest)))))))
  "Check one node's attrs alist against vocabulary quarantine, pixel
geometry, ephemeral state, size, and anchor rules.")

(define pads/quarantine-check
  (lambda
    (node)
    (cond
      ((or (string? node) (null? node) (not (pair? node))) (list))
      (else
        (let
          ((tag (car node))
           (attrs (pads/node-attrs node))
           (kids (pads/node-kids node)))
          (let
            ((tag-errs
               (append
                 (if (member tag pads/html-heading-fossils)
                   (list (string-append "html-heading-fossil:" (as-str tag)))
                   (list))
                 (if (and (equal? tag (quote raw)) (not (pads/attr (quote tag) attrs)))
                   (list "raw-missing-tag")
                   (list))
                 (if (and (equal? tag (quote text-run)) (not (pads/text-run-valid? node)))
                   (list "text-run-contains-box")
                   (list))))
             (attr-errs (pads/check-attrs-quarantine tag attrs))
             (kid-errs
               (list/foldl
                 (lambda (acc k) (append acc (pads/quarantine-check k)))
                 (list)
                 kids)))
            (append tag-errs (append attr-errs kid-errs)))))))
  "Validate a pad tree against all quarantine rules. Returns () when
clean, or a list of violation strings.")

;; ====================================================================
;; 2. Text runs (pads.borg#pads-contract/text-runs)
;; ====================================================================

(define pads/inline-tags
  (quote (link code emphasis badge text text-run))
  "Inline primitives permitted inside a text-run stream.")

(define pads/inline-tag?
  (lambda
    (tag)
    (or (member tag pads/inline-tags)
        (and (string? tag) (string-eq tag "span"))))
  "True when tag is an inline text-run member (link, code, emphasis,
badge, text, text-run, or string span).")

(define pads/text-run
  (lambda
    (attrs &rest kids)
    (pads/make (quote text-run) attrs kids))
  "Construct a text-run node: inline primitives live inside a stream so
paragraphs stay measurable and breakable by the renderer.")

(define pads/text-run?
  (lambda
    (node)
    (and (pair? node) (equal? (car node) (quote text-run))))
  "True when node is a text-run pad.")

(define pads/text-run-kid-valid?
  (lambda
    (kid)
    (cond
      ((string? kid) #t)
      ((null? kid) #t)
      ((not (pair? kid)) #t)
      (else
        (let
          ((tag (car kid))
           (attrs (pads/node-attrs kid))
           (kids (pads/node-kids kid)))
          (if (not (pads/inline-tag? tag))
            #f
            (if (and (equal? tag (quote text)) (pads/attr (quote size) attrs))
              #f
              (list/foldl
                (lambda (ok k) (and ok (pads/text-run-kid-valid? k)))
                #t
                kids)))))))
  "True when kid is a legal inline text-run member (no nested tier-2
box nodes row/column/flow/float and no sized block text boxes).")

(define pads/text-run-valid?
  (lambda
    (node)
    (if (not (pads/text-run? node))
      #f
      (list/foldl
        (lambda (ok k) (and ok (pads/text-run-kid-valid? k)))
        #t
        (pads/node-kids node))))
  "True when a text-run node holds only strings and inline primitives.")

(define pads/has-pixel-geometry?
  (lambda
    (node)
    (cond
      ((or (string? node) (null? node) (not (pair? node))) #f)
      (else
        (let
          ((attrs (pads/node-attrs node))
           (kids (pads/node-kids node)))
          (let
            ((here
               (list/foldl
                 (lambda
                   (found entry)
                   (or found
                       (and (pair? entry)
                            (member (car entry) pads/pixel-geometry-keys))))
                 #f
                 attrs)))
            (if here
              #t
              (list/foldl
                (lambda (found k) (or found (pads/has-pixel-geometry? k)))
                #f
                kids)))))))
  "True if any node in the pad tree carries forbidden pixel-geometry
attrs (Clay rule: renderer measures text; tree never holds pixels).")

(define pads/text-content
  (lambda
    (node)
    (cond
      ((string? node) node)
      ((null? node) "")
      ((not (pair? node)) "")
      (else (pads/text-content-kids (pads/node-kids node)))))
  "Concatenated text-run content of a pad subtree. Text kids only:
attr values are never content.")

(define pads/text-content-kids
  (lambda
    (kids)
    (cond
      ((null? kids) "")
      (else
        (string-append
          (pads/text-content (car kids))
          (pads/text-content-kids (cdr kids))))))
  "Text content folded over kids.")

(define pads/text-run-measure
  (lambda
    (node measure-fn)
    (measure-fn (pads/text-content node)))
  "Measure a text-run using a RENDERER-supplied measure-fn (e.g.
string-length for terminal cells, glyph advance for native Clay). The
pad tree carries zero pixel geometry.")

(define pads/wrap-words-loop
  (lambda
    (words max-w cur acc)
    (if (null? words)
      (if (string-eq cur "") (reverse acc) (reverse (cons cur acc)))
      (let ((w (car words)) (rest (cdr words)))
        (cond
          ((string-eq cur "")
            (pads/wrap-words-loop rest max-w w acc))
          ((<= (+ (string-length cur) (+ 1 (string-length w))) max-w)
            (pads/wrap-words-loop rest max-w (string-append cur " " w) acc))
          (else
            (pads/wrap-words-loop rest max-w w (cons cur acc)))))))
  "Greedy word wrapper over a list of words at max-w character cells.")

(define pads/text-run-wrap
  (lambda
    (node max-width)
    (let
      ((txt (string-trim (pads/text-content node)))
       (w (if (and (number? max-width) (> max-width 0)) max-width 80)))
      (if (string-eq txt "")
        (list "")
        (let ((words (list/filter (lambda (s) (not (string-eq s ""))) (string-split txt " "))))
          (pads/wrap-words-loop words w "" (list))))))
  "Break a text-run stream into lines of at most max-width character
cells, demonstrating renderer-owned measurement and stream breaking.")

;; ====================================================================
;; 3. Value & 3-layer constructors + structed handshake
;;    (pads.borg#pads-contract/value-and-constructors)
;; ====================================================================

(define pads/flatten-kids
  (lambda
    (kids)
    (cond
      ((null? kids) (list))
      ((null? (car kids)) (pads/flatten-kids (cdr kids)))
      ((and (pair? (car kids)) (pair? (car (car kids))))
        (append (pads/flatten-kids (car kids)) (pads/flatten-kids (cdr kids))))
      (else (cons (car kids) (pads/flatten-kids (cdr kids))))))
  "Splice one level: a kid whose car is a pair is a list of kids and
contributes its flattened elements; strings, pad nodes, and nil
(dropped) pass through the recursion.")

;; Layer 1: base positional constructor function
(define pads/make
  (lambda
    (tag attrs kids)
    (cons tag (cons attrs (pads/flatten-kids kids))))
  "Layer 1 base positional constructor: (pads/make tag attrs kids) ->
proper-list pad value (tag attrs kid...). Strings in kid position are
implicit text leaves; nested kid lists splice one level; () drops.")

;; Layer 2: variadic &rest kids wrapper (emits Layer 1)
(define pad
  (lambda
    (tag attrs &rest kids)
    (pads/make tag attrs kids))
  "Layer 2 variadic pad constructor: (pad tag attrs kid...). Emits
Layer 1 (pads/make). Proper-list kids satisfy structed day one.")

;; Layer 3 helpers + thin defmacro sugar (emits Layer 2)
(define pads/split-tag-classes
  (lambda
    (sym-or-str)
    (let
      ((raw (as-str sym-or-str))
       (was-str (string? sym-or-str)))
      (let ((parts (string-split raw ".")))
        (if (or (null? parts) (null? (cdr parts)))
          (list (if was-str raw (string->symbol raw)) #f)
          (let
            ((head (car parts))
             (cls (string-join (cdr parts) " ")))
            (list (if was-str head (string->symbol head)) cls))))))
  "Split hiccup-ish tag.c1.c2 into (base-tag class-string-or-#f) at
macro-expand time. Zero reader tricks.")

(define pads/merge-class
  (lambda
    (extra-cls attrs)
    (let ((existing (pads/attr (quote class) attrs)))
      (if (not existing)
        (cons (cons (quote class) extra-cls) attrs)
        (let ((merged (string-append extra-cls " " (as-str existing))))
          (list/map
            (lambda
              (entry)
              (if (and (pair? entry) (equal? (car entry) (quote class)))
                (cons (quote class) merged)
                entry))
            attrs)))))
  "Merge expand-time hiccup classes into an attrs alist, prepending
extra-cls before any explicit class attr.")

(defmacro pads/el (tag attrs &rest kids)
  (let ((split (pads/split-tag-classes tag)))
    (let ((base (car split)) (cls (car (cdr split))))
      (let
        ((tag-expr (if (string? base) base (list (quote quote) base)))
         (attrs-expr
           (if cls
             (list (quote pads/merge-class) cls attrs)
             attrs)))
        (append (list (quote pad) tag-expr attrs-expr) kids)))))

(define pads/node-tag
  (lambda
    (node)
    (if (pair? node) (car node) #f))
  "Tag of a pad node (car), or #f for non-pad values.")

(define pads/node-attrs
  (lambda
    (node)
    (if
      (and (pair? node) (pair? (cdr node)))
      (car (cdr node))
      (list)))
  "Attrs alist of a pad node (cadr). Non-pad input yields nil.")

(define pads/node-kids
  (lambda
    (node)
    (if
      (and (pair? node) (pair? (cdr node)))
      (cdr (cdr node))
      (list)))
  "Kids of a pad node: (tag attrs kid...) -> (kid...). Non-pad input
yields the empty list. Proper-list kids satisfy structed.")

(define pads/set-kids
  (lambda
    (node new-kids)
    (if (and (pair? node) (pair? (cdr node)))
      (pads/make (car node) (car (cdr node)) new-kids)
      node))
  "Structed handshake: return a NEW pad node with kids replaced by
new-kids, preserving tag, attrs, and stable node id.")

(define pads/node-id
  (lambda
    (node)
    (if (and (pair? node) (pair? (cdr node)))
      (let ((id (pads/attr (quote id) (pads/node-attrs node))))
        (if id (as-str id) #f))
      #f))
  "Stable node id from attrs (id . \"...\"), or #f when absent.")

(define pads/set-attr
  (lambda
    (attrs k v)
    (let ((replaced
            (list/foldl
              (lambda
                (acc entry)
                (if (and (pair? entry) (equal? (car entry) k))
                  (cons (cons k v) acc)
                  (cons entry acc)))
              (list)
              attrs)))
      (if (assoc k attrs)
        (reverse replaced)
        (cons (cons k v) attrs))))
  "Return a new attrs alist with (k . v) set or updated immutably.")

(define pads/with-id
  (lambda
    (node id)
    (if (and (pair? node) (pair? (cdr node)))
      (pads/make
        (car node)
        (pads/set-attr (pads/node-attrs node) (quote id) (as-str id))
        (pads/node-kids node))
      node))
  "Return a new pad node carrying stable (id . id) in attrs.")

(define pads/assign-ids-at
  (lambda
    (node path)
    (if (or (string? node) (null? node) (not (pair? node)))
      node
      (let
        ((existing (pads/node-id node))
         (my-id (if (pads/node-id node) (pads/node-id node) path)))
        (let
          ((new-attrs
             (if existing
               (pads/node-attrs node)
               (pads/set-attr (pads/node-attrs node) (quote id) my-id)))
           (new-kids (pads/assign-ids-kids (pads/node-kids node) my-id 0)))
          (pads/make (car node) new-attrs new-kids)))))
  "Stamp deterministic stable path ids on any pad node lacking an
explicit id, preserving existing ids.")

(define pads/assign-ids-kids
  (lambda
    (kids path i)
    (if (null? kids)
      (list)
      (cons
        (pads/assign-ids-at (car kids) (pads/scene-path path i))
        (pads/assign-ids-kids (cdr kids) path (+ i 1)))))
  "Recursively stamp deterministic path ids across a kid list.")

(define pads/assign-ids
  (lambda
    (node)
    (pads/assign-ids-at node "0"))
  "Ensure every pad node in tree carries a stable id attr (preserving
explicit ids and synthesizing path ids 0, 0/0, 0/1, ... otherwise).")

(define pads/find-by-id
  (lambda
    (tree id)
    (let ((target (as-str id)))
      (cond
        ((or (string? tree) (null? tree) (not (pair? tree))) #f)
        ((let ((nid (pads/node-id tree)))
           (and nid (string-eq nid target)))
         tree)
        (else (pads/find-by-id-kids (pads/node-kids tree) target)))))
  "Depth-first lookup of a pad node by stable id, or #f when absent.")

(define pads/find-by-id-kids
  (lambda
    (kids target)
    (if (null? kids)
      #f
      (let ((hit (pads/find-by-id (car kids) target)))
        (if hit hit (pads/find-by-id-kids (cdr kids) target)))))
  "Helper: search a kid list for stable id target.")

;; Structed adapter: structed/id reads (car n), so a structed pad node
;; has shape (id-str tag attrs kids...) — get-kids/set-kids operate on
;; proper-list kids directly and round-trip losslessly with pad trees.
(define pads/to-structed
  (lambda
    (node)
    (let ((stamped (pads/assign-ids node)))
      (pads/to-structed* stamped "0")))
  "Adapt a pad tree for libs/structed (car = stable id string, proper
list kids). String leaves wrap as (path-id \"#text\" () str).")

(define pads/to-structed*
  (lambda
    (node path)
    (cond
      ((string? node)
        (list path (quote #text) (list) node))
      ((and (pair? node) (pair? (cdr node)))
        (let ((nid (if (pads/node-id node) (pads/node-id node) path)))
          (cons nid
            (cons (car node)
              (cons (pads/node-attrs node)
                (pads/to-structed-kids (pads/node-kids node) nid 0))))))
      (else (list path (quote #text) (list) (as-str node)))))
  "Internal recursive structed wrapper.")

(define pads/to-structed-kids
  (lambda
    (kids path i)
    (if (null? kids)
      (list)
      (cons
        (pads/to-structed* (car kids) (pads/scene-path path i))
        (pads/to-structed-kids (cdr kids) path (+ i 1)))))
  "Map structed wrapper over kids with deterministic leaf paths.")

(define pads/structed-get-kids
  (lambda
    (snode)
    (if (and (pair? snode) (pair? (cdr snode)) (pair? (cdr (cdr snode))))
      (if (equal? (car (cdr snode)) (quote #text))
        (list)
        (cdr (cdr (cdr snode))))
      (list)))
  "get-kids callback for libs/structed over structed-adapted pad nodes.")

(define pads/structed-set-kids
  (lambda
    (snode new-kids)
    (if (and (pair? snode) (pair? (cdr snode)) (pair? (cdr (cdr snode))))
      (cons (car snode)
        (cons (car (cdr snode))
          (cons (car (cdr (cdr snode))) new-kids)))
      snode))
  "set-kids callback for libs/structed over structed-adapted pad nodes.")

(define pads/from-structed
  (lambda
    (snode)
    (if (and (pair? snode) (pair? (cdr snode)) (pair? (cdr (cdr snode))))
      (let ((tag (car (cdr snode))) (attrs (car (cdr (cdr snode)))))
        (if (equal? tag (quote #text))
          (car (cdr (cdr (cdr snode))))
          (pads/make tag attrs
            (list/map pads/from-structed (cdr (cdr (cdr snode)))))))
      snode))
  "Convert a structed-adapted pad tree back into a plain pad tree.")

;; ====================================================================
;; 4. Ops contract (pads.borg#pads-contract/ops-contract)
;; ====================================================================

(define pads/op-replace
  (lambda (id subtree) (list (quote replace) id subtree))
  "OP: replace the node with stable id `id` by `subtree`. Web lowers to
htmx outerHTML/morph; native scene lowers to node replacement.")

(define pads/op-insert-at
  (lambda
    (id idx node)
    (list (quote insert-at) id idx node))
  "OP: insert `node` at 0-based index idx in the kids of node `id`.")

(define pads/op-remove
  (lambda (id) (list (quote remove) id))
  "OP: remove node `id` from its parent.")

(define pads/op-move
  (lambda
    (id new-parent idx)
    (list (quote move) id new-parent idx))
  "OP: move node `id` to index idx under parent `new-parent`.")

(define pads/list-insert-at
  (lambda
    (xs idx v)
    (cond
      ((or (null? xs) (<= idx 0)) (cons v xs))
      (else (cons (car xs) (pads/list-insert-at (cdr xs) (- idx 1) v)))))
  "Insert v into proper list xs at 0-based idx (clamped to bounds).")

(define pads/replace-node
  (lambda
    (tree target-id subtree)
    (cond
      ((or (string? tree) (null? tree) (not (pair? tree))) tree)
      ((let ((nid (pads/node-id tree))) (and nid (string-eq nid target-id)))
        (if (and (pair? subtree) (pair? (cdr subtree)) (not (pads/node-id subtree)))
          (pads/with-id subtree target-id)
          subtree))
      (else
        (pads/set-kids
          tree
          (list/map
            (lambda (k) (pads/replace-node k target-id subtree))
            (pads/node-kids tree))))))
  "Immutably replace node with target-id by subtree; if subtree lacks
an explicit id, target-id survives replacement.")

(define pads/insert-at-node
  (lambda
    (tree parent-id idx new-node)
    (cond
      ((or (string? tree) (null? tree) (not (pair? tree))) tree)
      ((let ((nid (pads/node-id tree))) (and nid (string-eq nid parent-id)))
        (pads/set-kids
          tree
          (pads/list-insert-at (pads/node-kids tree) idx new-node)))
      (else
        (pads/set-kids
          tree
          (list/map
            (lambda (k) (pads/insert-at-node k parent-id idx new-node))
            (pads/node-kids tree))))))
  "Immutably insert new-node at idx under parent-id.")

(define pads/remove-node
  (lambda
    (tree target-id)
    (cond
      ((or (string? tree) (null? tree) (not (pair? tree))) tree)
      (else
        (let
          ((kept
             (list/filter
               (lambda
                 (k)
                 (not (and (pair? k)
                           (let ((nid (pads/node-id k)))
                             (and nid (string-eq nid target-id))))))
               (pads/node-kids tree))))
          (pads/set-kids
            tree
            (list/map (lambda (k) (pads/remove-node k target-id)) kept))))))
  "Immutably remove the child node with target-id from its parent.")

(define pads/subtree-contains-id?
  (lambda
    (subtree id)
    (if (pads/find-by-id subtree id) #t #f))
  "True when node with stable id lies inside subtree (including root).")

(define pads/apply-op
  (lambda
    (tree op)
    (if (or (null? op) (not (pair? op)))
      tree
      (let ((verb (car op)))
        (cond
          ((equal? verb (quote replace))
            (pads/replace-node tree (as-str (nth op 1)) (nth op 2)))
          ((equal? verb (quote insert-at))
            (pads/insert-at-node tree (as-str (nth op 1)) (nth op 2) (nth op 3)))
          ((equal? verb (quote remove))
            (pads/remove-node tree (as-str (nth op 1))))
          ((equal? verb (quote move))
            (let
              ((id (as-str (nth op 1)))
               (new-parent (as-str (nth op 2)))
               (idx (nth op 3)))
              (let ((moving (pads/find-by-id tree id)))
                (if (or (not moving)
                        (string-eq id new-parent)
                        (pads/subtree-contains-id? moving new-parent)
                        (not (pads/find-by-id tree new-parent)))
                  tree
                  (let ((pruned (pads/remove-node tree id)))
                    (pads/insert-at-node pruned new-parent idx moving))))))
          (else tree)))))
  "Apply one pad edit op (replace | insert-at | remove | move)
immutably, returning a new pad tree.")

(define pads/apply-ops
  (lambda
    (tree ops)
    (list/foldl pads/apply-op tree ops))
  "Apply a list of pad edit ops in order, returning a new pad tree.")

(define pads/kid-ids
  (lambda
    (kids)
    (list/filter
      (lambda (x) (not (not x)))
      (list/map pads/node-id kids)))
  "Extract stable ids of pad-node kids in order.")

(define pads/index-of-id
  (lambda
    (kids target-id i)
    (cond
      ((null? kids) -1)
      ((let ((nid (pads/node-id (car kids)))) (and nid (string-eq nid target-id))) i)
      (else (pads/index-of-id (cdr kids) target-id (+ i 1)))))
  "0-based index of kid with target-id in kids, or -1.")

(define pads/all-kids-id?
  (lambda
    (kids)
    (= (length (pads/kid-ids kids)) (length kids)))
  "True when every kid in kids is a pad node carrying a stable id.")

(define pads/diff-ops
  (lambda
    (old-tree new-tree)
    (cond
      ((equal? old-tree new-tree) (list))
      ((or (not (pair? old-tree)) (not (pair? new-tree)))
        (let ((oid (pads/node-id old-tree)))
          (if oid (list (pads/op-replace oid new-tree)) (list))))
      (else
        (let
          ((oid (pads/node-id old-tree))
           (nid (pads/node-id new-tree)))
          (if (or (not oid)
                  (not nid)
                  (not (string-eq oid nid))
                  (not (equal? (car old-tree) (car new-tree)))
                  (not (equal? (pads/node-attrs old-tree) (pads/node-attrs new-tree))))
            (list (pads/op-replace (if oid oid (if nid nid "0")) new-tree))
            (let
              ((okids (pads/node-kids old-tree))
               (nkids (pads/node-kids new-tree)))
              (if (and (pads/all-kids-id? okids) (pads/all-kids-id? nkids))
                (pads/diff-kids oid okids nkids)
                (list (pads/op-replace oid new-tree)))))))))
  "Compute a minimal op sequence (replace/insert-at/remove/move) that
transforms old-tree into new-tree. Operates on tree data, never string
diffs.")

(define pads/diff-kids
  (lambda
    (parent-id old-kids new-kids)
    (let
      ((old-ids (pads/kid-ids old-kids))
       (new-ids (pads/kid-ids new-kids)))
      (let
        ((removes
           (list/map
             (lambda (id) (pads/op-remove id))
             (list/filter (lambda (id) (not (member id new-ids))) old-ids)))
         (after-rm
           (list/filter
             (lambda (k) (member (pads/node-id k) new-ids))
             old-kids)))
        (let
          ((pos-ops (pads/diff-kids-align parent-id after-rm new-kids 0))
           (rec-ops
             (list/foldl
               (lambda
                 (acc nk)
                 (let ((ok (pads/find-by-id-kids after-rm (pads/node-id nk))))
                   (if ok (append acc (pads/diff-ops ok nk)) acc)))
               (list)
               new-kids)))
          (append removes (append pos-ops rec-ops))))))
  "Diff two id-stamped kid lists under parent-id into remove, move,
insert-at, and recursive replace ops.")

(define pads/diff-kids-align
  (lambda
    (parent-id cur-kids target-kids idx)
    (if (null? target-kids)
      (list)
      (let ((tk (car target-kids)) (tid (pads/node-id (car target-kids))))
        (let ((cur-pos (pads/index-of-id cur-kids tid 0)))
          (cond
            ((< cur-pos 0)
              (let ((next-cur (pads/list-insert-at cur-kids idx tk)))
                (cons
                  (pads/op-insert-at parent-id idx tk)
                  (pads/diff-kids-align parent-id next-cur (cdr target-kids) (+ idx 1)))))
            ((= cur-pos idx)
              (pads/diff-kids-align parent-id cur-kids (cdr target-kids) (+ idx 1)))
            (else
              (let
                ((moved-node (nth cur-kids cur-pos))
                 (without
                   (list/filter
                     (lambda (k) (not (string-eq (pads/node-id k) tid)))
                     cur-kids)))
                (let ((next-cur (pads/list-insert-at without idx moved-node)))
                  (cons
                    (pads/op-move tid parent-id idx)
                    (pads/diff-kids-align parent-id next-cur (cdr target-kids) (+ idx 1)))))))))))
  "Align cur-kids to target-kids order via insert-at and move ops.")

(define pads/diff-trees
  (lambda
    (old-tree new-tree)
    (pads/diff-ops old-tree new-tree))
  "Public tree-diff entrypoint: returns a clean op list (replace |
insert-at | remove | move) transforming old-tree into new-tree.")

;; Backend op lowerings
(define pads/op->html-swap
  (lambda
    (op)
    (let ((verb (car op)))
      (cond
        ((equal? verb (quote replace))
          (let ((id (as-str (nth op 1))) (sub (nth op 2)))
            (list
              (cons (quote op) "replace")
              (cons "target" (string-append "#" id))
              (cons "swap" "outerHTML")
              (cons "html" (pads/render-html sub)))))
        ((equal? verb (quote insert-at))
          (let ((id (as-str (nth op 1))) (idx (nth op 2)) (node (nth op 3)))
            (list
              (cons (quote op) "insert-at")
              (cons "target" (string-append "#" id))
              (cons "index" idx)
              (cons "swap" (if (= idx 0) "afterbegin" "beforeend"))
              (cons "html" (pads/render-html node)))))
        ((equal? verb (quote remove))
          (let ((id (as-str (nth op 1))))
            (list
              (cons (quote op) "remove")
              (cons "target" (string-append "#" id))
              (cons "swap" "delete")
              (cons "html" ""))))
        ((equal? verb (quote move))
          (let ((id (as-str (nth op 1))) (np (as-str (nth op 2))) (idx (nth op 3)))
            (list
              (cons (quote op) "move")
              (cons "source" (string-append "#" id))
              (cons "target" (string-append "#" np))
              (cons "index" idx)
              (cons "swap" "move"))))
        (else (list (cons (quote op) "noop"))))))
  "Web backend op lowering: convert one pad op into an htmx swap/morph
fragment alist compatible with soup/apply-parts!.")

(define pads/op->scene-json
  (lambda
    (op)
    (let ((verb (car op)))
      (cond
        ((equal? verb (quote replace))
          (let ((id (as-str (nth op 1))) (sub (nth op 2)))
            (string-append
              "{\"op\":\"replace\",\"id\":\""
              (json-escape id)
              "\",\"node\":"
              (pads/scene-node sub id)
              "}")))
        ((equal? verb (quote insert-at))
          (let ((id (as-str (nth op 1))) (idx (nth op 2)) (node (nth op 3)))
            (string-append
              "{\"op\":\"insert-at\",\"id\":\""
              (json-escape id)
              "\",\"index\":"
              (as-str idx)
              ",\"node\":"
              (pads/scene-node node (pads/scene-path id idx))
              "}")))
        ((equal? verb (quote remove))
          (string-append
            "{\"op\":\"remove\",\"id\":\""
            (json-escape (as-str (nth op 1)))
            "\"}"))
        ((equal? verb (quote move))
          (string-append
            "{\"op\":\"move\",\"id\":\""
            (json-escape (as-str (nth op 1)))
            "\",\"new_parent\":\""
            (json-escape (as-str (nth op 2)))
            "\",\"index\":"
            (as-str (nth op 3))
            "}"))
        (else "{\"op\":\"noop\"}"))))
  "Native scene backend op lowering: deterministic JSON op object for
wlr_scene/soil retained surfaces.")

(define pads/op->ansi-patch
  (lambda
    (tree op &optional width)
    (let
      ((next (pads/apply-op tree op))
       (w (if (and (number? width) (> width 0)) width 80)))
      (list
        (cons (quote op) (as-str (car op)))
        (cons (quote dirty-id) (as-str (nth op 1)))
        (cons (quote tree) next)
        (cons (quote frame) (pads/render-ansi next w)))))
  "Terminal/ANSI backend op lowering: apply op to tree and emit a
repaint patch carrying dirty-id, new tree, and repainted ANSI frame.")

;; ====================================================================
;; 5. Layers, modality & ephemeral state
;;    (pads.borg#pads-contract/layers-modality)
;; ====================================================================

(define pads/z-bands
  (quote (base float scrim))
  "The three z-bands: base (content), float (anchored/transient),
scrim (modal dimmer).")

(define pads/z-band-rank
  (lambda
    (band)
    (cond
      ((equal? band (quote scrim)) 2)
      ((equal? band (quote float)) 1)
      (else 0)))
  "Numeric stacking rank of a z-band: base=0, float=1, scrim=2.")

(define pads/anchor-valid?
  (lambda
    (anchor)
    (cond
      ((not anchor) #t)
      ((not (pair? anchor)) #f)
      ((equal? (car anchor) (quote event-point))
        (and (= (length anchor) 3)
             (number? (nth anchor 1))
             (number? (nth anchor 2))))
      ((equal? (car anchor) (quote element-id))
        (and (= (length anchor) 3)
             (not (string-eq (as-str (nth anchor 1)) ""))))
      ((equal? (car anchor) (quote viewport))
        (= (length anchor) 2))
      (else #f)))
  "Validate float anchor specs: (event-point x y) | (element-id id attach)
| (viewport pos).")

(define pads/anchor-server-placeable?
  (lambda
    (anchor)
    (and (pair? anchor)
         (or (equal? (car anchor) (quote event-point))
             (equal? (car anchor) (quote viewport)))))
  "True when server can place the float with zero client geometry
(event-point carries pointer x/y; viewport is relative). element-id
anchors are a web renderer job (CSS anchor positioning).")

(define pads/float
  (lambda
    (attrs &rest kids)
    (let
      ((with-layer
         (if (pads/attr (quote layer) attrs)
           attrs
           (cons (cons (quote layer) (quote float)) attrs))))
      (let
        ((with-cap
           (if (pads/attr (quote capture) with-layer)
             with-layer
             (cons (cons (quote capture) (quote passthrough)) with-layer))))
        (pads/make (quote float) with-cap kids))))
  "Fourth layout primitive: a floating overlay node with z-band layer
(default float), anchor spec, optional offset, and capture mode
(passthrough | capture).")

(define pads/modal
  (lambda
    (id attrs &rest kids)
    (let
      ((a1 (pads/set-attr attrs (quote id) (as-str id)))
       (a2 (pads/set-attr (pads/set-attr attrs (quote id) (as-str id)) (quote layer) (quote scrim))))
      (let
        ((a3 (pads/set-attr a2 (quote modal) #t)))
        (let
          ((a4 (pads/set-attr a3 (quote capture) (quote capture))))
          (pads/make (quote float) a4 kids)))))
  "Construct a modal float node in the scrim z-band with capture mode
and modal=#t (event-router scope, not a visual class).")

(define pads/node-layer
  (lambda
    (node)
    (if (or (string? node) (null? node) (not (pair? node)))
      (quote base)
      (let ((l (pads/attr (quote layer) (pads/node-attrs node))))
        (cond
          (l l)
          ((equal? (car node) (quote float))
            (if (pads/attr (quote modal) (pads/node-attrs node))
              (quote scrim)
              (quote float)))
          (else (quote base))))))
  "Effective z-band of a pad node: base, float, or scrim.")

(define pads/collect-band
  (lambda
    (tree band)
    (cond
      ((or (string? tree) (null? tree) (not (pair? tree))) (list))
      (else
        (let
          ((here (if (equal? (pads/node-layer tree) band) (list tree) (list)))
           (sub
             (list/foldl
               (lambda (acc k) (append acc (pads/collect-band k band)))
               (list)
               (pads/node-kids tree))))
          (append here sub)))))
  "Collect all pad nodes belonging to z-band band in tree order.")

(define pads/layers-partition
  (lambda
    (tree)
    (list
      (cons (quote base) (pads/collect-band tree (quote base)))
      (cons (quote float) (pads/collect-band tree (quote float)))
      (cons (quote scrim) (pads/collect-band tree (quote scrim)))))
  "Partition pad tree nodes into the three z-bands (base, float, scrim).")

(define pads/collect-modals
  (lambda
    (tree)
    (cond
      ((or (string? tree) (null? tree) (not (pair? tree))) (list))
      (else
        (let
          ((here (if (pads/attr (quote modal) (pads/node-attrs tree)) (list tree) (list)))
           (sub
             (list/foldl
               (lambda (acc k) (append acc (pads/collect-modals k)))
               (list)
               (pads/node-kids tree))))
          (append here sub)))))
  "Collect all active modal nodes in tree order.")

(define pads/active-modal
  (lambda
    (tree)
    (let ((ms (pads/collect-modals tree)))
      (if (null? ms)
        #f
        (list/foldl
          (lambda
            (best cur)
            (if (>= (pads/z-band-rank (pads/node-layer cur))
                    (pads/z-band-rank (pads/node-layer best)))
              cur
              best))
          (car ms)
          (cdr ms)))))
  "Return the topmost active modal pad node in tree, or #f if none.")

(define pads/active-modal-id
  (lambda
    (tree)
    (let ((m (pads/active-modal tree)))
      (if m (pads/node-id m) #f)))
  "Stable id of the active modal scope in tree, or #f if none.")

(define pads/route-event
  (lambda
    (tree event)
    (let
      ((target-id (let ((t (pads/attr (quote target) event))) (if t (as-str t) "")))
       (modal-node (pads/active-modal tree)))
      (if (not modal-node)
        (list (quote dispatch) target-id event)
        (if (pads/subtree-contains-id? modal-node target-id)
          (list (quote dispatch) target-id event)
          (if (pads/attr (quote dismiss-on-outside) (pads/node-attrs modal-node))
            (list (quote dismiss) (pads/node-id modal-node) event)
            (list (quote swallowed) (pads/node-id modal-node) event))))))
  "Modal event-router scope: when no modal is active, dispatches
normally. While modal X is active, events inside X's subtree dispatch;
events targeting outside X are swallowed (or dismiss X when
dismiss-on-outside=#t, per the rio eat-or-dismiss rule).")

;; Plan 9 shaped menus: (label . event) alists -> plumbing event out
(define pads/menu
  (lambda
    (id anchor entries)
    (pads/float
      (list
        (cons (quote id) (as-str id))
        (cons (quote anchor) anchor)
        (cons (quote capture) (quote capture))
        (cons (quote dismiss-on-outside) #t)
        (cons (quote class) "pad-menu"))
      (pads/make
        (quote list)
        (list (cons (quote class) "pad-menu-list"))
        (list/map
          (lambda
            (entry)
            (pad (quote item)
              (list (cons (quote on) (list (cons (quote click) (cdr entry)))))
              (as-str (car entry))))
          entries))))
  "Build a Plan 9 shaped float menu from (label . event) alists.")

(define pads/menu-choose
  (lambda
    (entries label)
    (let ((hit (assoc (as-str label) entries)))
      (if hit (cdr hit) #f)))
  "Choose an entry by label from (label . event) alists, returning its
plumbing event for ordinary dispatch (or #f when absent).")

;; Ephemeral UI state store: lives OUTSIDE the pad tree, keyed by stable id
(define pads/ephemeral-empty
  (lambda () (list))
  "Empty ephemeral workspace state (open/focus/scroll/caret/hover live
here, never inside the pad tree).")

(define pads/ephemeral-get
  (lambda
    (state node-id key)
    (let ((slot (assoc (as-str node-id) state)))
      (if (not slot)
        #f
        (pads/attr key (cdr slot)))))
  "Read ephemeral state key for stable node-id, or #f when absent.")

(define pads/ephemeral-set
  (lambda
    (state node-id key val)
    (let ((nid (as-str node-id)))
      (let ((slot (assoc nid state)))
        (if (not slot)
          (cons (cons nid (list (cons key val))) state)
          (list/map
            (lambda
              (entry)
              (if (string-eq (car entry) nid)
                (cons nid (pads/set-attr (cdr entry) key val))
                entry))
            state)))))
  "Immutably set ephemeral state key=val for stable node-id.")

(define pads/ephemeral-prune
  (lambda
    (state tree)
    (list/filter
      (lambda (entry) (pads/subtree-contains-id? tree (car entry)))
      state))
  "Prune ephemeral state entries whose node ids no longer exist in tree,
keeping focus/scroll/caret/open state for surviving stable ids.")

(define pads/tree-clean-of-ephemeral?
  (lambda
    (tree)
    (cond
      ((or (string? tree) (null? tree) (not (pair? tree))) #t)
      (else
        (let
          ((tag (car tree))
           (attrs (pads/node-attrs tree))
           (kids (pads/node-kids tree)))
          (let
            ((here-clean
               (if (equal? tag (quote raw))
                 #t
                 (list/foldl
                   (lambda
                     (ok entry)
                     (and ok (not (and (pair? entry) (member (car entry) pads/ephemeral-keys)))))
                   #t
                   attrs))))
            (and here-clean
                 (list/foldl
                   (lambda (ok k) (and ok (pads/tree-clean-of-ephemeral? k)))
                   #t
                   kids)))))))
  "True when no ephemeral UI state keys (open/focus/scroll/caret/hover)
have leaked into the pad tree.")

;; ====================================================================
;; 6. Renderer dialects: HTML, ANSI, Scene
;;    (pads.borg#pads-contract/renderer-dialects)
;; ====================================================================

;; --- 6a. HTML dialect (blessed path; byte-identical with libs/html) ---

(define pads/attrs-html
  (lambda
    (attrs)
    (list/foldl
      (lambda
        (acc a)
        (string-append
          acc
          (if (string-eq acc "") "" " ")
          (html/attr (car a) (cdr a))))
      ""
      attrs))
  "Attrs alist -> space-joined k=\"v\" attribute string with html/attr
semantics (values html-escaped, keys as-str). Order = alist order, so
renderers stay byte-identical.")

(define pads/transport-html-pairs
  (lambda
    (attrs)
    (let
      ((html-ns (pads/attr-ns (quote html) attrs))
       (on-ns (pads/attr-ns (quote on) attrs)))
      (append
        html-ns
        (list/map
          (lambda
            (e)
            (cons (string-append "data-pad-on-" (as-str (car e))) (as-str (cdr e))))
          on-ns))))
  "Extract Tier 3 web transport attrs: (html . (...)) verbatim plus
(on . (...)) lowered to data-pad-on-<event>.")

(define pads/common-html-pairs
  (lambda
    (attrs)
    (let
      ((id (pads/attr (quote id) attrs))
       (class (pads/attr (quote class) attrs))
       (trans (pads/transport-html-pairs attrs)))
      (append
        (if id (list (cons (quote id) id)) (list))
        (append
          (if class (list (cons (quote class) class)) (list))
          trans))))
  "Common HTML attr pairs (id, class, Tier 3 transport) in canonical
order; returns () when none are present.")

(define pads/box-attr-pairs
  (lambda
    (kind attrs)
    (let
      ((id (pads/attr (quote id) attrs))
       (class (pads/attr (quote class) attrs))
       (style (pads/box-style kind attrs))
       (trans (pads/transport-html-pairs attrs)))
      (append
        (if id (list (cons (quote id) id)) (list))
        (append
          (if class (list (cons (quote class) class)) (list))
          (append
            (if (not (string-eq style ""))
              (list (cons (quote style) style))
              (list))
            trans)))))
  "HTML attr pairs for a box in canonical order: id (when present),
class, style (only when non-empty), then Tier 3 transport attrs. When
id and transport are absent, emits class then style identically to v0.")

(define pads/text-attr-pairs
  (lambda
    (attrs)
    (let
      ((id (pads/attr (quote id) attrs))
       (class (pads/attr (quote class) attrs))
       (style (pads/size-css (pads/attr (quote size) attrs)))
       (trans (pads/transport-html-pairs attrs)))
      (append
        (if id (list (cons (quote id) id)) (list))
        (append
          (if class (list (cons (quote class) class)) (list))
          (append
            (if (not (string-eq style ""))
              (list (cons (quote style) style))
              (list))
            trans)))))
  "HTML attr pairs for a text box: id, class, size flex fragment only
(no display:flex — the parent row/column owns the flex context), plus
Tier 3 transport attrs.")

(define pads/raw-attrs
  (lambda
    (attrs)
    (cond
      ((null? attrs) (list))
      ((equal? (car (car attrs)) (quote tag))
        (pads/raw-attrs (cdr attrs)))
      (else (cons (car attrs) (pads/raw-attrs (cdr attrs))))))
  "Attrs for a raw passthrough element: drop the (tag . name) pair
itself, keep the rest in order.")

(define pads/render-box
  (lambda
    (kind attrs kids)
    (html/tag
      "div"
      (pads/attrs-html (pads/box-attr-pairs kind attrs))
      (pads/render-kids kids)))
  "row/column/flow -> div with canonical flex style and Tier 3
transport attrs.")

(define pads/render-text
  (lambda
    (attrs kids)
    (let
      ((pairs (pads/text-attr-pairs attrs)))
      (if
        (null? pairs)
        (pads/render-kids kids)
        (html/tag
          "div"
          (pads/attrs-html pairs)
          (pads/render-kids kids)))))
  "text -> escaped body. Bare when it carries no box attrs; with
id/size/class/transport attrs it becomes a div wrapper carrying them.")

(define pads/anchor-css
  (lambda
    (anchor offset)
    (let
      ((ox (if (and (pair? offset) (= (length offset) 2)) (nth offset 0) 0))
       (oy (if (and (pair? offset) (= (length offset) 2)) (nth offset 1) 0)))
      (cond
        ((not anchor) "")
        ((and (pair? anchor) (equal? (car anchor) (quote event-point)))
          (string-append
            "position:fixed;left:"
            (as-str (+ (nth anchor 1) ox))
            "px;top:"
            (as-str (+ (nth anchor 2) oy))
            "px"))
        ((and (pair? anchor) (equal? (car anchor) (quote viewport)))
          "position:fixed")
        ((and (pair? anchor) (equal? (car anchor) (quote element-id)))
          "position:absolute")
        (else ""))))
  "CSS positioning for a float anchor spec (event-point is
server-placeable; element-id delegates anchor positioning to CSS).")

(define pads/anchor-string
  (lambda
    (anchor)
    (cond
      ((not anchor) "")
      ((and (pair? anchor) (equal? (car anchor) (quote event-point)))
        (string-append "event-point:" (as-str (nth anchor 1)) "," (as-str (nth anchor 2))))
      ((and (pair? anchor) (equal? (car anchor) (quote element-id)))
        (string-append "element-id:" (as-str (nth anchor 1)) ":" (as-str (nth anchor 2))))
      ((and (pair? anchor) (equal? (car anchor) (quote viewport)))
        (string-append "viewport:" (as-str (nth anchor 1))))
      (else (as-str anchor))))
  "Canonical string representation of a float anchor spec.")

(define pads/render-float
  (lambda
    (attrs kids)
    (let
      ((layer (let ((l (pads/attr (quote layer) attrs))) (if l (as-str l) "float")))
       (anchor (pads/attr (quote anchor) attrs))
       (offset (pads/attr (quote offset) attrs))
       (capture (let ((c (pads/attr (quote capture) attrs))) (if c (as-str c) "passthrough")))
       (is-modal (pads/attr (quote modal) attrs)))
      (let
        ((z-idx (cond ((string-eq layer "scrim") "200") ((string-eq layer "float") "100") (else "0")))
         (pos-css (pads/anchor-css anchor offset)))
        (let
          ((style
             (string-append
               (if (string-eq pos-css "") "" (string-append pos-css ";"))
               "z-index:" z-idx)))
          (let
            ((pairs
               (append
                 (pads/common-html-pairs attrs)
                 (append
                   (list
                     (cons (quote data-pad-layer) layer)
                     (cons (quote data-pad-capture) capture))
                   (append
                     (if anchor (list (cons (quote data-pad-anchor) (pads/anchor-string anchor))) (list))
                     (append
                       (if is-modal
                         (list (cons (quote role) "dialog") (cons (quote aria-modal) "true"))
                         (list))
                       (list (cons (quote style) style))))))))
            (html/tag "div" (pads/attrs-html pairs) (pads/render-kids kids)))))))
  "Render a float/modal layer node to HTML with stacking context and
accessibility attributes.")

(define pads/render-list-kid
  (lambda
    (k)
    (if (and (pair? k) (or (equal? (car k) (quote item)) (equal? (car k) "li")))
      (pads/render-html k)
      (html/tag "li" "" (pads/render-html k))))
  "Render one kid of a (pad 'list ...), wrapping non-item kids in <li>.")

(define pads/render-html
  (lambda
    (node)
    (cond
      ((string? node) (html-escape node))
      ((null? node) "")
      ((not (pair? node)) (html-escape (as-str node)))
      (else
        (let
          ((tag (car node))
           (attrs (pads/node-attrs node))
           (kids (pads/node-kids node)))
          (cond
            ((equal? tag (quote row))
              (pads/render-box (quote row) attrs kids))
            ((equal? tag (quote column))
              (pads/render-box (quote column) attrs kids))
            ((equal? tag (quote flow))
              (pads/render-box (quote flow) attrs kids))
            ((equal? tag (quote float))
              (pads/render-float attrs kids))
            ((equal? tag (quote heading))
              (let
                ((level (pads/attr (quote level) attrs))
                 (pairs (pads/common-html-pairs attrs)))
                (html/tag
                  (string-append "h" (if level (as-str level) "2"))
                  (pads/attrs-html pairs)
                  (pads/render-kids kids))))
            ((equal? tag (quote para))
              (html/tag
                "p"
                (pads/attrs-html (pads/common-html-pairs attrs))
                (pads/render-kids kids)))
            ((equal? tag (quote text))
              (pads/render-text attrs kids))
            ((equal? tag (quote text-run))
              (let ((pairs (pads/common-html-pairs attrs)))
                (if (null? pairs)
                  (pads/render-kids kids)
                  (html/tag "span" (pads/attrs-html pairs) (pads/render-kids kids)))))
            ((equal? tag (quote link))
              (let
                ((href (pads/attr (quote href) attrs))
                 (title (pads/attr (quote title) attrs))
                 (common (pads/common-html-pairs attrs)))
                (let
                  ((pairs
                     (append
                       common
                       (append
                         (if href (list (cons (quote href) href)) (list))
                         (if title (list (cons (quote title) title)) (list))))))
                  (html/tag "a" (pads/attrs-html pairs) (pads/render-kids kids)))))
            ((equal? tag (quote list))
              (let ((ordered (pads/attr (quote ordered) attrs)))
                (html/tag
                  (if ordered "ol" "ul")
                  (pads/attrs-html (pads/common-html-pairs attrs))
                  (html/join (list/map pads/render-list-kid kids)))))
            ((equal? tag (quote item))
              (html/tag
                "li"
                (pads/attrs-html (pads/common-html-pairs attrs))
                (pads/render-kids kids)))
            ((equal? tag (quote code))
              (let
                ((is-block (pads/attr (quote block) attrs))
                 (lang (pads/attr (quote lang) attrs))
                 (common (pads/common-html-pairs attrs)))
                (let
                  ((code-attrs
                     (if (and lang (not (pads/attr (quote class) attrs)))
                       (cons (cons (quote class) (string-append "language-" (as-str lang))) common)
                       common)))
                  (let ((inner (html/tag "code" (pads/attrs-html code-attrs) (pads/render-kids kids))))
                    (if is-block (html/tag "pre" "" inner) inner)))))
            ((equal? tag (quote table))
              (html/tag "table" (pads/attrs-html (pads/common-html-pairs attrs)) (pads/render-kids kids)))
            ((equal? tag (quote table-row))
              (html/tag "tr" (pads/attrs-html (pads/common-html-pairs attrs)) (pads/render-kids kids)))
            ((equal? tag (quote table-head))
              (html/tag "th" (pads/attrs-html (pads/common-html-pairs attrs)) (pads/render-kids kids)))
            ((equal? tag (quote table-cell))
              (html/tag "td" (pads/attrs-html (pads/common-html-pairs attrs)) (pads/render-kids kids)))
            ((equal? tag (quote image))
              (let
                ((src (pads/attr (quote src) attrs))
                 (alt (pads/attr (quote alt) attrs))
                 (w (pads/attr (quote width) attrs))
                 (h (pads/attr (quote height) attrs))
                 (common (pads/common-html-pairs attrs)))
                (let
                  ((pairs
                     (append
                       (if src (list (cons (quote src) src)) (list))
                       (append
                         (if alt (list (cons (quote alt) alt)) (list))
                         (append
                           common
                           (append
                             (if w (list (cons (quote width) w)) (list))
                             (if h (list (cons (quote height) h)) (list))))))))
                  (html/void "img" (pads/attrs-html pairs)))))
            ((equal? tag (quote emphasis))
              (let ((strong (or (pads/attr (quote strong) attrs)
                                (let ((lv (pads/attr (quote level) attrs)))
                                  (and lv (string-eq (as-str lv) "strong"))))))
                (html/tag
                  (if strong "strong" "em")
                  (pads/attrs-html (pads/common-html-pairs attrs))
                  (pads/render-kids kids))))
            ((equal? tag (quote badge))
              (let
                ((tone (pads/attr (quote tone) attrs))
                 (cls (pads/attr (quote class) attrs)))
                (let
                  ((full-cls
                     (cond
                       ((and cls tone) (string-append (as-str cls) " badge-" (as-str tone)))
                       (cls (as-str cls))
                       (tone (string-append "badge badge-" (as-str tone)))
                       (else "badge"))))
                  (html/tag
                    "span"
                    (pads/attrs-html
                      (pads/set-attr (pads/common-html-pairs attrs) (quote class) full-cls))
                    (pads/render-kids kids)))))
            ((equal? tag (quote fragment))
              (html/join (list/map as-str kids)))
            ((equal? tag (quote raw))
              (html/tag
                (as-str (pads/attr (quote tag) attrs))
                (pads/attrs-html (pads/raw-attrs attrs))
                (pads/render-kids kids)))
            ((string? tag)
              (html/tag
                tag
                (pads/attrs-html attrs)
                (pads/render-kids kids)))
            (else
              (html/tag
                (as-str tag)
                (pads/attrs-html attrs)
                (pads/render-kids kids))))))))
  "Render a pad tree to an HTML fragment string, byte-identical with
the libs/html string pipeline (the adoption gate: html/tag + html-escape
semantics, pads/renderer-dialects). Supports all Tier 1 semantics, Tier
2 layout boxes (row/column/flow/float), Tier 3 transport attrs, raw
passthrough, fragment interop, and string tags.")

(define pads/render-kids
  (lambda
    (kids)
    (cond
      ((null? kids) "")
      (else
        (string-append
          (pads/render-html (car kids))
          (pads/render-kids (cdr kids))))))
  "Render each kid and concatenate (html/join semantics).")

;; Fragment-level interop between legacy HTML strings and pad trees
(define pads/fragment
  (lambda
    (html-str)
    (pads/make (quote fragment) (list) (list (as-str html-str))))
  "Wrap a pre-rendered HTML string fragment for side-by-side migration
interop inside a pad tree without double-escaping.")

(define pads/as-fragment
  (lambda
    (x)
    (cond
      ((string? x) x)
      ((null? x) "")
      ((pair? x) (pads/render-html x))
      (else (as-str x))))
  "Fragment assembly coercion: legacy HTML strings pass through as-is;
pad tree values lower via pads/render-html.")

(define pads/join-fragments
  (lambda
    (parts)
    (html/join (list/map pads/as-fragment parts)))
  "Compose legacy HTML string fragments and pad tree fragments side by
side (pads/renderer-dialects INTEROP AT FRAGMENTS).")

;; Canonical layout/card pad tree (adoption gate proof)
(define pads/layout-card-pad
  (lambda
    (title body)
    (pad "div" (list (cons (quote class) "layout-card"))
      (pad (quote heading)
        (list (cons (quote level) 3) (cons (quote class) "layout-card-title"))
        title)
      (pad "div" (list (cons (quote class) "layout-card-body"))
        (if (pair? body) body (pads/fragment (as-str body))))))
  "Pad tree lowering of layout/card: byte-identical with libs/layout
layout/card when rendered via pads/render-html.")

;; --- 6b. ANSI terminal dialect (pads/render-ansi) ---
;; Quarantine proof: ignores Tier 3 (html . ...) / hx-* and class attrs!

(define pads/repeat-str
  (lambda
    (s n)
    (if (<= n 0)
      ""
      (string-append s (pads/repeat-str s (- n 1)))))
  "Repeat string s n times.")

(define pads/pad-right
  (lambda
    (s w)
    (let ((len (string-length s)))
      (cond
        ((>= len w) (substring s 0 w))
        (else (string-append s (pads/repeat-str " " (- w len)))))))
  "Pad or clip plain string s to exact cell width w.")

(define pads/ansi-wrap-style
  (lambda
    (attrs s)
    (let
      ((sel (pads/attr (quote sel) attrs))
       (dim (pads/attr (quote dim) attrs)))
      (cond
        (sel (string-append "\027[1;36m" s "\027[0m"))
        (dim (string-append "\027[2m" s "\027[0m"))
        (else s))))
  "Apply ANSI display-hint styling for sel (accent) and dim (muted).
Never reads class or html/hx-* transport attrs.")

(define pads/ansi-inline
  (lambda
    (node)
    (cond
      ((string? node) node)
      ((null? node) "")
      ((not (pair? node)) (as-str node))
      (else
        (let
          ((tag (car node))
           (attrs (pads/node-attrs node))
           (kids (pads/node-kids node)))
          (let ((inner (html/join (list/map pads/ansi-inline kids))))
            (cond
              ((equal? tag (quote link))
                (let ((href (pads/attr (quote href) attrs)))
                  (if href
                    (string-append "\027[4m" inner "\027[0m (" (as-str href) ")")
                    (string-append "\027[4m" inner "\027[0m"))))
              ((equal? tag (quote code))
                (string-append "`" inner "`"))
              ((equal? tag (quote emphasis))
                (if (pads/attr (quote strong) attrs)
                  (string-append "\027[1m" inner "\027[0m")
                  (string-append "\027[3m" inner "\027[0m")))
              ((equal? tag (quote badge))
                (string-append "[" inner "]"))
              ((equal? tag (quote text-run)) inner)
              (else (pads/ansi-wrap-style attrs inner))))))))
  "Render an inline text-run subtree to an ANSI-styled string, ignoring
all web transport (html/hx-*) and CSS class attrs.")

(define pads/ansi-col-widths
  (lambda
    (kids total-w gap)
    (let ((n (length kids)))
      (if (= n 0)
        (list)
        (let ((avail (max 1 (- total-w (* gap (max 0 (- n 1)))))))
          (let
            ((specs
               (list/map
                 (lambda
                   (k)
                   (let ((sz (if (pair? k) (pads/attr (quote size) (pads/node-attrs k)) #f)))
                     (cond
                       ((and (pair? sz) (equal? (car sz) (quote fixed)))
                         (list (quote fixed) (max 1 (min avail (car (cdr sz))))))
                       ((and (pair? sz) (equal? (car sz) (quote grow)))
                         (list (quote grow) (max 1 (car (cdr sz)))))
                       (else
                         (list (quote fit) (max 1 (min avail (string-length (pads/text-content k)))))))))
                 kids)))
            (let
              ((used
                 (list/foldl
                   (lambda
                     (acc sp)
                     (if (equal? (car sp) (quote grow)) acc (+ acc (car (cdr sp)))))
                   0
                   specs))
               (grow-sum
                 (list/foldl
                   (lambda
                     (acc sp)
                     (if (equal? (car sp) (quote grow)) (+ acc (car (cdr sp))) acc))
                   0
                   specs)))
              (let ((rem (max 0 (- avail used))))
                (list/map
                  (lambda
                    (sp)
                    (if (equal? (car sp) (quote grow))
                      (max 1 (quotient (* rem (car (cdr sp))) (max 1 grow-sum)))
                      (car (cdr sp))))
                  specs))))))))
  "Distribute character-cell column widths for a row using Clay's
sizing algebra (fixed/fit/grow) and gap.")

(define pads/ansi-zip-lines
  (lambda
    (col-lines-list col-widths gap-str)
    (let
      ((max-h
         (list/foldl
           (lambda (m ls) (max m (length ls)))
           0
           col-lines-list)))
      (list/map
        (lambda
          (row-idx)
          (pads/ansi-join-row-cells col-lines-list col-widths row-idx gap-str))
        (list/range max-h))))
  "Combine column line lists side-by-side into horizontal terminal rows.")

(define pads/ansi-join-row-cells
  (lambda
    (cols widths row-idx gap-str)
    (cond
      ((null? cols) "")
      (else
        (let
          ((lines (car cols))
           (w (car widths)))
          (let
            ((cell (if (< row-idx (length lines)) (nth lines row-idx) ""))
             (rest (pads/ansi-join-row-cells (cdr cols) (cdr widths) row-idx gap-str)))
            (let
              ((padded
                 (if (string-contains? cell "\027[")
                   cell
                   (pads/pad-right cell w))))
              (if (null? (cdr cols))
                padded
                (string-append padded gap-str rest))))))))
  "Join one horizontal line across column cells separated by gap-str.")

(define pads/ansi-render-row-cols
  (lambda
    (kids widths)
    (cond
      ((or (null? kids) (null? widths)) (list))
      (else
        (cons
          (pads/ansi-lines (car kids) (car widths))
          (pads/ansi-render-row-cols (cdr kids) (cdr widths))))))
  "Render each row kid into its allocated character-column width.")

(define pads/ansi-flow-lines
  (lambda
    (items max-w cur acc)
    (if (null? items)
      (if (string-eq cur "") (reverse acc) (reverse (cons cur acc)))
      (let ((item (car items)) (rest (cdr items)))
        (cond
          ((string-eq cur "")
            (pads/ansi-flow-lines rest max-w item acc))
          ((<= (+ (string-length cur) (+ 1 (string-length item))) max-w)
            (pads/ansi-flow-lines rest max-w (string-append cur " " item) acc))
          (else
            (pads/ansi-flow-lines rest max-w item (cons cur acc)))))))
  "Wrap flow items across lines within max-w character cells.")

(define pads/ansi-lines
  (lambda
    (node width)
    (let ((w (max 4 width)))
      (cond
        ((string? node) (pads/text-run-wrap node w))
        ((null? node) (list))
        ((not (pair? node)) (list (as-str node)))
        (else
          (let
            ((tag (car node))
             (attrs (pads/node-attrs node))
             (kids (pads/node-kids node)))
            (cond
              ((equal? tag (quote row))
                (let
                  ((gap-n (let ((g (pads/attr (quote gap) attrs)))
                            (if g (min 4 (max 1 (quotient (parse-int (as-str g)) 4))) 1))))
                  (let
                    ((col-ws (pads/ansi-col-widths kids w gap-n))
                     (gap-str (pads/repeat-str " " gap-n)))
                    (let ((cols (pads/ansi-render-row-cols kids col-ws)))
                      (pads/ansi-zip-lines cols col-ws gap-str)))))
              ((equal? tag (quote column))
                (list/foldl
                  (lambda (acc k) (append acc (pads/ansi-lines k w)))
                  (list)
                  kids))
              ((equal? tag (quote flow))
                (let ((items (list/map (lambda (k) (string-trim (pads/ansi-inline k))) kids)))
                  (pads/ansi-flow-lines items w "" (list))))
              ((equal? tag (quote float))
                (let
                  ((inner (list/foldl (lambda (acc k) (append acc (pads/ansi-lines k (max 4 (- w 4))))) (list) kids))
                   (label (if (pads/attr (quote modal) attrs) "MODAL" "FLOAT")))
                  (append
                    (list (string-append "+-- " label " --+"))
                    (append
                      (list/map (lambda (l) (string-append "| " l)) inner)
                      (list "+-----------+")))))
              ((equal? tag (quote heading))
                (let
                  ((lvl (let ((l (pads/attr (quote level) attrs)))
                          (if l (max 1 (min 6 (parse-int (as-str l)))) 2)))
                   (txt (pads/text-content node)))
                  (list
                    (pads/ansi-wrap-style
                      attrs
                      (string-append "\027[1m" (pads/repeat-str "#" lvl) " " txt "\027[0m")))))
              ((equal? tag (quote para))
                (list/map
                  (lambda (line) (pads/ansi-wrap-style attrs line))
                  (pads/text-run-wrap node w)))
              ((equal? tag (quote text-run))
                (let ((plain (pads/text-content node)))
                  (if (> (string-length plain) w)
                    (pads/text-run-wrap node w)
                    (list (pads/ansi-inline node)))))
              ((equal? tag (quote text))
                (list (pads/ansi-wrap-style attrs (pads/text-content node))))
              ((equal? tag (quote link))
                (list (pads/ansi-inline node)))
              ((equal? tag (quote code))
                (if (pads/attr (quote block) attrs)
                  (list (string-append "    " (pads/text-content node)))
                  (list (pads/ansi-inline node))))
              ((equal? tag (quote emphasis))
                (list (pads/ansi-inline node)))
              ((equal? tag (quote badge))
                (list (pads/ansi-inline node)))
              ((equal? tag (quote list))
                (let ((ordered (pads/attr (quote ordered) attrs)))
                  (pads/ansi-list-lines kids ordered 1)))
              ((equal? tag (quote item))
                (list (string-append "- " (pads/ansi-inline (pads/make (quote text-run) (list) kids)))))
              ((equal? tag (quote table))
                (list/foldl
                  (lambda (acc row) (append acc (pads/ansi-lines row w)))
                  (list)
                  kids))
              ((equal? tag (quote table-row))
                (list (string-join (list/map pads/text-content kids) " | ")))
              ((equal? tag (quote image))
                (let ((alt (pads/attr (quote alt) attrs)))
                  (list (string-append "[img: " (if alt (as-str alt) "") "]"))))
              (else
                (list (pads/ansi-wrap-style attrs (pads/text-content node))))))))))
  "Render a pad node to a list of ANSI terminal lines at cell width w.")

(define pads/ansi-list-lines
  (lambda
    (kids ordered idx)
    (if (null? kids)
      (list)
      (let
        ((prefix (if ordered (string-append (as-str idx) ". ") "- "))
         (txt (pads/text-content (car kids))))
        (cons
          (string-append prefix txt)
          (pads/ansi-list-lines (cdr kids) ordered (+ idx 1))))))
  "Render list items with bullet or numbered prefixes for ANSI output.")

(define pads/render-ansi
  (lambda
    (node &optional width)
    (let ((w (if (and (number? width) (> width 0)) width 80)))
      (string-join (pads/ansi-lines node w) "\n")))
  "ANSI terminal renderer dialect (pads/renderer-dialects): rows lower
to character columns using Clay's sizing algebra, text-runs wrap at
cell width, display hints sel/dim style output, and Tier 3 web attrs
(html/hx-*) + CSS classes are completely ignored (quarantine proof).")

;; --- 6c. Scene dialect v0 (normative for native/soil-hello + filmstrip) ---

(define pads/render-scene
  (lambda
    (node)
    (string-append
      "{\"version\":0,\"root\":"
      (pads/scene-node node "0")
      "}"))
  "SCENE DIALECT v0 (normative; W4 — consumers: native/soil-hello).
Emits one JSON object string: {\"version\":0,\"root\":<node>} where a
node is {\"kind\":...,\"id\":...,\"text\":...? ,\"attrs\":{...},
\"kids\":[...]} — text fields only on text leaves. Kinds v0: row |
column | text (heading lowers to text with a level attr; link lowers to
text with href; flow lowers to row with wrap=true). Attrs are
string-valued; the size grammar is fit | grow:N | fixed:N. Ids use
explicit stable node id when set, else deterministic path ids \"0\",
\"0/0\", \"0/1\", ... No Nopales eval happens on any consumer frame
path (soil contract): this is a pure data render.")

(define pads/scene-attr
  (lambda
    (a)
    (string-append
      "\""
      (json-escape (as-str (car a)))
      "\":\""
      (json-escape (pads/attr-string (cdr a)))
      "\""))
  "One attr pair -> \"key\":\"value\" (values via pads/attr-string,
so sizes normalize to the size grammar).")

(define pads/scene-attrs
  (lambda
    (attrs)
    (cond
      ((null? attrs) "{}")
      (else
        (string-append "{" (pads/scene-attrs-body attrs) "}"))))
  "Attrs alist -> JSON object string in definition order; empty attrs
-> {}. Object syntax is built by hand: json-emit lowers alists to
arrays, and dict-set would coerce numeric-looking strings to JSON
numbers, but the dialect wants string values.")

(define pads/scene-attrs-body
  (lambda
    (attrs)
    (cond
      ((null? attrs) "")
      ((null? (cdr attrs)) (pads/scene-attr (car attrs)))
      (else
        (string-append
          (pads/scene-attr (car attrs))
          ","
          (pads/scene-attrs-body (cdr attrs))))))
  "Comma-joined attr members (no braces).")

(define pads/scene-box
  (lambda
    (kind attrs kids path)
    (string-append
      "{\"kind\":\""
      kind
      "\",\"id\":\""
      (json-escape path)
      "\",\"attrs\":"
      (pads/scene-attrs attrs)
      ",\"kids\":"
      (pads/scene-kids kids path)
      "}"))
  "A row/column/float scene object: kind, id, attrs, kids.")

(define pads/scene-kids
  (lambda
    (kids path)
    (string-append
      "["
      (pads/scene-kids-body kids path 0)
      "]"))
  "Kids as a JSON array with path ids parent/0, parent/1, ...")

(define pads/scene-kids-body
  (lambda
    (kids path i)
    (cond
      ((null? kids) "")
      ((null? (cdr kids))
        (pads/scene-node (car kids) (pads/scene-path path i)))
      (else
        (string-append
          (pads/scene-node (car kids) (pads/scene-path path i))
          ","
          (pads/scene-kids-body (cdr kids) path (+ i 1))))))
  "Comma-joined kid objects at incrementing path indices.")

(define pads/scene-node
  (lambda
    (node path)
    (cond
      ((string? node)
        (string-append
          "{\"kind\":\"text\",\"id\":\""
          (json-escape path)
          "\",\"text\":\""
          (json-escape node)
          "\",\"attrs\":{},\"kids\":[]}"))
      ((or (null? node) (not (pair? node)))
        (string-append
          "{\"kind\":\"text\",\"id\":\""
          (json-escape path)
          "\",\"text\":\"\",\"attrs\":{},\"kids\":[]}"))
      (else
        (let
          ((tag (car node))
           (attrs (pads/node-attrs node))
           (kids (pads/node-kids node)))
          (let ((nid (let ((eid (pads/node-id node))) (if eid eid path))))
            (cond
              ((equal? tag (quote row))
                (pads/scene-box "row" attrs kids nid))
              ((equal? tag (quote column))
                (pads/scene-box "column" attrs kids nid))
              ((equal? tag (quote flow))
                (let
                  ((flow-attrs
                     (if (pads/attr (quote wrap) attrs)
                       attrs
                       (append attrs (list (cons (quote wrap) "true"))))))
                  (pads/scene-box "row" flow-attrs kids nid)))
              ((equal? tag (quote float))
                (pads/scene-box "float" attrs kids nid))
              (else
                (string-append
                  "{\"kind\":\"text\",\"id\":\""
                  (json-escape nid)
                  "\",\"text\":\""
                  (json-escape (pads/text-content node))
                  "\",\"attrs\":"
                  (pads/scene-attrs attrs)
                  ",\"kids\":[]}"))))))))
  "One scene node object at stable id (explicit id attr or path id).
Boxes (row/column/flow/float) carry attrs and kids; non-box nodes lower
to text leaves carrying text content plus attrs (level, href, sizes,
sel/dim hints survive as strings).")

(define pads/scene-path
  (lambda (path i) (string-append path "/" (as-str i)))
  "Stable path id for kid i under path: parent/0/2/1 style.")

;; ====================================================================
;; 7. Drift-proofing (pads.borg#pads-contract/drift-proofing)
;; ====================================================================

(define pads/strip-html-sentinel
  (lambda
    (s)
    (let ((str-s (as-str s)))
      (if (string-starts-with? str-s "__html__:")
        (substring str-s 9 (- (string-length str-s) 9))
        str-s)))
  "Strip the render-html __html__: raw sentinel prefix when comparing
against pads/render-html output.")

(define pads/verify
  (lambda
    (route legacy-html pad-tree)
    (let
      ((legacy-body (pads/strip-html-sentinel legacy-html))
       (pad-html (pads/render-html pad-tree)))
      (let
        ((byte-eq (string-eq legacy-body pad-html))
         (diff (soup/diff (soup/parse legacy-body) (soup/parse pad-html))))
        (list
          (cons (quote route) (as-str route))
          (cons (quote status) (if byte-eq "green" "red"))
          (cons (quote byte-identical) byte-eq)
          (cons (quote diff) (if byte-eq "no changes" diff))
          (cons (quote legacy-bytes) (string-length legacy-body))
          (cons (quote pads-bytes) (string-length pad-html))))))
  "Compare a route's legacy HTML pipeline output against its pad tree
lowering. Computes exact byte-identity AND soup/diff; status is green
only when byte-identical (byte-identity is the port gate).")

(define pads/eval-or-val
  (lambda
    (x)
    (if (string-eq (type-of x) "lambda") (x) x))
  "Invoke zero-arg thunk or return value directly.")

(define pads/verify-all
  (lambda
    (bindings)
    (let
      ((reports
         (list/map
           (lambda
             (b)
             (pads/verify
               (nth b 0)
               (pads/eval-or-val (nth b 1))
               (pads/eval-or-val (nth b 2))))
           bindings)))
      (let
        ((greens
           (length
             (list/filter
               (lambda (r) (string-eq (pads/attr (quote status) r) "green"))
               reports)))
         (reds
           (length
             (list/filter
               (lambda (r) (string-eq (pads/attr (quote status) r) "red"))
               reports))))
        (list
          (cons (quote ok) (= reds 0))
          (cons (quote green) greens)
          (cons (quote red) reds)
          (cons (quote total) (length reports))
          (cons (quote routes) reports)))))
  "Walk route binding triples ((route legacy-fn-or-html pad-fn-or-tree)
...) and return an aggregate red/green drift report.")

(define pads/port-gate?
  (lambda
    (report)
    (let ((ok (pads/attr (quote ok) report)))
      (if (assoc (quote ok) report)
        (if ok #t #f)
        (let ((st (pads/attr (quote status) report)))
          (and st (string-eq (as-str st) "green"))))))
  "Port gate predicate: #t iff a pads/verify route report is green (or a
pads/verify-all summary has 0 reds). A route may not be called ported
while its twin is red.")

(define pads/render-twin-pane
  (lambda
    (route legacy-html pad-tree)
    (let
      ((report (pads/verify route legacy-html pad-tree))
       (legacy-body (pads/strip-html-sentinel legacy-html)))
      (let
        ((status (pads/attr (quote status) report))
         (diff (pads/attr (quote diff) report)))
        (pad (quote column)
          (list (cons (quote class) "pads-twin-pane") (cons (quote gap) "8"))
          (pad (quote row)
            (list (cons (quote class) "pads-twin-header") (cons (quote gap) "8"))
            (pad (quote heading) (list (cons (quote level) 3)) (as-str route))
            (pad (quote badge) (list (cons (quote tone) status)) status)
            (pad (quote code) (list) diff))
          (pad (quote row)
            (list (cons (quote class) "pads-twin-bodies") (cons (quote gap) "12"))
            (pad (quote column) (list (cons (quote class) "pads-twin-legacy") (cons (quote size) (list (quote grow) 1)))
              (pads/fragment legacy-body))
            (pad (quote column) (list (cons (quote class) "pads-twin-pads") (cons (quote size) (list (quote grow) 1)))
              pad-tree))))))
  "Drift-as-rendering twin-pane view: renders legacy HTML and pads tree
side by side with the red/green diff badge visible.")
