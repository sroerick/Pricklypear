;; package forge -- exported from live branch system/main
;; Sync: scripts/pp-sync.sh status|pull|snapshot

(package forge
  (requires std))

(define forge/add-constraint
  (lambda
    (graph path note)
    (let
      ((pair (forge/node-by-path graph path)))
      (if
        (null? pair)
        ""
        (let
          ((f (cdr pair)))
          (let
            ((cs (json-parse (forge/field-str f "constraints"))))
            (seq
              (update
                (quote forge-node)
                (car pair)
                (dict-set
                  f
                  "constraints"
                  (json-emit (forge/append cs (list note)))))
              (car pair)))))))
  "Append a reroll-with-note constraint; the next draft prompt includes it.")

(define forge/add-node
  (lambda
    (graph path kind title parent)
    (if
      (forge/node-exists? graph path)
      (forge/node-id graph path)
      (let
        ((id
          (create
            (quote forge-node)
            (dict-set*
              "{}"
              (list
                "graph" graph
                "path" path
                "kind" kind
                "title" title
                "body" ""
                "verify" ""
                "effects" "pure"
                "status" "planned"
                "constraints" "[]"
                "parent" parent
                "children" "[]"
                "target" ""
                "test-fn" ""
                "branch" (current-branch)
                "author" (whoami))))))
        (if
          (string-eq parent "")
          id
          (forge/link-child graph parent path)))))
  "Create a planned node and link it under parent (when parent non-empty).")

(define forge/all-open-flags
  (lambda
    ()
    (list/filter
      (lambda
        (pair)
        (not
          (string-eq
            (forge/field-str (cdr pair) "resolved")
            "true")))
      (rows (quote forge-flag) 500)))
  "All unresolved forge-flag rows — one DB scan, reused per node.")

(define forge/append
  (lambda
    (a b)
    (if (null? a) b (cons (car a) (forge/append (cdr a) b))))
  "Concatenate two lists.")

(define forge/apply-review
  (lambda
    (verdict graph path)
    (let*
      ((first-line (car (string-split verdict "\n")))
        (head (forge/trim first-line)))
      (cond
        ((string-starts-with? head "APPROVE")
          "review: approved")
        ((string-starts-with? head "DENY")
          (let
            ((reason (forge/review-reason head)))
            (seq
              (forge/add-constraint
                graph
                path
                (string-append "reviewer denied: " reason))
              (forge/flag
                path
                "judgment"
                (string-append "reviewer denied: " reason))
              "review: denied (constraint + judgment flag added)")))
        ((string-starts-with? head "FLAG")
          (let
            ((reason (forge/review-reason head)))
            (seq
              (forge/flag
                path
                "judgment"
                (string-append "reviewer flagged: " reason))
              "review: flagged (judgment flag added)")))
        (#t
          (seq
            (forge/flag
              path
              "judgment"
              (string-append "reviewer verdict unparseable: " head))
            "review: unparseable verdict")))))
  "Apply the reviewer's verdict. Takes the FIRST line of the verdict, trims it,\n   and checks prefixes (APPROVE/DENY/FLAG). APPROVE: no-op (stays drafted,\n   human gates the level). DENY: append reason as a constraint + judgment flag.\n   FLAG: judgment flag. Unknown: judgment flag. Robust to trailing commentary.")

(define forge/approve-action
  (lambda
    ()
    (let
      ((graph (as-str (request-param "graph")))
        (path (as-str (request-param "path"))))
      (let
        ((all-flags (forge/all-open-flags)))
        (let
          ((has-victory
            (not
              (null?
                (list/filter
                  (lambda
                    (p)
                    (string-eq (forge/field-str (cdr p) "check") "victory"))
                  (forge/open-flags-for-node-in path all-flags))))))
          (seq
            (if
              has-victory
              ""
              (seq
                (forge/resolve-non-victory-flags path all-flags "approved by human")
                (forge/set-status graph path "approved")))
            (render-html
              (forge/node-row-html
                graph
                (forge/node-by-path graph path)
                (forge/all-open-flags))))))))
  "POST /forge/approve — set node status approved (refuses if open victory flag exists), return updated node row.")

(define forge/resolve-non-victory-flags
  (lambda
    (path flags resolution)
    (if
      (null? flags)
      ""
      (let
        ((pair (car flags)))
        (let
          ((fid (car pair))
            (np (forge/field-str (cdr pair) "node_path"))
            (check (forge/field-str (cdr pair) "check"))
            (resolved (forge/field-str (cdr pair) "resolved")))
          (seq
            (if
              (and
                (string-eq np path)
                (not (string-eq resolved "true"))
                (not (string-eq check "victory")))
              (forge/resolve-flag fid resolution)
              "")
            (forge/resolve-non-victory-flags path (cdr flags) resolution))))))
  "Resolve all non-victory open flags on path when human approves.")

(define forge/balanced-end
  (lambda
    (s i depth in-str)
    (let
      ((n (string-length s)))
      (if
        (>= i n)
        i
        (let
          ((c (substring s i 1)))
          (cond
            ((string-eq c "\"")
              (if
                in-str
                (forge/balanced-end s (+ i 1) depth #f)
                (forge/balanced-end s (+ i 1) depth #t)))
            (in-str (forge/balanced-end s (+ i 1) depth #t))
            ((string-eq c "(")
              (forge/balanced-end s (+ i 1) (+ depth 1) #f))
            ((string-eq c ")")
              (if
                (<= depth 1)
                (+ i 1)
                (forge/balanced-end s (+ i 1) (- depth 1) #f)))
            (#t (forge/balanced-end s (+ i 1) depth #f)))))))
  "Return the index just past the close paren matching the open\n   paren at the starting depth.")

(define forge/children-of
  (lambda
    (graph path)
    (let
      ((pair (forge/node-by-path graph path)))
      (if
        (null? pair)
        (list)
        (json-parse (forge/field-str (cdr pair) "children")))))
  "List of child paths for a node.")

(define forge/commit-draft
  (lambda
    (graph path body-src verify-src)
    (seq
      (forge/set-body-verify graph path body-src verify-src)
      (forge/set-status graph path "drafted")
      (forge/set-inferred-effects graph path body-src)
      (let
        ((nodes (forge/nodes-of-graph graph)))
        (seq
          (forge/raise-flags
            graph
            path
            (forge/mechanical-flags nodes path))
          path))))
  "Write the drafted body, mark drafted, set inferred effects, raise flags.\n   Fetches the graph's nodes AFTER the body/effects writes so the flaggers\n   see the fresh body (not a stale empty one). The five mechanical flaggers\n   search the graph's own nodes (not all 500 rows) — O(nodes-in-graph).")

(define forge/constant?
  (lambda
    (name)
    (forge/member?
      name
      (list
        "nil"
        "#t"
        "#f"
        "true"
        "false"
        "else")))
  "True for literal constants that are not free variables.")

(define forge/constraints-text
  (lambda
    (cs)
    (if
      (null? cs)
      ""
      (string-append
        "\nConstraints from prior rerolls:\n"
        (forge/str-join "\n" cs)
        "\n")))
  "Render constraints as prompt text.")

(define forge/count-slashes
  (lambda
    (s i n)
    (if
      (>= i (string-length s))
      n
      (forge/count-slashes
        s
        (+ i 1)
        (if (string-eq (substring s i 1) "/") (+ n 1) n))))
  "Count '/' characters in s (recursive over index).")

(define forge/descent-scan
  (lambda
    (graph-name nodes)
    (if
      (null? nodes)
      "done: no further descent"
      (let
        ((f (cdr (car nodes))))
        (let
          ((status (forge/field-str f "status"))
            (path (forge/field-str f "path")))
          (cond
            ((string-eq status "approved")
              (seq
                (forge/stub-children graph-name path)
                (forge/descent-scan graph-name (cdr nodes))))
            (#t (forge/descent-scan graph-name (cdr nodes))))))))
  "For each approved node, stub its unresolved refs as children (descent).")

(define forge/difference
  (lambda
    (xs exclude)
    (if
      (null? xs)
      (list)
      (if
        (forge/member? (car xs) exclude)
        (forge/difference (cdr xs) exclude)
        (cons (car xs) (forge/difference (cdr xs) exclude)))))
  "xs with any element in exclude removed.")

(define forge/draft-frontier
  (lambda
    (graph-name)
    (let
      ((f (forge/frontier graph-name)))
      (if
        (null? f)
        "frontier empty"
        (let
          ((path (car f)))
          (seq
            (forge/draft-node graph-name path)
            (forge/verify-node graph-name path)
            (forge/review-node graph-name path))))))
  "Draft the first ready node, run its verify (TDD gate), then tri-state review. The verify must pass before review fires — mechanical flags (including victory) gate first.")

(define forge/safe-seed+verse
  (lambda
    (seed book chapter vstart vend)
    (guard
      (lambda (e) seed)
      (ai/seed+verse-range seed book chapter vstart vend)))
  "Append verse range when ai/seed+verse-range is bound; fallback to seed.")

(define forge/draft-node
  (lambda
    (graph path)
    (let*
      ((prompt (forge/draft-prompt graph path)))
      (guard
        (lambda
          (e)
          (seq
            (forge/flag
              path
              "judgment"
              (string-append "drafter crashed: " (str e)))
            (forge/commit-draft graph path "" "")))
        (let*
          ((sid
              (agent-session-new
                (forge/safe-seed+verse
                  (forge/safe-seed+verse forge/drafter-seed "Luke" 16 10 10)
                  "Ps"
                  119
                  130
                  130)
                #t))
            (resp (agent-say sid prompt 16))
            (body (forge/first-form resp))
            (verify (forge/second-form resp)))
          (seq
            (agent-session-delete sid)
            (if
              (forge/drafter-failed? resp)
              (seq
                (forge/flag
                  path
                  "judgment"
                  (string-append "drafter failed: " resp))
                (forge/commit-draft graph path "" ""))
              (if
                (forge/parse-ok? body)
                (forge/commit-draft graph path body verify)
                (seq
                  (forge/flag
                    path
                    "judgment"
                    "drafter body unparseable (missing parens or syntax error)")
                  (forge/commit-draft graph path "" "")))))))))
  "Agentic draft: spin up a drafter agent session (eval_expr enabled, seed closes with Luke 16:10 via ai/seed+verse-range), let it test-and-iterate up to 16 steps, harvest the body (first form) + verify (second form); seed closes with Luke 16:10 and Ps 119:130 (the unfolding of words gives light), parse-check the body, then commit-draft. Guard-wrapped: any crash (agent loop, eval, effects) becomes a judgment flag + empty body, not an uncaught exception.")

(define forge/draft-prompt
  (lambda
    (graph path)
    (let
      ((node (forge/node-by-path graph path)))
      (if
        (null? node)
        ""
        (let
          ((f (cdr node)))
          (let
            ((title (forge/field-str f "title"))
              (kind (forge/field-str f "kind"))
              (target (forge/field-str f "target"))
              (test-fn (forge/field-str f "test-fn"))
              (constraints
                (json-parse (forge/field-str f "constraints"))))
            (if
              (string-eq target "")
              (string-append
                "You are drafting a Nopales (Lisp-1) function for a Pricklypear spec graph.\n"
                "Node: "
                path
                "\n"
                "Kind: "
                kind
                "\n"
                "Purpose: "
                title
                "\n"
                "Output TWO s-expressions on separate lines: (1) the (lambda ...) body, (2) a verify expression using `fn` that returns #t if correct.\n"
                "Available prims: + - * = < > list car cdr cons null? string-append str\n"
                "  get create update delete rows dict-get dict-set render-html\n"
                (forge/constraints-text constraints))
              (string-append
                "You are MODIFYING an existing Nopales (Lisp-1) function on a Pricklypear spec graph.\n"
                "Node: "
                path
                "\n"
                "Kind: "
                kind
                "\n"
                "Purpose: "
                title
                "\n"
                "Target binding: "
                target
                "\n"
                "CURRENT IMPLEMENTATION (you are changing this — produce the FULL new body, not a diff):\n"
                (forge/safe-source target)
                "\n\n"
                "Output TWO s-expressions on separate lines: (1) the FULL new (lambda ...) body, (2) a verify expression using `fn` that returns #t if correct.\n"
                (forge/test-fn-prompt test-fn)
                "Available prims: + - * = < > list car cdr cons null? string-append str\n"
                "  get create update delete rows dict-get dict-set render-html\n"
                (forge/constraints-text constraints))))))))
  "Assemble the draft prompt from a node's context + accumulated constraints.\n   Greenfield when target is empty; modify-existing (includes the target's\n   current source) when target is set.")

(define forge/drafter-failed?
  (lambda
    (s)
    (or
      (string-starts-with? s "agent error:")
      (string-starts-with? s "agent: max steps exceeded")))
  "True when the agent session errored or exhausted its steps without a clean final turn. (agent-say returns these prefixes on failure.)")

(define forge/drafter-seed
  (string-append
    "You are a Nopales (Lisp-1) drafter for a Pricklypear spec graph. "
    "Your job: produce ONE working (lambda ...) body for a single node.\n"
    "\n"
    "PROCESS (mandatory):\n"
    "1. Use eval_expr to TEST your draft. Call it like: "
    "((lambda (a b) (+ a b)) 1 2) — it returns the value or an error.\n"
    "2. If eval_expr errors, READ the error, FIX the lambda, and re-eval. "
    "Iterate until it produces the CORRECT RESULT with realistic args — "
    "not just no-error. Check that the returned value is what the function "
    "should actually return for those inputs.\n"
    "3. Do NOT use install_function, register_route, or smoke_route — "
    "forge manages the body in a graph node, NOT on the branch. "
    "install_function is forbidden; only eval_expr is allowed for testing.\n"
    "4. Your FINAL message must contain EXACTLY TWO s-expression forms,\n"
    "   each on its own line, nothing else:\n"
    "   Line 1: the (lambda ...) body you verified — copy it verbatim.\n"
    "   Line 2: a VERIFY expression that ASSERTS THE OUTCOME — not just\n"
    "   the return type. Use `fn` (bound to your lambda) and assert what\n"
    "   the function should actually produce or change.\n"
    "\n"
    "   GOOD verifies (assert the outcome):\n"
    "     (= (fn 5) 10)                           ; doubling: 5 -> 10\n"
    "     (string-eq (dict-get (fn 'user id) \"name\") \"Alice\")  ; field value\n"
    "     (let* ((id (fn \"x\" \"y\"))\n"
    "            (row (get 'type id)))\n"
    "       (string-eq (dict-get (cdr row) \"title\") \"y\"))      ; row was created with right data\n"
    "     (let* ((id (fn \"x\"))\n"
    "            (_ (fn-remove id)))\n"
    "       (null? (get 'type id)))                ; row is gone after remove\n"
    "   BAD verifies (too weak — just check types, not correctness):\n"
    "     (string? (fn \"x\" \"y\"))            ; only checks return is a string\n"
    "     (not (null? (fn)))                       ; only checks non-empty\n"
    "\n"
    "   For DB-reading functions, assert the actual field values returned.\n"
    "   For DB-writing functions, read back the created row and assert its fields.\n"
    "   For DB-deleting functions, assert the row is gone after the delete.\n"
    "   If the verify needs a row to exist first, create it inside the verify\n"
    "   with (create ...) before calling fn. Keep verifies SHORT — one assertion.\n"
    "   The verify MUST return #t only when the function is correct.\n"
    "   Count parens carefully on both lines.\n"
    "\n"
    "NOPALES SYNTAX REMINDERS:\n"
    "  - let takes exactly ONE body form; use (seq a b) for multi-step.\n"
    "  - let* is sequential binding: (let* ((a 1) (b (+ a 1))) b) => 2.\n"
    "  - There is NO named-let (no (let loop ...)); use list/foldl or recursion.\n"
    "  - dict-get returns JSON values as strings; compare with string-eq.\n"
    "  - substring takes (start, length), not (start, end).\n"
    "  - create: (create 'type-name (dict-set* \"{}\" (list \"field1\" val1 \"field2\" val2))) "
    "-> returns an id string. Fields MUST be a JSON dict string built via "
    "dict-set*, NOT an assoc list.\n"
    "  - rows: (rows 'type-name 200) -> list of (id . json-string) pairs; "
    "(cdr row) is the JSON field string; use (dict-get (cdr row) \"field\").\n"
    "  - CRITICAL: prims return error STRINGS (e.g. \"create: bad args\") "
    "instead of throwing. After eval_expr, CHECK the returned value: if it "
    "contains \": bad args\" or \"error\" or starts with the prim name + \":\", "
    "it FAILED — fix and re-test. A returned string is not always success.\n"
    "\n"
    "AVAILABLE PRIMS: + - * = < > list car cdr cons null? count "
    "string-append str type-of whoami list-bindings dict-get dict-set "
    "dict-set* render-html get create update delete rows as-str string-eq "
    "string-length string-starts-with? request-param request-method "
    "list/map list/filter list/foldl with-transaction")
  "Seed for the forge drafter agent session. Tells the LLM to use eval_expr to test-and-iterate, forbids install/route tools, and pins Nopales syntax gotchas. The drafter returns TWO forms: the (lambda ...) body, then a verify expression that uses `fn` as the bound name.")

(define forge/effect-escalates?
  (lambda
    (declared actual)
    (not (forge/effect-subset? declared actual)))
  "True when actual is NOT a subset of declared — i.e. the child does\n   more than the parent promised.")

(define forge/effect-norm
  (lambda
    (badge)
    (cond
      ((string-eq badge "read-db") "db-read")
      ((string-eq badge "write-db") "db-write")
      ((string-eq badge "publish") "page")
      (#t badge)))
  "Normalize effect badge aliases to Effect.EffSet.badge names.")

(define forge/effect-rank
  (lambda
    (badge)
    (let
      ((b (forge/effect-norm badge)))
      (cond
        ((string-eq b "pure") 0)
        ((string-eq b "html") 1)
        ((string-eq b "db-read") 2)
        ((string-eq b "db-write") 3)
        ((string-eq b "net") 4)
        ((string-eq b "branch") 5)
        ((string-eq b "page") 6)
        ((string-eq b "ai") 7)
        (#t 99))))
  "Rank of an effect badge in the capability lattice.")

(define forge/effect-subset?
  (lambda
    (declared actual)
    (let
      ((d (forge/effect-norm declared))
        (a (forge/effect-norm actual)))
      (cond
        ((string-eq a "pure") #t)
        ((string-eq d a) #t)
        (#t (<= (forge/effect-rank a) (forge/effect-rank d))))))
  "Coarse effect lattice: pure < html < db-read < db-write < net < branch < page < ai.\n   A read-only parent allows a pure/read child and forbids db-write; a pure parent forbids any effect.")

(define forge/eval-failed?
  (lambda (s) (string-starts-with? s "error:"))
  "True when eval-or-error caught an exception.")

(define forge/eval-or-error
  (lambda
    (src)
    (guard
      (lambda (e) (string-append "error: " (as-str e)))
      (str (eval-string src))))
  "Eval a string; return the str'd result on success or 'error: ...' on exception.")

(define forge/field
  (lambda (fields-json key) (dict-get fields-json key))
  "dict-get over a fields JSON string; () when absent.")

(define forge/field-str
  (lambda
    (fields-json key)
    (let
      ((v (forge/field fields-json key)))
      (if (null? v) "" (as-str v))))
  "Field as a string; \"\" when absent.")

(define forge/find-row
  (lambda
    (pred xs)
    (if
      (null? xs)
      (list)
      (if
        (pred (car xs))
        (car xs)
        (forge/find-row pred (cdr xs)))))
  "First element of xs satisfying pred, or ().")

(define forge/finish-union
  (lambda
    (b acc)
    (if
      (null? b)
      (forge/reverse acc)
      (if
        (forge/member? (car b) acc)
        (forge/finish-union (cdr b) acc)
        (forge/finish-union (cdr b) (cons (car b) acc)))))
  "Fold remaining b, then reverse.")

(define forge/first-form
  (lambda (s) (forge/first-form-at s 0))
  "Extract the first balanced s-expression from the LLM response,\n   ignoring trailing prose/reasoning. Scans for the first '(',\n   tracks paren depth respecting \" strings, returns the substring\n   up to the matching close. Robust to dots and other prose tokens.")

(define forge/first-form-at
  (lambda
    (s i)
    (let
      ((n (string-length s)))
      (if
        (>= i n)
        ""
        (if
          (string-eq (substring s i 1) "(")
          (let
            ((end (forge/balanced-end s i 0 #f)))
            (if (<= end i) "" (substring s i (- end i))))
          (forge/first-form-at s (+ i 1))))))
  "Find the first '(' then return substring from there to its match.")

(define forge/first-form-end
  (lambda
    (s i)
    (let
      ((n (string-length s)))
      (if
        (>= i n)
        0
        (if
          (string-eq (substring s i 1) "(")
          (let
            ((end (forge/balanced-end s i 0 #f)))
            (if (<= end i) 0 end))
          (forge/first-form-end s (+ i 1))))))
  "Return the index just past the end of the first balanced form, or 0.")

(define forge/flag
  (lambda
    (node-path check detail)
    (let
      ((id
        (create
          (quote forge-flag)
          (dict-set*
            "{}"
            (list
              "node_path" node-path
              "check" check
              "detail" detail
              "resolved" "false"
              "resolution" "")))))
      (seq
        (if
          (string-eq check "judgment")
          (guard
            (lambda (e) "")
            (notes/issues/add
              "DESIGN"
              (string-append "forge judgment: " node-path)
              detail))
          "")
        id)))
  "Raise a flag on a node. check ∈ capability|victory|dangling|cycle|orphan|size|judgment.\n   Judgment flags also land in notes/issues/add (log/issues / shared Board).")

(define forge/flag-capability
  (lambda
    (nodes path)
    (let
      ((node (forge/node-by-path-in nodes path)))
      (if
        (null? node)
        (list)
        (let
          ((f (cdr node)))
          (let
            ((parent-path (forge/field-str f "parent")))
            (if
              (string-eq parent-path "")
              (list)
              (let
                ((parent (forge/node-by-path-in nodes parent-path)))
                (if
                  (null? parent)
                  (list)
                  (let
                    ((body (forge/field-str f "body"))
                      (declared (forge/field-str (cdr parent) "effects")))
                    (if
                      (string-eq body "")
                      (list)
                      (let
                        ((actual (forge-effects body)))
                        (if
                          (forge/effect-escalates? declared actual)
                          (list
                            (forge/make-flag-spec
                              path
                              "capability"
                              (string-append
                                "declared "
                                declared
                                " but body is "
                                actual)))
                          (list)))))))))))))
  "Raise a capability flag when a child's inferred effect exceeds the\n   parent's declared badge. Takes the pre-fetched nodes list.")

(define forge/flag-dangling
  (lambda
    (nodes path)
    (let
      ((node (forge/node-by-path-in nodes path)))
      (if
        (null? node)
        (list)
        (let
          ((f (cdr node)))
          (let
            ((body (forge/field-str f "body"))
              (graph (forge/field-str f "graph")))
            (if
              (string-eq body "")
              (list)
              (let
                ((unres (forge/unresolved-in nodes path body)))
                (if
                  (null? unres)
                  (list)
                  (list
                    (forge/make-flag-spec
                      path
                      "dangling"
                      (string-append
                        "unresolved references: "
                        (forge/str-join ", " unres))))))))))))
  "Flag drafted bodies with references that resolve to nothing.")

(define forge/flag-cycle
  (lambda
    (nodes path)
    (let
      ((node (forge/node-by-path-in nodes path)))
      (if
        (null? node)
        (list)
        (let
          ((body (forge/field-str (cdr node) "body")))
          (if
            (string-eq body "")
            (list)
            (if
              (forge/has-dep-cycle? nodes path)
              (list
                (forge/make-flag-spec
                  path
                  "cycle"
                  (string-append "dependency cycle involving " path)))
              (list)))))))
  "Flag nodes involved in a mutual dependency cycle (A→B→…→A).")

(define forge/leaf-name
  (lambda
    (path)
    (let
      ((p (forge/parent-of path)))
      (if
        (string-eq p "")
        path
        (substring
          path
          (+ (string-length p) 1)
          (- (string-length path) (+ (string-length p) 1))))))
  "Final /segment of path.")

(define forge/node-body-fvs
  (lambda
    (node)
    (let
      ((body (forge/field-str (cdr node) "body")))
      (let
        ((form-src (forge/first-form body)))
        (if
          (not (forge/parse-ok? form-src))
          (list)
          (forge/free-vars (read-string form-src) (list))))))
  "Raw free-vars of a node's drafted body.")

(define forge/node-deps-in
  (lambda
    (nodes path)
    (let
      ((node (forge/node-by-path-in nodes path)))
      (if
        (null? node)
        (list)
        (let
          ((fvs (forge/node-body-fvs node)))
          (list/filter
            (lambda
              (p)
              (not (string-eq p path)))
            (list/map
              (lambda (n) (forge/field-str (cdr n) "path"))
              (list/filter
                (lambda
                  (n)
                  (forge/member?
                    (forge/leaf-name (forge/field-str (cdr n) "path"))
                    fvs))
                nodes)))))))
  "Other node paths in nodes referenced by path's body.")

(define forge/has-dep-cycle?
  (lambda
    (nodes start)
    (forge/cycle-dfs nodes start (forge/node-deps-in nodes start) (list)))
  "True if start can reach itself via >= 1 step through other nodes.")

(define forge/cycle-dfs
  (lambda
    (nodes target queue visited)
    (if
      (null? queue)
      #f
      (let
        ((cur (car queue)))
        (cond
          ((string-eq cur target) #t)
          ((forge/member? cur visited)
            (forge/cycle-dfs nodes target (cdr queue) visited))
          (#t
            (forge/cycle-dfs
              nodes
              target
              (forge/append (forge/node-deps-in nodes cur) (cdr queue))
              (cons cur visited)))))))
  "DFS for dependency cycle back to target.")

(define forge/flag-detail-html
  (lambda
    (flags)
    (if
      (null? flags)
      ""
      (string-append
        "<ul>"
        (forge/flag-item-html flags)
        "</ul>")))
  "Render flag list as a <ul>, or empty when clean.")

(define forge/flag-item-html
  (lambda
    (flags)
    (if
      (null? flags)
      ""
      (let
        ((f (cdr (car flags))))
        (string-append
          "<li><b>"
          (html-escape (forge/field-str f "check"))
          "</b>: "
          (html-escape (forge/field-str f "detail"))
          "</li>"
          (forge/flag-item-html (cdr flags))))))
  "One <li> per flag (HTML-escaped).")

(define forge/flag-orphan
  (lambda
    (nodes path)
    (if
      (forge/has-requirement-ancestor? nodes path)
      (list)
      (list
        (forge/make-flag-spec
          path
          "orphan"
          "traces to no requirement ancestor"))))
  "Flag nodes with no requirement node in their ancestor chain.")

(define forge/form-count
  (lambda
    (expr)
    (if
      (not (pair? expr))
      0
      (+
        1
        (+
          (forge/form-count (car expr))
          (if (null? (cdr expr)) 0 (forge/form-count (cdr expr)))))))
  "Count compound s-expression forms in a parsed body (size heuristic).")

(define forge/flag-size
  (lambda
    (nodes path)
    (let
      ((node (forge/node-by-path-in nodes path)))
      (if
        (null? node)
        (list)
        (let
          ((f (cdr node)))
          (let
            ((body (forge/field-str f "body")))
            (let
              ((oversized
                (if
                  (forge/parse-ok? body)
                  (> (forge/form-count (read-string body)) 20)
                  (forge/too-big? body 600))))
              (if
                oversized
                (list
                  (forge/make-flag-spec
                    path
                    "size"
                    "body exceeds review-in-one-glance threshold"))
                (list))))))))
  "Flag bodies exceeding ~20 forms (review-in-one-glance threshold).")

(define forge/flag-victory
  (lambda
    (nodes path)
    (let
      ((node (forge/node-by-path-in nodes path)))
      (if
        (null? node)
        (list)
        (let
          ((f (cdr node)))
          (let
            ((verify (forge/field-str f "verify"))
              (kind (forge/field-str f "kind")))
            (if
              (string-eq kind "requirement")
              (list)
              (if
                (string-eq verify "")
                (list
                  (forge/make-flag-spec
                    path
                    "victory"
                    "node has no verify stanza — unapprovable"))
                (list))))))))
  "Flag nodes (non-requirement) with no verify source.")

(define forge/flags-for
  (lambda
    (node-path)
    (list/filter
      (lambda
        (pair)
        (string-eq
          (forge/field-str (cdr pair) "node_path")
          node-path))
      (rows (quote forge-flag) 500)))
  "All flag rows for a node path.")

(define forge/let-exprs
  (lambda
    (bindings)
    (if
      (null? bindings)
      (list)
      (let
        ((b (car bindings)))
        (if
          (and (pair? b) (pair? (cdr b)))
          (cons (car (cdr b)) (forge/let-exprs (cdr bindings)))
          (forge/let-exprs (cdr bindings))))))
  "List of RHS expressions from a let bindings list.")

(define forge/free-vars-let*
  (lambda
    (bindings bodies bound)
    (if
      (null? bindings)
      (forge/free-vars-list bodies bound)
      (let
        ((b (car bindings)))
        (let
          ((rhs
            (if
              (and (pair? b) (pair? (cdr b)))
              (forge/free-vars (car (cdr b)) bound)
              (list)))
            (next-bound
              (if
                (pair? b)
                (forge/append bound (list (as-str (car b))))
                bound)))
          (forge/union
            rhs
            (forge/free-vars-let* (cdr bindings) bodies next-bound))))))
  "Free variables of sequential let* bindings + body.")

(define forge/free-vars
  (lambda
    (expr bound)
    (cond
      ((null? expr) (list))
      ((not (pair? expr))
        (if
          (string-eq (type-of expr) "symbol")
          (let
            ((name (as-str expr)))
            (if
              (or (forge/member? name bound) (forge/constant? name))
              (list)
              (list name)))
          (list)))
      ((string-eq (as-str (car expr)) "quote") (list))
      ((string-eq (as-str (car expr)) "lambda")
        (forge/free-vars-list
          (cdr (cdr expr))
          (forge/append bound (forge/lambda-params (cadr expr)))))
      ((string-eq (as-str (car expr)) "let")
        (let
          ((bindings (cadr expr))
            (bodies (cdr (cdr expr))))
          (forge/union
            (forge/free-vars-list (forge/let-exprs bindings) bound)
            (forge/free-vars-list
              bodies
              (forge/append bound (forge/let-names bindings))))))
      ((string-eq (as-str (car expr)) "let*")
        (forge/free-vars-let* (cadr expr) (cdr (cdr expr)) bound))
      ((string-eq (as-str (car expr)) "letrec")
        (let*
          ((bindings (cadr expr))
            (bodies (cdr (cdr expr)))
            (new-bound (forge/append bound (forge/let-names bindings))))
          (forge/union
            (forge/free-vars-list (forge/let-exprs bindings) new-bound)
            (forge/free-vars-list bodies new-bound))))
      ((string-eq (as-str (car expr)) "define") (list))
      ((string-eq (as-str (car expr)) "if")
        (forge/free-vars-list (cdr expr) bound))
      (#t (forge/free-vars-list expr bound))))
  "Free variables of a parsed expression: symbols not bound by an\n   enclosing lambda/let/let*/letrec and not a special form. quote is a literal;\n   define is top-level (handled by the caller).")

(define forge/free-vars-list
  (lambda
    (exprs bound)
    (if
      (null? exprs)
      (list)
      (forge/union
        (forge/free-vars (car exprs) bound)
        (forge/free-vars-list (cdr exprs) bound))))
  "Union of free-vars over each expr in a list.")

(define forge/frontier
  (lambda
    (graph)
    (let
      ((nodes (forge/nodes-of-graph graph))
        (max-d (forge/graph-max-depth graph)))
      (forge/frontier-scan graph nodes nodes max-d (list))))
  "Planned nodes whose unresolved set is empty and whose children are all\n   at least drafted, within max-depth. Bottom-up build order.")

(define forge/frontier-non-empty?
  (lambda
    (graph-name)
    (not (null? (forge/frontier graph-name))))
  "True when the computed frontier has ready nodes.")

(define forge/has-planned-child?
  (lambda
    (nodes parent-path)
    (not
      (null?
        (list/filter
          (lambda
            (pair)
            (let
              ((f (cdr pair)))
              (and
                (string-eq (forge/field-str f "parent") parent-path)
                (string-eq (forge/field-str f "status") "planned"))))
          nodes))))
  "True when any direct child of parent-path is still planned.")

(define forge/frontier-scan
  (lambda
    (graph all-nodes nodes max-d acc)
    (if
      (null? nodes)
      (forge/reverse acc)
      (let
        ((pair (car nodes)))
        (let
          ((f (cdr pair)))
          (let
            ((status (forge/field-str f "status"))
              (path (forge/field-str f "path"))
              (kind (forge/field-str f "kind"))
              (body (forge/field-str f "body")))
            (let
              ((ready
                (if
                  (and
                    (string-eq status "planned")
                    (<= (forge/node-depth path) max-d)
                    (not (forge/has-planned-child? all-nodes path)))
                  (if
                    (string-eq kind "requirement")
                    #f
                    (if
                      (string-eq body "")
                      #t
                      (null? (forge/unresolved-frontier all-nodes path body))))
                  #f)))
              (forge/frontier-scan
                graph
                all-nodes
                (cdr nodes)
                max-d
                (if ready (cons path acc) acc))))))))
  "Scan nodes; a planned non-requirement node within max-depth with no\n   planned children and no unresolved dependencies is ready.")

(define forge/graph-by-name
  (lambda
    (name)
    (let
      ((all (rows (quote forge-graph) 100)))
      (forge/find-row
        (lambda
          (pair)
          (string-eq (forge/field-str (cdr pair) "name") name))
        all)))
  "Find a forge-graph row by its name field; () when absent.")

(define forge/graph-list-html
  (lambda
    (gs all-flags)
    (if
      (null? gs)
      "<p><em>No graphs yet. Create one with (forge/new-graph \"name\" \"title\" 4).</em></p>"
      (string-append
        "<table><tr><th>graph</th><th>status</th><th>open flags</th></tr>"
        (forge/graph-row-html gs all-flags)
        "</table>")))
  "Render the graph list table body (or empty-state message).")

(define forge/open-flags-for-graph-in
  (lambda
    (graph all-flags)
    (list/filter
      (lambda
        (pair)
        (forge/node-in-graph?
          graph
          (forge/field-str (cdr pair) "node_path")))
      all-flags))
  "Unresolved flags belonging to graph from pre-fetched all-flags.")

(define forge/graph-row-html
  (lambda
    (gs all-flags)
    (if
      (null? gs)
      ""
      (let
        ((f (cdr (car gs))))
        (let
          ((name (forge/field-str f "name"))
            (status (forge/field-str f "status")))
          (let
            ((flag-count
              (count (forge/open-flags-for-graph-in name all-flags))))
            (string-append
              "<tr><td><a href=\"/forge/"
              (html-escape (url-encode name))
              "\">"
              (html-escape name)
              "</a></td>"
              "<td>"
              (html-escape status)
              "</td>"
              "<td>"
              (as-str flag-count)
              "</td></tr>"
              (forge/graph-row-html (cdr gs) all-flags)))))))
  "One table row per graph with status and open flag count (HTML-escaped).")

(define forge/has-requirement-ancestor?
  (lambda
    (nodes path)
    (let
      ((node (forge/node-by-path-in nodes path)))
      (if
        (null? node)
        #t
        (let
          ((f (cdr node)))
          (let
            ((kind (forge/field-str f "kind"))
              (parent (forge/field-str f "parent")))
            (cond
              ((string-eq kind "requirement") #t)
              ((string-eq parent "") #f)
              (#t (forge/has-requirement-ancestor? nodes parent))))))))
  "Walk parent chain; true when a requirement kind node is found.")

(define forge/has-unapproved-level?
  (lambda
    (graph-name)
    (forge/has-unapproved-scan
      graph-name
      (forge/nodes-of-graph-by-name graph-name)))
  "True when any node at the current working depth is below approved.")

(define forge/has-unapproved-scan
  (lambda
    (graph-name nodes)
    (if
      (null? nodes)
      #f
      (let
        ((f (cdr (car nodes))))
        (let
          ((status (forge/field-str f "status")))
          (cond
            ((string-eq status "drafted") #t)
            ((string-eq status "verified") #t)
            (#t (forge/has-unapproved-scan graph-name (cdr nodes))))))))
  "A drafted/verified node is unapproved (past planned, not yet approved).\n   Planned/approved/implemented nodes are not unapproved — keep scanning.")

(define forge/image-bound-names
  (lambda
    (names)
    (if
      (null? names)
      (list)
      (if
        (forge/image-bound? (car names))
        (cons (car names) (forge/image-bound-names (cdr names)))
        (forge/image-bound-names (cdr names)))))
  "Subset of names that ARE bound in the image (prims + defs + specials).")

(define forge/image-bound?
  (lambda
    (name)
    (or
      (forge/special-form? name)
      (not (null? (function-doc name)))
      (not (null? (function-source name)))))
  "True when name resolves to a kernel prim, special form, or\n   user binding.")

(define forge/import-function
  (lambda
    (graph path binding-name parent)
    (let
      ((src (forge/safe-source binding-name)))
      (if
        (string-eq src "")
        (seq
          (forge/flag
            path
            "judgment"
            (string-append
              "import-function: no source for "
              binding-name))
          "")
        (seq
          (forge/add-node
            graph
            path
            "function"
            binding-name
            parent)
          (forge/set-body-verify graph path src "(begin #t)")
          (forge/set-status graph path "implemented")
          (forge/set-target graph path binding-name)
          (forge/set-inferred-effects graph path src)
          (forge/node-id graph path)))))
  "Import an existing binding into the graph as a status=implemented node.\n   Reads source via function-source, sets body=source, verify=(begin #t)\n   (pre-existing code is trusted), target=binding-name, effects=inferred.\n   Bootstraps a graph from an existing package without hand-authoring nodes.")

(define forge/insert-sorted
  (lambda
    (x xs)
    (if
      (null? xs)
      (list x)
      (if
        (<= x (car xs))
        (cons x xs)
        (cons (car xs) (forge/insert-sorted x (cdr xs))))))
  "Insert x into sorted xs.")

(define forge/lambda-params
  (lambda
    (params)
    (cond
      ((null? params) (list))
      ((not (pair? params)) (list (as-str params)))
      (#t
        (let
          ((head (as-str (car params))))
          (if
            (string-eq head "&rest")
            (forge/lambda-params (cdr params))
            (cons head (forge/lambda-params (cdr params))))))))
  "List of param name strings from a lambda formals list.")

(define forge/let-names
  (lambda
    (bindings)
    (if
      (null? bindings)
      (list)
      (let
        ((b (car bindings)))
        (let
          ((name (car b)))
          (cons (as-str name) (forge/let-names (cdr bindings)))))))
  "List of bound name strings from a let bindings list.")

(define forge/levels
  (lambda
    (graph)
    (forge/levels-scan (forge/nodes-of-graph graph) (list)))
  "Distinct depths present in the graph, ascending.")

(define forge/levels-scan
  (lambda
    (nodes acc)
    (if
      (null? nodes)
      (forge/sort-numbers acc)
      (let
        ((d
          (forge/node-depth
            (forge/field-str (cdr (car nodes)) "path"))))
        (forge/levels-scan
          (cdr nodes)
          (if (forge/member? d acc) acc (cons d acc))))))
  "Collect distinct depths.")

(define forge/link-child
  (lambda
    (graph parent-path child-path)
    (let
      ((pair (forge/node-by-path graph parent-path)))
      (if
        (null? pair)
        ""
        (let
          ((f (cdr pair)))
          (let
            ((kids (json-parse (forge/field-str f "children"))))
            (if
              (forge/member? child-path kids)
              (car pair)
              (seq
                (update
                  (quote forge-node)
                  (car pair)
                  (dict-set
                    f
                    "children"
                    (json-emit (forge/append kids (list child-path)))))
                (car pair))))))))
  "Append child-path to parent's children index (idempotent).")

(define forge/llm-error?
  (lambda (s) (string-starts-with? s "llm-chat:"))
  "Legacy: true when a raw llm-chat call returned an error string. Kept for frontier/review paths that still use llm-chat directly.")

(define forge/make-flag-spec
  (lambda (path check detail) (cons check detail))
  "A flag spec is (check . detail); raised as a row by forge/raise-flags.")

(define forge/mechanical-flags
  (lambda
    (nodes path)
    (forge/append
      (forge/append
        (forge/append
          (forge/flag-capability nodes path)
          (forge/flag-victory nodes path))
        (forge/append
          (forge/flag-dangling nodes path)
          (forge/flag-cycle nodes path)))
      (forge/append
        (forge/flag-orphan nodes path)
        (forge/flag-size nodes path))))
  "All mechanical flags for one node (capability, victory, dangling, cycle, orphan, size).\n   Returns a list of flag-spec pairs: (check . detail).")

(define forge/member?
  (lambda
    (x xs)
    (if
      (null? xs)
      #f
      (if
        (string-eq (as-str (car xs)) (as-str x))
        #t
        (forge/member? x (cdr xs)))))
  "String membership over a list.")

(define forge/graph-max-depth
  (lambda
    (name)
    (let
      ((g (forge/graph-by-name name)))
      (if
        (null? g)
        4
        (let
          ((raw (forge/field-str (cdr g) "max_depth")))
          (if
            (string-eq raw "")
            4
            (guard (lambda (e) 4) (parse-int raw)))))))
  "Configured max_depth of graph (defaults to 4).")

(define forge/set-graph-status
  (lambda
    (name status)
    (let
      ((g (forge/graph-by-name name)))
      (if
        (null? g)
        ""
        (update
          (quote forge-graph)
          (car g)
          (dict-set (cdr g) "status" status)))))
  "Update a forge-graph row's status.")

(define forge/new-graph
  (lambda
    (name &rest rest)
    (let*
      ((arg1 (if (null? rest) "" (car rest)))
        (has2 (and (not (null? rest)) (not (null? (cdr rest)))))
        (root-title
          (cond
            ((null? rest) "")
            (has2 (as-str arg1))
            ((number? arg1) "")
            (#t (as-str arg1))))
        (max-depth
          (cond
            (has2 (car (cdr rest)))
            ((and (not (null? rest)) (number? arg1)) arg1)
            (#t 4))))
      (create
        (quote forge-graph)
        (dict-set*
          "{}"
          (list
            "name" name
            "root_path" name
            "title" root-title
            "status" "planning"
            "created_by" (whoami)
            "created_at" (as-str (now-ms))
            "max_depth" (as-str max-depth))))))
  "Create a graph row; returns the new id. Accepts (name), (name max-depth),\n   or (name root-title max-depth). Root node is added separately via forge/add-node.")

(define forge/node-actions-html
  (lambda
    (graph path status)
    (if
      (or
        (string-eq status "approved")
        (string-eq status "implemented"))
      " <em>approved</em>"
      (let
        ((eg (html-escape graph))
          (ep (html-escape path)))
        (string-append
          " <form hx-post=\"/forge/approve\" hx-target=\"closest div\" "
          "hx-swap=\"outerHTML\" style=\"display:inline\">"
          "<input type=\"hidden\" name=\"graph\" value=\""
          eg
          "\">"
          "<input type=\"hidden\" name=\"path\" value=\""
          ep
          "\">"
          "<button>approve</button></form> "
          "<form hx-post=\"/forge/reroll\" hx-target=\"closest div\" "
          "hx-swap=\"outerHTML\" style=\"display:inline\">"
          "<input type=\"hidden\" name=\"graph\" value=\""
          eg
          "\">"
          "<input type=\"hidden\" name=\"path\" value=\""
          ep
          "\">"
          "<input type=\"text\" name=\"note\" placeholder=\"reroll note\">"
          "<button>reroll</button></form> "
          "<form hx-post=\"/forge/veto\" hx-target=\"closest div\" "
          "hx-swap=\"outerHTML\" style=\"display:inline\">"
          "<input type=\"hidden\" name=\"graph\" value=\""
          eg
          "\">"
          "<input type=\"hidden\" name=\"path\" value=\""
          ep
          "\">"
          "<input type=\"text\" name=\"note\" placeholder=\"veto reason\">"
          "<button>veto</button></form>"))))
  "Action buttons for a node: approve, reroll-with-note, and veto (HTML-escaped).")

(define forge/node-by-path
  (lambda
    (graph path)
    (forge/find-row
      (lambda
        (pair)
        (let
          ((f (cdr pair)))
          (if
            (string-eq (forge/field-str f "graph") graph)
            (string-eq (forge/field-str f "path") path)
            #f)))
      (rows (quote forge-node) 500)))
  "Find a node (id . fields) pair by graph+path; () when absent.")

(define forge/node-by-path-in
  (lambda
    (nodes path)
    (forge/find-row
      (lambda
        (pair)
        (string-eq (forge/field-str (cdr pair) "path") path))
      nodes))
  "Find a node in a PRE-FETCHED nodes list (the graph's own nodes, not\n   all 500 rows). O(nodes-in-graph) vs O(500) for node-by-path. Use this\n   in any loop that touches many nodes (flaggers, frontier, scans) to\n   avoid re-scanning the whole forge-node table per lookup.")

(define forge/node-depth
  (lambda (path) (forge/count-slashes path 0 0))
  "Depth of a node = number of '/' separators in its path. Root has 0.")

(define forge/node-exists?
  (lambda
    (graph path)
    (not (null? (forge/node-by-path graph path))))
  "True when a node row exists for graph+path.")

(define forge/node-id
  (lambda
    (graph path)
    (let
      ((pair (forge/node-by-path graph path)))
      (if (null? pair) "" (car pair))))
  "Id of the node at graph+path, or \"\".")

(define forge/node-in-graph?
  (lambda
    (graph node-path)
    (let
      ((g (string-append graph "/")))
      (or
        (string-eq node-path graph)
        (string-starts-with? node-path g))))
  "True when node-path belongs to graph — by path PREFIX, no row scan.\n   Paths are graph/scoped/... so node-path starts with graph/ (or equals\n   graph for the root). Replaces path-in-graph? (which called node-by-path\n   per flag, O(flags×nodes)).")

(define forge/flag-priority
  (list "judgment" "capability" "victory" "dangling" "cycle" "orphan" "size")
  "Anomaly-first ordering of flag check types.")

(define forge/node-primary-flag
  (lambda
    (path all-flags)
    (let
      ((flags (forge/open-flags-for-node-in path all-flags)))
      (if
        (null? flags)
        ""
        (forge/pick-priority-flag forge/flag-priority flags))))
  "Primary (highest-priority) open flag check for path, or \"\" if clean.")

(define forge/pick-priority-flag
  (lambda
    (order flags)
    (if
      (null? order)
      (forge/field-str (cdr (car flags)) "check")
      (let
        ((chk (car order)))
        (if
          (not
            (null?
              (list/filter
                (lambda (p) (string-eq (forge/field-str (cdr p) "check") chk))
                flags)))
          chk
          (forge/pick-priority-flag (cdr order) flags)))))
  "Pick first matching check type in priority order, else first flag's check.")

(define forge/extra-flag-checks
  (lambda
    (nodes all-flags)
    (forge/extra-checks-scan nodes all-flags (list)))
  "Any open flag check names present on nodes not in forge/flag-priority.")

(define forge/extra-checks-scan
  (lambda
    (nodes all-flags acc)
    (if
      (null? nodes)
      (forge/reverse acc)
      (let*
        ((path (forge/field-str (cdr (car nodes)) "path"))
          (chk (forge/node-primary-flag path all-flags)))
        (forge/extra-checks-scan
          (cdr nodes)
          all-flags
          (if
            (or
              (string-eq chk "")
              (forge/member? chk forge/flag-priority)
              (forge/member? chk acc))
            acc
            (cons chk acc))))))
  "Collect non-standard flag checks.")

(define forge/nodes-with-primary-flag
  (lambda
    (nodes all-flags target-check)
    (list/filter
      (lambda
        (pair)
        (string-eq
          (forge/node-primary-flag
            (forge/field-str (cdr pair) "path")
            all-flags)
          target-check))
      nodes))
  "Filter nodes whose primary open flag equals target-check (or \"\" for clean).")

(define forge/render-node-rows
  (lambda
    (graph nodes all-flags)
    (if
      (null? nodes)
      ""
      (string-append
        (forge/node-row-html graph (car nodes) all-flags)
        (forge/render-node-rows graph (cdr nodes) all-flags))))
  "Render a list of node rows.")

(define forge/render-flag-groups
  (lambda
    (graph nodes all-flags checks)
    (if
      (null? checks)
      ""
      (let*
        ((chk (car checks))
          (group (forge/nodes-with-primary-flag nodes all-flags chk)))
        (string-append
          (if
            (null? group)
            ""
            (string-append
              "<section class=\"forge-flag-group\" data-flag-type=\""
              (html-escape chk)
              "\"><h2>"
              (html-escape chk)
              " ("
              (as-str (count group))
              ")</h2>"
              (forge/render-node-rows graph group all-flags)
              "</section>"))
          (forge/render-flag-groups graph nodes all-flags (cdr checks))))))
  "Render flagged nodes grouped by flag type.")

(define forge/min-active-depth
  (lambda
    (nodes all-flags best)
    (if
      (null? nodes)
      best
      (let*
        ((f (cdr (car nodes)))
          (path (forge/field-str f "path"))
          (status (forge/field-str f "status"))
          (active
            (or
              (and
                (not (string-eq status "approved"))
                (not (string-eq status "implemented")))
              (not (null? (forge/open-flags-for-node-in path all-flags)))))
          (d (forge/node-depth path)))
        (forge/min-active-depth
          (cdr nodes)
          all-flags
          (if (and active (or (< best 0) (< d best))) d best)))))
  "Shallowest depth with unapproved or flagged nodes, or -1 if all done.")

(define forge/current-level-nodes
  (lambda
    (nodes all-flags)
    (let
      ((d (forge/min-active-depth nodes all-flags -1)))
      (if
        (< d 0)
        nodes
        (list/filter
          (lambda
            (pair)
            (= (forge/node-depth (forge/field-str (cdr pair) "path")) d))
          nodes))))
  "Nodes at the current active gate depth (or all nodes if all approved).")

(define forge/node-list-html
  (lambda
    (graph nodes all-flags)
    (if
      (null? nodes)
      "<p><em>No nodes.</em></p>"
      (let*
        ((checks
          (forge/append
            forge/flag-priority
            (forge/extra-flag-checks nodes all-flags)))
          (flagged-html
            (forge/render-flag-groups graph nodes all-flags checks))
          (clean-nodes
            (forge/nodes-with-primary-flag nodes all-flags ""))
          (clean-html
            (if
              (null? clean-nodes)
              ""
              (string-append
                "<section class=\"forge-clean-group\"><h2>clean ("
                (as-str (count clean-nodes))
                ")</h2>"
                (forge/render-node-rows graph clean-nodes all-flags)
                "</section>"))))
        (string-append flagged-html clean-html))))
  "Render anomaly-first node list: flagged nodes grouped by flag type first,\n   then clean nodes rendered one-line.")

(define forge/node-row-html
  (lambda
    (graph pair all-flags)
    (if
      (null? pair)
      ""
      (let
        ((path (forge/field-str (cdr pair) "path"))
          (title (forge/field-str (cdr pair) "title"))
          (status (forge/field-str (cdr pair) "status"))
          (effects (forge/field-str (cdr pair) "effects")))
        (let
          ((flags (forge/open-flags-for-node-in path all-flags))
            (ep (html-escape path))
            (et (html-escape title))
            (es (html-escape status))
            (ee (html-escape effects)))
          (if
            (null? flags)
            (string-append
              "<div id=\"node-"
              ep
              "\" class=\"forge-node-clean\" style=\"padding:4px 8px;margin:2px\">"
              "<b>"
              ep
              "</b> — "
              et
              " <span class=\"badge\">"
              ee
              "</span> | "
              es
              (forge/node-actions-html graph path status)
              "</div>")
            (string-append
              "<div id=\"node-"
              ep
              "\" class=\"forge-node-flagged\" style=\"border:1px solid #c33;padding:8px;margin:4px\">"
              (forge/flag-detail-html flags)
              "<b>"
              ep
              "</b> — "
              et
              "<br>"
              "status: "
              es
              " | effects: "
              ee
              (forge/node-actions-html graph path status)
              "</div>"))))))
  "One node row: flagged renders flag detail FIRST; clean renders one-line (HTML-escaped).")

(define forge/node-titles->names
  (lambda
    (graph paths)
    (if
      (null? paths)
      (list)
      (let
        ((p (car paths)))
        (let
          ((node (forge/node-by-path graph p)))
          (if
            (null? node)
            (forge/node-titles->names graph (cdr paths))
            (cons
              (forge/field-str (cdr node) "title")
              (forge/node-titles->names graph (cdr paths))))))))
  "Titles of the nodes at the given paths.")

(define forge/nodes-at-depth
  (lambda
    (graph d)
    (list/filter
      (lambda
        (pair)
        (string-eq
          (as-str
            (forge/node-depth (forge/field-str (cdr pair) "path")))
          (as-str d)))
      (forge/nodes-of-graph graph)))
  "All node pairs at a given depth.")

(define forge/nodes-of-graph
  (lambda
    (graph)
    (list/filter
      (lambda
        (pair)
        (string-eq (forge/field-str (cdr pair) "graph") graph))
      (rows (quote forge-node) 500)))
  "All node (id . fields) pairs belonging to a graph.")

(define forge/nodes-of-graph-by-name
  (lambda (graph-name) (forge/nodes-of-graph graph-name))
  "Alias for nodes-of-graph (kept for step/descent callers).")

(define forge/open-flags
  (lambda
    (graph)
    (list/filter
      (lambda
        (pair)
        (let
          ((f (cdr pair)))
          (if
            (string-eq (forge/field-str f "resolved") "true")
            #f
            (forge/node-in-graph?
              graph
              (forge/field-str f "node_path")))))
      (rows (quote forge-flag) 500)))
  "Unresolved flags whose node_path belongs to the graph. Uses the path\n   prefix check (node-in-graph?) — O(flags) with cheap string ops, no\n   per-flag node row scan.")

(define forge/open-flags-for-node-in
  (lambda
    (path flags)
    (list/filter
      (lambda
        (pair)
        (and
          (string-eq
            (forge/field-str (cdr pair) "node_path")
            path)
          (not
            (string-eq
              (forge/field-str (cdr pair) "resolved")
              "true"))))
      flags))
  "Unresolved flags for a node path, filtered from a pre-fetched list (no DB).")

(define forge/open-judgment-flags
  (lambda
    (graph-name)
    (list/filter
      (lambda
        (pair)
        (string-eq
          (forge/field-str (cdr pair) "check")
          "judgment"))
      (forge/open-flags graph-name)))
  "Open flags with check=judgment (the human escape hatch).")

(define forge/veto-action
  (lambda
    ()
    (let
      ((graph (as-str (request-param "graph")))
        (path (as-str (request-param "path")))
        (note (as-str (request-param "note"))))
      (seq
        (forge/flag
          path
          "judgment"
          (string-append
            "vetoed by human"
            (if
              (string-eq note "")
              ""
              (string-append ": " note))))
        (forge/set-status graph path "planned")
        (render-html
          (forge/node-row-html
            graph
            (forge/node-by-path graph path)
            (forge/all-open-flags))))))
  "POST /forge/veto — send the node back to planned with a judgment flag.")

(define forge/approve-all-clean
  (lambda
    (graph nodes all-flags)
    (if
      (null? nodes)
      ""
      (let
        ((f (cdr (car nodes))))
        (let
          ((path (forge/field-str f "path"))
            (status (forge/field-str f "status")))
          (seq
            (if
              (and
                (not (string-eq status "approved"))
                (not (string-eq status "implemented"))
                (null? (forge/open-flags-for-node-in path all-flags)))
              (forge/set-status graph path "approved")
              "")
            (forge/approve-all-clean graph (cdr nodes) all-flags))))))
  "Approve every node in the level that has no open flags. Flagged nodes are
   left for the human; this is the one-click clean path.")

(define forge/approve-all-action
  (lambda
    ()
    (let*
      ((graph (as-str (request-param "graph")))
        (all-flags (forge/all-open-flags))
        (level-nodes
          (forge/current-level-nodes
            (forge/nodes-of-graph graph)
            all-flags)))
      (seq
        (forge/approve-all-clean graph level-nodes all-flags)
        (let*
          ((fresh-flags (forge/all-open-flags))
            (fresh-level
              (forge/current-level-nodes
                (forge/nodes-of-graph graph)
                fresh-flags)))
          (render-html
            (forge/node-list-html graph fresh-level fresh-flags))))))
  "POST /forge/approve-all — approve every clean node at the current level.")

(define forge/approve-all-html
  (lambda
    (graph nodes all-flags)
    (let
      ((clean (forge/clean-count nodes all-flags)))
      (if
        (<= clean 0)
        ""
        (string-append
          "<form hx-post=\"/forge/approve-all\" hx-target=\"#forge-nodes\" "
          "hx-swap=\"innerHTML\">"
          "<input type=\"hidden\" name=\"graph\" value=\""
          (html-escape graph)
          "\">"
          "<button>approve all clean ("
          (as-str clean)
          ")</button></form>"))))
  "The approve-all-clean button, rendered only when a clean node exists.")

(define forge/clean-count
  (lambda
    (nodes all-flags)
    (if
      (null? nodes)
      0
      (let
        ((f (cdr (car nodes))))
        (let
          ((path (forge/field-str f "path"))
            (status (forge/field-str f "status")))
          (+
            (if
              (and
                (not (string-eq status "approved"))
                (not (string-eq status "implemented"))
                (null? (forge/open-flags-for-node-in path all-flags)))
              1
              0)
            (forge/clean-count (cdr nodes) all-flags))))))
  "Count nodes eligible for approve-all-clean.")

(define forge/page
  (lambda
    ()
    (let
      ((name (forge/page-name)))
      (if
        (string-eq name "")
        (forge/page-graphs)
        (forge/page-graph name))))
  "GET /forge — list graphs; GET /forge/<name> — that graph's approval page.")

(define forge/page-name
  (lambda
    ()
    (let
      ((q (request-param "graph")))
      (if
        (null? q)
        (forge/path-name (request-path))
        (if
          (string-eq (as-str q) "")
          (forge/path-name (request-path))
          (as-str q)))))
  "Graph name from ?graph= else from the /forge/<name> path suffix.")

(define forge/path-name
  (lambda
    (path)
    (let
      ((prefix "/forge/"))
      (if
        (string-starts-with? path prefix)
        (url-decode
          (substring
            path
            (string-length prefix)
            (- (string-length path) (string-length prefix))))
        "")))
  "The decoded <name> of a /forge/<name> path (\"\" when the path is just /forge).")

(define forge/page-graph
  (lambda
    (name)
    (let
      ((graph (forge/graph-by-name name))
        (ename (html-escape name)))
      (if
        (null? graph)
        (render-html
          (string-append
            "<h1>Forge</h1><p>Graph not found: "
            ename
            "</p>"
            "<p><a href=\"/forge\">← all graphs</a></p>"))
        (let*
          ((all-flags (forge/all-open-flags))
            (level-nodes
              (forge/current-level-nodes
                (forge/nodes-of-graph name)
                all-flags)))
          (render-html
            (string-append
              "<h1>Forge: "
              ename
              "</h1>"
              "<p><a href=\"/forge\">← all graphs</a></p>"
              (forge/approve-all-html name level-nodes all-flags)
              "<div id=\"forge-nodes\">"
              (forge/node-list-html name level-nodes all-flags)
              "</div>"))))))
  "GET /forge/<name> — anomaly-first view of the current level's nodes.")

(define forge/page-graphs
  (lambda
    ()
    (let
      ((gs (rows (quote forge-graph) 100))
        (all-flags (forge/all-open-flags)))
      (render-html
        (string-append
          "<h1>Forge</h1>"
          "<p>Executable spec graphs. The flag queue is the human surface — "
          "review anomalies, not a wall of nodes.</p>"
          (forge/graph-list-html gs all-flags)))))
  "List all forge graphs with status and open flag count.")

(define forge/parent-of
  (lambda (path) (forge/parent-of-scan path (- (string-length path) 1)))
  "Parent path: drop the last /segment.")

(define forge/parent-of-scan
  (lambda
    (path i)
    (if
      (< i 0)
      ""
      (if
        (string-eq (substring path i 1) "/")
        (substring path 0 i)
        (forge/parent-of-scan path (- i 1)))))
  "Scan backwards to last '/', return prefix before it (or \"\" for root).")

(define forge/parse-ok?
  (lambda
    (s)
    (if
      (string-eq s "")
      #f
      (guard (lambda (e) #f) (seq (read-string s) #t))))
  "True when s parses as valid Lisp. read-string raises on parse error; guard catches it and returns #f. Empty string is #f.")

(define forge/path-in-graph?
  (lambda
    (graph node-path)
    (forge/node-in-graph? graph node-path))
  "Legacy alias for node-in-graph? (prefix check, no row scan).")

(define forge/propose-descent
  (lambda
    (graph-name)
    (forge/descent-scan
      graph-name
      (forge/nodes-of-graph-by-name graph-name)))
  "Stub children for every approved node with a body; propose the next level.")

(define forge/flag-already-open?
  (lambda
    (path check detail flags)
    (not
      (null?
        (list/filter
          (lambda
            (p)
            (let
              ((f (cdr p)))
              (and
                (string-eq (forge/field-str f "node_path") path)
                (string-eq (forge/field-str f "check") check)
                (string-eq (forge/field-str f "detail") detail)
                (not (string-eq (forge/field-str f "resolved") "true")))))
          flags))))
  "True when an identical unresolved flag already exists on path.")

(define forge/raise-flags
  (lambda
    (graph path specs)
    (forge/raise-flags-with path specs (forge/all-open-flags)))
  "Raise each flag-spec as a forge-flag row on the node (deduplicated).")

(define forge/raise-flags-with
  (lambda
    (path specs open-flags)
    (if
      (null? specs)
      (list)
      (let
        ((spec (car specs)))
        (seq
          (if
            (forge/flag-already-open? path (car spec) (cdr spec) open-flags)
            ""
            (forge/flag path (car spec) (cdr spec)))
          (forge/raise-flags-with path (cdr specs) open-flags)))))
  "Deduplicated raise-flags fold.")

(define forge/ready?
  (lambda
    (graph path body)
    (let
      ((unres (forge/unresolved graph path body)))
      (null? unres)))
  "True when a drafted body has no unresolved references.")

(define forge/reroll-action
  (lambda
    ()
    (let
      ((graph (as-str (request-param "graph")))
        (path (as-str (request-param "path")))
        (note (as-str (request-param "note"))))
      (seq
        (forge/add-constraint graph path note)
        (forge/set-status graph path "planned")
        (render-html
          (forge/node-row-html
            graph
            (forge/node-by-path graph path)
            (forge/all-open-flags))))))
  "POST /forge/reroll — append the note as a constraint, return node to planned, render updated row.")

(define forge/resolve-flag
  (lambda
    (flag-id resolution)
    (let
      ((row (get (quote forge-flag) flag-id)))
      (if
        (null? row)
        ""
        (update
          (quote forge-flag)
          flag-id
          (dict-set
            (dict-set row "resolved" "true")
            "resolution"
            resolution)))))
  "Close a flag with a resolution note.")

(define forge/resolve-victory-flag
  (lambda
    (graph path)
    (let
      ((flags (forge/flags-for path)))
      (forge/resolve-victory-scan path flags)))
  "Resolve all open victory flags on a node (the verify passed).")

(define forge/resolve-victory-scan
  (lambda
    (path flags)
    (if
      (null? flags)
      ""
      (let
        ((pair (car flags)))
        (let
          ((fid (car pair))
            (check (forge/field-str (cdr pair) "check"))
            (resolved (forge/field-str (cdr pair) "resolved")))
          (seq
            (if
              (and
                (string-eq check "victory")
                (not (string-eq resolved "true")))
              (forge/resolve-flag fid "verify passed")
              "")
            (forge/resolve-victory-scan path (cdr flags)))))))
  "Scan flags, resolve each open victory flag.")

(define forge/reverse
  (lambda (xs) (forge/reverse-into xs (list)))
  "Reverse a list.")

(define forge/reverse-into
  (lambda
    (xs acc)
    (if
      (null? xs)
      acc
      (forge/reverse-into (cdr xs) (cons (car xs) acc))))
  "Tail-recursive reverse.")

(define forge/review-node
  (lambda
    (graph path)
    (let*
      ((node (forge/node-by-path graph path)))
      (if
        (null? node)
        "review: node not found"
        (let*
          ((f (cdr node))
            (body (forge/field-str f "body"))
            (title (forge/field-str f "title")))
          (if
            (string-eq body "")
            "review: empty body"
            (let*
              ((all-flags (forge/flags-for path))
                (mflags
                  (list/filter
                    (lambda
                      (p)
                      (not
                        (string-eq (forge/field-str (cdr p) "resolved") "true")))
                    all-flags)))
              (if
                (not (null? mflags))
                "review: skipped (mechanical flags open)"
                (let*
                  ((prompt (forge/review-prompt path body title))
                    (verdict
                      (llm-chat
                        (forge/safe-seed+verse forge/reviewer-seed "1Cor" 6 2 3)
                        prompt)))
                  (if
                    (forge/llm-error? verdict)
                    (seq
                      (forge/flag
                        path
                        "judgment"
                        (string-append "reviewer call failed: " verdict))
                      "review: reviewer call failed")
                    (forge/apply-review verdict graph path))))))))))
  "Tri-state review of a drafted node. Skips if mechanical flags are open\n   (mechanical checks gate first). Calls the reviewer LLM (a separate\n   session via llm-chat — no tools, pure judgment; seed closes with\n   1Cor 6:2-3 via ai/seed+verse-range). Returns a status string.")

(define forge/review-prompt
  (lambda
    (path body title)
    (string-append
      "Review this Nopales function draft.\n\n"
      "Node: "
      path
      "\n"
      "Purpose: "
      title
      "\n"
      "Body:\n"
      body
      "\n\n"
      "Respond with one line: APPROVE, DENY: <reason>, or FLAG: <reason>."))
  "Assemble the review prompt from the node's body + purpose.")

(define forge/review-reason
  (lambda
    (head)
    (let
      ((parts (string-split head ":")))
      (if
        (null? (cdr parts))
        "no reason given"
        (forge/trim (forge/str-join ":" (cdr parts))))))
  "Extract the reason from a DENY:/FLAG: verdict line — the text after the\n   first colon, trimmed. Joins on ':' in case the reason itself has colons.")

(define forge/reviewer-seed
  (string-append
    "You are a Nopales code reviewer for a Pricklypear spec graph. "
    "A drafter (a different LLM session) produced a function body. "
    "Judge it for correctness and style.\n"
    "\n"
    "Respond with EXACTLY one line, starting with one of:\n"
    "  APPROVE — the body is correct and clean\n"
    "  DENY: <reason> — the body is wrong (bad syntax, wrong prim args, logic error); the drafter will redraft with this reason as a constraint\n"
    "  FLAG: <reason> — you are unsure or it needs a human judgment\n"
    "\n"
    "Check for: balanced parens, valid Nopales prims (create takes dict-set* JSON not assoc lists; let takes one body form; no named-let), correct field access (dict-get on cdr of row), and that the body matches the node purpose. Do not nitpick style; only flag real defects.")
  "Seed for the reviewer LLM. Separation of powers: never the drafter's session.")

(define forge/run
  (lambda
    (graph-name)
    (submit-job
      "forge/step-job"
      (dict-set* "{}" (list "graph" graph-name))))
  "Submit forge/step as a background job. The runner evals (forge/step-job {\"graph\":...})\n   on your branch; the loop persists across HTTP requests and survives the\n   laptop disconnecting. Poll (job-status id) to watch progress. The step-job\n   function below is the job's entry point — it calls forge/step once per run.\n   Re-submit (forge/run graph) after each gate (approval) to continue the descent.")

(define forge/run-regression
  (lambda
    (graph path body-src f)
    (let
      ((target (forge/field-str f "target")))
      (if
        (string-eq target "")
        ""
        (forge/run-regression-2
          graph
          path
          body-src
          f
          target
          (forge/field-str f "test-fn")))))
  "Run regression for a modify-existing node. Dispatches to part 2 with\n   target + test-fn extracted. Returns \"\" when no regression configured.")

(define forge/run-regression-2
  (lambda
    (graph path body-src f target test-fn)
    (if
      (string-eq test-fn "")
      ""
      (let
        ((old (forge/safe-source target)))
        (if
          (string-eq old "")
          (seq
            (forge/flag
              path
              "judgment"
              (string-append
                "regression skipped: no source for target "
                target))
            "verify: passed; regression skipped (target has no source — flagged)")
          (forge/run-regression-3
            graph
            path
            body-src
            target
            test-fn
            old)))))
  "Part 2: check old source exists, dispatch to install+test+restore.")

(define forge/run-regression-3
  (lambda
    (graph path body-src target test-fn old)
    (let
      ((install-ok
        (forge/eval-or-error
          (string-append "(define " target " " body-src ")"))))
      (if
        (forge/eval-failed? install-ok)
        (seq
          (forge/flag
            path
            "judgment"
            (string-append "regression install failed: " install-ok))
          "verify: passed; regression install failed (judgment flag)")
        (forge/run-regression-4 graph path target test-fn old))))
  "Part 3: install the drafted body, dispatch to test+restore.")

(define forge/run-regression-4
  (lambda
    (graph path target test-fn old)
    (let
      ((test-result
        (forge/eval-or-error (string-append "(" test-fn ")"))))
      (seq
        (forge/eval-or-error
          (string-append "(define " target " " old ")"))
        (if
          (forge/eval-failed? test-result)
          (seq
            (forge/flag
              path
              "judgment"
              (string-append "regression test errored: " test-result))
            "verify: passed; regression test errored (judgment flag)")
          (if
            (forge/truthy? test-result)
            "verify: passed; regression test passed (target restored)"
            (seq
              (forge/flag
                path
                "judgment"
                "regression test returned falsey — existing tests break")
              "verify: passed; regression FAILED (judgment flag)"))))))
  "Part 4: run the test, restore original source, report result.")

(define forge/safe-source
  (lambda
    (name)
    (guard
      (lambda (e) "")
      (let
        ((s (function-source name)))
        (if (null? s) "" (as-str s)))))
  "Read a binding's stored source via function-source; \"\" on any error\n   or absent binding (e.g. a prim with no stored source).")

(define forge/scan-flags-nodes
  (lambda
    (graph nodes)
    (if
      (null? nodes)
      (list)
      (let
        ((pair (car nodes)))
        (let
          ((path (forge/field-str (cdr pair) "path")))
          (seq
            (forge/raise-flags
              graph
              path
              (forge/mechanical-flags nodes path))
            (forge/scan-flags-nodes graph (cdr nodes)))))))
  "Scan all nodes, raise their mechanical flags.")

(define forge/scan-mechanical-flags
  (lambda
    (graph)
    (forge/scan-flags-nodes
      graph
      (forge/nodes-of-graph graph)))
  "Run mechanical flaggers over every node in the graph and raise flags.")

(define forge/second-form
  (lambda
    (s)
    (let
      ((first-end (forge/first-form-end s 0)))
      (if
        (<= first-end 0)
        ""
        (forge/first-form-at s first-end))))
  "Extract the SECOND balanced s-expression (the verify expression).\n   Finds the end of the first form, then scans from there for the next '('.\n   Returns \"\" if there is no second form.")

(define forge/set-body-verify
  (lambda
    (graph path body verify)
    (let
      ((pair (forge/node-by-path graph path)))
      (if
        (null? pair)
        ""
        (let
          ((f (cdr pair)))
          (update
            (quote forge-node)
            (car pair)
            (dict-set (dict-set f "body" body) "verify" verify))))))
  "Write a drafted body + verify source onto a node.")

(define forge/set-inferred-effects
  (lambda
    (graph path body-src)
    (let
      ((pair (forge/node-by-path graph path)))
      (if
        (null? pair)
        ""
        (let
          ((f (cdr pair)))
          (let
            ((badge (forge-effects body-src)))
            (update
              (quote forge-node)
              (car pair)
              (dict-set f "effects" badge)))))))
  "Set the node's effects field to the inferred badge.")

(define forge/set-status
  (lambda
    (graph path status)
    (let
      ((pair (forge/node-by-path graph path)))
      (if
        (null? pair)
        ""
        (update
          (quote forge-node)
          (car pair)
          (dict-set (cdr pair) "status" status)))))
  "Set a node's status; \"\" when the node is absent.")

(define forge/set-target
  (lambda
    (graph path target)
    (let
      ((pair (forge/node-by-path graph path)))
      (if
        (null? pair)
        ""
        (update
          (quote forge-node)
          (car pair)
          (dict-set (cdr pair) "target" target)))))
  "Set the target field — names an existing binding this node modifies.\n   Empty string = greenfield (create-new).")

(define forge/set-test-fn
  (lambda
    (graph path test-fn)
    (let
      ((pair (forge/node-by-path graph path)))
      (if
        (null? pair)
        ""
        (update
          (quote forge-node)
          (car pair)
          (dict-set (cdr pair) "test-fn" test-fn)))))
  "Set the test-fn field — existing test binding to run as a regression\n   after the drafted body is installed as the target.")

(define forge/sibling-names
  (lambda
    (graph path)
    (let
      ((siblings
        (forge/children-of graph (forge/parent-of path))))
      (forge/node-titles->names graph siblings)))
  "Names offered by sibling nodes (their label, derived from path).")

(define forge/sort-numbers
  (lambda
    (xs)
    (if
      (null? xs)
      (list)
      (forge/insert-sorted
        (car xs)
        (forge/sort-numbers (cdr xs)))))
  "Insertion sort for small lists of numbers.")

(define forge/special-form?
  (lambda
    (name)
    (forge/member?
      name
      (list
        "lambda"
        "let"
        "let*"
        "letrec"
        "if"
        "define"
        "quote"
        "seq"
        "begin"
        "match"
        "guard"
        "error"
        "prim"
        "with-transaction"
        "with-step"
        "quasiquote"
        "unquote"
        "unquote-splicing"
        "defmacro"
        "macroexpand-1"
        "macroexpand"
        "gensym"
        "cond"
        "and"
        "or"
        "apply"
        "list/map"
        "list/filter"
        "list/foldl"
        "list/foldr"
        "delay"
        "force"
        "else"
        "=>")))
  "Is name a Nopales special form / keyword?")

(define forge/status-rank
  (lambda
    (status fallback)
    (cond
      ((string-eq status "planned") 0)
      ((string-eq status "drafted") 1)
      ((string-eq status "verified") 2)
      ((string-eq status "approved") 3)
      ((string-eq status "implemented") 4)
      (#t fallback)))
  "Numeric rank of a status string.")

(define forge/status>=?
  (lambda
    (status target)
    (>= (forge/status-rank status 0) (forge/status-rank target 0)))
  "Status ordering: planned < drafted < verified < approved < implemented.")

(define forge/step
  (lambda
    (graph-name)
    (let
      ((graph (forge/graph-by-name graph-name)))
      (if
        (null? graph)
        "graph not found"
        (let
          ((st (forge/field-str (cdr graph) "status"))
            (judgment (forge/open-judgment-flags graph-name)))
          (cond
            ((string-eq st "stalled")
              "stalled: max-depth reached — see /forge")
            ((string-eq st "done")
              "done")
            ((not (null? judgment))
              "blocked: open judgment flags — see /forge")
            ((forge/has-unapproved-level? graph-name)
              "pending: level needs approval — see /forge")
            ((forge/frontier-non-empty? graph-name)
              (forge/draft-frontier graph-name))
            (#t (forge/propose-descent graph-name)))))))
  "One step of the loop. Returns a status string or the drafted path.")

(define forge/step-job
  (lambda
    (args)
    (let
      ((graph-name (dict-get args "graph")))
      (if
        (null? graph-name)
        "no graph in args"
        (forge/step graph-name))))
  "Job entry point for forge/run. Calls forge/step once. The runner records\n   the step result; the caller re-submits after approving the level. This is\n   the loop-persists-across-requests shape from borge/forge.borg forge/run.")

(define forge/str-join
  (lambda
    (sep xs)
    (if
      (null? xs)
      ""
      (if
        (null? (cdr xs))
        (as-str (car xs))
        (string-append
          (as-str (car xs))
          (string-append sep (forge/str-join sep (cdr xs)))))))
  "Join a list of strings with sep.")

(define forge/strlen
  (lambda (s) (string-length s))
  "String length (wrapper for readability).")

(define forge/ancestor-names
  (lambda
    (path)
    (if
      (string-eq path "")
      (list)
      (cons (forge/leaf-name path) (forge/ancestor-names (forge/parent-of path)))))
  "All path segment names along path's ancestor chain.")

(define forge/stub-children
  (lambda
    (graph path)
    (let
      ((node (forge/node-by-path graph path)))
      (if
        (null? node)
        (list)
        (let
          ((f (cdr node)))
          (let
            ((body (forge/field-str f "body")))
            (if
              (string-eq body "")
              (list)
              (let
                ((unres (forge/unresolved graph path body)))
                (if
                  (null? unres)
                  (list)
                  (let
                    ((max-d (forge/graph-max-depth graph)))
                    (if
                      (> (+ (forge/node-depth path) 1) max-d)
                      (seq
                        (forge/set-graph-status graph "stalled")
                        (forge/flag
                          path
                          "judgment"
                          (string-append
                            "max-depth ("
                            (as-str max-d)
                            ") exceeded — loop stalled"))
                        (list))
                      (forge/stub-list graph path unres)))))))))))
  "Create a planned child node for each unresolved reference in the body,\n   enforcing max-depth hard stop and ancestor cycle detection.")

(define forge/stub-list
  (lambda
    (graph parent-path names)
    (if
      (null? names)
      (list)
      (let
        ((name (car names))
          (ancestors (forge/ancestor-names parent-path)))
        (if
          (forge/member? name ancestors)
          (seq
            (forge/flag
              parent-path
              "cycle"
              (string-append "cycle: reference to ancestor " name))
            (forge/stub-list graph parent-path (cdr names)))
          (let
            ((child-path (string-append parent-path "/" name)))
            (seq
              (forge/add-node
                graph
                child-path
                "function"
                name
                parent-path)
              (forge/stub-list graph parent-path (cdr names))))))))
  "Stub each unresolved name as a child node (unless it would form an ancestor cycle).")

(define forge/test-fn-prompt
  (lambda
    (test-fn)
    (if
      (string-eq test-fn "")
      ""
      (string-append
        "A regression test function exists: "
        test-fn
        "\n"
        "After install, forge will call ("
        test-fn
        ") with your new body\n"
        "bound to the target name. Write your verify to test `fn` directly;\n"
        "the regression is automatic. Your verify should still assert the\n"
        "new behavior.\n")))
  "Prompt fragment telling the drafter a regression test will run.")

(define forge/too-big?
  (lambda (s limit) (> (forge/strlen s) limit))
  "True when string length exceeds limit.")

(define forge/trim
  (lambda (s) (string-trim s))
  "Trim whitespace (wrapper over string-trim).")

(define forge/truthy?
  (lambda
    (s)
    (not
      (or
        (string-eq s "#f")
        (string-eq s "()")
        (string-eq s ""))))
  "True when the eval result string is truthy (not #f, not (), not empty).")

(define forge/union
  (lambda (a b) (forge/union-into a b (list)))
  "Set union of two lists of strings (dedup, order-preserving).")

(define forge/union-into
  (lambda
    (a b acc)
    (if
      (null? a)
      (forge/finish-union b acc)
      (if
        (forge/member? (car a) acc)
        (forge/union-into (cdr a) b acc)
        (forge/union-into (cdr a) b (cons (car a) acc)))))
  "Fold a into acc, then fold b.")

(define forge/node-leaf-names
  (lambda
    (nodes)
    (list/map
      (lambda (p) (forge/leaf-name (forge/field-str (cdr p) "path")))
      nodes))
  "Leaf names of all nodes in nodes.")

(define forge/ready-node-leaf-names
  (lambda
    (nodes)
    (forge/node-leaf-names
      (list/filter
        (lambda
          (p)
          (not (string-eq (forge/field-str (cdr p) "status") "planned")))
        nodes)))
  "Leaf names of nodes whose status is drafted or higher.")

(define forge/unresolved-in
  (lambda
    (nodes path body-src)
    (let
      ((form-src (forge/first-form body-src)))
      (if
        (not (forge/parse-ok? form-src))
        (list)
        (let*
          ((fvs (forge/free-vars (read-string form-src) (list)))
            (known
              (forge/append
                (forge/image-bound-names fvs)
                (forge/node-leaf-names nodes))))
          (forge/difference fvs known)))))
  "Free vars of body-src not bound in the image or present as any node in nodes.")

(define forge/unresolved-frontier
  (lambda
    (nodes path body-src)
    (let
      ((form-src (forge/first-form body-src)))
      (if
        (not (forge/parse-ok? form-src))
        (list)
        (let*
          ((fvs (forge/free-vars (read-string form-src) (list)))
            (known
              (forge/append
                (forge/image-bound-names fvs)
                (forge/ready-node-leaf-names nodes))))
          (forge/difference fvs known)))))
  "Free vars of body-src not bound in the image or drafted/implemented in nodes.")

(define forge/unresolved
  (lambda
    (graph path body-src)
    (if
      (string-eq graph "")
      (forge/unresolved-in (list) path body-src)
      (forge/unresolved-in (forge/nodes-of-graph graph) path body-src)))
  "Free vars of body that resolve to nothing: not a prim, not a\n   binding, not a special form, not a node in graph. Parses first-form\n   via read-string before computing free-vars.")

(define forge/verify-node
  (lambda
    (graph path)
    (let
      ((node (forge/node-by-path graph path)))
      (if
        (null? node)
        "verify: node not found"
        (let
          ((f (cdr node)))
          (let
            ((body (forge/field-str f "body"))
              (verify (forge/field-str f "verify")))
            (if
              (string-eq body "")
              "verify: empty body"
              (if
                (string-eq verify "")
                "verify: empty verify (victory flag stays open)"
                (if
                  (not (forge/parse-ok? verify))
                  (seq
                    (forge/flag
                      path
                      "judgment"
                      "verify expression unparseable")
                    "verify: unparseable")
                  (let
                    ((test-src
                      (string-append "(let ((fn " body ")) " verify ")")))
                    (let
                      ((result (forge/eval-or-error test-src)))
                      (if
                        (forge/eval-failed? result)
                        (seq
                          (forge/flag
                            path
                            "judgment"
                            (string-append "verify failed: " result))
                          "verify: failed (judgment flag)")
                        (if
                          (forge/truthy? result)
                          (let
                            ((reg (forge/run-regression graph path body f)))
                            (if
                              (or
                                (string-eq reg "")
                                (string-starts-with?
                                  reg
                                  "verify: passed; regression test passed"))
                              (seq
                                (forge/resolve-victory-flag graph path)
                                (forge/set-status graph path "verified")
                                (if
                                  (string-eq reg "")
                                  "verify: passed (victory flag resolved, status verified)"
                                  reg))
                              reg))
                          (seq
                            (forge/flag
                              path
                              "judgment"
                              "verify returned falsey — function fails its own test")
                            "verify: returned falsey (judgment flag)")))))))))))))
  "Run the node's verify expression. Evals (let ((fn body)) verify). If it\n   returns truthy, resolve the victory flag and set status verified. If it\n   errors or returns falsey, raise a judgment flag. This is the TDD gate:\n   the drafter's test must pass before review fires.")

(route "/forge" "forge/page")
(route "/forge/approve" "forge/approve-action")
(route "/forge/reroll" "forge/reroll-action")
(route "/forge/veto" "forge/veto-action")
(route "/forge/approve-all" "forge/approve-all-action")
