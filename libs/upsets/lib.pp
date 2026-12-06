;; package upsets -- prediction-market informed-flow analytics (borge/upsets.borg v1)
;; Covers:
;;   - ingest          (scheduled Gamma / CLOB / data-api pollers over http-get)
;;   - data-model      (idempotent deftypes, row codecs/upserts, pure projections)
;;   - premise         (24-72h buyable-window velocity, concentration, ladder-sweep)
;;   - parity-contract (one pure rule evaluation engine for live & replay, L-1 tax, L-4 gate)
;; No kernel signing prims (upsets/execution stays planned behind >= 30 settled holdout signals).

(package upsets
  (requires std)
  (export
    upsets/ensure-schema
    upsets/data-model-types
    upsets/clob
    upsets/data-api
    upsets/gamma
    upsets/fetch-json
    upsets/flow-agg
    upsets/flow-agg-add
    upsets/flow-bucket
    upsets/flow-loop
    upsets/flow-max
    upsets/flow-row-json
    upsets/flow-upsert
    upsets/flow-write
    upsets/install
    upsets/key-side
    upsets/key-wallet
    upsets/market-json
    upsets/market-record-json
    upsets/market-json-of
    upsets/max2
    upsets/min-trade-usd
    upsets/min2
    upsets/num-or
    upsets/str-or
    upsets/bool-or
    upsets/sort-by
    upsets/odds-chunk
    upsets/odds-loop
    upsets/odds-row-json
    upsets/odds-scan-max
    upsets/odds-write
    upsets/poll
    upsets/poll-flow
    upsets/poll-loop
    upsets/poll-odds
    upsets/poll-odds-market
    upsets/poll-page
    upsets/poll-pages
    upsets/upsert-market
    upsets/upsert-market-record
    upsets/watch-max
    upsets/watch-threshold
    upsets/watched-loop
    upsets/watched-rows
    upsets/wallet-row-json
    upsets/upsert-wallet
    upsets/signal-row-json
    upsets/create-signal
    upsets/paper-order-json
    upsets/paper-settled-json
    upsets/create-paper-order
    upsets/manifest-row-json
    upsets/create-manifest
    upsets/rule-row-json
    upsets/resolution-row-json
    upsets/tax-row-json
    upsets/find-by-id
    upsets/project-watched-markets
    upsets/project-market-odds
    upsets/project-market-flows
    upsets/project-wallet-profiles
    upsets/project-ledger-summary
    upsets/detect-window-start-h
    upsets/detect-window-end-h
    upsets/window-start-ts
    upsets/window-end-ts
    upsets/in-buyable-window?
    upsets/market-decided?
    upsets/market-eligible?
    upsets/mean
    upsets/stdev
    upsets/zscore
    upsets/trailing-baseline
    upsets/price-delta
    upsets/concentration-topk
    upsets/flow-concentration
    upsets/cooccur-clusters
    upsets/detect-velocity
    upsets/detect-concentration
    upsets/detect-ladder
    upsets/detect-sharp
    upsets/rule-canonical-json
    upsets/rule-hash
    upsets/snapshot-canonical-json
    upsets/dataset-hash
    upsets/signal-canonical-json
    upsets/make-as-of-view
    upsets/eval-rule-at
    upsets/evaluate-live
    upsets/next-print
    upsets/fill-price
    upsets/settle-pnl
    upsets/band-of
    upsets/compute-base-rate-tax
    upsets/band-tax-rate
    upsets/holdout-allowed?
    upsets/parity-tolerance
    upsets/parity-ok?
    upsets/replay-snapshot
    upsets/execution-ready?))

;; ---------------------------------------------------------------------------
;; Idempotent schema declarations (borge/upsets.borg#data-model)
;; ---------------------------------------------------------------------------

(deftype (quote pm-market)
  (quote question)
  (quote slug)
  (quote condition-id)
  (quote token-yes)
  (quote token-no)
  (quote vol)
  (quote end)
  (quote status)
  (quote last-odds)
  (quote observed-at)
  (quote category)
  (quote watched)
  (quote last-odds-ts)
  (quote last-flow-ts)
  (quote cluster)
  (quote resolved-ts)
  (quote outcome-won))

(deftype (quote pm-odds)
  (quote market-id)
  (quote ts)
  (quote p))

(deftype (quote wallet-flow)
  (quote market-id)
  (quote wallet)
  (quote side)
  (quote usd)
  (quote n)
  (quote first-ts)
  (quote last-ts)
  (quote bucket))

(deftype (quote upsets-wallet)
  (quote wallet)
  (quote cluster)
  (quote realized-pnl)
  (quote total-usd)
  (quote markets-count)
  (quote wins)
  (quote losses)
  (quote updated-at))

(deftype (quote signal)
  (quote market-id)
  (quote side)
  (quote kind)
  (quote score)
  (quote odds)
  (quote evidence-json)
  (quote fired-at)
  (quote rule-id)
  (quote status))

(deftype (quote paper-order)
  (quote signal-id)
  (quote market-id)
  (quote side)
  (quote kind)
  (quote entry-odds)
  (quote size-usd)
  (quote opened-at)
  (quote settled-at)
  (quote resolved-outcome)
  (quote won)
  (quote pnl)
  (quote status)
  (quote rule-id)
  (quote manifest-id)
  (quote window-kind))

(deftype (quote sim-manifest)
  (quote dataset-hash)
  (quote rule-hash)
  (quote params-json)
  (quote window-from)
  (quote window-to)
  (quote window-kind)
  (quote metrics-json)
  (quote created-at))

(deftype (quote upsets-rule)
  (quote rule-id)
  (quote rule-hash)
  (quote params-json)
  (quote window-kind)
  (quote live)
  (quote manifest-id)
  (quote created-at))

(deftype (quote upsets-resolution)
  (quote market-id)
  (quote outcome)
  (quote resolved-ts)
  (quote fees-bps))

(deftype (quote upsets-tax)
  (quote band)
  (quote lost)
  (quote won))

(define upsets/data-model-types
  (list
    "pm-market"
    "pm-odds"
    "wallet-flow"
    "upsets-wallet"
    "signal"
    "paper-order"
    "sim-manifest"
    "upsets-rule"
    "upsets-resolution"
    "upsets-tax")
  "All typed row schemas declared by package upsets.")

(define upsets/ensure-schema
  (lambda
    ()
    (seq
      (deftype (quote pm-market)
        (quote question) (quote slug) (quote condition-id)
        (quote token-yes) (quote token-no) (quote vol) (quote end)
        (quote status) (quote last-odds) (quote observed-at)
        (quote category) (quote watched) (quote last-odds-ts)
        (quote last-flow-ts) (quote cluster) (quote resolved-ts)
        (quote outcome-won))
      (deftype (quote pm-odds) (quote market-id) (quote ts) (quote p))
      (deftype (quote wallet-flow)
        (quote market-id) (quote wallet) (quote side) (quote usd)
        (quote n) (quote first-ts) (quote last-ts) (quote bucket))
      (deftype (quote upsets-wallet)
        (quote wallet) (quote cluster) (quote realized-pnl)
        (quote total-usd) (quote markets-count) (quote wins)
        (quote losses) (quote updated-at))
      (deftype (quote signal)
        (quote market-id) (quote side) (quote kind) (quote score)
        (quote odds) (quote evidence-json) (quote fired-at)
        (quote rule-id) (quote status))
      (deftype (quote paper-order)
        (quote signal-id) (quote market-id) (quote side) (quote kind)
        (quote entry-odds) (quote size-usd) (quote opened-at)
        (quote settled-at) (quote resolved-outcome) (quote won)
        (quote pnl) (quote status) (quote rule-id) (quote manifest-id)
        (quote window-kind))
      (deftype (quote sim-manifest)
        (quote dataset-hash) (quote rule-hash) (quote params-json)
        (quote window-from) (quote window-to) (quote window-kind)
        (quote metrics-json) (quote created-at))
      (deftype (quote upsets-rule)
        (quote rule-id) (quote rule-hash) (quote params-json)
        (quote window-kind) (quote live) (quote manifest-id)
        (quote created-at))
      (deftype (quote upsets-resolution)
        (quote market-id) (quote outcome) (quote resolved-ts) (quote fees-bps))
      (deftype (quote upsets-tax)
        (quote band) (quote lost) (quote won))
      "ok"))
  "Idempotently ensure all upsets row schemas exist.")

;; ---------------------------------------------------------------------------
;; Scalar, JSON, and list utilities
;; ---------------------------------------------------------------------------

(define upsets/str-or
  (lambda (v d) (if (null? v) d (as-str v))))

(define upsets/num-or
  (lambda (v d)
    (if (null? v)
      d
      (let ((s (string-trim (as-str v))))
        (if (string-eq s "") d (parse-float v))))))

(define upsets/bool-or
  (lambda (v d)
    (if (null? v)
      d
      (let ((s (string-downcase (string-trim (as-str v)))))
        (cond
          ((or (string-eq s "true") (string-eq s "#t") (string-eq s "1")) #t)
          ((or (string-eq s "false") (string-eq s "#f") (string-eq s "0")) #f)
          (else d))))))

(define upsets/json-list-or
  (lambda (v)
    (cond
      ((null? v) (list))
      ((string? v)
        (let ((s (string-trim v)))
          (if (string-eq s "") (list) (json-parse s))))
      (else v))))

(define upsets/max2
  (lambda (a b) (if (> a b) a b)))

(define upsets/min2
  (lambda (a b) (if (< a b) a b)))

(define upsets/clamp
  (lambda (lo hi x) (upsets/max2 lo (upsets/min2 hi x))))

(define upsets/mem-str?
  (lambda (x xs)
    (cond
      ((null? xs) #f)
      ((string-eq (as-str x) (as-str (car xs))) #t)
      (else (upsets/mem-str? x (cdr xs))))))

(define upsets/add-uniq-str
  (lambda (x xs)
    (if (upsets/mem-str? x xs) xs (cons (as-str x) xs))))

(define upsets/uniq-strs
  (lambda (xs)
    (list/foldl
      (lambda (acc x) (upsets/add-uniq-str x acc))
      (list)
      xs)))

(define upsets/insert-by
  (lambda (item sorted cmp)
    (cond
      ((null? sorted) (list item))
      ((cmp item (car sorted)) (cons item sorted))
      (else (cons (car sorted) (upsets/insert-by item (cdr sorted) cmp))))))

(define upsets/sort-by
  (lambda (xs cmp)
    (list/foldl
      (lambda (acc x) (upsets/insert-by x acc cmp))
      (list)
      xs))
  "Insertion sort using comparator (cmp a b) -> #t when a precedes b.")

(define upsets/assoc-get
  (lambda (al key dflt)
    (cond
      ((null? al) dflt)
      ((string-eq (as-str (car (car al))) (as-str key)) (car (cdr (car al))))
      (else (upsets/assoc-get (cdr al) key dflt)))))

(define upsets/assoc-set
  (lambda (al key val)
    (cond
      ((null? al) (list (list (as-str key) val)))
      ((string-eq (as-str (car (car al))) (as-str key))
        (cons (list (as-str key) val) (cdr al)))
      (else (cons (car al) (upsets/assoc-set (cdr al) key val))))))

(define upsets/find-by-id
  (lambda (type-sym row-id)
    (let ((fields (get type-sym (as-str row-id))))
      (if (null? fields)
        ()
        (cons (as-str row-id) fields))))
  "Fetch a single (id . fields) row by primary row id via get (never find-row).")

;; ---------------------------------------------------------------------------
;; Ingest constants and pollers (borge/upsets.borg#ingest)
;; ---------------------------------------------------------------------------

(define upsets/clob "https://clob.polymarket.com")
(define upsets/data-api "https://data-api.polymarket.com")
(define upsets/gamma "https://gamma-api.polymarket.com")
(define upsets/flow-max 5)
(define upsets/min-trade-usd 1)
(define upsets/odds-chunk 200)
(define upsets/poll-pages 2)
(define upsets/watch-max 12)
(define upsets/watch-threshold 0.4)

(define upsets/fetch-json
  (lambda (url)
    (let ((r (http-get url)))
      (if (string-eq (as-str (dict-get r "ok")) "true")
        (json-parse (dict-get r "body"))
        (error
          (string-append
            "upsets/fetch-json: "
            (as-str (dict-get r "err"))
            " "
            (as-str (dict-get r "status")))))))
  "GET url and json-parse the body; raises on transport / non-ok.")

(define upsets/key-side
  (lambda (key) (nth (string-split key "|") 1)))

(define upsets/key-wallet
  (lambda (key) (nth (string-split key "|") 0)))

(define upsets/flow-bucket
  (lambda (ts) (* 3600 (quotient (floor ts) 3600)))
  "Hour bucket start; canonical first-ts for dedupe.")

(define upsets/flow-agg-add
  (lambda (agg key usd ts bucket)
    (cond
      ((null? agg) (list (list key usd 1 bucket ts)))
      ((string-eq (car (car agg)) key)
        (let ((e (car agg)))
          (cons
            (list
              key
              (+ (car (cdr e)) usd)
              (+ 1 (car (cdr (cdr e))))
              (upsets/min2 (car (cdr (cdr (cdr e)))) bucket)
              (upsets/max2 (car (cdr (cdr (cdr (cdr e))))) ts))
            (cdr agg))))
      (else
        (cons
          (car agg)
          (upsets/flow-agg-add (cdr agg) key usd ts bucket)))))
  "Functionally merge one trade into the aggregate list [key usd n first last].")

(define upsets/flow-agg
  (lambda (trades tok-yes agg)
    (if (null? trades)
      agg
      (let ((t (car trades)) (rest (cdr trades)))
        (let ((side-raw (upsets/str-or (dict-get t "side") ""))
              (usd (* (upsets/num-or (dict-get t "size") 0)
                      (upsets/num-or (dict-get t "price") 0))))
          (if (or (not (string-eq side-raw "BUY"))
                  (< usd upsets/min-trade-usd))
            (upsets/flow-agg rest tok-yes agg)
            (let ((oside
                    (if (string-eq (upsets/str-or (dict-get t "asset") "") tok-yes)
                      "YES"
                      "NO"))
                  (wallet
                    (upsets/str-or
                      (dict-get t "pseudonym")
                      (upsets/str-or (dict-get t "proxyWallet") "?")))
                  (ts (floor (upsets/num-or (dict-get t "timestamp") 0))))
              (upsets/flow-agg
                rest
                tok-yes
                (upsets/flow-agg-add
                  agg
                  (string-append wallet "|" oside)
                  usd
                  ts
                  (upsets/flow-bucket ts)))))))))
  "Fold BUY prints into per (wallet|side|hour-bucket) aggregates.")

(define upsets/flow-row-json
  (lambda (mid wallet side usd n first-ts last-ts)
    (string-append
      "{\"market-id\":\"" (json-escape (as-str mid))
      "\",\"wallet\":\"" (json-escape (as-str wallet))
      "\",\"side\":\"" (json-escape (as-str side))
      "\",\"usd\":" (as-str usd)
      ",\"n\":" (as-str n)
      ",\"first-ts\":" (as-str first-ts)
      ",\"last-ts\":" (as-str last-ts)
      ",\"bucket\":" (as-str (upsets/flow-bucket first-ts))
      "}"))
  "Canonical wallet-flow JSON row.")

(define upsets/flow-upsert
  (lambda (mid wallet oside usd n first-ts last-ts)
    (let ((existing
            (find-rows
              (quote wallet-flow)
              "market-id" mid
              "wallet" wallet
              "side" oside
              "first-ts" (as-str first-ts)
              1)))
      (if (null? existing)
        (create
          (quote wallet-flow)
          (upsets/flow-row-json mid wallet oside usd n first-ts last-ts))
        (let ((f (cdr (car existing))))
          (update
            (quote wallet-flow)
            (car (car existing))
            (upsets/flow-row-json
              mid
              wallet
              oside
              (+ usd (upsets/num-or (dict-get f "usd") 0))
              (+ n (upsets/num-or (dict-get f "n") 0))
              first-ts
              (upsets/max2 last-ts (upsets/num-or (dict-get f "last-ts") 0))))))))
  "Upsert one hourly wallet-flow row keyed (market, wallet, side, bucket).")

(define upsets/flow-write
  (lambda (mid agg written)
    (if (null? agg)
      written
      (let ((e (car agg)) (rest (cdr agg)))
        (let ((key (car e))
              (usd (car (cdr e)))
              (n (car (cdr (cdr e))))
              (first-ts (car (cdr (cdr (cdr e)))))
              (last-ts (car (cdr (cdr (cdr (cdr e)))))))
          (seq
            (upsets/flow-upsert
              mid
              (upsets/key-wallet key)
              (upsets/key-side key)
              usd
              n
              first-ts
              last-ts)
            (upsets/flow-write mid rest (+ written 1))))))))

(define upsets/flow-loop
  (lambda (watched idx total)
    (if (or (null? watched) (>= idx upsets/flow-max))
      (string-append "{\"flows\":" (as-str total) "}")
      (let* ((row (car watched))
             (fields (cdr row))
             (cid (upsets/str-or (dict-get fields "condition-id") ""))
             (tok (upsets/str-or (dict-get fields "token-yes") ""))
             (trades
               (upsets/fetch-json
                 (string-append upsets/data-api "/trades?market=" cid "&limit=500")))
             (agg (upsets/flow-agg trades tok (list)))
             (n (upsets/flow-write cid agg 0)))
        (upsets/flow-loop (cdr watched) (+ idx 1) (+ total n))))))

(define upsets/market-record-json
  (lambda (question slug cid tok-yes tok-no vol end status last-odds observed category watched lots flos cluster resolved-ts outcome-won)
    (string-append
      "{\"question\":\"" (json-escape (as-str question))
      "\",\"slug\":\"" (json-escape (as-str slug))
      "\",\"condition-id\":\"" (json-escape (as-str cid))
      "\",\"token-yes\":\"" (json-escape (as-str tok-yes))
      "\",\"token-no\":\"" (json-escape (as-str tok-no))
      "\",\"vol\":" (as-str vol)
      ",\"end\":\"" (json-escape (as-str end))
      "\",\"status\":\"" (json-escape (as-str status))
      "\",\"last-odds\":" (as-str last-odds)
      ",\"observed-at\":" (as-str observed)
      ",\"category\":\"" (json-escape (as-str category))
      "\",\"watched\":" (if watched "true" "false")
      ",\"last-odds-ts\":" (as-str lots)
      ",\"last-flow-ts\":" (as-str flos)
      ",\"cluster\":\"" (json-escape (as-str cluster))
      "\",\"resolved-ts\":" (as-str resolved-ts)
      ",\"outcome-won\":\"" (json-escape (as-str outcome-won))
      "\"}")))

(define upsets/market-json
  (lambda (question slug cid tok-yes tok-no vol end status last-odds observed watched lots flos)
    (upsets/market-record-json
      question slug cid tok-yes tok-no vol end status last-odds observed
      "" watched lots flos "" 0 "")))

(define upsets/market-json-of
  (lambda (fields lots)
    (upsets/market-record-json
      (upsets/str-or (dict-get fields "question") "")
      (upsets/str-or (dict-get fields "slug") "")
      (upsets/str-or (dict-get fields "condition-id") "")
      (upsets/str-or (dict-get fields "token-yes") "")
      (upsets/str-or (dict-get fields "token-no") "")
      (upsets/num-or (dict-get fields "vol") 0)
      (upsets/str-or (dict-get fields "end") "")
      (upsets/str-or (dict-get fields "status") "open")
      (upsets/num-or (dict-get fields "last-odds") 1)
      (upsets/num-or (dict-get fields "observed-at") 0)
      (upsets/str-or (dict-get fields "category") "")
      (upsets/bool-or (dict-get fields "watched") #f)
      lots
      (upsets/num-or (dict-get fields "last-flow-ts") 0)
      (upsets/str-or (dict-get fields "cluster") "")
      (upsets/num-or (dict-get fields "resolved-ts") 0)
      (upsets/str-or (dict-get fields "outcome-won") "")))
  "Rebuild a pm-market payload from existing fields, overriding last-odds-ts.")

(define upsets/odds-row-json
  (lambda (mid ts p)
    (string-append
      "{\"market-id\":\"" (json-escape (as-str mid))
      "\",\"ts\":" (as-str ts)
      ",\"p\":" (as-str p)
      "}")))

(define upsets/odds-scan-max
  (lambda (pts acc)
    (if (null? pts)
      acc
      (upsets/odds-scan-max
        (cdr pts)
        (upsets/max2 acc (parse-float (dict-get (car pts) "t")))))))

(define upsets/odds-write
  (lambda (mid pts last-ts written budget)
    (if (or (null? pts) (<= budget 0))
      written
      (let ((pt (car pts)) (rest (cdr pts)))
        (let ((ts (parse-float (dict-get pt "t")))
              (p (parse-float (dict-get pt "p"))))
          (if (> ts last-ts)
            (seq
              (create (quote pm-odds) (upsets/odds-row-json mid ts p))
              (upsets/odds-write mid rest ts (+ written 1) (- budget 1)))
            (upsets/odds-write mid rest last-ts written budget))))))
  "Write pm-odds rows for points with ts > last-ts (capped by budget).")

(define upsets/poll-odds-market
  (lambda (row)
    (let ((fields (cdr row))
          (mid (as-str (dict-get (cdr row) "condition-id")))
          (tok (as-str (dict-get (cdr row) "token-yes")))
          (last-ts (upsets/num-or (dict-get (cdr row) "last-odds-ts") 0)))
      (let ((hist
              (upsets/fetch-json
                (string-append
                  upsets/clob
                  "/prices-history?market="
                  tok
                  "&interval=max&fidelity=60"))))
        (let ((pts (upsets/json-list-or (dict-get hist "history"))))
          (if (null? pts)
            (cons 0 last-ts)
            (let ((n (upsets/odds-write mid pts last-ts 0 upsets/odds-chunk)))
              (cons n (upsets/odds-scan-max pts last-ts))))))))
  "Fetch hourly history for one watched market; write new points; return (written . max-ts).")

(define upsets/odds-loop
  (lambda (watched total)
    (if (null? watched)
      (string-append "{\"points\":" (as-str total) "}")
      (let* ((row (car watched))
             (fields (cdr row))
             (res (upsets/poll-odds-market row))
             (n (car res))
             (max-ts (cdr res)))
        (seq
          (if (> n 0)
            (update
              (quote pm-market)
              (car row)
              (upsets/market-json-of fields max-ts))
            ())
          (upsets/odds-loop (cdr watched) (+ total n)))))))

(define upsets/upsert-market
  (lambda (m)
    (let ((cid (dict-get m "conditionId"))
          (toks-raw (dict-get m "clobTokenIds")))
      (if (or (null? cid) (null? toks-raw))
        "skip"
        (let ((toks (upsets/json-list-or toks-raw)))
          (if (not (= (length toks) 2))
            "skip"
            (let ((question (upsets/str-or (dict-get m "question") ""))
                  (slug (upsets/str-or (dict-get m "slug") ""))
                  (vol (upsets/num-or (dict-get m "volumeNum") 0))
                  (end (upsets/str-or (dict-get m "endDate") ""))
                  (category (upsets/str-or (dict-get m "category") ""))
                  (prices (upsets/json-list-or (dict-get m "outcomePrices"))))
              (let ((last-odds
                      (if (< (length prices) 2)
                        1
                        (upsets/min2
                          (parse-float (car prices))
                          (parse-float (car (cdr prices))))))
                    (now-ts (now)))
                (let ((watched (< last-odds upsets/watch-threshold))
                      (existing (find-rows (quote pm-market) "condition-id" (as-str cid) 1)))
                  (if (null? existing)
                    (seq
                      (create
                        (quote pm-market)
                        (upsets/market-record-json
                          question slug (as-str cid)
                          (as-str (car toks)) (as-str (car (cdr toks)))
                          vol end "open" last-odds now-ts category watched 0 0 "" 0 ""))
                      "ok")
                    (let ((f (cdr (car existing))))
                      (seq
                        (update
                          (quote pm-market)
                          (car (car existing))
                          (upsets/market-record-json
                            question slug (as-str cid)
                            (as-str (car toks)) (as-str (car (cdr toks)))
                            vol end
                            (upsets/str-or (dict-get f "status") "open")
                            last-odds now-ts
                            (if (string-eq category "") (upsets/str-or (dict-get f "category") "") category)
                            watched
                            (upsets/num-or (dict-get f "last-odds-ts") 0)
                            (upsets/num-or (dict-get f "last-flow-ts") 0)
                            (upsets/str-or (dict-get f "cluster") "")
                            (upsets/num-or (dict-get f "resolved-ts") 0)
                            (upsets/str-or (dict-get f "outcome-won") "")))
                        "ok")))))))))))
  "Upsert one gamma market dict; returns ok | skip.")

(define upsets/poll-loop
  (lambda (ms page seen)
    (if (null? ms)
      (upsets/poll-page (+ page 1) seen)
      (upsets/poll-loop
        (cdr ms)
        page
        (if (string-eq (upsets/upsert-market (car ms)) "ok")
          (+ seen 1)
          seen)))))

(define upsets/poll-page
  (lambda (page seen)
    (if (>= page upsets/poll-pages)
      (string-append "{\"markets\":" (as-str seen) "}")
      (let ((ms
              (upsets/fetch-json
                (string-append
                  upsets/gamma
                  "/markets?closed=false&limit=100&offset="
                  (as-str (* page 100))
                  "&order=volume24hr&ascending=false"))))
        (upsets/poll-loop ms page seen))))
  "Fetch gamma pages of open markets and upsert; recurse to poll-pages.")

(define upsets/poll
  (lambda () (upsets/poll-page 0 0))
  "Discovery tick: gamma open markets -> upsert pm-market rows.")

(define upsets/watched-loop
  (lambda (rs acc n)
    (if (null? rs)
      acc
      (let ((fields (cdr (car rs))) (rest (cdr rs)))
        (if (and (upsets/bool-or (dict-get fields "watched") #f)
                 (string-eq (as-str (dict-get fields "status")) "open")
                 (< n upsets/watch-max))
          (upsets/watched-loop rest (append acc (list (car rs))) (+ n 1))
          (upsets/watched-loop rest acc n))))))

(define upsets/watched-rows
  (lambda () (upsets/watched-loop (rows (quote pm-market) 500) (list) 0))
  "Open watched pm-market rows, capped at watch-max.")

(define upsets/poll-odds
  (lambda () (upsets/odds-loop (upsets/watched-rows) 0))
  "Odds tick: hourly YES prices for watched markets.")

(define upsets/poll-flow
  (lambda () (upsets/flow-loop (upsets/watched-rows) 0 0))
  "Flow tick: data-api trade prints for watched markets -> hourly wallet-flow rows.")

(define upsets/install
  (lambda ()
    (seq
      (schedule "upsets-poll" "*/5 * * * *" "upsets/poll")
      (schedule "upsets-odds" "3 * * * *" "upsets/poll-odds")
      (schedule "upsets-flow" "*/15 * * * *" "upsets/poll-flow")
      (schedules)))
  "Register the three ingest schedules (shipped off until operator runs install).")

;; ---------------------------------------------------------------------------
;; Data-model codecs, upserts, and pure projections (borge/upsets.borg#data-model)
;; ---------------------------------------------------------------------------

(define upsets/upsert-market-record
  (lambda (m)
    (let ((cid (upsets/str-or (dict-get m "condition-id") (upsets/str-or (dict-get m "market-id") ""))))
      (let ((payload
              (upsets/market-record-json
                (upsets/str-or (dict-get m "question") "")
                (upsets/str-or (dict-get m "slug") "")
                cid
                (upsets/str-or (dict-get m "token-yes") "")
                (upsets/str-or (dict-get m "token-no") "")
                (upsets/num-or (dict-get m "vol") 0)
                (upsets/str-or (dict-get m "end") "")
                (upsets/str-or (dict-get m "status") "open")
                (upsets/num-or (dict-get m "last-odds") 0.5)
                (upsets/num-or (dict-get m "observed-at") 0)
                (upsets/str-or (dict-get m "category") "")
                (upsets/bool-or (dict-get m "watched") #t)
                (upsets/num-or (dict-get m "last-odds-ts") 0)
                (upsets/num-or (dict-get m "last-flow-ts") 0)
                (upsets/str-or (dict-get m "cluster") "")
                (upsets/num-or (dict-get m "resolved-ts") 0)
                (upsets/str-or (dict-get m "outcome-won") "")))
            (existing (find-rows (quote pm-market) "condition-id" cid 1)))
        (if (null? existing)
          (create (quote pm-market) payload)
          (update (quote pm-market) (car (car existing)) payload)))))
  "Idempotently create or update one pm-market row by condition-id using find-rows.")

(define upsets/wallet-row-json
  (lambda (wallet cluster realized-pnl total-usd markets-count wins losses updated-at)
    (string-append
      "{\"wallet\":\"" (json-escape (as-str wallet))
      "\",\"cluster\":\"" (json-escape (as-str cluster))
      "\",\"realized-pnl\":" (as-str realized-pnl)
      ",\"total-usd\":" (as-str total-usd)
      ",\"markets-count\":" (as-str markets-count)
      ",\"wins\":" (as-str wins)
      ",\"losses\":" (as-str losses)
      ",\"updated-at\":" (as-str updated-at)
      "}")))

(define upsets/upsert-wallet
  (lambda (w)
    (let ((addr (upsets/str-or (dict-get w "wallet") "")))
      (let ((payload
              (upsets/wallet-row-json
                addr
                (upsets/str-or (dict-get w "cluster") "")
                (upsets/num-or (dict-get w "realized-pnl") 0)
                (upsets/num-or (dict-get w "total-usd") 0)
                (upsets/num-or (dict-get w "markets-count") 0)
                (upsets/num-or (dict-get w "wins") 0)
                (upsets/num-or (dict-get w "losses") 0)
                (upsets/num-or (dict-get w "updated-at") 0)))
            (existing (find-rows (quote upsets-wallet) "wallet" addr 1)))
        (if (null? existing)
          (create (quote upsets-wallet) payload)
          (update (quote upsets-wallet) (car (car existing)) payload)))))
  "Idempotently create or update an upsets-wallet row by wallet using find-rows.")

(define upsets/signal-row-json
  (lambda (mid side kind score odds evidence-json fired-at rule-id status)
    (string-append
      "{\"market-id\":\"" (json-escape (as-str mid))
      "\",\"side\":\"" (json-escape (as-str side))
      "\",\"kind\":\"" (json-escape (as-str kind))
      "\",\"score\":" (as-str score)
      ",\"odds\":" (as-str odds)
      ",\"evidence-json\":\"" (json-escape (as-str evidence-json))
      "\",\"fired-at\":" (as-str fired-at)
      ",\"rule-id\":\"" (json-escape (as-str rule-id))
      "\",\"status\":\"" (json-escape (as-str status))
      "\"}")))

(define upsets/create-signal
  (lambda (sig rule-id status)
    (create
      (quote signal)
      (upsets/signal-row-json
        (upsets/str-or (dict-get sig "market-id") (upsets/str-or (dict-get sig "market_id") ""))
        (upsets/str-or (dict-get sig "side") "YES")
        (upsets/str-or (dict-get sig "kind") "VELOCITY")
        (upsets/num-or (dict-get sig "score") 0)
        (upsets/num-or (dict-get sig "odds") 0)
        (upsets/str-or (dict-get sig "evidence") (upsets/str-or (dict-get sig "evidence-json") "{}"))
        (upsets/num-or (dict-get sig "ts") (upsets/num-or (dict-get sig "fired-at") 0))
        rule-id
        status)))
  "Persist one signal row and return its minted row id.")

(define upsets/paper-order-json
  (lambda (signal-id mid side kind entry-odds size-usd opened-at rule-id manifest-id window-kind)
    (string-append
      "{\"signal-id\":\"" (json-escape (as-str signal-id))
      "\",\"market-id\":\"" (json-escape (as-str mid))
      "\",\"side\":\"" (json-escape (as-str side))
      "\",\"kind\":\"" (json-escape (as-str kind))
      "\",\"entry-odds\":" (as-str entry-odds)
      ",\"size-usd\":" (as-str size-usd)
      ",\"opened-at\":" (as-str opened-at)
      ",\"settled-at\":0"
      ",\"resolved-outcome\":\"\""
      ",\"won\":false"
      ",\"pnl\":0"
      ",\"status\":\"open\""
      ",\"rule-id\":\"" (json-escape (as-str rule-id))
      "\",\"manifest-id\":\"" (json-escape (as-str manifest-id))
      "\",\"window-kind\":\"" (json-escape (as-str window-kind))
      "\"}")))

(define upsets/paper-settled-json
  (lambda (fields resolved-outcome won pnl settled-ts)
    (string-append
      "{\"signal-id\":\"" (json-escape (upsets/str-or (dict-get fields "signal-id") ""))
      "\",\"market-id\":\"" (json-escape (upsets/str-or (dict-get fields "market-id") ""))
      "\",\"side\":\"" (json-escape (upsets/str-or (dict-get fields "side") ""))
      "\",\"kind\":\"" (json-escape (upsets/str-or (dict-get fields "kind") ""))
      "\",\"entry-odds\":" (as-str (upsets/num-or (dict-get fields "entry-odds") 0))
      ",\"size-usd\":" (as-str (upsets/num-or (dict-get fields "size-usd") 0))
      ",\"opened-at\":" (as-str (upsets/num-or (dict-get fields "opened-at") 0))
      ",\"settled-at\":" (as-str settled-ts)
      ",\"resolved-outcome\":\"" (json-escape (as-str resolved-outcome))
      "\",\"won\":" (if won "true" "false")
      ",\"pnl\":" (as-str pnl)
      ",\"status\":\"settled\""
      ",\"rule-id\":\"" (json-escape (upsets/str-or (dict-get fields "rule-id") ""))
      "\",\"manifest-id\":\"" (json-escape (upsets/str-or (dict-get fields "manifest-id") ""))
      "\",\"window-kind\":\"" (json-escape (upsets/str-or (dict-get fields "window-kind") "holdout"))
      "\"}")))

(define upsets/create-paper-order
  (lambda (signal-id mid side kind entry-odds size-usd opened-at rule-id manifest-id window-kind)
    (create
      (quote paper-order)
      (upsets/paper-order-json
        signal-id mid side kind entry-odds size-usd opened-at rule-id manifest-id window-kind)))
  "Create an open paper-order row.")

(define upsets/manifest-row-json
  (lambda (ds-hash rule-hash params-json w-from w-to w-kind metrics-json created-at)
    (string-append
      "{\"dataset-hash\":\"" (json-escape (as-str ds-hash))
      "\",\"rule-hash\":\"" (json-escape (as-str rule-hash))
      "\",\"params-json\":\"" (json-escape (as-str params-json))
      "\",\"window-from\":" (as-str w-from)
      ",\"window-to\":" (as-str w-to)
      ",\"window-kind\":\"" (json-escape (as-str w-kind))
      "\",\"metrics-json\":\"" (json-escape (as-str metrics-json))
      "\",\"created-at\":" (as-str created-at)
      "}")))

(define upsets/create-manifest
  (lambda (ds-hash rule-hash params-json w-from w-to w-kind metrics-json created-at)
    (create
      (quote sim-manifest)
      (upsets/manifest-row-json
        ds-hash rule-hash params-json w-from w-to w-kind metrics-json created-at)))
  "Persist one immutable sim-manifest row.")

(define upsets/rule-row-json
  (lambda (rule-id rule-hash params-json window-kind live manifest-id created-at)
    (string-append
      "{\"rule-id\":\"" (json-escape (as-str rule-id))
      "\",\"rule-hash\":\"" (json-escape (as-str rule-hash))
      "\",\"params-json\":\"" (json-escape (as-str params-json))
      "\",\"window-kind\":\"" (json-escape (as-str window-kind))
      "\",\"live\":" (if live "true" "false")
      ",\"manifest-id\":\"" (json-escape (as-str manifest-id))
      "\",\"created-at\":" (as-str created-at)
      "}")))

(define upsets/resolution-row-json
  (lambda (mid outcome resolved-ts fees-bps)
    (string-append
      "{\"market-id\":\"" (json-escape (as-str mid))
      "\",\"outcome\":\"" (json-escape (as-str outcome))
      "\",\"resolved-ts\":" (as-str resolved-ts)
      ",\"fees-bps\":" (as-str fees-bps)
      "}")))

(define upsets/tax-row-json
  (lambda (band lost won)
    (string-append
      "{\"band\":" (as-str band)
      ",\"lost\":" (as-str lost)
      ",\"won\":" (as-str won)
      "}")))

;; Pure projections over row lists (rows are either (id . fields) pairs or field dicts).

(define upsets/row-fields
  (lambda (r)
    (if (pair? r) (cdr r) r)))

(define upsets/project-watched-markets
  (lambda (market-rows threshold)
    (list/filter
      (lambda (r)
        (let ((f (upsets/row-fields r)))
          (and (string-eq (upsets/str-or (dict-get f "status") "open") "open")
               (or (upsets/bool-or (dict-get f "watched") #f)
                   (< (upsets/num-or (dict-get f "last-odds") 1) threshold)))))
      market-rows))
  "Pure projection: open watched markets.")

(define upsets/project-market-odds
  (lambda (odds-rows mid as-of-ts)
    (let ((pts
            (list/foldl
              (lambda (acc r)
                (let ((f (upsets/row-fields r)))
                  (let ((rmid (upsets/str-or (dict-get f "market-id") ""))
                        (ts (upsets/num-or (dict-get f "ts") 0))
                        (p (upsets/num-or (dict-get f "p") 0)))
                    (if (and (string-eq rmid mid) (<= ts as-of-ts))
                      (cons (list ts p) acc)
                      acc))))
              (list)
              odds-rows)))
      (upsets/sort-by pts (lambda (a b) (< (car a) (car b))))))
  "Pure projection: ascending (ts p) list for mid with ts <= as-of-ts (L-2 no lookahead).")

(define upsets/project-market-flows
  (lambda (flow-rows mid as-of-ts)
    (list/filter
      (lambda (r)
        (let ((f (upsets/row-fields r)))
          (and (string-eq (upsets/str-or (dict-get f "market-id") "") mid)
               (<= (upsets/num-or (dict-get f "last-ts") 0) as-of-ts))))
      flow-rows))
  "Pure projection: wallet-flow rows for mid visible at <= as-of-ts.")

(define upsets/project-wallet-profiles
  (lambda (flow-rows market-rows)
    (let ((mkt-index
            (list/foldl
              (lambda (acc r)
                (let ((f (upsets/row-fields r)))
                  (let ((cid (upsets/str-or (dict-get f "condition-id") (upsets/str-or (dict-get f "id") ""))))
                    (upsets/assoc-set acc cid f))))
              (list)
              market-rows)))
      (let ((by-w
              (list/foldl
                (lambda (acc r)
                  (let* ((f (upsets/row-fields r))
                         (w (upsets/str-or (dict-get f "wallet") "?"))
                         (mid (upsets/str-or (dict-get f "market-id") ""))
                         (side (string-upcase (upsets/str-or (dict-get f "side") "YES")))
                         (usd (upsets/num-or (dict-get f "usd") 0))
                         (cur (upsets/assoc-get acc w (list 0 (list) 0 0 "")))
                         (tot-usd (+ (car cur) usd))
                         (ms (upsets/add-uniq-str mid (nth cur 1)))
                         (wins (nth cur 2))
                         (losses (nth cur 3))
                         (cl (nth cur 4))
                         (mf (upsets/assoc-get mkt-index mid ()))
                         (won-side (if (null? mf) "" (string-upcase (upsets/str-or (dict-get mf "outcome-won") ""))))
                         (m-cl (if (null? mf) "" (upsets/str-or (dict-get mf "cluster") "")))
                         (next-cl (if (string-eq cl "") m-cl cl))
                         (next-w (if (and (not (string-eq won-side "")) (string-eq won-side side)) (+ wins 1) wins))
                         (next-l (if (and (not (string-eq won-side "")) (not (string-eq won-side side))) (+ losses 1) losses)))
                    (upsets/assoc-set acc w (list tot-usd ms next-w next-l next-cl))))
                (list)
                flow-rows)))
        (list/map
          (lambda (entry)
            (let ((w (car entry)) (st (car (cdr entry))))
              (string-append
                "{\"wallet\":\"" (json-escape w)
                "\",\"cluster\":\"" (json-escape (nth st 4))
                "\",\"total-usd\":" (as-str (car st))
                ",\"markets-count\":" (as-str (length (nth st 1)))
                ",\"wins\":" (as-str (nth st 2))
                ",\"losses\":" (as-str (nth st 3))
                "}")))
          by-w))))
  "Pure projection: aggregate wallet-flow + market rows into per-wallet JSON profiles.")

(define upsets/project-ledger-summary
  (lambda (order-rows)
    (let* ((open-cnt
             (count
               (list/filter
                 (lambda (r) (string-eq (upsets/str-or (dict-get (upsets/row-fields r) "status") "") "open"))
                 order-rows)))
           (settled
             (upsets/sort-by
               (list/filter
                 (lambda (r) (string-eq (upsets/str-or (dict-get (upsets/row-fields r) "status") "") "settled"))
                 order-rows)
               (lambda (a b)
                 (< (upsets/num-or (dict-get (upsets/row-fields a) "settled-at") 0)
                    (upsets/num-or (dict-get (upsets/row-fields b) "settled-at") 0)))))
           (n-settled (length settled))
           (wins
             (count
               (list/filter
                 (lambda (r) (upsets/bool-or (dict-get (upsets/row-fields r) "won") #f))
                 settled)))
           (losses (- n-settled wins))
           (stats
             (list/foldl
               (lambda (acc r)
                 (let* ((f (upsets/row-fields r))
                        (pnl (upsets/num-or (dict-get f "pnl") 0))
                        (cum (+ (car acc) pnl))
                        (peak (upsets/max2 (nth acc 1) cum))
                        (dd (upsets/max2 (nth acc 2) (- peak cum))))
                   (list cum peak dd)))
               (list 0.0 0.0 0.0)
               settled))
           (total-pnl (car stats))
           (max-dd (nth stats 2))
           (hit-rate (if (= n-settled 0) 0.0 (/ (* 1.0 wins) n-settled)))
           (expectancy (if (= n-settled 0) 0.0 (/ total-pnl n-settled))))
      (string-append
        "{\"total_orders\":" (as-str (length order-rows))
        ",\"open_count\":" (as-str open-cnt)
        ",\"settled_count\":" (as-str n-settled)
        ",\"wins\":" (as-str wins)
        ",\"losses\":" (as-str losses)
        ",\"hit_rate\":" (as-str hit-rate)
        ",\"total_pnl\":" (as-str total-pnl)
        ",\"expectancy\":" (as-str expectancy)
        ",\"max_drawdown\":" (as-str max-dd)
        "}")))
  "Pure projection: paper-ledger summary metrics from paper-order rows.")

;; ---------------------------------------------------------------------------
;; Premise: 24-72h buyable window, stats, and informed-flow detectors
;; (borge/upsets.borg#premise)
;; ---------------------------------------------------------------------------

(define upsets/detect-window-start-h 24)
(define upsets/detect-window-end-h 72)

(define upsets/window-start-ts
  (lambda (resolved-ts) (- resolved-ts (* upsets/detect-window-end-h 3600)))
  "72h-before-resolution lower bound.")

(define upsets/window-end-ts
  (lambda (resolved-ts) (- resolved-ts (* upsets/detect-window-start-h 3600)))
  "24h-before-resolution upper bound.")

(define upsets/in-buyable-window?
  (lambda (ts end-ts)
    (and (> end-ts 0)
         (<= ts end-ts)
         (>= ts (upsets/window-start-ts end-ts))
         (<= ts (upsets/window-end-ts end-ts))))
  "True iff ts sits in the 24-72h buyable window before end-ts (ignores late at-declaration hours).")

(define upsets/market-decided?
  (lambda (p-yes)
    (>= (upsets/max2 p-yes (- 1.0 p-yes)) 0.95))
  "True when either side already repriced to ~1.0 (>= 0.95).")

(define upsets/market-eligible?
  (lambda (m as-of-ts p-yes)
    (let* ((status (string-downcase (upsets/str-or (dict-get m "status") "open")))
           (res-ts (upsets/num-or (dict-get m "resolved-ts") (upsets/num-or (dict-get m "resolved_ts") 0)))
           (end-ts (upsets/num-or (dict-get m "end-ts") (upsets/num-or (dict-get m "end_ts") res-ts))))
      (and (string-eq status "open")
           (or (<= res-ts 0) (> res-ts as-of-ts))
           (if (> end-ts 0) (upsets/in-buyable-window? as-of-ts end-ts) #t)
           (not (upsets/market-decided? p-yes)))))
  "True when market is open, unresolved at as-of-ts, in the 24-72h window, and not already ~1.0.")

(define upsets/mean
  (lambda (xs)
    (let ((n (length xs)))
      (if (= n 0)
        0.0
        (/ (list/foldl (lambda (a x) (+ a x)) 0.0 xs) (* 1.0 n)))))
  "Arithmetic mean; 0.0 on empty list.")

(define upsets/stdev
  (lambda (xs m)
    (let ((n (length xs)))
      (if (< n 2)
        0.0
        (let ((sq
                (list/foldl
                  (lambda (a x)
                    (let ((d (- x m))) (+ a (* d d))))
                  0.0
                  xs)))
          (sqrt (/ sq (* 1.0 (- n 1))))))))
  "Sample standard deviation (n-1 denominator); 0.0 when n < 2.")

(define upsets/zscore
  (lambda (base x)
    (if (< (length base) 2)
      0.0
      (let* ((m (upsets/mean base))
             (s (upsets/stdev base m)))
        (if (< s 0.000000001)
          0.0
          (/ (- x m) s)))))
  "Standardized z-score of x against trailing baseline.")

(define upsets/trailing-baseline
  (lambda (pts t window-s)
    (if (null? pts)
      (list)
      (let* ((last-pt (nth pts (- (length pts) 1)))
             (last-ts (car last-pt))
             (lo (- t window-s)))
        (list/foldl
          (lambda (acc pt)
            (let ((ts (car pt)) (p (car (cdr pt))))
              (if (and (> ts lo) (< ts last-ts))
                (append acc (list p))
                acc)))
          (list)
          pts))))
  "Strictly trailing odds values in (t - window-s, last-ts); excludes point under test (L-2).")

(define upsets/price-delta
  (lambda (pts t window-s)
    (let ((base (upsets/trailing-baseline pts t window-s)))
      (if (or (null? base) (null? pts))
        ()
        (let ((p-now (car (cdr (nth pts (- (length pts) 1))))))
          (- p-now (upsets/mean base))))))
  "Current price minus trailing baseline mean; nil when baseline absent.")

(define upsets/sum-first-k
  (lambda (xs k)
    (if (or (null? xs) (<= k 0))
      0.0
      (+ (car xs) (upsets/sum-first-k (cdr xs) (- k 1))))))

(define upsets/concentration-topk
  (lambda (usds k)
    (if (or (null? usds) (<= k 0))
      0.0
      (let ((total (list/foldl (lambda (a x) (+ a x)) 0.0 usds)))
        (if (<= total 0.0)
          0.0
          (let ((desc (reverse (sort (list/map (lambda (x) (* 1.0 x)) usds)))))
            (/ (upsets/sum-first-k desc k) total))))))
  "Top-k share of buy-side USD values (0.0 .. 1.0).")

(define upsets/flow-concentration
  (lambda (flows k)
    (let ((by-w
            (list/foldl
              (lambda (acc f)
                (let* ((w (upsets/str-or (dict-get f "wallet") "?"))
                       (u (upsets/num-or (dict-get f "usd") 0))
                       (cur (upsets/assoc-get acc w 0.0)))
                  (upsets/assoc-set acc w (+ cur u))))
              (list)
              flows)))
      (upsets/concentration-topk
        (list/map (lambda (e) (car (cdr e))) by-w)
        k)))
  "Top-k wallet share over a list of flow dicts.")

(define upsets/series-for
  (lambda (view mid)
    (upsets/assoc-get (dict-get view "series") mid (list))))

(define upsets/latest-p
  (lambda (view mid side)
    (let ((pts (upsets/series-for view mid)))
      (if (null? pts)
        ()
        (let ((p (car (cdr (nth pts (- (length pts) 1))))))
          (if (string-eq side "YES") p (- 1.0 p)))))))

(define upsets/cooccur-clusters
  (lambda (flows min-usd)
    (let ((wm
            (list/foldl
              (lambda (acc f)
                (let* ((w (upsets/str-or (dict-get f "wallet") "?"))
                       (m (upsets/str-or (dict-get f "market-id") (upsets/str-or (dict-get f "market_id") "")))
                       (u (upsets/num-or (dict-get f "usd") 0))
                       (k (string-append w "|" m))
                       (cur (upsets/assoc-get acc k 0.0)))
                  (upsets/assoc-set acc k (+ cur u))))
              (list)
              flows)))
      (let ((w-ms
              (list/foldl
                (lambda (acc entry)
                  (let* ((k (car entry))
                         (u (car (cdr entry)))
                         (w (upsets/key-wallet k))
                         (m (upsets/key-side k)))
                    (if (>= u min-usd)
                      (upsets/assoc-set acc w (upsets/add-uniq-str m (upsets/assoc-get acc w (list))))
                      acc)))
                (list)
                wm)))
        (list/filter
          (lambda (e) (>= (length (car (cdr e))) 2))
          w-ms))))
  "Wallets active on >= 2 distinct markets each with >= min-usd.")

(define upsets/make-signal
  (lambda (mid side kind score odds ts evidence-json)
    (list
      (cons "market_id" mid)
      (cons "side" side)
      (cons "kind" kind)
      (cons "score" (* 1.0 score))
      (cons "odds" (* 1.0 odds))
      (cons "ts" (floor ts))
      (cons "evidence" evidence-json))))

(define upsets/detect-velocity
  (lambda (view vp)
    (if (null? vp)
      (list)
      (let ((t (upsets/num-or (dict-get view "t") 0))
            (win (upsets/num-or (dict-get vp "window") 21600))
            (z-min (upsets/num-or (dict-get vp "z") 2.0))
            (min-odds (upsets/num-or (dict-get vp "min_odds") 0.05))
            (max-odds (upsets/num-or (dict-get vp "max_odds") 0.65))
            (min-move (upsets/num-or (dict-get vp "min_move") 0.05))
            (open-ms (dict-get view "open")))
        (list/foldl
          (lambda (acc m)
            (let* ((mid (upsets/str-or (dict-get m "id") (upsets/str-or (dict-get m "condition-id") "")))
                   (pts (upsets/series-for view mid)))
              (if (< (length pts) 6)
                acc
                (let ((p-now (car (cdr (nth pts (- (length pts) 1)))))
                      (base-yes (upsets/trailing-baseline pts t win)))
                  (if (or (< (length base-yes) 5)
                          (not (upsets/market-eligible? m t p-now)))
                    acc
                    (let* ((base-no (list/map (lambda (p) (- 1.0 p)) base-yes))
                           (zy (upsets/zscore base-yes p-now))
                           (mov-y (- p-now (car base-yes)))
                           (p-no (- 1.0 p-now))
                           (zn (upsets/zscore base-no p-no))
                           (mov-n (- p-no (car base-no)))
                           (yes-ok (and (>= p-now min-odds) (<= p-now max-odds)
                                        (>= zy z-min) (>= mov-y min-move)))
                           (no-ok (and (>= p-no min-odds) (<= p-no max-odds)
                                       (>= zn z-min) (>= mov-n min-move))))
                      (cond
                        (yes-ok
                          (cons
                            (upsets/make-signal
                              mid "YES" "VELOCITY" zy p-now t
                              (string-append
                                "{\"z\":" (as-str zy)
                                ",\"odds\":" (as-str p-now)
                                ",\"move\":" (as-str mov-y) "}"))
                            acc))
                        (no-ok
                          (cons
                            (upsets/make-signal
                              mid "NO" "VELOCITY" zn p-no t
                              (string-append
                                "{\"z\":" (as-str zn)
                                ",\"odds\":" (as-str p-no)
                                ",\"move\":" (as-str mov-n) "}"))
                            acc))
                        (else acc))))))))
          (list)
          open-ms))))
  "Velocity anomaly detector over eligible 24-72h open markets.")

(define upsets/detect-concentration
  (lambda (view cp)
    (if (null? cp)
      (list)
      (let ((t (upsets/num-or (dict-get view "t") 0))
            (win (upsets/num-or (dict-get cp "window") 86400))
            (k (floor (upsets/num-or (dict-get cp "topk") 3)))
            (min-share (upsets/num-or (dict-get cp "min_share") 0.24))
            (min-usd (upsets/num-or (dict-get cp "min_usd") 1000.0))
            (min-odds (upsets/num-or (dict-get cp "min_odds") 0.05))
            (max-odds (upsets/num-or (dict-get cp "max_odds") 0.65))
            (open-ms (dict-get view "open"))
            (flows (dict-get view "flows")))
        (list/foldl
          (lambda (acc m)
            (let* ((mid (upsets/str-or (dict-get m "id") (upsets/str-or (dict-get m "condition-id") "")))
                   (p-yes (upsets/latest-p view mid "YES")))
              (if (or (null? p-yes) (not (upsets/market-eligible? m t p-yes)))
                acc
                (let ((m-flows
                        (list/filter
                          (lambda (f)
                            (let ((fm (upsets/str-or (dict-get f "market-id") (upsets/str-or (dict-get f "market_id") "")))
                                  (lts (upsets/num-or (dict-get f "last-ts") (upsets/num-or (dict-get f "last_ts") 0))))
                              (and (string-eq fm mid) (<= lts t) (> lts (- t win)))))
                          flows)))
                  (list/foldl
                    (lambda (acc2 side)
                      (let* ((s-flows
                               (list/filter
                                 (lambda (f) (string-eq (string-upcase (upsets/str-or (dict-get f "side") "")) side))
                                 m-flows))
                             (tot (list/foldl (lambda (u f) (+ u (upsets/num-or (dict-get f "usd") 0))) 0.0 s-flows))
                             (share (upsets/flow-concentration s-flows k))
                             (price (if (string-eq side "YES") p-yes (- 1.0 p-yes))))
                        (if (and (>= tot min-usd) (>= share min-share)
                                 (>= price min-odds) (<= price max-odds))
                          (cons
                            (upsets/make-signal
                              mid side "CONCENTRATION" share price t
                              (string-append
                                "{\"top_k_share\":" (as-str share)
                                ",\"k\":" (as-str k)
                                ",\"total_usd\":" (as-str tot) "}"))
                            acc2)
                          acc2)))
                    acc
                    (list "YES" "NO"))))))
          (list)
          open-ms))))
  "Buy-side concentration detector (top-k wallet share over trailing window).")

(define upsets/detect-ladder
  (lambda (view lp)
    (if (null? lp)
      (list)
      (let* ((t (upsets/num-or (dict-get view "t") 0))
             (win (upsets/num-or (dict-get lp "window") 86400))
             (min-mkts (floor (upsets/num-or (dict-get lp "min_markets") 3)))
             (min-usd (upsets/num-or (dict-get lp "min_usd") 5000.0))
             (min-odds (upsets/num-or (dict-get lp "min_odds") 0.02))
             (max-odds (upsets/num-or (dict-get lp "max_odds") 0.65))
             (flows (dict-get view "flows"))
             (mkt-index (dict-get view "markets_by_id"))
             (wflows
               (list/filter
                 (lambda (f)
                   (let ((lts (upsets/num-or (dict-get f "last-ts") (upsets/num-or (dict-get f "last_ts") 0))))
                     (and (<= lts t) (> lts (- t win)))))
                 flows))
             ;; Aggregate per wallet -> (usd_total, distinct_markets)
             (by-w
               (list/foldl
                 (lambda (acc f)
                   (let* ((w (upsets/str-or (dict-get f "wallet") "?"))
                          (mid (upsets/str-or (dict-get f "market-id") (upsets/str-or (dict-get f "market_id") "")))
                          (u (upsets/num-or (dict-get f "usd") 0))
                          (cur (upsets/assoc-get acc w (list 0.0 (list)))))
                     (upsets/assoc-set
                       acc w (list (+ (car cur) u) (upsets/add-uniq-str mid (car (cdr cur)))))))
                 (list)
                 wflows))
             (sweeps
               (list/filter
                 (lambda (e)
                   (let ((u (car (car (cdr e))))
                         (ms (car (cdr (car (cdr e))))))
                     (and (>= (length ms) min-mkts) (>= u min-usd))))
                 by-w)))
        (list/foldl
          (lambda (acc sweep)
            (let* ((wallet (car sweep))
                   (u-tot (car (car (cdr sweep))))
                   (ms (car (cdr (car (cdr sweep)))))
                   (tags
                     (upsets/uniq-strs
                       (list/foldl
                         (lambda (ts mid)
                           (let ((m (upsets/assoc-get mkt-index mid ())))
                             (if (null? m)
                               ts
                               (let ((cl (upsets/str-or (dict-get m "cluster") "")))
                                 (if (string-eq cl "") ts (cons cl ts))))))
                         (list)
                         ms)))
                   (tag-ok (<= (length tags) 1)))
              (if (not tag-ok)
                acc
                (list/foldl
                  (lambda (acc2 mid)
                    (let ((m (upsets/assoc-get mkt-index mid ())))
                      (if (null? m)
                        acc2
                        (let* ((yes-u
                                 (list/foldl
                                   (lambda (a f)
                                     (let ((fw (upsets/str-or (dict-get f "wallet") ""))
                                           (fm (upsets/str-or (dict-get f "market-id") (upsets/str-or (dict-get f "market_id") "")))
                                           (fs (string-upcase (upsets/str-or (dict-get f "side") ""))))
                                       (if (and (string-eq fw wallet) (string-eq fm mid) (string-eq fs "YES"))
                                         (+ a (upsets/num-or (dict-get f "usd") 0))
                                         a)))
                                   0.0 wflows))
                               (no-u
                                 (list/foldl
                                   (lambda (a f)
                                     (let ((fw (upsets/str-or (dict-get f "wallet") ""))
                                           (fm (upsets/str-or (dict-get f "market-id") (upsets/str-or (dict-get f "market_id") "")))
                                           (fs (string-upcase (upsets/str-or (dict-get f "side") ""))))
                                       (if (and (string-eq fw wallet) (string-eq fm mid) (string-eq fs "NO"))
                                         (+ a (upsets/num-or (dict-get f "usd") 0))
                                         a)))
                                   0.0 wflows))
                               (side (if (>= yes-u no-u) "YES" "NO"))
                               (p-yes (upsets/latest-p view mid "YES"))
                               (price (if (null? p-yes) () (if (string-eq side "YES") p-yes (- 1.0 p-yes)))))
                          (if (and (not (null? p-yes))
                                   (upsets/market-eligible? m t p-yes)
                                   (>= price min-odds)
                                   (<= price max-odds))
                            (cons
                              (upsets/make-signal
                                mid side "LADDER-SWEEP" u-tot price t
                                (string-append
                                  "{\"wallet\":\"" (json-escape wallet)
                                  "\",\"usd\":" (as-str u-tot)
                                  ",\"markets\":" (as-str (length ms)) "}"))
                              acc2)
                            acc2)))))
                  acc
                  ms))))
          (list)
          sweeps))))
  "Correlated outcome-bucket ladder sweep detector.")

(define upsets/detect-sharp
  (lambda (view sp)
    (if (null? sp)
      (list)
      (let* ((t (upsets/num-or (dict-get view "t") 0))
             (min-pnl (upsets/num-or (dict-get sp "min_pnl") 1000.0))
             (min-usd (upsets/num-or (dict-get sp "min_usd") 500.0))
             (max-odds (upsets/num-or (dict-get sp "max_odds") 0.40))
             (mkt-index (dict-get view "markets_by_id"))
             (wpnl (dict-get view "wallet_pnl"))
             (fresh
               (list/filter
                 (lambda (f)
                   (let ((fts (upsets/num-or (dict-get f "first-ts") (upsets/num-or (dict-get f "first_ts") 0)))
                         (lts (upsets/num-or (dict-get f "last-ts") (upsets/num-or (dict-get f "last_ts") 0))))
                     (and (<= lts t) (> fts (- t 3600)))))
                 (dict-get view "flows")))
             (agg
               (list/foldl
                 (lambda (acc f)
                   (let* ((w (upsets/str-or (dict-get f "wallet") "?"))
                          (mid (upsets/str-or (dict-get f "market-id") (upsets/str-or (dict-get f "market_id") "")))
                          (side (string-upcase (upsets/str-or (dict-get f "side") "YES")))
                          (k (string-append w "|" mid "|" side))
                          (cur (upsets/assoc-get acc k 0.0)))
                     (upsets/assoc-set acc k (+ cur (upsets/num-or (dict-get f "usd") 0)))))
                 (list)
                 fresh)))
        (list/foldl
          (lambda (acc e)
            (let* ((parts (string-split (car e) "|"))
                   (w (nth parts 0))
                   (mid (nth parts 1))
                   (side (nth parts 2))
                   (usd (car (cdr e)))
                   (pnl (upsets/num-or (dict-get wpnl w) 0))
                   (m (upsets/assoc-get mkt-index mid ()))
                   (p-yes (if (null? m) () (upsets/latest-p view mid "YES")))
                   (price (if (null? p-yes) () (if (string-eq side "YES") p-yes (- 1.0 p-yes)))))
              (if (and (not (null? m))
                       (not (null? p-yes))
                       (>= pnl min-pnl)
                       (>= usd min-usd)
                       (<= price max-odds)
                       (upsets/market-eligible? m t p-yes))
                (cons
                  (upsets/make-signal
                    mid side "SHARP-ENTRY" pnl price t
                    (string-append
                      "{\"wallet\":\"" (json-escape w)
                      "\",\"pnl\":" (as-str pnl)
                      ",\"fresh_usd\":" (as-str usd) "}"))
                  acc)
                acc)))
          (list)
          agg))))
  "Sharp-wallet fresh entry detector.")

;; ---------------------------------------------------------------------------
;; Parity-contract: deterministic rule engine, L-1 base-rate tax, L-4 gate
;; (borge/upsets.borg#parity-contract)
;; ---------------------------------------------------------------------------

(define upsets/parity-tolerance 0.000001)

(define upsets/parity-ok?
  (lambda (a b tol)
    (<= (abs (- a b)) tol))
  "Determinism check: two engines' metric must match within tolerance.")

(define upsets/velocity-canonical-json
  (lambda (v)
    (if (null? v)
      "null"
      (string-append
        "{\"window\":" (as-str (floor (upsets/num-or (dict-get v "window") 21600)))
        ",\"z\":" (as-str (upsets/num-or (dict-get v "z") 2.0))
        ",\"min_odds\":" (as-str (upsets/num-or (dict-get v "min_odds") 0.05))
        ",\"max_odds\":" (as-str (upsets/num-or (dict-get v "max_odds") 0.65))
        ",\"min_move\":" (as-str (upsets/num-or (dict-get v "min_move") 0.05)) "}"))))

(define upsets/concentration-canonical-json
  (lambda (c)
    (if (null? c)
      "null"
      (string-append
        "{\"window\":" (as-str (floor (upsets/num-or (dict-get c "window") 86400)))
        ",\"topk\":" (as-str (floor (upsets/num-or (dict-get c "topk") 3)))
        ",\"min_share\":" (as-str (upsets/num-or (dict-get c "min_share") 0.24))
        ",\"min_usd\":" (as-str (upsets/num-or (dict-get c "min_usd") 1000.0))
        ",\"min_odds\":" (as-str (upsets/num-or (dict-get c "min_odds") 0.05))
        ",\"max_odds\":" (as-str (upsets/num-or (dict-get c "max_odds") 0.65)) "}"))))

(define upsets/ladder-canonical-json
  (lambda (l)
    (if (null? l)
      "null"
      (string-append
        "{\"window\":" (as-str (floor (upsets/num-or (dict-get l "window") 86400)))
        ",\"min_markets\":" (as-str (floor (upsets/num-or (dict-get l "min_markets") 3)))
        ",\"min_usd\":" (as-str (upsets/num-or (dict-get l "min_usd") 5000.0))
        ",\"min_odds\":" (as-str (upsets/num-or (dict-get l "min_odds") 0.02))
        ",\"max_odds\":" (as-str (upsets/num-or (dict-get l "max_odds") 0.65)) "}"))))

(define upsets/sharp-canonical-json
  (lambda (s)
    (if (null? s)
      "null"
      (string-append
        "{\"min_pnl\":" (as-str (upsets/num-or (dict-get s "min_pnl") 1000.0))
        ",\"min_usd\":" (as-str (upsets/num-or (dict-get s "min_usd") 500.0))
        ",\"max_odds\":" (as-str (upsets/num-or (dict-get s "max_odds") 0.40)) "}"))))

(define upsets/sizing-canonical-json
  (lambda (sz)
    (string-append
      "{\"frac\":" (as-str (upsets/num-or (dict-get sz "frac") 0.02))
      ",\"bankroll\":" (as-str (upsets/num-or (dict-get sz "bankroll") 10000.0))
      ",\"cap\":" (as-str (upsets/num-or (dict-get sz "cap") 500.0))
      ",\"slip_coef\":" (as-str (upsets/num-or (dict-get sz "slip_coef") 0.25))
      ",\"max_slip\":" (as-str (upsets/num-or (dict-get sz "max_slip") 0.15))
      ",\"fees_bps\":" (as-str (upsets/num-or (dict-get sz "fees_bps") 20.0))
      ",\"cooldown\":" (as-str (floor (upsets/num-or (dict-get sz "cooldown") 86400))) "}")))

(define upsets/rule-canonical-json
  (lambda (rule)
    (string-append
      "{\"velocity\":" (upsets/velocity-canonical-json (dict-get rule "velocity"))
      ",\"concentration\":" (upsets/concentration-canonical-json (dict-get rule "concentration"))
      ",\"ladder\":" (upsets/ladder-canonical-json (dict-get rule "ladder"))
      ",\"sharp\":" (upsets/sharp-canonical-json (dict-get rule "sharp"))
      ",\"sizing\":" (upsets/sizing-canonical-json (dict-get rule "sizing")) "}"))
  "Canonical deterministic JSON serialization of a rule dict.")

(define upsets/rule-hash
  (lambda (rule) (sha256 (upsets/rule-canonical-json rule)))
  "SHA-256 over the canonical JSON of a rule (L-5).")

(define upsets/snapshot-canonical-json
  (lambda (snap)
    (json-emit snap))
  "Canonical JSON representation of a snapshot.")

(define upsets/dataset-hash
  (lambda (snap) (sha256 (upsets/snapshot-canonical-json snap)))
  "SHA-256 over canonical snapshot JSON.")

(define upsets/signal-canonical-json
  (lambda (sig)
    (string-append
      "{\"market_id\":\"" (json-escape (upsets/str-or (dict-get sig "market_id") ""))
      "\",\"side\":\"" (json-escape (upsets/str-or (dict-get sig "side") ""))
      "\",\"kind\":\"" (json-escape (upsets/str-or (dict-get sig "kind") ""))
      "\",\"score\":" (as-str (upsets/num-or (dict-get sig "score") 0))
      ",\"odds\":" (as-str (upsets/num-or (dict-get sig "odds") 0))
      ",\"ts\":" (as-str (floor (upsets/num-or (dict-get sig "ts") 0)))
      ",\"evidence\":\"" (json-escape (upsets/str-or (dict-get sig "evidence") "{}"))
      "\"}"))
  "Deterministic canonical JSON for one emitted signal.")

(define upsets/make-as-of-view
  (lambda (markets odds flows wallet-pnl as-of-ts)
    (let* ((open-ms
             (list/filter
               (lambda (m)
                 (let ((st (string-downcase (upsets/str-or (dict-get m "status") "open")))
                       (rts (upsets/num-or (dict-get m "resolved-ts") (upsets/num-or (dict-get m "resolved_ts") 0))))
                   (and (string-eq st "open")
                        (or (<= rts 0) (> rts as-of-ts)))))
               markets))
           (mkt-index
             (list/foldl
               (lambda (acc m)
                 (let ((mid (upsets/str-or (dict-get m "id") (upsets/str-or (dict-get m "condition-id") ""))))
                   (upsets/assoc-set acc mid m)))
               (list)
               markets))
           (series
             (list/foldl
               (lambda (acc o)
                 (let ((mid (upsets/str-or (dict-get o "market-id") (upsets/str-or (dict-get o "market_id") "")))
                       (ts (upsets/num-or (dict-get o "ts") 0))
                       (p (upsets/num-or (dict-get o "p") 0)))
                   (if (<= ts as-of-ts)
                     (upsets/assoc-set
                       acc mid
                       (upsets/sort-by
                         (cons (list ts p) (upsets/assoc-get acc mid (list)))
                         (lambda (a b) (< (car a) (car b)))))
                     acc)))
               (list)
               odds))
           (vis-flows
             (list/filter
               (lambda (f)
                 (let ((lts (upsets/num-or (dict-get f "last-ts") (upsets/num-or (dict-get f "last_ts") 0))))
                   (<= lts as-of-ts)))
               flows)))
      (list
        (cons "t" as-of-ts)
        (cons "open" open-ms)
        (cons "markets_by_id" mkt-index)
        (cons "series" series)
        (cons "flows" vis-flows)
        (cons "wallet_pnl" wallet-pnl))))
  "Build point-in-time as-of view at as-of-ts (all rows ts <= as-of-ts, L-2).")

(define upsets/signal-cmp
  (lambda (a b)
    (let ((sa (upsets/num-or (dict-get a "score") 0))
          (sb (upsets/num-or (dict-get b "score") 0)))
      (if (not (= sa sb))
        (> sa sb)
        (let ((ma (upsets/str-or (dict-get a "market_id") ""))
              (mb (upsets/str-or (dict-get b "market_id") "")))
          (if (not (string-eq ma mb))
            (string<? ma mb)
            (let ((ka (upsets/str-or (dict-get a "kind") ""))
                  (kb (upsets/str-or (dict-get b "kind") "")))
              (if (not (string-eq ka kb))
                (string<? ka kb)
                (string<?
                  (upsets/str-or (dict-get a "side") "")
                  (upsets/str-or (dict-get b "side") "")))))))))
  "Deterministic signal order: score desc, then market_id/kind/side asc.")

(define upsets/eval-rule-at
  (lambda (view rule)
    (let* ((s1 (upsets/detect-velocity view (dict-get rule "velocity")))
           (s2 (upsets/detect-concentration view (dict-get rule "concentration")))
           (s3 (upsets/detect-ladder view (dict-get rule "ladder")))
           (s4 (upsets/detect-sharp view (dict-get rule "sharp")))
           (all (append s1 (append s2 (append s3 s4)))))
      (upsets/sort-by all upsets/signal-cmp)))
  "THE single pure rule evaluation function used by both live evaluation and backtest/holdout replay.")

(define upsets/evaluate-live
  (lambda (markets odds flows wallet-pnl rule now-ts)
    (let ((view (upsets/make-as-of-view markets odds flows wallet-pnl now-ts)))
      (upsets/eval-rule-at view rule)))
  "Live rule evaluation: builds as-of view at now-ts and calls upsets/eval-rule-at.")

(define upsets/next-print
  (lambda (pts t side)
    (if (null? pts)
      ()
      (let* ((pt (car pts))
             (ts (car pt))
             (p (car (cdr pt))))
        (if (> ts t)
          (let ((price (if (string-eq side "YES") p (- 1.0 p))))
            (if (and (> price 0.001) (< price 0.999))
              (list ts price)
              ()))
          (upsets/next-print (cdr pts) t side)))))
  "First print strictly after t on that token (L-2 fill discipline).")

(define upsets/fill-price
  (lambda (p-next size depth-usd sizing)
    (let* ((depth (upsets/max2 depth-usd 500.0))
           (coef (upsets/num-or (dict-get sizing "slip_coef") 0.25))
           (max-slip (upsets/num-or (dict-get sizing "max_slip") 0.15))
           (slip (upsets/min2 max-slip (/ (* coef size) depth))))
      (upsets/min2 0.98 (* p-next (+ 1.0 slip)))))
  "Fill price adjusted by named depth-haircut params (matches fills.ml).")

(define upsets/settle-pnl
  (lambda (entry size won fees-bps)
    (let ((fee (* (/ fees-bps 10000.0) size)))
      (if won
        (- (- (/ size entry) size) fee)
        (- (- 0.0 size) fee))))
  "Settled PnL for one order (matches fills.ml).")

(define upsets/band-of
  (lambda (p)
    (let ((b (* 0.05 (floor (/ p 0.05)))))
      (upsets/clamp 0.0 0.95 b)))
  "0.05-wide odds band lower bound in [0.0, 0.95].")

(define upsets/compute-base-rate-tax
  (lambda (markets odds)
    (let ((mkt-idx
            (list/foldl
              (lambda (acc m)
                (let ((mid (upsets/str-or (dict-get m "id") (upsets/str-or (dict-get m "condition-id") ""))))
                  (upsets/assoc-set acc mid m)))
              (list)
              markets)))
      (let ((bins
              (list/foldl
                (lambda (acc o)
                  (let* ((mid (upsets/str-or (dict-get o "market-id") (upsets/str-or (dict-get o "market_id") "")))
                         (ts (upsets/num-or (dict-get o "ts") 0))
                         (p (upsets/num-or (dict-get o "p") 0.5))
                         (m (upsets/assoc-get mkt-idx mid ())))
                    (if (null? m)
                      acc
                      (let ((rts (upsets/num-or (dict-get m "resolved-ts") (upsets/num-or (dict-get m "resolved_ts") 0)))
                            (won-side (string-upcase (upsets/str-or (dict-get m "outcome-won") (upsets/str-or (dict-get m "outcome_won") "")))))
                        (if (or (string-eq won-side "") (and (> rts 0) (>= ts rts)))
                          acc
                          (let* ((by (as-str (upsets/band-of p)))
                                 (bn (as-str (upsets/band-of (- 1.0 p))))
                                 (cur-y (upsets/assoc-get acc by (list 0 0)))
                                 (acc1
                                   (upsets/assoc-set
                                     acc by
                                     (if (string-eq won-side "YES")
                                       (list (car cur-y) (+ 1 (car (cdr cur-y))))
                                       (list (+ 1 (car cur-y)) (car (cdr cur-y))))))
                                 (cur-n (upsets/assoc-get acc1 bn (list 0 0))))
                            (upsets/assoc-set
                              acc1 bn
                              (if (string-eq won-side "NO")
                                (list (car cur-n) (+ 1 (car (cdr cur-n))))
                                (list (+ 1 (car cur-n)) (car (cdr cur-n)))))))))))
                (list)
                odds)))
        (upsets/sort-by
          (list/map
            (lambda (e)
              (let* ((b (parse-float (car e)))
                     (l (car (car (cdr e))))
                     (w (car (cdr (car (cdr e)))))
                     (n (+ l w))
                     (rate (if (= n 0) 0.0 (/ (* 1.0 l) n))))
                (list (cons "band" b) (cons "lost" l) (cons "won" w) (cons "tax" rate))))
            bins)
          (lambda (a b) (< (upsets/num-or (dict-get a "band") 0) (upsets/num-or (dict-get b "band") 0)))))))
  "L-1 base-rate tax table over 0.05 odds bands across untriggered pre-resolution points.")

(define upsets/band-tax-rate
  (lambda (tax-rows band)
    (let ((hit
            (list/filter
              (lambda (r) (< (abs (- (upsets/num-or (dict-get r "band") -1) band)) 0.001))
              tax-rows)))
      (if (null? hit)
        0.0
        (upsets/num-or (dict-get (car hit) "tax") 0.0))))
  "Lookup base-rate loss probability for one 0.05 odds band.")

(define upsets/holdout-allowed?
  (lambda (prior-manifests ds-hash r-hash window-kind)
    (if (not (string-eq (string-downcase (as-str window-kind)) "holdout"))
      #t
      (let ((dups
              (list/filter
                (lambda (m)
                  (let ((d (upsets/str-or (dict-get m "dataset_hash") (upsets/str-or (dict-get m "dataset-hash") "")))
                        (r (upsets/str-or (dict-get m "rule_hash") (upsets/str-or (dict-get m "rule-hash") "")))
                        (wk (string-downcase (upsets/str-or (dict-get m "window_kind") (upsets/str-or (dict-get m "window-kind") "")))))
                    (and (string-eq d ds-hash)
                         (string-eq r r-hash)
                         (string-eq wk "holdout"))))
                prior-manifests)))
        (null? dups))))
  "L-4: holdout window may be contacted at most once per (dataset_hash, rule_hash).")

(define upsets/collect-event-ts
  (lambda (markets odds flows from-ts to-ts)
    (let* ((ts1
             (list/foldl
               (lambda (acc o)
                 (let ((ts (floor (upsets/num-or (dict-get o "ts") 0))))
                   (if (and (>= ts from-ts) (<= ts to-ts)) (cons ts acc) acc)))
               (list) odds))
           (ts2
             (list/foldl
               (lambda (acc f)
                 (let ((ts (floor (upsets/num-or (dict-get f "last-ts") (upsets/num-or (dict-get f "last_ts") 0)))))
                   (if (and (>= ts from-ts) (<= ts to-ts)) (cons ts acc) acc)))
               ts1 flows))
           (ts3
             (list/foldl
               (lambda (acc m)
                 (let ((ts (floor (upsets/num-or (dict-get m "resolved-ts") (upsets/num-or (dict-get m "resolved_ts") 0)))))
                   (if (and (> ts 0) (>= ts from-ts) (<= ts to-ts)) (cons ts acc) acc)))
               ts2 markets))
           (sorted (upsets/sort-by ts3 (lambda (a b) (< a b)))))
      (list/foldl
        (lambda (acc ts)
          (if (or (null? acc) (not (= ts (car acc))))
            (cons ts acc)
            acc))
        (list)
        (reverse sorted))))
  "Sorted ascending list of unique event timestamps in [from-ts, to-ts].")

(define upsets/execution-ready?
  (lambda (settled-count expectancy base-rate-tax parity-ok)
    (let* ((min-n 30)
           (count-ok (>= settled-count min-n))
           (pos-ok (> expectancy 0.0))
           (tax-ok (> expectancy base-rate-tax))
           (ready (and count-ok pos-ok tax-ok parity-ok))
           (reason
             (cond
               ((not parity-ok) "parity-contract check failed")
               ((not count-ok) "need >= 30 settled holdout signals")
               ((not pos-ok) "holdout expectancy is non-positive")
               ((not tax-ok) "expectancy does not exceed L-1 base-rate tax")
               (else "ready for gated execution review"))))
      (list
        (cons "ready" ready)
        (cons "settled_count" settled-count)
        (cons "min_settled" min-n)
        (cons "expectancy" (* 1.0 expectancy))
        (cons "base_rate_tax" (* 1.0 base-rate-tax))
        (cons "parity_ok" parity-ok)
        (cons "reason" reason))))
  "L-4 execution gate: requires >= 30 settled holdout signals, positive expectancy above L-1 base-rate tax, and parity green.")

(define upsets/replay-snapshot
  (lambda (snap rule prior-manifests)
    (let* ((w-kind (upsets/str-or (dict-get snap "window_kind") (upsets/str-or (dict-get snap "window-kind") "train")))
           (ds-hash (upsets/dataset-hash snap))
           (r-hash (upsets/rule-hash rule)))
      (if (not (upsets/holdout-allowed? prior-manifests ds-hash r-hash w-kind))
        (list (cons "ok" #f) (cons "error" "holdout already contacted by this rule on this dataset"))
        (let* ((markets (upsets/json-list-or (dict-get snap "markets")))
               (odds (upsets/json-list-or (dict-get snap "odds")))
               (flows (upsets/json-list-or (dict-get snap "flows")))
               (from-ts (upsets/num-or (dict-get snap "from") 0))
               (to-ts (upsets/num-or (dict-get snap "to") 0))
               (sizing (dict-get rule "sizing"))
               (frac (upsets/num-or (dict-get sizing "frac") 0.02))
               (bankroll (upsets/num-or (dict-get sizing "bankroll") 10000.0))
               (cap (upsets/num-or (dict-get sizing "cap") 500.0))
               (fees-bps (upsets/num-or (dict-get sizing "fees_bps") 20.0))
               (cooldown (upsets/num-or (dict-get sizing "cooldown") 86400))
               (ord-size (upsets/min2 (* frac bankroll) cap))
               (events (upsets/collect-event-ts markets odds flows from-ts to-ts))
               (full-series
                 (list/foldl
                   (lambda (acc o)
                     (let ((mid (upsets/str-or (dict-get o "market-id") (upsets/str-or (dict-get o "market_id") "")))
                           (ts (upsets/num-or (dict-get o "ts") 0))
                           (p (upsets/num-or (dict-get o "p") 0)))
                       (upsets/assoc-set
                         acc mid
                         (upsets/sort-by
                           (cons (list ts p) (upsets/assoc-get acc mid (list)))
                           (lambda (a b) (< (car a) (car b)))))))
                   (list)
                   odds))
               (init-state
                 (list
                   (cons "signals" (list))
                   (cons "orders" (list))
                   (cons "open" (list))
                   (cons "settled" (list))
                   (cons "unfilled" 0)
                   (cons "cooldown" (list))
                   (cons "settled_mkts" (list))
                   (cons "wallet_pnl" (list))
                   (cons "cum" 0.0)
                   (cons "peak" 0.0)
                   (cons "max_dd" 0.0)))
               (final-st
                 (list/foldl
                   (lambda (st t)
                     ;; 1. Settle any markets resolved <= t
                     (let* ((s-mkts (dict-get st "settled_mkts"))
                            (open-ords (dict-get st "open"))
                            (settled-acc (dict-get st "settled"))
                            (wpnl (dict-get st "wallet_pnl"))
                            (cum (upsets/num-or (dict-get st "cum") 0))
                            (peak (upsets/num-or (dict-get st "peak") 0))
                            (max-dd (upsets/num-or (dict-get st "max_dd") 0))
                            (settle-res
                              (list/foldl
                                (lambda (sacc m)
                                  (let ((mid (upsets/str-or (dict-get m "id") (upsets/str-or (dict-get m "condition-id") "")))
                                        (rts (upsets/num-or (dict-get m "resolved-ts") (upsets/num-or (dict-get m "resolved_ts") 0)))
                                        (won-side (string-upcase (upsets/str-or (dict-get m "outcome-won") (upsets/str-or (dict-get m "outcome_won") "")))))
                                    (if (and (> rts 0) (<= rts t) (not (upsets/mem-str? mid (nth sacc 0))))
                                      (let* ((next-sm (cons mid (nth sacc 0)))
                                             (cur-open (nth sacc 1))
                                             (cur-set (nth sacc 2))
                                             (cur-cum (nth sacc 3))
                                             (cur-peak (nth sacc 4))
                                             (cur-dd (nth sacc 5))
                                             (ord-step
                                               (list/foldl
                                                 (lambda (oacc o)
                                                   (if (and (string-eq (upsets/str-or (dict-get o "market_id") "") mid)
                                                            (<= (upsets/num-or (dict-get o "fill_ts") 0) t))
                                                     (let* ((won (string-eq (upsets/str-or (dict-get o "side") "") won-side))
                                                            (pnl (upsets/settle-pnl
                                                                   (upsets/num-or (dict-get o "entry") 0.5)
                                                                   (upsets/num-or (dict-get o "size") 0)
                                                                   won fees-bps))
                                                            (nc (+ (nth oacc 2) pnl))
                                                            (np (upsets/max2 (nth oacc 3) nc))
                                                            (nd (upsets/max2 (nth oacc 4) (- np nc)))
                                                            (srec (list (cons "order" o) (cons "won" won) (cons "pnl" pnl) (cons "settled_ts" t))))
                                                       (list (nth oacc 0) (cons srec (nth oacc 1)) nc np nd))
                                                     (list (cons o (nth oacc 0)) (nth oacc 1) (nth oacc 2) (nth oacc 3) (nth oacc 4))))
                                                 (list (list) cur-set cur-cum cur-peak cur-dd)
                                                 cur-open)))
                                        (list next-sm (reverse (nth ord-step 0)) (nth ord-step 1) (nth ord-step 2) (nth ord-step 3) (nth ord-step 4)))
                                      sacc)))
                                (list s-mkts open-ords settled-acc cum peak max-dd)
                                markets))
                            (next-s-mkts (nth settle-res 0))
                            (next-open (nth settle-res 1))
                            (next-settled (nth settle-res 2))
                            (next-cum (nth settle-res 3))
                            (next-peak (nth settle-res 4))
                            (next-dd (nth settle-res 5))
                            ;; 2. Evaluate the EXACT same pure rule function on as-of view at t
                            (view (upsets/make-as-of-view markets odds flows wpnl t))
                            (sigs (upsets/eval-rule-at view rule))
                            (cd-map (dict-get st "cooldown"))
                            (sig-acc (dict-get st "signals"))
                            (ord-acc (dict-get st "orders"))
                            (unf (upsets/num-or (dict-get st "unfilled") 0))
                            (sig-step
                              (list/foldl
                                (lambda (a s)
                                  (let* ((mid (upsets/str-or (dict-get s "market_id") ""))
                                         (side (upsets/str-or (dict-get s "side") ""))
                                         (kind (upsets/str-or (dict-get s "kind") ""))
                                         (key (string-append mid "|" side "|" kind))
                                         (last-t (upsets/assoc-get (nth a 0) key -1000000000)))
                                    (if (< (- t last-t) cooldown)
                                      a
                                      (let* ((ncd (upsets/assoc-set (nth a 0) key t))
                                             (nsigs (cons s (nth a 1)))
                                             (m-pts (upsets/assoc-get full-series mid (list)))
                                             (np (upsets/next-print m-pts t side)))
                                        (if (null? np)
                                          (list ncd nsigs (nth a 2) (nth a 3) (+ 1 (nth a 4)))
                                          (let* ((fill-ts (car np))
                                                 (p-next (car (cdr np)))
                                                 (depth
                                                   (list/foldl
                                                     (lambda (da f)
                                                       (let ((fm (upsets/str-or (dict-get f "market-id") (upsets/str-or (dict-get f "market_id") "")))
                                                             (lts (upsets/num-or (dict-get f "last-ts") (upsets/num-or (dict-get f "last_ts") 0))))
                                                         (if (and (string-eq fm mid) (<= lts t) (> lts (- t 86400)))
                                                           (+ da (upsets/num-or (dict-get f "usd") 0))
                                                           da)))
                                                     0.0 flows))
                                                 (entry (upsets/fill-price p-next ord-size depth sizing))
                                                 (ord (list
                                                        (cons "market_id" mid)
                                                        (cons "side" side)
                                                        (cons "kind" kind)
                                                        (cons "signal_ts" t)
                                                        (cons "fill_ts" fill-ts)
                                                        (cons "entry" entry)
                                                        (cons "size" ord-size))))
                                            (list ncd nsigs (cons ord (nth a 2)) (cons ord (nth a 3)) (nth a 4))))))))
                                (list cd-map sig-acc ord-acc next-open unf)
                                sigs)))
                       (list
                         (cons "signals" (nth sig-step 1))
                         (cons "orders" (nth sig-step 2))
                         (cons "open" (nth sig-step 3))
                         (cons "settled" next-settled)
                         (cons "unfilled" (nth sig-step 4))
                         (cons "cooldown" (nth sig-step 0))
                         (cons "settled_mkts" next-s-mkts)
                         (cons "wallet_pnl" wpnl)
                         (cons "cum" next-cum)
                         (cons "peak" next-peak)
                         (cons "max_dd" next-dd))))
                   init-state
                   events))
               (signals (reverse (dict-get final-st "signals")))
               (orders (reverse (dict-get final-st "orders")))
               (settled (reverse (dict-get final-st "settled")))
               (within (list/filter (lambda (o) (<= (upsets/num-or (dict-get o "fill_ts") 0) to-ts)) orders))
               (n-beyond (- (length orders) (length within)))
               (n-settled (length settled))
               (wins (length (list/filter (lambda (s) (upsets/bool-or (dict-get s "won") #f)) settled)))
               (total-pnl (list/foldl (lambda (a s) (+ a (upsets/num-or (dict-get s "pnl") 0))) 0.0 settled))
               (expectancy (if (= n-settled 0) 0.0 (/ total-pnl n-settled)))
               (hit-rate (if (= n-settled 0) 0.0 (/ (* 1.0 wins) n-settled)))
               (avg-entry
                 (if (= (length within) 0)
                   0.0
                   (/ (list/foldl (lambda (a o) (+ a (upsets/num-or (dict-get o "entry") 0))) 0.0 within)
                      (* 1.0 (length within)))))
               (tax-all (upsets/compute-base-rate-tax markets odds))
               (base-loss-avg
                 (if (= (length within) 0)
                   0.0
                   (/ (list/foldl
                        (lambda (a o)
                          (+ a (upsets/band-tax-rate tax-all (upsets/band-of (upsets/num-or (dict-get o "entry") 0.5)))))
                        0.0 within)
                      (* 1.0 (length within)))))
               (base-exp
                 (if (= (length within) 0)
                   0.0
                   (let ((untrig-win (- 1.0 base-loss-avg))
                         (fee (* (/ fees-bps 10000.0) ord-size)))
                     (upsets/max2 0.0
                       (- (* ord-size (- (/ untrig-win (upsets/max2 avg-entry 0.01)) 1.0)) fee)))))
               (readiness
                 (upsets/execution-ready?
                   n-settled
                   expectancy
                   base-exp
                   #t))
               (metrics
                 (list
                   (cons "n_signals" (length signals))
                   (cons "n_filled" (length within))
                   (cons "n_beyond_end" n-beyond)
                   (cons "n_unfilled" (upsets/num-or (dict-get final-st "unfilled") 0))
                   (cons "n_open" (- (length within) n-settled))
                   (cons "n_settled" n-settled)
                   (cons "wins" wins)
                   (cons "hit_rate" hit-rate)
                   (cons "avg_entry" avg-entry)
                   (cons "expectancy" expectancy)
                   (cons "total_pnl" total-pnl)
                   (cons "max_drawdown" (upsets/num-or (dict-get final-st "max_dd") 0))
                   (cons "base_rate_loss" base-loss-avg)
                   (cons "base_rate_tax" base-exp))))
          (list
            (cons "ok" #t)
            (cons "dataset_hash" ds-hash)
            (cons "rule_hash" r-hash)
            (cons "window_kind" w-kind)
            (cons "signals" signals)
            (cons "orders" orders)
            (cons "settled" settled)
            (cons "metrics" metrics)
            (cons "tax_all" tax-all)
            (cons "readiness" readiness))))))
  "Deterministic point-in-time snapshot replay (L-1, L-2, L-4, L-5).")
