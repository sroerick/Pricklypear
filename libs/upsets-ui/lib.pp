;; package upsets-ui -- read-only private HTML faces for upsets (borge/upsets.borg#control-surface)
;; All routes are private (never public-route) and strictly HTML-escaped via
;; html/text, html/code, html/attr, and html-escape.

(package upsets-ui
  (requires std html upsets)
  (export
    upsets/ui/market-href
    upsets/ui/routes
    upsets/ui/band-label
    upsets/ui/metric-cell
    upsets/ui/sparkline
    upsets/ui/board-table
    upsets/ui/board-partial
    upsets/ui/board-page
    upsets/ui/market-page
    upsets/ui/wallets-page
    upsets/ui/rules-page
    upsets/ui/positions-page))

;; ---------------------------------------------------------------------------
;; Route inventory & escaping helpers
;; ---------------------------------------------------------------------------

(define upsets/ui/market-href
  (lambda (mid)
    (string-append "/upsets/m?mid=" (url-encode (as-str mid))))
  "Canonical read-only drill-down href for a market.")

(define upsets/ui/routes
  (list
    (list "/upsets" "upsets/ui/board-page" "private")
    (list "/upsets/partial" "upsets/ui/board-partial" "private")
    (list "/upsets/m" "upsets/ui/market-page" "private")
    (list "/upsets/wallets" "upsets/ui/wallets-page" "private")
    (list "/upsets/rules" "upsets/ui/rules-page" "private")
    (list "/upsets/positions" "upsets/ui/positions-page" "private"))
  "All upsets UI faces; every route is read-only and private.")

(define upsets/ui/td
  (lambda (v)
    (string-append "<td>" (html/text (as-str v)) "</td>"))
  "HTML-escaped table cell.")

(define upsets/ui/td-code
  (lambda (v)
    (string-append "<td>" (html/code (as-str v)) "</td>"))
  "HTML-escaped monospace table cell.")

(define upsets/ui/band-label
  (lambda (lo lost won)
    (string-append
      "base "
      (as-str lo)
      "-"
      (as-str (+ lo 0.05))
      ": "
      (as-str lost)
      " lost / "
      (as-str won)
      " won"))
  "L-1 band label: observed lost/won split of one 0.05 odds band.")

(define upsets/ui/metric-cell
  (lambda (value band)
    (html/span
      (html/attr "class" "metric")
      (html/join
        (list
          (html/span (html/attr "class" "value") (html/text (as-str value)))
          (html/span (html/attr "class" "band muted") (html/text (as-str band)))))))
  "Metric cell pairing value with its L-1 base-rate band (both escaped).")

;; ---------------------------------------------------------------------------
;; Sparkline (numeric-only polyline; never interpolates unescaped strings)
;; ---------------------------------------------------------------------------

(define upsets/ui/series-lo
  (lambda (pts acc)
    (if (null? pts)
      acc
      (upsets/ui/series-lo
        (cdr pts)
        (upsets/min2 acc (upsets/num-or (car (cdr (car pts))) 0))))))

(define upsets/ui/series-hi
  (lambda (pts acc)
    (if (null? pts)
      acc
      (upsets/ui/series-hi
        (cdr pts)
        (upsets/max2 acc (upsets/num-or (car (cdr (car pts))) 0))))))

(define upsets/ui/spark-points
  (lambda (pts i n lo hi w h)
    (if (null? pts)
      ""
      (let* ((denom-x (upsets/max2 1 (- n 1)))
             (denom-y (upsets/max2 0.000001 (- hi lo)))
             (px (floor (/ (* i w) denom-x)))
             (val (upsets/num-or (car (cdr (car pts))) lo))
             (py (floor (* (- 1.0 (/ (- val lo) denom-y)) h))))
        (string-append
          (as-str px) "," (as-str py) " "
          (upsets/ui/spark-points (cdr pts) (+ i 1) n lo hi w h))))))

(define upsets/ui/sparkline
  (lambda (pts label w h)
    (if (< (length pts) 2)
      (html/p*
        (html/attr "class" "muted")
        (html/text (string-append (as-str label) ": no history yet")))
      (let ((wi (floor (upsets/num-or w 320)))
            (hi (floor (upsets/num-or h 64))))
        (html/join
          (list
            (html/span (html/attr "class" "title") (html/text (as-str label)))
            (string-append
              "<svg class=\"spark\" "
              (html/attr "width" (as-str wi)) " "
              (html/attr "height" (as-str hi)) " "
              (html/attr "viewBox" (string-append "0 0 " (as-str wi) " " (as-str hi)))
              "><polyline fill=\"none\" stroke=\"currentColor\" "
              (html/attr
                "points"
                (upsets/ui/spark-points
                  pts 0 (length pts)
                  (upsets/ui/series-lo pts 1.0)
                  (upsets/ui/series-hi pts 0.0)
                  wi hi))
              "/></svg>"))))))
  "Inline SVG sparkline with escaped labels and numeric-only coordinates.")

(define upsets/ui/points-of-odds
  (lambda (odds-rows)
    (let ((pts
            (list/map
              (lambda (r)
                (let ((f (cdr r)))
                  (list
                    (upsets/num-or (dict-get f "ts") 0)
                    (upsets/num-or (dict-get f "p") 0))))
              odds-rows)))
      (upsets/sort-by pts (lambda (a b) (< (car a) (car b))))))
  "pm-odds rows -> ascending (ts p) points.")

;; ---------------------------------------------------------------------------
;; 1. Signal board (/upsets and /upsets/partial)
;; ---------------------------------------------------------------------------

(define upsets/ui/market-title-map
  (lambda (mkt-rows)
    (list/foldl
      (lambda (acc r)
        (let* ((f (cdr r))
               (cid (upsets/str-or (dict-get f "condition-id") ""))
               (q (upsets/str-or (dict-get f "question") cid))
               (note (upsets/str-or (dict-get f "note") "")))
          (if (string-eq cid "")
            acc
            (cons (list cid q note) acc))))
      (list)
      mkt-rows)))

(define upsets/ui/lookup-market-info
  (lambda (m-map mid)
    (cond
      ((null? m-map) (list mid ""))
      ((string-eq (car (car m-map)) mid) (cdr (car m-map)))
      (else (upsets/ui/lookup-market-info (cdr m-map) mid)))))

(define upsets/ui/signal-row-html
  (lambda (row m-map)
    (let* ((f (cdr row))
           (mid (upsets/str-or (dict-get f "market-id") ""))
           (info (upsets/ui/lookup-market-info m-map mid))
           (title (car info))
           (m-note (car (cdr info)))
           (s-note (upsets/str-or (dict-get f "note") m-note))
           (side (upsets/str-or (dict-get f "side") ""))
           (kind (upsets/str-or (dict-get f "kind") ""))
           (score (upsets/str-or (dict-get f "score") "0"))
           (ev (upsets/str-or (dict-get f "evidence-json") "{}")))
      (string-append
        "<tr>"
        (upsets/ui/td title)
        (upsets/ui/td-code mid)
        (upsets/ui/td side)
        (upsets/ui/td kind)
        (upsets/ui/td score)
        (upsets/ui/td s-note)
        "<td><details><summary>evidence</summary>"
        (html/code ev)
        "</details></td><td>"
        (html/a (upsets/ui/market-href mid) (html/text "drill"))
        "</td></tr>"))))

(define upsets/ui/ranked-signals
  (lambda ()
    (upsets/sort-by
      (rows (quote signal) 200)
      (lambda (a b)
        (> (upsets/num-or (dict-get (cdr a) "score") 0)
           (upsets/num-or (dict-get (cdr b) "score") 0))))))

(define upsets/ui/board-table
  (lambda (signals m-map)
    (if (null? signals)
      (html/p* (html/attr "class" "muted") (html/text "no signals on this branch yet"))
      (string-append
        "<table class=\"grid\"><thead><tr><th>market</th><th>id</th><th>side</th><th>kind</th><th>score</th><th>note</th><th>evidence</th><th></th></tr></thead><tbody>"
        (html/join (list/map (lambda (r) (upsets/ui/signal-row-html r m-map)) signals))
        "</tbody></table>"))))

(define upsets/ui/board-partial
  (lambda ()
    (let ((m-map (upsets/ui/market-title-map (rows (quote pm-market) 500))))
      (upsets/ui/board-table (upsets/ui/ranked-signals) m-map)))
  "Read-only htmx partial for signal board.")

(define upsets/ui/board-page
  (lambda ()
    (let ((m-map (upsets/ui/market-title-map (rows (quote pm-market) 500))))
      (html/page
        (list
          (html/h1 (html/text "Upsets: signal board"))
          (html/p*
            (html/attr "class" "muted")
            (html/text "Read-only private view. Ranked by score; human reviews leads before any action."))
          (html/div
            (html/attrs
              (list
                (html/attr "id" "upsets-board")
                (html/attr "hx-get" "/upsets/partial")
                (html/attr "hx-trigger" "every 30s")
                (html/attr "hx-swap" "innerHTML")))
            (upsets/ui/board-table (upsets/ui/ranked-signals) m-map))))))
  "Read-only private signal board face (/upsets).")

;; ---------------------------------------------------------------------------
;; 2. Market drill-down (/upsets/m)
;; ---------------------------------------------------------------------------

(define upsets/ui/flow-table
  (lambda (mid)
    (let ((flow-rows (find-rows (quote wallet-flow) "market-id" mid 200)))
      (if (null? flow-rows)
        (html/p* (html/attr "class" "muted") (html/text "no wallet flow yet"))
        (string-append
          "<table class=\"grid\"><thead><tr><th>wallet</th><th>side</th><th>usd</th><th>n</th><th>last ts</th></tr></thead><tbody>"
          (html/join
            (list/map
              (lambda (r)
                (let ((f (cdr r)))
                  (string-append
                    "<tr>"
                    (upsets/ui/td-code (upsets/str-or (dict-get f "wallet") "?"))
                    (upsets/ui/td (upsets/str-or (dict-get f "side") ""))
                    (upsets/ui/td (upsets/str-or (dict-get f "usd") "0"))
                    (upsets/ui/td (upsets/str-or (dict-get f "n") "0"))
                    (upsets/ui/td (upsets/str-or (dict-get f "last-ts") "0"))
                    "</tr>")))
              flow-rows))
          "</tbody></table>")))))

(define upsets/ui/related-markets
  (lambda (mid)
    (let ((hits (find-rows (quote pm-market) "condition-id" mid 1)))
      (if (null? hits)
        (html/p* (html/attr "class" "muted") (html/text "market not ingested on this branch"))
        (let ((cluster (upsets/str-or (dict-get (cdr (car hits)) "cluster") "")))
          (if (string-eq cluster "")
            (html/p* (html/attr "class" "muted") (html/text "no co-occurrence cluster yet"))
            (let ((peers (find-rows (quote pm-market) "cluster" cluster 20)))
              (html/join
                (list
                  (html/p*
                    (html/attr "class" "title")
                    (html/text (string-append "related markets (cluster " cluster ")")))
                  (html/join
                    (list/map
                      (lambda (r)
                        (let* ((f (cdr r))
                               (cid (upsets/str-or (dict-get f "condition-id") ""))
                               (q (upsets/str-or (dict-get f "question") cid)))
                          (string-append
                            (html/a (upsets/ui/market-href cid) (html/text q))
                            " ")))
                      peers)))))))))))

(define upsets/ui/market-page
  (lambda ()
    (let* ((mid (as-str (request-param "mid")))
           (hits (find-rows (quote pm-market) "condition-id" mid 1))
           (title
             (if (null? hits)
               mid
               (upsets/str-or (dict-get (cdr (car hits)) "question") mid)))
           (note
             (if (null? hits)
               ""
               (upsets/str-or (dict-get (cdr (car hits)) "note") ""))))
      (html/page
        (list
          (html/h1 (html/text (string-append "Upsets: " title)))
          (if (string-eq note "")
            ""
            (html/p note))
          (upsets/ui/sparkline
            (upsets/ui/points-of-odds (find-rows (quote pm-odds) "market-id" mid 500))
            "pm-odds (YES)"
            320
            64)
          (upsets/ui/flow-table mid)
          (upsets/ui/related-markets mid)))))
  "Read-only private market drill-down face (/upsets/m).")

;; ---------------------------------------------------------------------------
;; 3. Wallets & co-occurrence (/upsets/wallets)
;; ---------------------------------------------------------------------------

(define upsets/ui/wallets-page
  (lambda ()
    (let* ((wallet-rows (rows (quote upsets-wallet) 200))
           (flows (rows (quote wallet-flow) 500))
           (mkts (rows (quote pm-market) 500))
           (projected
             (if (not (null? wallet-rows))
               (list/map (lambda (r) (cdr r)) wallet-rows)
               (upsets/project-wallet-profiles flows mkts))))
      (html/page
        (list
          (html/h1 (html/text "Upsets: wallets"))
          (html/p*
            (html/attr "class" "muted")
            (html/text "Behavioral wallet flow clusters (leads, never verdicts)."))
          (if (null? projected)
            (html/p* (html/attr "class" "muted") (html/text "no wallets recorded yet"))
            (string-append
              "<table class=\"grid\"><thead><tr><th>wallet</th><th>cluster</th><th>total usd</th><th>markets</th><th>wins</th><th>losses</th></tr></thead><tbody>"
              (html/join
                (list/map
                  (lambda (w)
                    (string-append
                      "<tr>"
                      (upsets/ui/td-code (upsets/str-or (dict-get w "wallet") "?"))
                      (upsets/ui/td (upsets/str-or (dict-get w "cluster") ""))
                      (upsets/ui/td (upsets/str-or (dict-get w "total-usd") "0"))
                      (upsets/ui/td (upsets/str-or (dict-get w "markets-count") "0"))
                      (upsets/ui/td (upsets/str-or (dict-get w "wins") "0"))
                      (upsets/ui/td (upsets/str-or (dict-get w "losses") "0"))
                      "</tr>"))
                  projected))
              "</tbody></table>"))))))
  "Read-only private wallet cluster face (/upsets/wallets).")

;; ---------------------------------------------------------------------------
;; 4. Rules & manifest trail (/upsets/rules)
;; ---------------------------------------------------------------------------

(define upsets/ui/rules-page
  (lambda ()
    (let ((rules (rows (quote upsets-rule) 200))
          (manifests (rows (quote sim-manifest) 200)))
      (html/page
        (list
          (html/h1 (html/text "Upsets: rules & manifests"))
          (html/p*
            (html/attr "class" "muted")
            (html/text "Every rule edit is a new manifest; old manifests stay read-only."))
          (if (null? rules)
            (html/p* (html/attr "class" "muted") (html/text "no rules registered yet"))
            (string-append
              "<table class=\"grid\"><thead><tr><th>rule hash</th><th>window</th><th>live</th><th>manifest</th></tr></thead><tbody>"
              (html/join
                (list/map
                  (lambda (r)
                    (let ((f (cdr r)))
                      (string-append
                        "<tr>"
                        (upsets/ui/td-code (upsets/str-or (dict-get f "rule-hash") ""))
                        (upsets/ui/td (upsets/str-or (dict-get f "window-kind") ""))
                        (upsets/ui/td (upsets/str-or (dict-get f "live") "false"))
                        (upsets/ui/td-code (upsets/str-or (dict-get f "manifest-id") ""))
                        "</tr>")))
                  rules))
              "</tbody></table>"))
          (if (null? manifests)
            ""
            (string-append
              "<h2>Manifests</h2><table class=\"grid\"><thead><tr><th>dataset</th><th>rule</th><th>window</th><th>metrics</th></tr></thead><tbody>"
              (html/join
                (list/map
                  (lambda (r)
                    (let ((f (cdr r)))
                      (string-append
                        "<tr>"
                        (upsets/ui/td-code (upsets/str-or (dict-get f "dataset-hash") ""))
                        (upsets/ui/td-code (upsets/str-or (dict-get f "rule-hash") ""))
                        (upsets/ui/td (upsets/str-or (dict-get f "window-kind") ""))
                        (upsets/ui/td-code (upsets/str-or (dict-get f "metrics-json") "{}"))
                        "</tr>")))
                  manifests))
              "</tbody></table>"))))))
  "Read-only private rules and manifest trail face (/upsets/rules).")

;; ---------------------------------------------------------------------------
;; 5. Paper ledger (/upsets/positions)
;; ---------------------------------------------------------------------------

(define upsets/ui/orders-table
  (lambda (order-rows label)
    (if (null? order-rows)
      (html/p*
        (html/attr "class" "muted")
        (html/text (string-append (as-str label) ": none")))
      (html/join
        (list
          (html/p* (html/attr "class" "title") (html/text (as-str label)))
          (string-append
            "<table class=\"grid\"><thead><tr><th>market</th><th>side</th><th>kind</th><th>size</th><th>entry</th><th>status</th><th>pnl</th></tr></thead><tbody>"
            (html/join
              (list/map
                (lambda (r)
                  (let ((f (cdr r)))
                    (string-append
                      "<tr>"
                      (upsets/ui/td-code (upsets/str-or (dict-get f "market-id") ""))
                      (upsets/ui/td (upsets/str-or (dict-get f "side") ""))
                      (upsets/ui/td (upsets/str-or (dict-get f "kind") ""))
                      (upsets/ui/td (upsets/str-or (dict-get f "size-usd") "0"))
                      (upsets/ui/td (upsets/str-or (dict-get f "entry-odds") "0"))
                      (upsets/ui/td (upsets/str-or (dict-get f "status") ""))
                      (upsets/ui/td (upsets/str-or (dict-get f "pnl") "0"))
                      "</tr>")))
                order-rows))
            "</tbody></table>"))))))

(define upsets/ui/positions-page
  (lambda ()
    (let* ((open-orders (find-rows (quote paper-order) "status" "open" 200))
           (settled (find-rows (quote paper-order) "status" "settled" 500))
           (taxes (rows (quote upsets-tax) 20))
           (band-strip
             (html/join
               (list/map
                 (lambda (r)
                   (let ((f (cdr r)))
                     (html/span
                       (html/attr "class" "band muted")
                       (html/text
                         (upsets/ui/band-label
                           (upsets/num-or (dict-get f "band") 0)
                           (upsets/num-or (dict-get f "lost") 0)
                           (upsets/num-or (dict-get f "won") 0))))))
                 taxes)))
           (equity-pts
             (let ((st
                     (list/foldl
                       (lambda (acc r)
                         (let* ((f (cdr r))
                                (ts (upsets/num-or (dict-get f "settled-at") 0))
                                (cum (+ (car acc) (upsets/num-or (dict-get f "pnl") 0))))
                           (list cum (append (car (cdr acc)) (list (list ts cum))))))
                       (list 0.0 (list))
                       settled)))
               (car (cdr st)))))
      (html/page
        (list
          (html/h1 (html/text "Upsets: paper ledger"))
          (html/p*
            (html/attr "class" "muted")
            (html/text "Read-only paper ledger; execution stays gated behind >= 30 settled holdout signals."))
          (html/span
            (html/attr "class" "metric")
            (html/join
              (list
                (html/span
                  (html/attr "class" "value")
                  (html/text (string-append "settled orders " (as-str (length settled)))))
                band-strip)))
          (upsets/ui/sparkline equity-pts "equity curve (cumulative pnl)" 360 72)
          (upsets/ui/orders-table open-orders "open orders")
          (upsets/ui/orders-table settled "settled history")))))
  "Read-only private paper-ledger face (/upsets/positions).")

;; ---------------------------------------------------------------------------
;; Private routes (read-only; NEVER public-route)
;; ---------------------------------------------------------------------------

(route "/upsets" "upsets/ui/board-page" "private")
(route "/upsets/partial" "upsets/ui/board-partial" "private")
(route "/upsets/m" "upsets/ui/market-page" "private")
(route "/upsets/wallets" "upsets/ui/wallets-page" "private")
(route "/upsets/rules" "upsets/ui/rules-page" "private")
(route "/upsets/positions" "upsets/ui/positions-page" "private")
