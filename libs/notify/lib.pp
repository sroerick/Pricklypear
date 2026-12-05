;; package notify -- uniform in-habitat notification feed (borge/notify.borg)
;; Pull-side inbox flow: any package (todo, flashcards, chat, dabar, ...)
;; writes uniform notification rows into the user's garden (data.u.<user>)
;; via (notify title body link) or (notify/from source title body link).
;; Layout chrome contributes an hx-poll unread badge (/partials/notify/badge);
;; /partials/notify/feed serves the chrome-free feed fragment; /notify is the
;; interactive feed route.

(package notify
  (export
    notify
    notify/from
    notify/deliver
    notify/rows
    notify/unread-rows
    notify/unread-count
    notify/mark-read
    notify/mark-all-read
    notify/badge-html
    notify/nav-badge
    notify/badge-route
    notify/safe-link?
    notify/row-html
    notify/feed-fragment
    notify/feed-route
    notify/page)
  (contributes
    (nav notify/nav-badge)))

(deftype (quote notification)
  (quote title)
  (quote body)
  (quote link)
  (quote source)
  (quote read)
  (quote created_at))

(define notify/field
  (lambda
    (row key)
    (let
      ((v (dict-get (cdr row) key)))
      (if (null? v) "" (as-str v))))
  "Read a string field from a (id . fields-json) notification row, empty if absent.")

(define notify/row-read?
  (lambda
    (row)
    (let
      ((v (dict-get (cdr row) "read")))
      (if (null? v) #f (string-eq (as-str v) "true"))))
  "True when notification row has read=true.")

(define notify/row-json
  (lambda
    (source title body link read created-at)
    (string-append
      "{\"title\":\"" (json-escape (as-str title))
      "\",\"body\":\"" (json-escape (as-str body))
      "\",\"link\":\"" (json-escape (as-str link))
      "\",\"source\":\"" (json-escape (as-str source))
      "\",\"read\":" (if read "true" "false")
      ",\"created_at\":\"" (json-escape (as-str created-at))
      "\"}"))
  "Serialize one uniform notification row to JSON.")

(define notify/from
  (lambda
    (source title body link)
    (let
      ((s-raw (if (null? source) "" (string-trim (as-str source))))
       (t-raw (if (null? title) "" (string-trim (as-str title))))
       (b (if (null? body) "" (as-str body)))
       (l (if (null? link) "" (string-trim (as-str link)))))
      (let
        ((src (if (string-eq s-raw "") "habitat" s-raw))
         (t (if (string-eq t-raw "") "(untitled)" t-raw)))
        (create
          (quote notification)
          (notify/row-json src t b l #f (now-iso))))))
  "Write one uniform unread notification row tagged with package source into data.u.<user>; returns the new row id.")

(define notify
  (lambda
    (title body link)
    (notify/from "habitat" title body link))
  "Write one uniform unread notification row into the user's in-habitat feed; returns the new row id.")

(define notify/deliver
  (lambda
    (source title body link)
    (let
      ((id (notify/from source title body link)))
      (seq
        (guard (lambda (e) ()) (ntfy/send/click title body link))
        id)))
  "Write an in-habitat notification row and fan out to ntfy when configured (in-habitat write always lands).")

(define notify/newer?
  (lambda
    (a b)
    (let
      ((ta (notify/field a "created_at"))
       (tb (notify/field b "created_at")))
      (if
        (string-eq ta tb)
        (string>? (as-str (car a)) (as-str (car b)))
        (string>? ta tb))))
  "True when notification row a sorts ahead of b (newest created_at first).")

(define notify/insert-newest
  (lambda
    (row sorted)
    (if
      (null? sorted)
      (list row)
      (if
        (notify/newer? row (car sorted))
        (cons row sorted)
        (cons (car sorted) (notify/insert-newest row (cdr sorted))))))
  "Insert one notification row into a newest-first list.")

(define notify/sort-newest
  (lambda
    (rs)
    (if
      (null? rs)
      (list)
      (notify/insert-newest (car rs) (notify/sort-newest (cdr rs)))))
  "Order uniform notification rows newest-first across all package sources.")

(define notify/rows
  (lambda
    (limit)
    (notify/sort-newest (rows (quote notification) limit)))
  "Fetch the user's notification rows ordered newest-first.")

(define notify/unread-rows
  (lambda
    ()
    (list/filter
      (lambda (r) (not (notify/row-read? r)))
      (notify/rows 100)))
  "Unread notification rows for the current user, newest-first.")

(define notify/unread-count
  (lambda
    ()
    (length (notify/unread-rows)))
  "Count of unread notifications for the current user.")

(define notify/mark-read
  (lambda
    (id)
    (let
      ((rid (if (null? id) "" (string-trim (as-str id)))))
      (if
        (string-eq rid "")
        ()
        (update-field (quote notification) rid "read" "true"))))
  "Mark one notification row read by id.")

(define notify/mark-all-read-loop
  (lambda
    (rs acc)
    (if
      (null? rs)
      acc
      (seq
        (notify/mark-read (car (car rs)))
        (notify/mark-all-read-loop (cdr rs) (+ acc 1)))))
  "Internal helper: mark each notification row in rs read and return count.")

(define notify/mark-all-read
  (lambda
    ()
    (notify/mark-all-read-loop (notify/unread-rows) 0))
  "Mark all unread notifications read for the current user; returns count marked.")

(define notify/badge-html
  (lambda
    (count)
    (let
      ((unread? (> count 0)))
      (html/tag
        "a"
        (html/attrs
          (list
            (html/attr "id" "notify-badge")
            (html/attr "href" "/notify")
            (html/attr
              "class"
              (if unread? "notify-badge notify-badge-unread" "notify-badge"))
            (html/attr "hx-get" "/partials/notify/badge")
            (html/attr "hx-trigger" "every 30s")
            (html/attr "hx-swap" "outerHTML")))
        (html/text
          (if
            unread?
            (string-append "notify (" (as-str count) ")")
            "notify")))))
  "Render the hx-polling unread-count badge fragment (no chrome).")

(define notify/nav-badge
  (lambda
    ()
    (html/tag
      "a"
      (html/attrs
        (list
          (html/attr "id" "notify-badge")
          (html/attr "href" "/notify")
          (html/attr "class" "notify-badge")
          (html/attr "hx-get" "/partials/notify/badge")
          (html/attr "hx-trigger" "load, every 30s")
          (html/attr "hx-swap" "outerHTML")))
      (html/text "notify")))
  "Layout chrome nav contribution: hx-poll unread badge linking to /notify.")

(define notify/badge-route
  (lambda
    ()
    (render-html (notify/badge-html (notify/unread-count))))
  "Fragment route /partials/notify/badge (no chrome) for layout hx-poll.")

(define notify/safe-link?
  (lambda
    (url)
    (let
      ((u (if (null? url) "" (string-trim (as-str url)))))
      (if
        (string-eq u "")
        #f
        (let
          ((lo (string-downcase u)))
          (if
            (string-starts-with? u "/")
            (not (string-starts-with? u "//"))
            (or
              (string-starts-with? lo "http://")
              (string-starts-with? lo "https://")))))))
  "True only for relative paths starting with / (not //) or http(s):// URLs; rejects javascript:, data:, protocol-relative, etc.")

(define notify/row-html
  (lambda
    (row)
    (let
      ((id (as-str (car row)))
       (title (notify/field row "title"))
       (body (notify/field row "body"))
       (link (notify/field row "link"))
       (source (notify/field row "source"))
       (created (notify/field row "created_at"))
       (unread? (not (notify/row-read? row))))
      (html/li
        (html/attr
          "class"
          (if unread? "notify-row notify-unread card" "notify-row card"))
        (html/join
          (list
            (html/div
              (html/attr "class" "notify-row-head")
              (html/join
                (list
                  (html/span
                    (html/attr "class" "notify-source")
                    (html/text
                      (string-append
                        "["
                        (if (string-eq source "") "habitat" source)
                        "] ")))
                  (if
                    (notify/safe-link? link)
                    (html/a (string-trim link) (html/text title))
                    (html/strong title))
                  (if
                    (string-eq created "")
                    ""
                    (html/span
                      (html/attr "class" "muted")
                      (html/text (string-append " · " created)))))))
            (if
              (string-eq body "")
              ""
              (html/p body))
            (if
              unread?
              (html/form
                "POST"
                "/notify"
                (html/attrs
                  (list
                    (html/attr "class" "inline-form")
                    (html/attr "hx-post" "/notify")
                    (html/attr "hx-target" "#notify-feed")
                    (html/attr "hx-swap" "outerHTML")))
                (html/join
                  (list
                    (html/hidden "action" "mark-read")
                    (html/hidden "id" id)
                    (html/button
                      (html/attr "type" "submit")
                      (html/text "Mark read")))))
              ""))))))
  "Render one uniform notification row.")

(define notify/feed-fragment
  (lambda
    ()
    (let
      ((rs (notify/rows 100)))
      (let
        ((unread (length (list/filter (lambda (r) (not (notify/row-read? r))) rs))))
        (html/div
          (html/attrs
            (list
              (html/attr "id" "notify-feed")
              (html/attr "class" "notify-feed")
              (html/attr "hx-get" "/partials/notify/feed")
              (html/attr "hx-trigger" "every 30s")
              (html/attr "hx-swap" "outerHTML")))
          (html/join
            (list
              (html/div
                (html/attr "class" "notify-feed-bar")
                (html/join
                  (list
                    (html/span
                      (html/attr "class" "notify-unread-summary")
                      (html/text
                        (if
                          (> unread 0)
                          (string-append (as-str unread) " unread")
                          "All caught up")))
                    (if
                      (> unread 0)
                      (html/form
                        "POST"
                        "/notify"
                        (html/attrs
                          (list
                            (html/attr "class" "inline-form")
                            (html/attr "hx-post" "/notify")
                            (html/attr "hx-target" "#notify-feed")
                            (html/attr "hx-swap" "outerHTML")))
                        (html/join
                          (list
                            (html/hidden "action" "mark-all-read")
                            (html/button
                              (html/attr "type" "submit")
                              (html/text "Mark all read")))))
                      ""))))
              (if
                (null? rs)
                (html/p* (html/attr "class" "muted") (html/text "No notifications."))
                (html/ul
                  (html/attr "class" "notify-list")
                  (html/join (list/map notify/row-html rs))))))))))
  "Render the uniform pull-side notification feed fragment (no chrome, hx-poll enabled).")

(define notify/feed-route
  (lambda
    ()
    (render-html (notify/feed-fragment)))
  "Fragment route /partials/notify/feed (no chrome) for hx-poll.")

(define notify/handle-post
  (lambda
    ()
    (let
      ((action (let ((a (request-param "action"))) (if (null? a) "" (as-str a)))))
      (seq
        (if
          (string-eq action "mark-read")
          (notify/mark-read (request-param "id"))
          (if
            (string-eq action "mark-all-read")
            (notify/mark-all-read)
            ()))
        (if
          (hx-request?)
          (render-html (notify/feed-fragment))
          (redirect "/notify")))))
  "Handle POST /notify actions (mark-read, mark-all-read).")

(define notify/page
  (lambda
    ()
    (if
      (string-eq (request-method) "POST")
      (notify/handle-post)
      (if
        (hx-request?)
        (render-html (notify/feed-fragment))
        (html/page
          (list
            (html/h1 (html/text "Notifications"))
            (notify/feed-fragment))))))
  "Route handler for /notify: fragment on htmx request, full page otherwise.")

(route "/partials/notify/badge" "notify/badge-route")
(route "/partials/notify/feed" "notify/feed-route")
(route "/notify" "notify/page")
