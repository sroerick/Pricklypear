;; package workout-ksf-cjc -- the first program-as-sub-module.
;; Spec: borge/workout-ksf-cjc.borg. Composes with the core workout lib.
;; Uses defines instead of nested lets for clarity.

(package workout-ksf-cjc
  (export agenda is-ksf get-sets recent next-session cjc-data-js))

(define workout-ksf-cjc/program-name
  (lambda () "KSF — CJC block @ 20kg")
  "Active program title for the KSF CJC 20kg block.")

(define workout-ksf-cjc/target-sets
  (lambda () 60)
  "Target sets per KSF CJC session (60/60 sets = 30 min @ 1 set / 30s).")

(define workout-ksf-cjc/is-ksf
  (lambda (pair)
    (string-eq (as-str (workout/session-program (cdr pair))) "ksf"))
  "True when a (id . fields) session pair belongs to the ksf program.")

(define workout-ksf-cjc/get-sets
  (lambda (session-id)
    (workout/as-int
      (dict-get
        (workout/doc-progress (workout/parse-session-doc session-id))
        "sets_done")))
  "Completed sets_done integer for a KSF session id.")

(define workout-ksf-cjc/recent
  (lambda (n)
    (list/take
      (list/filter workout-ksf-cjc/is-ksf (workout/sessions-sorted))
      n))
  "Up to n most recent KSF sessions, newest first.")

(define workout-ksf-cjc/session-li
  (lambda (pair)
    (let* ((id (car pair))
           (f (cdr pair))
           (date (as-str (workout/session-date f)))
           (sets (workout-ksf-cjc/get-sets id))
           (target (workout-ksf-cjc/target-sets)))
      (html/li ""
        (html/join
          (list
            (html/a (string-append "/workout/session?id=" (as-str id))
              (html/text date))
            (html/text
              (string-append
                " — "
                (as-str sets)
                "/"
                (as-str target)
                " rounds @ 20kg")))))))
  "Compact list item for one KSF CJC session.")

(define workout-ksf-cjc/next-session
  (lambda ()
    (let ((active-id (workout/session-in-progress "ksf"))
          (target (workout-ksf-cjc/target-sets)))
      (if (and (not (null? active-id)) (not (string-eq (as-str active-id) "")))
        (let ((done (workout-ksf-cjc/get-sets active-id)))
          (html/div (html/attr "class" "cjc-next card")
            (html/join
              (list
                (html/h3 "What's next")
                (html/p* ""
                  (html/text
                    (string-append
                      "Session in progress: "
                      (as-str done)
                      "/"
                      (as-str target)
                      " sets @ 20kg (target 60/60).")))
                (html/p* ""
                  (html/a
                    (string-append "/workout/run?id=" (as-str active-id))
                    "Resume KSF run"))))))
        (let ((latest (workout-ksf-cjc/recent 1)))
          (html/div (html/attr "class" "cjc-next card")
            (html/join
              (list
                (html/h3 "What's next")
                (if (null? latest)
                  (html/p* ""
                    (html/text
                      "Next session: KSF — CJC block @ 20kg, target 60/60 sets (30 min, 1 set every 30s)."))
                  (let* ((pair (car latest))
                         (last-date (as-str (workout/session-date (cdr pair))))
                         (last-sets (workout-ksf-cjc/get-sets (car pair))))
                    (html/p* ""
                      (html/text
                        (if (>= last-sets target)
                          (string-append
                            "Cleared 60/60 on " last-date
                            " — next session: KSF CJC @ 20kg (target 60/60 sets).")
                          (string-append
                            "Next session: KSF CJC @ 20kg — target 60/60 sets (last: "
                            (as-str last-sets) "/" (as-str target)
                            " on " last-date ").")))))))))))))
  "Render the what's-next block from in-progress state or session history.")

(define workout-ksf-cjc/cjc-data-js
  (lambda ()
    (workout/join-csv
      (list/map
        (lambda (pair)
          (string-append
            (as-str (workout/session-date (cdr pair)))
            ":"
            (as-str (workout-ksf-cjc/get-sets (car pair)))))
        (reverse (workout-ksf-cjc/recent 999)))))
  "Chronological date:sets CSV string for the CJC rounds chart.")

(define workout-ksf-cjc/agenda
  (lambda ()
    (let ((recent-rows (workout-ksf-cjc/recent 8)))
      (html/page
        (list
          (html/h2 (html/text (workout-ksf-cjc/program-name)))
          (html/p* (html/attr "class" "muted")
            (html/text
              "Current program: KSF — CJC block @ 20kg. Target: 60/60 sets (30 min, long-cycle clean-jerk-clean)."))
          (workout-ksf-cjc/next-session)
          (html/h3 "Recent sessions")
          (html/tag "ul" (html/attr "class" "cjc-recent")
            (if (null? recent-rows)
              (html/li (html/attr "class" "muted")
                (html/text "No KSF sessions logged yet."))
              (html/join (list/map workout-ksf-cjc/session-li recent-rows))))
          (html/h3 "Rounds per session")
          (html/div (html/attr "style" "max-width:720px;margin:1em 0")
            (html/tag "canvas" (html/attr "id" "cjcChart") ""))
          (html/tag "script"
            (html/attr "src" "https://cdn.jsdelivr.net/npm/chart.js@4.4.1")
            "")
          (html/tag "script" ""
            (string-append
              "var raw=\"" (string-replace (json-escape (workout-ksf-cjc/cjc-data-js)) "<" "\\u003c") "\";"
              "var pts=raw?raw.split(',').map(function(s){var p=s.split(':');return[p[0],parseInt(p[1],10)||0];}):[];"
              "var c=document.getElementById('cjcChart');"
              "if(c&&typeof Chart!=='undefined'){new Chart(c,{type:'line',data:{labels:pts.map(function(x){return x[0];}),"
              "datasets:[{label:'CJC rounds (target 60/60)',data:pts.map(function(x){return x[1];}),"
              "borderColor:'#2a7',tension:.3}]},options:{scales:{y:{beginAtZero:true,suggestedMax:60}}}});}"))
          (html/p* (html/attr "class" "cjc-actions")
            (html/join
              (list
                (html/a "/workout/log" "Log workout")
                (html/text " · ")
                (html/a "/workout/chart" "All-sets chart")
                (html/text " · ")
                (html/a "/workout" (html/text "<- Workout home")))))))))
  "KSF CJC 20kg agenda page: current program, what's next, recent 8 sessions, chart, and log links.")

(route "/workout/cjc" "workout-ksf-cjc/agenda" "private")
