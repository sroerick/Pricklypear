;; package plan -- Unix-style .plan (borge/multi-user.borg#multi-user/user-plan)
;; Sync: scripts/pp-sync.sh status|pull|snapshot

(deftype (quote user-plan) (quote username) (quote body) (quote updated_at))

(define plan/open-space "user-plans"
  "Open data space hosting shared user-plan rows (post-013 broadcast repair).")

(define plan/ensure-space
  (lambda ()
    (if (string-eq (as-str (whoami)) "anonymous")
      #f
      (guard
        (lambda (e) #f)
        (seq
          (if (space-exists? plan/open-space)
            #t
            (space-create plan/open-space (quote open)))
          (guard
            (lambda (e) #f)
            (space-admit (quote user-plan) plan/open-space))
          #t))))
  "Create the shared open user-plans space and admit user-plan (idempotent,
best-effort; mirrors todo/ensure-space). Anonymous is a no-op; space-admit
always runs under guard even when the space already exists so a non-admin
first writer never poisons later admin admission.")

(define plan/all-rows
  (lambda ()
    (list/filter
      (lambda (row)
        (string-eq
          (plan/row-author row)
          (plan/fields-username (plan/row-fields row))))
      (rows-author (quote user-plan) 200)))
  "Retrieve up to 200 verified plan rows where real DB author matches fields.username")

(define plan/clear!
  (lambda () (plan/set! ""))
  "Clear user plan")

(define plan/directory-html
  (lambda
    ()
    (let
      ((xs (plan-list)))
      (if
        (null? xs)
        (html/p*
          (html/attr "class" "muted")
          "No one has set a plan yet.")
        (html/ul "" (html/join (list/map plan/directory-li xs))))))
  "Render plans directory HTML")

(define plan/directory-li
  (lambda
    (pair)
    (let
      ((user (as-str (car pair))) (body (as-str (cdr pair))))
      (html/li
        (html/attr "class" "card")
        (html/join
          (list
            (html/p*
              ""
              (html/a
                (string-append "/u/" user)
                (html/strong user)))
            (html/p body))))))
  "Render plan entry HTML list item")

(define plan/fields-body
  (lambda (fields) (as-str (dict-get fields "body")))
  "Extract plan body from fields")

(define plan/fields-updated
  (lambda
    (fields)
    (let
      ((u (dict-get fields "updated_at")))
      (if (null? u) "" (as-str u))))
  "Extract updated timestamp or empty string")

(define plan/fields-username
  (lambda (fields) (as-str (dict-get fields "username")))
  "Extract plan username from fields")

(define plan/find-row
  (lambda
    (username)
    (let
      ((want (as-str username)))
      (list/foldl
        (lambda
          (acc row)
          (if
            (null? acc)
            (if
              (string-eq
                (plan/fields-username (plan/row-fields row))
                want)
              row
              acc)
            acc))
        ()
        (plan/all-rows))))
  "Find plan row by username")

(define plan/form-html
  (lambda
    (body)
    (html/div
      (html/attr "class" "card")
      (html/join
        (list
          (html/h2 "Your plan (like a Unix .plan file)")
          (html/p*
            (html/attr "class" "muted")
            "Short note other users on this box can read. Examples: shipping macros, out until Thursday.")
          (html/form
            "POST"
            "/plan"
            (html/attrs
              (list
                (html/attr "hx-post" "/plan")
                (html/attr "hx-target" "#plan-main")
                (html/attr "hx-swap" "innerHTML")))
            (html/join
              (list
                (html/label
                  (html/attr "for" "plan-body")
                  "Your plan (like a Unix .plan file)")
                (html/textarea
                  "body"
                  (html/attrs
                    (list
                      (html/attr "id" "plan-body")
                      (html/attr "rows" "4")
                      (html/attr
                        "placeholder"
                        "No plan yet. What are you working on?")))
                  (as-str body))
                (html/button (html/attr "type" "submit") "Save plan"))))))))
  "Render plan entry HTML form")

(define plan/main-html
  (lambda
    ()
    (let
      ((body (plan/mine)))
      (html/div
        (html/attr "id" "plan-main")
        (html/join
          (list (plan/mine-display body) (plan/form-html body))))))
  "Render main plan page")

(define plan/mine
  (lambda () (plan/of (whoami)))
  "Get my own plan")

(define plan/mine-display
  (lambda
    (body)
    (html/div
      (html/attr "class" "card")
      (if
        (blank? body)
        (html/p*
          (html/attr "class" "muted")
          "No plan yet. What are you working on?")
        (html/p body))))
  "Render my plan display card")

(define plan/of
  (lambda
    (username)
    (let
      ((row (plan/find-row username)))
      (if
        (null? row)
        ""
        (plan/fields-body (plan/row-fields row)))))
  "Get another user's plan")

(define plan/page
  (lambda
    ()
    (if
      (string-eq (request-method) "POST")
      (seq
        (plan/set! (request-param "body"))
        (if
          (hx-request?)
          (render-html (plan/main-html))
          (redirect "/plan")))
      (html/page
        (list
          (html/h1 "Plan")
          (html/p*
            (html/attr "class" "muted")
            (string-append "Signed in as " (as-str (whoami))))
          (plan/main-html)
          (html/p* "" (html/a "/plans" "Everyone's plans"))))))
  "Plan page POST handler and HTML")

(define plan/plans-page
  (lambda
    ()
    (html/page
      (list
        (html/h1 "Plans")
        (html/p*
          (html/attr "class" "muted")
          "Who is working on what (Unix .plan directory).")
        (html/p* "" (html/a "/plan" "Edit my plan"))
        (plan/directory-html))))
  "Plans directory page")

(define plan/profile-username
  (lambda ()
    (let ((param-user (as-str (request-param "user"))))
      (if (not (blank? param-user))
        param-user
        (let ((p (as-str (request-path))))
          (if (string-starts-with? p "/u/")
            (substring p 3)
            "")))))
  "Resolve target username from ?user= or /u/:username path")

(define plan/profile-page
  (lambda
    ()
    (let
      ((user (plan/profile-username)))
      (if
        (blank? user)
        (html/page
          (list
            (html/h1 "Profile")
            (html/p*
              (html/attr "class" "muted")
              "Visit /u/<username> or pass ?user=username.")))
        (let*
          ((row (plan/find-row user))
            (body (if (null? row) "" (plan/fields-body (plan/row-fields row))))
            (updated (if (null? row) "" (plan/fields-updated (plan/row-fields row)))))
          (html/page
            (list
              (html/h1 (html/text user))
              (html/p* (html/attr "class" "muted") "Plan (finger)")
              (if
                (blank? body)
                (html/p*
                  (html/attr "class" "muted")
                  "No plan yet. What are you working on?")
                (html/div
                  (html/attr "class" "card")
                  (html/join
                    (list
                      (html/p body)
                      (if (blank? updated)
                        ""
                        (html/p*
                          (html/attr "class" "muted")
                          (string-append "Updated: " (html/text updated))))))))
              (html/p* "" (html/a "/plans" "All plans"))
              (html/p* "" (html/a "/plan" "My plan"))))))))
  "Render /u/:username and /profile?user= finger profile page")

(define plan/row-id
  (lambda (row) (as-str (car row)))
  "Extract row id from a rows-author triple (id author fields)")

(define plan/row-author
  (lambda (row) (as-str (car (cdr row))))
  "Extract real DB author from a rows-author triple (id author fields)")

(define plan/row-fields
  (lambda (row) (car (cdr (cdr row))))
  "Extract fields JSON from a rows-author triple (id author fields)")

(define plan/set!
  (lambda
    (body)
    (let*
      ((user (as-str (whoami)))
        (text (as-str body))
        (ts (as-str (now-iso)))
        (_space (plan/ensure-space))
        (row (plan/find-row user)))
      (if
        (null? row)
        (seq
          (create
            (quote user-plan)
            (dict-set*
              "{}"
              (list
                "username"
                user
                "body"
                text
                "updated_at"
                ts)))
          text)
        (seq
          (update
            (quote user-plan)
            (plan/row-id row)
            (dict-set*
              "{}"
              (list
                "username"
                user
                "body"
                text
                "updated_at"
                ts)))
          text))))
  "Set the current user's own plan in the shared user-plans open space")

;; Public Lisp API (borge/multi-user.borg#multi-user/user-plan).
;; (plan) -> my plan body or ""; (plan body) -> set my plan and return body.
;; Spoof-proof: always writes username=(whoami); no plan-as.

(define plan
  (lambda (&rest args)
    (if (null? args)
      (plan/mine)
      (plan/set! (car args))))
  "Get my plan with 0 args, or set my plan body with 1 arg (always whoami).")

(define plan-of
  (lambda (user) (plan/of user))
  "Get another user's plan body or empty string.")

(define plan-clear
  (lambda () (plan/clear!))
  "Clear my plan body to empty string.")

(define plan-list
  (lambda ()
    (list/filter
      (lambda (pair)
        (not (blank? (cdr pair))))
      (list/map
        (lambda (row)
          (let ((f (plan/row-fields row)))
            (cons (plan/fields-username f) (plan/fields-body f))))
        (plan/all-rows))))
  "Return list of (username . body) pairs for users with non-empty plans.")

(route "/plan" "plan/page")
(route "/plans" "plan/plans-page")
(route "/profile" "plan/profile-page")
