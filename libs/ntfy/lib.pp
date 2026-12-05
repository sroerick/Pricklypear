;; package ntfy -- outbound push notifications via ntfy (borge/notify.borg)
;; Sync: scripts/pp-sync.sh status|pull|snapshot

(package ntfy
  (export
    ntfy/config
    ntfy/topic-url
    ntfy/headers-json
    ntfy/headers-json-opts
    ntfy/send
    ntfy/send/click
    ntfy/send/opts))

(define ntfy/config
  (lambda
    ()
    (let
      ((rs (rows (quote ntfy-config) 5)))
      (if
        (null? rs)
        (error
          "ntfy/send: no ntfy-config row — create it (admin): (create 'ntfy-config \"{\\\"url\\\":\\\"https://ntfy.sh\\\",\\\"topic\\\":\\\"<topic>\\\",\\\"site\\\":\\\"https://pricklypear.rocks\\\"}\")")
        (cdr (car rs)))))
  "Load the ntfy-config row (first row of the type — there is exactly one); User_error if absent.")

(define ntfy/trim-trailing-slash
  (lambda
    (s)
    (let
      ((t (string-trim (as-str s))))
      (if
        (string-ends-with? t "/")
        (ntfy/trim-trailing-slash (substring t 0 (- (string-length t) 1)))
        t)))
  "Strip trailing slashes from a base URL.")

(define ntfy/trim-leading-slash
  (lambda
    (s)
    (let
      ((t (string-trim (as-str s))))
      (if
        (string-starts-with? t "/")
        (ntfy/trim-leading-slash (substring t 1 (string-length t)))
        t)))
  "Strip leading slashes from a topic name.")

(define ntfy/topic-url
  (lambda
    (cfg)
    (let
      ((url-f (dict-get cfg "url"))
       (topic-f (dict-get cfg "topic")))
      (let
        ((u (if (null? url-f) "" (ntfy/trim-trailing-slash url-f)))
         (t (if (null? topic-f) "" (ntfy/trim-leading-slash topic-f))))
        (if
          (or (string-eq u "") (string-eq t ""))
          (error "ntfy/send: ntfy-config missing url or topic")
          (string-append u "/" t)))))
  "Build <url>/<topic> from ntfy-config; clean error without leaking topic or token if missing.")

(define ntfy/headers-json-opts
  (lambda
    (title click token priority tags)
    (let
      ((t (if (null? title) "" (as-str title)))
       (p-raw (if (null? priority) "" (string-trim (as-str priority))))
       (c (if (null? click) "" (string-trim (as-str click))))
       (g (if (null? tags) "" (string-trim (as-str tags))))
       (tok (if (null? token) "" (string-trim (as-str token)))))
      (let
        ((p (if (string-eq p-raw "") "default" p-raw)))
        (string-append
          "{\"Title\": \""
          (json-escape t)
          "\", \"Priority\": \""
          (json-escape p)
          "\""
          (if
            (string-eq g "")
            ""
            (string-append ", \"Tags\": \"" (json-escape g) "\""))
          (if
            (string-eq c "")
            ""
            (string-append ", \"Click\": \"" (json-escape c) "\""))
          (if
            (string-eq tok "")
            ""
            (string-append
              ", \"Authorization\": \"Bearer "
              (json-escape tok)
              "\""))
          "}"))))
  "ntfy wire headers: Title, Priority (default), optional Tags, optional Click, optional Bearer Authorization.")

(define ntfy/headers-json
  (lambda
    (title click token)
    (ntfy/headers-json-opts title click token "default" ""))
  "ntfy wire headers: Title, Priority=default, optional Click, optional Authorization.")

(define ntfy/send/opts
  (lambda
    (title body click-url priority tags)
    (let
      ((cfg (ntfy/config)))
      (let
        ((target (ntfy/topic-url cfg))
         (token-f (dict-get cfg "token")))
        (let
          ((token (if (null? token-f) "" (as-str token-f))))
          (http-post
            target
            (ntfy/headers-json-opts title click-url token priority tags)
            (as-str body))))))
  "POST one ntfy message with explicit click-url, priority, and tags; returns the http-post payload dict. Transient network failures RAISE so jobs backoff retries them.")

(define ntfy/send
  (lambda (title body) (ntfy/send/click title body ""))
  "Push a notification with no click target (see ntfy/send/click).")

(define ntfy/send/click
  (lambda
    (title body click-url)
    (ntfy/send/opts title body click-url "default" ""))
  "POST one ntfy message; returns the http-post payload dict (dict-get it for ok/status/err/kind). Transient network failures RAISE — inside jobs the runner's attempts/backoff owns retries.")
