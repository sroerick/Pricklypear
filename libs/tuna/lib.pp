;; libs/tuna/lib.pp -- FED3 PP-half: thin PP client over tuna's host API.
;;
;; tuna = the tree substrate at pricklypear.club (repo wyo/tuna; book
;; tuna.borg + borg/*.borg). This client implements the PP half of FED3
;; (tuna/borg/federation.borg#federation/phases):
;;   - Tree surface: get/put/cas/list/log/state + ns/fork.
;;   - Bearer parity (v1): identity-mapped provisioning resolved strictly by
;;     calling identity ((current-actor) / (whoami)), never shared or forged.
;;   - Fed surface (v1): fed-value / fed-ops / fed-apply with strict
;;     rehash-verify-and-reject (Base-243 Tpack sha256 for trees, base64-decode
;;     + sha256 for bytes, per-row prev_hash + op_concat sha256 for ops).
;;
;; LAW (borg/federation.borg FED3, pre-registered failure 3): the library
;; NEVER sets actor fields on writes. tuna derives the actor from the bearer
;; token, so a bridge write is always attributed to the identity that owns the
;; bearer. Nothing here can forge attribution, by construction.
;;
;; LAW (FED1/FED2 rehash-verify-and-reject): every fetched value and ops
;; window is independently rehashed and chain-verified in PP before returning.
;; Any digest mismatch, broken op_hash link, unknown kind, or unverified flag
;; raises loudly and is never absorbed.

;; -- schema + config + transport ----------------------------------------

(define tuna/credential-declared
  (if
    (null? (type-fields (quote tuna-credential)))
    (deftype
      (quote tuna-credential)
      (quote identity)
      (quote base)
      (quote bearer))
    "tuna-credential ok"))

(define tuna/cfg
  (lambda (base bearer)
    "Config for the tuna prims: {base, bearer}. base like
https://pricklypear.club (no trailing slash); bearer is a tuna identity
token. Pure: callers pass the cfg to every call; nothing here is stored."
    (dict-set* "{}"
               (list "base" (as-str base) "bearer" (as-str bearer)))))

(define tuna/check
  (lambda (tag r)
    "Transport + tuna envelope discipline. The http result dict carries
ok/status/body/err: a transport failure raises with tag + err + status; a
delivered body parses as JSON and raises if tuna answered {error: ...}
(j_err paths, including the 409 CAS conflict). Returns tuna's parsed body."
    (if (string-eq (as-str (dict-get r "ok")) "true")
        (let ((j (json-parse (dict-get r "body"))))
          (if (null? j)
              (error (string-append "tuna " tag ": bad body HTTP "
                                    (as-str (dict-get r "status")) " - "
                                    (as-str (dict-get r "err"))))
              (if (null? (dict-get j "error"))
                  j
                  (error (string-append "tuna " tag ": HTTP "
                                        (as-str (dict-get r "status")) " - "
                                        (as-str (dict-get j "error")))))))
        (error (string-append "tuna " tag ": "
                              (as-str (dict-get r "err")) " HTTP "
                              (as-str (dict-get r "status")))))))

(define tuna/url
  (lambda (cfg path)
    "Absolute tuna URL for an API path."
    (string-append (dict-get cfg "base") path)))

(define tuna/headers
  (lambda (cfg)
    "Headers JSON for bearer-authed tuna calls."
    (string-append "{\"Content-Type\": \"application/json\", \"Authorization\": \"Bearer "
                   (json-escape (dict-get cfg "bearer"))
                   "\"}")))

(define tuna/get
  (lambda (cfg path)
    "Bearer GET an API path (query string included in path; prefixes must
be URL-safe - tuna prefixes are lowercase alnum + dots)."
    (tuna/check path (http-get (tuna/url cfg path) (tuna/headers cfg)))))

(define tuna/post
  (lambda (cfg path body)
    "Bearer POST a JSON body string to an API path."
    (tuna/check path (http-post (tuna/url cfg path) (tuna/headers cfg) body))))

;; -- tree surface (POST bodies; tuna answers bare JSON) ------------------

(define tuna/tree-get
  (lambda (cfg path)
    "Read one path: {path, value_ternary, value_hash, version, owner}.
A missing path raises (tuna journals the failed read - denials surface,
never drop)."
    (tuna/post cfg "/api/tree/get"
               (string-append "{\"path\":\"" (json-escape path) "\"}"))))

(define tuna/tree-put
  (lambda (cfg path value-ternary)
    "Unconditional put of a canonical ternary value: 201 ->
{path, version, value_hash}. value_ternary must be tuna-canonical
complete-tree ternary ('0' leaf / '1<child>' / '2<left><right>'; '20' is
a parse error at offset 2, not a value)."
    (tuna/post cfg "/api/tree/put"
               (string-append "{\"path\":\"" (json-escape path)
                              "\",\"value_ternary\":\"" (json-escape value-ternary)
                              "\"}"))))

(define tuna/tree-cas
  (lambda (cfg path value-ternary expected-version)
    "Compare-and-swap on the path version: 201 -> {path, version,
value_hash}; a moved head raises with tuna's 409 'tree put conflict:
version mismatch' (the denial is journaled by tuna)."
    (tuna/post cfg "/api/tree/put"
               (string-append "{\"path\":\"" (json-escape path)
                              "\",\"value_ternary\":\"" (json-escape value-ternary)
                              "\",\"expected_version\":" (as-str expected-version)
                              "}"))))

(define tuna/tree-list
  (lambda (cfg prefix)
    "Entries under a prefix (tuna default limit 1000): {entries:
[{path, value_hash, version, owner, updated_at}]}."
    (tuna/post cfg "/api/tree/list"
               (string-append "{\"prefix\":\"" (json-escape prefix) "\"}"))))

(define tuna/tree-log
  (lambda (cfg prefix)
    "Ops chain for a prefix: {ops: [{seq, path, op, value_hash,
prev_version, version, actor, ts, op_hash}]}. Clients fold ops (rewind
surface); every row's actor is the true caller."
    (tuna/get cfg (string-append "/api/tree/log?prefix=" prefix))))

(define tuna/tree-state
  (lambda (cfg prefix)
    "Folded state under a prefix: {prefix, at_seq, entries: [{path,
value_hash, version}]}."
    (tuna/get cfg (string-append "/api/tree/state?prefix=" prefix))))

(define tuna/ns-fork
  (lambda (cfg src dst)
    "Copy a whole namespace prefix to another: 201 -> {src, dst, copied}."
    (tuna/post cfg "/api/ns/fork"
               (string-append "{\"src\":\"" (json-escape src)
                              "\",\"dst\":\"" (json-escape dst) "\"}"))))

;; -- v1 bearer parity (identity-mapped provisioning by calling identity) -

(define tuna/caller-identity
  (lambda ()
    "Effective calling identity for FED3 attribution: (current-actor)
(delegated agent identity if delegated, else (whoami)). Refuses empty or
anonymous callers; never accepts a caller-supplied actor override."
    (let ((id (as-str (current-actor))))
      (if (or (string-eq id "") (string-eq id "anonymous"))
          (error "tuna bearer parity: anonymous caller has no tuna identity")
          id))))

(define tuna/cfg-from-map
  (lambda (base token-map)
    "Resolve a tuna cfg for the calling identity from an identity-keyed
map ({identity: bearer}). Refuses unprovisioned callers and never falls
back to another identity's bearer."
    (let ((id (tuna/caller-identity)))
      (let ((tok (dict-get token-map id)))
        (if (or (null? tok) (string-eq (as-str tok) ""))
            (error (string-append "tuna bearer parity: no bearer provisioned for identity " id))
            (dict-set* "{}"
                       (list "base" (as-str base)
                             "bearer" (as-str tok)
                             "identity" id)))))))

(define tuna/find-caller-cred
  (lambda (id)
    "Return the caller's own (id author fields) triple for 'tuna-credential
matching identity=id, filtering strictly by verified DB author == (whoami).
Returns nil if none. Never trusts a row written by another author."
    (let ((owner (as-str (whoami)))
          (rows (find-rows-author (quote tuna-credential) "identity" id)))
      (let ((own (list/filter
                   (lambda (r) (string-eq (as-str (nth r 1)) owner))
                   rows)))
        (if (null? own) () (car own))))))

(define tuna/cfg-bind!
  (lambda (base bearer)
    "Bind the calling identity's 1:1 tuna bearer in its own PP data
compartment (row type 'tuna-credential, keyed by (tuna/caller-identity)
and verified DB author == (whoami)). Refuses anonymous callers or empty
base/bearer."
    (let ((id (tuna/caller-identity))
          (b (as-str base))
          (t (as-str bearer)))
      (if (or (string-eq b "") (string-eq t ""))
          (error "tuna cfg-bind!: base and bearer must be non-empty")
          (let ((body (dict-set* "{}"
                                 (list "identity" id "base" b "bearer" t)))
                (existing (tuna/find-caller-cred id)))
            (if (null? existing)
                (create (quote tuna-credential) body)
                (update (quote tuna-credential) (car existing) body)))))))

(define tuna/cfg-for-caller
  (lambda ()
    "Resolve the calling identity's provisioned {base, bearer, identity}
from PP's store ('tuna-credential row where identity == caller AND
verified DB author == (whoami)). Raises if unprovisioned; never borrows
another identity's bearer or trusts a spoofed-author row."
    (let ((id (tuna/caller-identity)))
      (let ((row (tuna/find-caller-cred id)))
        (if (null? row)
            (error (string-append "tuna bearer parity: no stored credential for identity " id))
            (let ((fields (nth row 2)))
              (let ((base (dict-get fields "base"))
                    (bearer (dict-get fields "bearer")))
                (if (or (null? base) (null? bearer)
                        (string-eq (as-str base) "")
                        (string-eq (as-str bearer) ""))
                    (error (string-append "tuna bearer parity: incomplete credential for identity " id))
                    (dict-set* "{}"
                               (list "base" (as-str base)
                                     "bearer" (as-str bearer)
                                     "identity" id))))))))))

(define tuna/cite-ref
  (lambda (path value-hash op-hash)
    "Construct a cross-store citation dict {path, value_hash, op_hash, actor}
so PP rows and tuna paths cite each other by id/hash without encoding either
store's internals."
    (let ((id (tuna/caller-identity)))
      (dict-set* "{}"
                 (list "path" (as-str path)
                       "value_hash" (string-downcase (as-str value-hash))
                       "op_hash" (string-downcase (as-str op-hash))
                       "actor" id)))))

;; -- v1 FED1/FED2 rehash-verify-and-reject ------------------------------

(define tuna/hash-tree
  (lambda (ternary)
    "Content address of a canonical Polish ternary tree under tuna's
Base-243 Tpack hashing law: lowercase sha256(tpack-encode(ternary)).
Raises on invalid, incomplete, or trailing ternary."
    (string-downcase (sha256 (tpack-encode (as-str ternary))))))

(define tuna/hash-bytes
  (lambda (payload-b64)
    "Content address of a base64-encoded byte value: lowercase
sha256(base64-decode(payload-b64)). Raises on invalid base64."
    (string-downcase (sha256 (base64-decode (as-str payload-b64))))))

(define tuna/verify-value
  (lambda (expected-hash val)
    "FED1 rehash-verify-and-reject: independently recompute the sha256
digest of val ({hash?, kind, payload}) and assert it matches expected-hash.
Raises loudly on any mismatch, unknown kind, invalid encoding, or missing
field. Returns val iff verified."
    (let ((want (string-downcase (as-str expected-hash))))
      (if (string-eq want "")
          (error "tuna fed-value: expected hash must be non-empty")
          (let ((kind (dict-get val "kind"))
                (payload (dict-get val "payload"))
                (claimed (dict-get val "hash")))
            (if (or (null? kind) (null? payload))
                (error (string-append "tuna fed-value: missing kind or payload for " want))
                (if (and (not (null? claimed))
                         (not (string-eq (string-downcase (as-str claimed)) want)))
                    (error (string-append "tuna fed-value: hash mismatch claimed="
                                          (as-str claimed) " want=" want))
                    (let ((k (as-str kind)))
                      (let ((got
                              (if (string-eq k "tree")
                                  (tuna/hash-tree payload)
                                  (if (string-eq k "bytes")
                                      (tuna/hash-bytes payload)
                                      (error (string-append "tuna fed-value: unknown kind " k))))))
                        (if (string-eq got want)
                            val
                            (error (string-append "tuna fed-value: rehash mismatch got="
                                                  got " want=" want))))))))))))

(define tuna/opt-field
  (lambda (v)
    "Format an optional op row field for op_concat: nil -> empty string."
    (if (null? v) "" (as-str v))))

(define tuna/op-concat
  (lambda (row)
    "Canonical preimage suffix matching tuna/store/lib/store.ml op_concat:
seq:path|op|value_hash|prev_version|version|actor|ts."
    (string-append
      (as-str (dict-get row "seq")) ":"
      (as-str (dict-get row "path")) "|"
      (as-str (dict-get row "op")) "|"
      (tuna/opt-field (dict-get row "value_hash")) "|"
      (tuna/opt-field (dict-get row "prev_version")) "|"
      (tuna/opt-field (dict-get row "version")) "|"
      (as-str (dict-get row "actor")) "|"
      (let ((ts (dict-get row "ts")))
        (if (null? ts) "0" (as-str ts))))))

(define tuna/verify-op
  (lambda (row)
    "FED2 per-row chain verification: assert row carries seq, path, op,
actor, prev_hash, and op_hash, and that sha256(prev_hash ^ op_concat(row))
equals op_hash (lowercase hex). Raises loudly on tamper or missing field."
    (let ((seq (dict-get row "seq"))
          (path (dict-get row "path"))
          (op (dict-get row "op"))
          (actor (dict-get row "actor"))
          (prev (dict-get row "prev_hash"))
          (oh (dict-get row "op_hash")))
      (if (or (null? seq) (null? path) (null? op) (null? actor)
              (null? prev) (null? oh))
          (error "tuna fed-ops: op row missing required chain fields (seq/path/op/actor/prev_hash/op_hash)")
          (let ((want (string-downcase (as-str oh)))
                (got (string-downcase
                       (sha256 (string-append (as-str prev) (tuna/op-concat row))))))
            (if (string-eq got want)
                row
                (error (string-append "tuna fed-ops: op_hash mismatch at seq "
                                      (as-str seq) " got=" got " want=" want))))))))

(define tuna/verify-ops-list
  (lambda (ops)
    "Verify every op row in a list; raises on the first tampered/invalid row."
    (if (null? ops)
        #t
        (begin
          (tuna/verify-op (car ops))
          (tuna/verify-ops-list (cdr ops))))))

(define tuna/verify-values-list
  (lambda (vals)
    "Verify every inline value object ({hash, kind, payload}) in a list;
raises on the first tampered/invalid value."
    (if (null? vals)
        #t
        (let ((v (car vals)))
          (let ((h (dict-get v "hash")))
            (if (null? h)
                (error "tuna fed-apply: inline value missing hash")
                (begin
                  (tuna/verify-value h v)
                  (tuna/verify-values-list (cdr vals)))))))))

(define tuna/verify-ops-window
  (lambda (win)
    "FED2 window verification: require verified == true AND independently
verify every row in ops via tuna/verify-op. Never absorbs a tampered row
or verified:false response."
    (if (not (string-eq (as-str (dict-get win "verified")) "true"))
        (error "tuna fed-ops: server reported verified != true")
        (let ((ops (dict-get win "ops")))
          (if (null? ops)
              win
              (begin
                (tuna/verify-ops-list ops)
                win))))))

(define tuna/json-array-items
  (lambda (xs)
    "Serialize a list of Lisp values to a comma-separated JSON element string."
    (if (null? xs)
        ""
        (let ((head (json-emit (car xs)))
              (tail (cdr xs)))
          (if (null? tail)
              head
              (string-append head "," (tuna/json-array-items tail)))))))

(define tuna/json-array
  (lambda (xs)
    "Serialize a list (including empty nil) as a JSON array '[...]'."
    (string-append "[" (tuna/json-array-items xs) "]")))

;; -- v1 federation surface (/api/fed/*) ----------------------------------

(define tuna/hex-char?
  (lambda (c)
    "True when single-byte string c is lowercase hex [0-9a-f]."
    (string-contains? "0123456789abcdef" c)))

(define tuna/all-hex?
  (lambda (s i n)
    (if (>= i n)
        #t
        (if (tuna/hex-char? (substring s i 1))
            (tuna/all-hex? s (+ i 1) n)
            #f))))

(define tuna/valid-hash?
  (lambda (h)
    "True when h is a 64-character lowercase hex SHA-256 digest."
    (and (= (string-length h) 64)
         (tuna/all-hex? h 0 64))))

(define tuna/nonneg-int-str
  (lambda (name v)
    "Validate that v is a non-negative integer and return its string form."
    (if (and (integer? v) (>= v 0))
        (as-str v)
        (error (string-append "tuna: " name " must be a non-negative integer")))))

(define tuna/fed-value
  (lambda (cfg hash)
    "FED1: GET /api/fed/value/:hash and rehash-verify the payload locally.
Raises on invalid hash, 404, transport failure, unknown kind, invalid
encoding, or digest mismatch; returns verified {hash, kind, payload}."
    (let ((h (string-downcase (as-str hash))))
      (if (not (tuna/valid-hash? h))
          (error (string-append "tuna fed-value: hash must be 64 hex chars, got " h))
          (tuna/verify-value h
                             (tuna/get cfg (string-append "/api/fed/value/" (url-encode h))))))))

(define tuna/fed-ops
  (lambda (cfg prefix after-seq limit)
    "FED2 pull: GET /api/fed/ops?prefix=&after_seq=&limit= and independently
verify verified==true plus every row's prev_hash -> op_hash chain link.
Raises loudly on invalid args or any broken chain or tamper."
    (let ((aseq (tuna/nonneg-int-str "after-seq" after-seq))
          (lim (tuna/nonneg-int-str "limit" limit)))
      (let ((url (string-append "/api/fed/ops?prefix=" (url-encode (as-str prefix))
                                "&after_seq=" (url-encode aseq)
                                "&limit=" (url-encode lim))))
        (tuna/verify-ops-window (tuna/get cfg url))))))

(define tuna/fed-apply
  (lambda (cfg src-prefix dst-prefix ops values)
    "FED2 push: pre-verify every op row and inline value locally, then
POST /api/fed/ops/apply. Never sets/overrides destination actor fields:
tuna re-attributes destination ops and owners from the caller's bearer."
    (if (or (string-eq (as-str src-prefix) "")
            (string-eq (as-str dst-prefix) "")
            (null? ops))
        (error "tuna fed-apply: src-prefix, dst-prefix, and non-empty ops required")
        (begin
          (tuna/verify-ops-list ops)
          (tuna/verify-values-list values)
          (tuna/post cfg "/api/fed/ops/apply"
                     (string-append "{\"src_prefix\":\"" (json-escape (as-str src-prefix))
                                    "\",\"dst_prefix\":\"" (json-escape (as-str dst-prefix))
                                    "\",\"ops\":" (tuna/json-array ops)
                                    ",\"values\":" (tuna/json-array values)
                                    "}"))))))
