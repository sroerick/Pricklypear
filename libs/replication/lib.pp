;; package replication -- exported from live branch system/main
;; Sync: scripts/pp-sync.sh status|pull|snapshot
;;
;; borge/local-first.borg#local-first/client-packages: the Nopales-side
;; product surface of the lens sync. Seeded as an empty stub — this name
;; makes the package importable on system/main; it carries no behavior
;; until the client-sync make gives the package a surface.

(define replication/stub
  "stub"
  "Client-packages seed marker for the replication package: importable by\nname, no behavior yet (the client-sync make lands the real surface).")
