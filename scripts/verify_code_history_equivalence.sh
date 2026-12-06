#!/bin/sh
# verify_code_history_equivalence.sh — Phase-2 equivalence gate for 012
# code_history vs tree_versions (function_defs, type_defs, view_bindings).
#
# Runs the OCaml equivalence verifier against Postgres (using PP_DB_* or
# PG* env vars, defaulting to scripts/dev.sh settings on port 5433).
# Passes any extra flags (--shadowed-only, --sample N, --json) through.
set -eu

PP_ROOT="${PP_ROOT:-$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)}"
export PP_DB_PORT="${PP_DB_PORT:-${PGPORT:-5433}}"
export PP_DB_HOST="${PP_DB_HOST:-${PGHOST:-127.0.0.1}}"
export PP_DB_USER="${PP_DB_USER:-${PGUSER:-postgres}}"
export PP_DB_NAME="${PP_DB_NAME:-${PGDATABASE:-pricklypear}}"

if command -v opam >/dev/null 2>&1; then
  eval "$(opam env --switch=poohstack --set-switch)" 2>/dev/null || true
fi

cd "$PP_ROOT"
exec dune exec --root=. image/bin/verify_code_history_equivalence.exe -- "$@"
