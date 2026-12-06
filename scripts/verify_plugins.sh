#!/bin/sh
# verify_plugins.sh — offline structural check for monorepo Nopales plugins.
#
# Layout: <wyo>/plugins/<pkg>/lib.pp, one package per directory. The image
# loads that directory as a package root in dev (PP_LIBS_PATH) and the
# release stages each package under vendor/ beside libs/.
#
# No image, no Postgres, no network.

set -eu

SCRIPT_DIR=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
ROOT=$(CDPATH= cd -- "$SCRIPT_DIR/../.." && pwd)
PLUGINS="$ROOT/plugins"
PP_ROOT="$ROOT/pp"

passed=0
fail() {
  printf 'verify_plugins: FAIL: %s\n' "$*" >&2
  printf 'COUNTS run=%d passed=%d failed=1 skipped=0\n' $((passed + 1)) "$passed"
  exit 1
}
ok() { passed=$((passed + 1)); printf 'ok   %s\n' "$*"; }

[ -d "$PP_ROOT/libs" ] || fail "missing $PP_ROOT/libs (core package root)"
[ -d "$PLUGINS" ] || fail "missing $PLUGINS (monorepo plugin root)"

n=0
for pkgdir in "$PLUGINS"/*; do
  [ -d "$pkgdir" ] || continue
  pkg=$(basename "$pkgdir")
  lib="$pkgdir/lib.pp"
  [ -f "$lib" ] || fail "plugin $pkg has no lib.pp"
  # The package name is the directory name; the loader grammar is PP's.
  if ! grep -Eq "^[[:space:]]*\\(package[[:space:]]+$pkg([[:space:])]|$)" "$lib"; then
    fail "plugin $pkg: lib.pp does not declare (package $pkg ...)"
  fi
  n=$((n + 1))
  ok "plugin $pkg"
done

[ "$n" -gt 0 ] || fail "no plugin packages found under $PLUGINS"

# One package per directory: a nested lib.pp would be a second package the
# loader cannot address.
strays=$(find "$PLUGINS" -mindepth 3 -name lib.pp -type f 2>/dev/null || true)
[ -z "$strays" ] || fail "nested lib.pp under plugins/: $strays"

# The dev and release roots point at the monorepo plugins directory, never
# at an individual plugin directory (the loader wants <root>/<pkg>/lib.pp).
for script in "$PP_ROOT/scripts/dev.sh" "$PP_ROOT/scripts/measure-boot.sh"; do
  grep -q '\$PP_ROOT/\.\./plugins' "$script" \
    || fail "$(basename "$script") does not add \$PP_ROOT/../plugins to PP_LIBS_PATH"
done
grep -q 'PLUGINS_DIR="\$PP_ROOT/\.\./plugins"' "$PP_ROOT/scripts/build-release-openbsd.ksh" \
  || fail "build-release-openbsd.ksh does not stage \$PP_ROOT/../plugins"

# pp-borge ships a corpus importer; its path mapping/escaping is pure and
# must stay in lockstep with the Nopales pp-borge/claim-path.
if [ -f "$PLUGINS/pp-borge/import_corpus.py" ]; then
  command -v python3 >/dev/null 2>&1 \
    || fail "python3 not found (needed for the pp-borge self-test)"
  python3 "$PLUGINS/pp-borge/import_corpus.py" --self-test \
    || fail "pp-borge import_corpus.py --self-test failed"
  ok "pp-borge importer self-test"
fi

# pp-borge's work board consumes borge's fact stream and derives stable
# per-claim indexes, with status inheritance and no todo-card generation.
if [ -f "$PLUGINS/pp-borge/project_work.py" ]; then
  python3 "$PLUGINS/pp-borge/project_work.py" --self-test \
    || fail "pp-borge project_work.py --self-test failed"
  ok "pp-borge work projection self-test"
fi

# Borge-reference execution has a non-card resolver and a non-commenting drift
# path. Its opaque work id never crosses into the todo APIs.
if [ -f "$PLUGINS/pp-borge/requirement.py" ]; then
  python3 "$PLUGINS/pp-borge/requirement.py" --self-test \
    || fail "pp-borge requirement.py --self-test failed"
  ok "pp-borge requirement execution self-test"
fi

# pp-borge stages a pinned claim at .borg/cards/<cid>.borg; the host write is
# pure and must keep writing exact bytes (and never a file on a skip).
if [ -f "$PLUGINS/pp-borge/materialize.py" ]; then
  command -v python3 >/dev/null 2>&1 \
    || fail "python3 not found (needed for the pp-borge materialize test)"
  python3 "$PLUGINS/pp-borge/materialize.py" --self-test \
    || fail "pp-borge materialize.py --self-test failed"
  ok "pp-borge materialize self-test"
fi

# pp-borge's drift floor treats borge's error verdict as the review failure and
# never turns a crash or an empty run into a comment. The offline half uses a
# fake borge, so it needs no binary, image or network.
if [ -f "$PLUGINS/pp-borge/drift_card.py" ]; then
  command -v python3 >/dev/null 2>&1 \
    || fail "python3 not found (needed for the pp-borge drift test)"
  python3 "$PLUGINS/pp-borge/drift_card.py" --self-test \
    || fail "pp-borge drift_card.py --self-test failed"
  ok "pp-borge drift self-test"
fi

# borge/local-first.borg#local-first/client-packages: libs/sync and
# libs/replication are the Nopales-side product surface of the lens sync.
# Each must declare its real importable functions on system/main.
for seed in sync replication; do
  lib="$PP_ROOT/libs/$seed/lib.pp"
  [ -f "$lib" ] || fail "missing client-packages $PP_ROOT/libs/$seed/lib.pp"
  grep -Eq "^\(define[[:space:]]+$seed/[A-Za-z0-9_/?!<>=*+-]+" "$lib" \
    || fail "libs/$seed/lib.pp declares no importable ($seed/...) name"
  ok "client-packages $seed"
done
grep -q '^(define sync/plan-three-way' "$PP_ROOT/libs/sync/lib.pp" \
  || fail "libs/sync/lib.pp missing sync/plan-three-way"
grep -q '^(define sync/conflict-obituary' "$PP_ROOT/libs/sync/lib.pp" \
  || fail "libs/sync/lib.pp missing sync/conflict-obituary"
grep -q '^(define replication/filter-pushable' "$PP_ROOT/libs/replication/lib.pp" \
  || fail "libs/replication/lib.pp missing replication/filter-pushable"
grep -q '^(define replication/lens-name' "$PP_ROOT/libs/replication/lib.pp" \
  || fail "libs/replication/lib.pp missing replication/lens-name"
ok "client-packages surface functions"

# borge/work-triage.borg#work-triage: the triage convention is a pinned
# chapter, and the pass consumes live surfaces that must stay addressable.
# The phase-1 planner defines live per-identity (gregor/personal), so the
# durable pin here is the chapter's own sections + placement rule plus the
# two shared sources the pass reads: the list pipeline columns and the
# issue-as-card register. Losing any of them silently un-specs the chapter.
triage_chapter="$PP_ROOT/borge/work-triage.borg"
[ -f "$triage_chapter" ] || fail "missing $triage_chapter (pinned work-triage chapter)"
for section in board triage-pass issue-board-bridge; do
  grep -q "^ (section $section" "$triage_chapter" \
    || fail "work-triage.borg has no (section $section)"
done
grep -q 'STREAM PLACEMENT RULE' "$triage_chapter" \
  || fail "work-triage.borg lost the stream placement rule (workstreams stream-pipelines)"
grep -q '(section work-triage' "$PP_ROOT/pricklypear.borg" \
  || fail "pp/pricklypear.borg has no (section work-triage"
grep -q '(inline borge/work-triage.borg)' "$PP_ROOT/pricklypear.borg" \
  || fail "pp/pricklypear.borg#work-triage does not inline borge/work-triage.borg"
grep -q 'todo/state/columns-for-list' "$PP_ROOT/libs/todo/lib.pp" \
  || fail "libs/todo: no todo/state/columns-for-list (triage pipeline source)"
grep -q '(define notes/issues/cards' "$PP_ROOT/libs/notes/lib.pp" \
  || fail "libs/notes: no notes/issues/cards (issue-as-card register)"
ok "work-triage chapter pins"

ok "plugins root: $PLUGINS ($n package(s))"
printf 'COUNTS run=%d passed=%d failed=0 skipped=0\n' "$passed" "$passed"
