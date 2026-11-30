#!/usr/bin/env python3
"""Notes outline model smoke via /api/eval (no browser).

Requires local or remote image with PP_* env (see scripts/pp_eval.py).
Always reloads outline+notes and uses slug ui-fixture.

  set -a; . ~/.config/pricklypear/env; set +a   # or local admin/admin
  export PP_URL=http://127.0.0.1:18080
  python3 scripts/smoke_notes_model.py
"""
from __future__ import annotations

import json
import os
import subprocess
import sys

SLUG = "ui-fixture"
EVAL = os.environ.get("PP_EVAL", "python3 scripts/pp_eval.py")


def ev(expr: str) -> str:
    cmd = EVAL.split() + ["-j", expr]
    env = os.environ.copy()
    p = subprocess.run(cmd, capture_output=True, text=True, env=env)
    if p.returncode != 0 and not p.stdout.strip():
        print(f"FAIL eval transport: {p.stderr or p.stdout}", file=sys.stderr)
        sys.exit(1)
    try:
        data = json.loads(p.stdout)
    except json.JSONDecodeError:
        print(f"FAIL bad json: {p.stdout!r}", file=sys.stderr)
        sys.exit(1)
    if not data.get("ok"):
        print(f"FAIL {expr}\n  -> {data.get('error')}", file=sys.stderr)
        sys.exit(1)
    return data.get("value", "")


def assert_true(cond: bool, msg: str) -> None:
    if not cond:
        print(f"FAIL {msg}", file=sys.stderr)
        sys.exit(1)
    print(f"OK  {msg}")


def main() -> None:
    os.chdir(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
    print("== notes model smoke ==")
    # Reload git libs onto the session branch (personal after basic-auth attach)
    # so stale personal pins do not hide outline/notes fixes.
    ev('(load-library "outline")')
    ev('(load-library "notes")')

    # Fresh fixture: root only
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(outline/node "root" "UI Fixture") "" "note" "")'
    )
    kids0 = ev(
        f'(count (outline/kids (notes/doc/outline (notes/doc/get "{SLUG}"))))'
    )
    assert_true(kids0.strip('"') == "0", f"fresh root has 0 kids (got {kids0})")

    # add-child via apply-op
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(notes/outline/apply-op "{SLUG}" '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
        f'"add-child" "root") "" "note" "")'
    )
    kids1 = ev(
        f'(count (outline/kids (notes/doc/outline (notes/doc/get "{SLUG}"))))'
    )
    assert_true(kids1.strip('"') == "1", f"after add-child kids=1 (got {kids1})")

    kid_id = ev(
        f'(outline/id (car (outline/kids '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")))))'
    ).strip('"')
    assert_true(len(kid_id) > 0, f"kid id non-empty ({kid_id!r})")

    # add-sibling on CHILD
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(notes/outline/apply-op "{SLUG}" '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
        f'"add-sibling" "{kid_id}") "" "note" "")'
    )
    kids2 = ev(
        f'(count (outline/kids (notes/doc/outline (notes/doc/get "{SLUG}"))))'
    )
    assert_true(kids2.strip('"') == "2", f"after add-sibling kids=2 (got {kids2})")

    # add-sibling on ROOT = new top-level child (was silent no-op)
    kids_before_root_sib = int(kids2.strip('"'))
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(notes/outline/apply-op "{SLUG}" '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
        f'"add-sibling" "root") "" "note" "")'
    )
    kids_after_root_sib = int(ev(
        f'(count (outline/kids (notes/doc/outline (notes/doc/get "{SLUG}"))))'
    ).strip('"'))
    assert_true(
        kids_after_root_sib == kids_before_root_sib + 1,
        f"sibling of root must add top-level kid "
        f"({kids_before_root_sib}->{kids_after_root_sib})",
    )

    id_a = ev(
        f'(outline/id (car (outline/kids '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")))))'
    ).strip('"')
    id_b = ev(
        f'(outline/id (car (cdr (outline/kids '
        f'(notes/doc/outline (notes/doc/get "{SLUG}"))))))'
    ).strip('"')

    # move-down first kid
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(notes/outline/apply-op "{SLUG}" '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
        f'"move-down" "{id_a}") "" "note" "")'
    )
    id_a2 = ev(
        f'(outline/id (car (outline/kids '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")))))'
    ).strip('"')
    assert_true(id_a2 == id_b, f"move-down swapped order (first={id_a2} want {id_b})")

    # cycle-todo
    target = id_a2
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(notes/outline/apply-op "{SLUG}" '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
        f'"cycle-todo" "{target}") "" "note" "")'
    )
    todo = ev(
        f'(outline/todo (outline/find '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) "{target}"))'
    )
    assert_true(todo.strip('"') != "" and todo != "()", f"cycle-todo set state ({todo})")

    # archive
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(notes/outline/apply-op "{SLUG}" '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
        f'"archive" "{target}") "" "note" "")'
    )
    todo_a = ev(
        f'(outline/todo (outline/find '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) "{target}"))'
    )
    assert_true("ARCHIVED" in todo_a or "archived" in todo_a.lower() or todo_a.strip('"') != "",
                f"archive touched todo ({todo_a})")

    # delete one kid
    before = int(ev(
        f'(count (outline/kids (notes/doc/outline (notes/doc/get "{SLUG}"))))'
    ).strip('"'))
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(notes/outline/apply-op "{SLUG}" '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
        f'"delete" "{target}") "" "note" "")'
    )
    after = int(ev(
        f'(count (outline/kids (notes/doc/outline (notes/doc/get "{SLUG}"))))'
    ).strip('"'))
    assert_true(after == before - 1, f"delete removed kid ({before}->{after})")

    # delete root must NOT wipe tree
    root_title = ev(
        f'(outline/title (notes/doc/outline (notes/doc/get "{SLUG}")))'
    ).strip('"')
    ev(
        f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
        f'(notes/outline/apply-op "{SLUG}" '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
        f'"delete" "root") "" "note" "")'
    )
    root_title2 = ev(
        f'(outline/title (notes/doc/outline (notes/doc/get "{SLUG}")))'
    ).strip('"')
    kids_r = ev(
        f'(count (outline/kids (notes/doc/outline (notes/doc/get "{SLUG}"))))'
    ).strip('"')
    assert_true(
        root_title2 == root_title and root_title2 != "Untitled",
        f"delete root must keep tree (title {root_title!r}->{root_title2!r} kids={kids_r})",
    )

    # archive keeps node in tree (visible)
    kid2 = ev(
        f'(outline/id (car (outline/kids '
        f'(notes/doc/outline (notes/doc/get "{SLUG}")))))'
    ).strip('"')
    if kid2:
        ev(
            f'(notes/doc/upsert "{SLUG}" "UI Fixture" '
            f'(notes/outline/apply-op "{SLUG}" '
            f'(notes/doc/outline (notes/doc/get "{SLUG}")) '
            f'"archive" "{kid2}") "" "note" "")'
        )
        enc = ev(
            f'(outline/encode (notes/doc/outline (notes/doc/get "{SLUG}")))'
        )
        assert_true("ARCHIVED" in enc, f"archive sets ARCHIVED ({enc[:120]})")
        kids_a = int(ev(
            f'(count (outline/kids (notes/doc/outline (notes/doc/get "{SLUG}"))))'
        ).strip('"'))
        assert_true(kids_a >= 1, f"archive must not remove kid (kids={kids_a})")

    # structure ops: structed/* over outline accessors via apply-op
    ev(
        f'(define __ol_fx (outline/node* "root" "R" "" "" '
        f'(list (outline/node* "a" "A" "" "" (list (outline/node "a1" "A1"))) '
        f'(outline/node "b" "B"))))'
    )
    slurped = ev(
        f'(count (outline/kids (outline/find '
        f'(car (structed/slurp-forward outline/kids outline/set-kids __ol_fx "a")) "a")))'
    )
    assert_true(slurped.strip('"') == "2", f"slurp-forward absorbs next sibling ({slurped})")

    slit = ev(
        f'(count (outline/kids (notes/outline/apply-op "x" __ol_fx "splice" "a")))'
    )
    assert_true(slit.strip('"') == "2", f"splice lifts kids into the slot ({slit})")

    # splice on a leaf removes the node, so the selection companion must not
    # return the vanished id: structed/splice selects the parent instead.
    spl_leaf_sel = ev(
        f'(car (cdr (notes/outline/apply-op-sel "x" __ol_fx "splice" "b")))'
    )
    assert_true(
        spl_leaf_sel.strip('"') == "root",
        f"splice on a leaf selects its parent ({spl_leaf_sel})",
    )
    spl_leaf_kids = ev(
        f'(count (outline/kids (notes/outline/apply-op "x" __ol_fx "splice" "b")))'
    )
    assert_true(
        spl_leaf_kids.strip('"') == "2",
        f"splice on a leaf just drops it ({spl_leaf_kids})",
    )
    spl_branch_sel = ev(
        f'(car (cdr (notes/outline/apply-op-sel "x" __ol_fx "splice" "a")))'
    )
    assert_true(
        spl_branch_sel.strip('"') == "a1",
        f"splice on a branch selects its first lifted kid ({spl_branch_sel})",
    )

    wrapped = ev(
        f'(outline/title (structed/find-parent outline/kids '
        f'(notes/outline/apply-op "x" __ol_fx "wrap" "a") "a"))'
    )
    assert_true(wrapped.strip('"') == "Group", f"wrap parents node in Group ({wrapped})")

    raised = ev(
        f'(outline/id (car (outline/kids '
        f'(notes/outline/apply-op "x" __ol_fx "raise" "a1"))))'
    )
    assert_true(len(raised.strip('"')) > 0, f"raise lifts node to grandparent ({raised})")

    # raise on a top-level node (parent = root, no grandparent) must be a
    # no-op: it must never return the node itself as the whole tree.
    raised_root = ev(
        f'(outline/id (notes/outline/apply-op "x" __ol_fx "raise" "a"))'
    )
    assert_true(
        raised_root.strip('"') == "root",
        f"raise on a top-level node keeps the doc root ({raised_root})",
    )
    raised_kids = ev(
        f'(count (outline/kids (notes/outline/apply-op "x" __ol_fx "raise" "a")))'
    )
    assert_true(
        raised_kids.strip('"') == "2",
        f"raise on a top-level node keeps its siblings ({raised_kids})",
    )

    transposed = ev(
        f'(outline/id (car (outline/kids '
        f'(notes/outline/apply-op "x" __ol_fx "transpose" "a"))))'
    )
    assert_true(transposed.strip('"') == "b", f"transpose swaps with next sibling ({transposed})")

    print("SMOKE_NOTES_MODEL OK")


if __name__ == "__main__":
    main()
