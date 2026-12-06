-- tests/sql/rls_equivalence.sql — the security floor of perf 1104.
--
-- For every user x path case it asserts that the SECURITY DEFINER read
-- wrapper returns exactly what the SAME query returns with RLS enforced as
-- that user. If the wrappers ever see more than the policy allows, this
-- fails. Run it against a scratch database:
--
--   ksh tests/sql/run-rls-equivalence.sh          (creates + drops the DB)
--   psql -v ON_ERROR_STOP=1 -f tests/sql/rls_equivalence.sql   (existing DB)
--
-- Fixtures cover: own garden, other garden, data.shared, a closed member
-- space (alice only), an encrypted note garden, a lens, and a code path
-- (kind <> 'datum', which the policy leaves open by design). The find-by
-- rows carry body.vis=users so the routed viewer/garden vis floor can be
-- compared on a row that the RLS floor admits.

\set ON_ERROR_STOP on
BEGIN;

-- ---------------------------------------------------------------------------
-- Fixtures. Inserted as the migration role with pp.user UNSET: the policy's
-- `pp.user = ''` disjunct is the system/mirror lane and accepts them.
-- ---------------------------------------------------------------------------
SELECT set_config('pp.user', '', true);

DO $$
DECLARE
  alice text := tree_enc_label('alice');
  bob   text := tree_enc_label('bob');
  sp    text := tree_enc_label('closed-space');
  lens  text := tree_enc_label('lens-one');
BEGIN
  INSERT INTO data_spaces (name, owner, open)
    VALUES ('closed-space', 'alice', false)
    ON CONFLICT (name) DO NOTHING;
  INSERT INTO data_space_members (space, username)
    VALUES ('closed-space', 'alice')
    ON CONFLICT DO NOTHING;

  -- Declared-public row type (migration 055, card 806d582c): routes to
  -- data.shared.<type>.<id> and opens the anonymous read floor, while an
  -- undeclared private type stays under data.u.<author>.*.
  INSERT INTO data_public_types (type_name, declared_by)
    VALUES ('rls-pub-landmark', 'admin')
    ON CONFLICT (type_name) DO NOTHING;

  INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author) VALUES
    (tree_datum_path('rls-pub-landmark', '11111111-1111-1111-1111-111111111111'::uuid, 'alice', NULL, ''),
     'datum', 'rls-pub-landmark',
     jsonb_build_object('body', jsonb_build_object('title','public landmark')), 'h8', 'alice'),
    (tree_datum_path('rls-priv-secret', '22222222-2222-2222-2222-222222222222'::uuid, 'alice', NULL, ''),
     'datum', 'rls-priv-secret',
     jsonb_build_object('body', jsonb_build_object('title','private secret')), 'h9', 'alice')
  ON CONFLICT (path) DO NOTHING;

  INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author) VALUES
    (('data.u.' || alice || '.todo-item.' || tree_enc_label('a1'))::ltree, 'datum', 'todo-item',
     jsonb_build_object('body', jsonb_build_object('title','alice own')), 'h1', 'alice'),
    (('data.u.' || bob || '.todo-item.' || tree_enc_label('b1'))::ltree, 'datum', 'todo-item',
     jsonb_build_object('body', jsonb_build_object('title','bob own','vis','users')), 'h2', 'bob'),
    (('data.shared.todo-item.' || tree_enc_label('s1'))::ltree, 'datum', 'todo-item',
     jsonb_build_object('body', jsonb_build_object('title','shared','vis','users')), 'h3', 'alice'),
    (('data.s.' || sp || '.todo-item.' || tree_enc_label('p1'))::ltree, 'datum', 'todo-item',
     jsonb_build_object('body', jsonb_build_object('title','member space','vis','users')), 'h4', 'alice'),
    (('data.note.u.' || alice || '.note.' || tree_enc_label('n1'))::ltree, 'note', 'note',
     jsonb_build_object('body', jsonb_build_object('slug','enc-note')), 'h5', 'alice'),
    (('data.l.' || lens || '.' || alice || '.todo-item.' || tree_enc_label('l1'))::ltree, 'datum', 'todo-item',
     jsonb_build_object('body', jsonb_build_object('title','lens')), 'h6', 'alice'),
    (('b.00000000000000000000000000000001.fn.' || tree_enc_label('demo'))::ltree, 'fn', 'fn',
     jsonb_build_object('body', jsonb_build_object('name','demo')), 'h7', 'alice')
  ON CONFLICT (path) DO NOTHING;
END $$;

-- ---------------------------------------------------------------------------
-- Equivalence. Ran as pp_rls_probe: no BYPASSRLS, so the reference queries
-- below are filtered by the real policies.
-- ---------------------------------------------------------------------------
SET LOCAL ROLE pp_rls_probe;

DO $$
DECLARE
  users  text[] := ARRAY['alice', 'bob', 'carol', 'anonymous'];
  u      text;
  enc    text;
  sp     text := tree_enc_label('closed-space');
  exp    text[];
  act    text[];
  cases  int := 0;
  bad    int := 0;
  msg    text := '';
  paths  text[];
  p      text;
  prefixes text[];
  pf     text;
BEGIN
  FOREACH u IN ARRAY users LOOP
    PERFORM set_config('pp.user', u, true);
    enc := tree_enc_label(u);

    -- 1. path equality: own garden, other garden, shared, member space,
    --    note, lens, code path.
      paths := ARRAY[
        'data.u.' || enc || '.todo-item.' || tree_enc_label('a1'),
        'data.u.' || enc || '.todo-item.' || tree_enc_label('b1'),
        'data.shared.todo-item.' || tree_enc_label('s1'),
        'data.shared.' || tree_enc_label('rls-pub-landmark') || '.' || tree_uuid_label('11111111-1111-1111-1111-111111111111'::uuid),
        'data.u.' || tree_enc_label('alice') || '.' || tree_enc_label('rls-priv-secret') || '.' || tree_uuid_label('22222222-2222-2222-2222-222222222222'::uuid),
        'data.s.' || tree_enc_label('closed-space') || '.todo-item.' || tree_enc_label('p1'),
        'data.note.u.' || enc || '.note.' || tree_enc_label('n1'),
        'data.l.' || tree_enc_label('lens-one') || '.' || enc || '.todo-item.' || tree_enc_label('l1'),
        'b.00000000000000000000000000000001.fn.' || tree_enc_label('demo'),
        'data.u.' || tree_enc_label('carol') || '.todo-item.' || tree_enc_label('none') ];
    FOREACH p IN ARRAY paths LOOP
      exp := ARRAY(SELECT path::text FROM tree_nodes
                    WHERE path = p::ltree AND pp_node_visible(path, kind)
                    ORDER BY 1);
      act := ARRAY(SELECT path::text FROM pp_node_get(p::ltree) ORDER BY 1);
      cases := cases + 1;
      IF exp IS DISTINCT FROM act THEN
        bad := bad + 1;
        msg := msg || format(E'\n  get user=%s path=%s rls=%s wrapper=%s',
                             u, p, exp, act);
      END IF;
    END LOOP;

    -- 2. containment list (and the depth=1 children shape).
    prefixes := ARRAY['data.u', 'data.shared', 'data.s', 'data.note.u',
                      'data.l', 'b'];
    FOREACH pf IN ARRAY prefixes LOOP
      exp := ARRAY(SELECT path::text FROM tree_nodes
                    WHERE path <@ pf::ltree AND pp_node_visible(path, kind)
                    ORDER BY rank COLLATE "C" NULLS LAST, path::text LIMIT 1000);
      act := ARRAY(SELECT path::text FROM pp_node_list(pf::ltree, NULL, 1000));
      cases := cases + 1;
      IF exp IS DISTINCT FROM act THEN
        bad := bad + 1;
        msg := msg || format(E'\n  list user=%s prefix=%s rls=%s wrapper=%s',
                             u, pf, exp, act);
      END IF;
      exp := ARRAY(SELECT path::text FROM tree_nodes n
                    WHERE n.path <@ pf::ltree AND n.path <> pf::ltree
                      AND (nlevel(n.path) = nlevel(pf::ltree) + 1
                           OR (nlevel(n.path) = nlevel(pf::ltree) + 2
                               AND subpath(n.path, nlevel(pf::ltree), 1)::text = 'h'))
                      AND pp_node_visible(n.path, n.kind)
                    ORDER BY n.rank COLLATE "C" NULLS LAST, n.path::text LIMIT 1000);
      act := ARRAY(SELECT path::text FROM pp_node_list(pf::ltree, NULL, 1000, 1));
      cases := cases + 1;
      IF exp IS DISTINCT FROM act THEN
        bad := bad + 1;
        msg := msg || format(E'\n  children user=%s prefix=%s rls=%s wrapper=%s',
                             u, pf, exp, act);
      END IF;
    END LOOP;

    -- 3. find-by on a body field (RLS floor only: no viewer, so the wrapper
    --    applies no note vis floor either).
    exp := ARRAY(SELECT path::text FROM tree_nodes
                  WHERE kind = 'note' AND payload #>> '{body,slug}' = 'enc-note'
                    AND path <@ ('data.note.u.' || enc)::ltree
                    AND pp_node_visible(path, kind)
                  ORDER BY path::text LIMIT 50);
    act := ARRAY(SELECT path::text
                   FROM pp_node_find_by(('data.note.u.' || enc)::ltree,
                                        'slug', 'enc-note', 'note',
                                        NULL, NULL, 50)
                  ORDER BY 1);
    cases := cases + 1;
    IF exp IS DISTINCT FROM act THEN
      bad := bad + 1;
      msg := msg || format(E'\n  find_by user=%s rls=%s wrapper=%s', u, exp, act);
    END IF;
      -- 4. The routed store shapes, in the shape the OCaml now calls them:
      --    find-by (pp_node_find_by) with the caller's viewer+garden vis floor,
      --    and children depth 1 (pp_node_list p_depth=1). Own garden, shared
      --    member space, other garden denial.
      -- 4a. find-by, own note garden: only the caller's own note.
      exp := ARRAY(SELECT path::text FROM tree_nodes
                    WHERE kind = 'note' AND payload #>> '{body,slug}' = 'enc-note'
                      AND path <@ 'data.note.u'::ltree
                      AND (path <@ ('data.note.u.' || enc)::ltree
                           OR COALESCE(payload #>> '{body,vis}','private') = 'public'
                           OR (COALESCE(payload #>> '{body,vis}','private') = 'users'
                               AND u <> 'anonymous'))
                      AND pp_node_visible(path, kind)
                    ORDER BY path::text LIMIT 50);
      act := ARRAY(SELECT path::text
                     FROM pp_node_find_by('data.note.u'::ltree, 'slug', 'enc-note',
                                          'note', u, ('data.note.u.' || enc)::ltree, 50)
                    ORDER BY 1);
      cases := cases + 1;
      IF exp IS DISTINCT FROM act THEN
        bad := bad + 1;
        msg := msg || format(E'\n  find_by own-garden user=%s rls=%s wrapper=%s',
                             u, exp, act);
      END IF;

      -- 4b. find-by, closed member space: alice (member) sees it, bob/carol
      --     (not members) do not. kind is NULL here, so this also covers the
      --     wrapper's no-kind-filter path.
      exp := ARRAY(SELECT path::text FROM tree_nodes
                    WHERE path <@ ('data.s.' || sp)::ltree
                      AND payload #>> '{body,title}' = 'member space'
                      AND (path <@ ('data.note.u.' || enc)::ltree
                           OR COALESCE(payload #>> '{body,vis}','private') = 'public'
                           OR (COALESCE(payload #>> '{body,vis}','private') = 'users'
                               AND u <> 'anonymous'))
                      AND pp_node_visible(path, kind)
                    ORDER BY path::text LIMIT 50);
      act := ARRAY(SELECT path::text
                     FROM pp_node_find_by(('data.s.' || sp)::ltree, 'title',
                                          'member space', NULL, u,
                                          ('data.note.u.' || enc)::ltree, 50)
                    ORDER BY 1);
      cases := cases + 1;
      IF exp IS DISTINCT FROM act THEN
        bad := bad + 1;
        msg := msg || format(E'\n  find_by member-space user=%s rls=%s wrapper=%s',
                             u, exp, act);
      END IF;

      -- 4c. find-by, other garden denial: bob's datum carries vis=users, so
      --     the vis floor passes for everyone and only the RLS datum floor
      --     decides. alice/carol must get nothing; bob sees his own.
      exp := ARRAY(SELECT path::text FROM tree_nodes
                    WHERE path <@ ('data.u.' || tree_enc_label('bob'))::ltree
                      AND payload #>> '{body,title}' = 'bob own'
                      AND (path <@ ('data.note.u.' || enc)::ltree
                           OR COALESCE(payload #>> '{body,vis}','private') = 'public'
                           OR (COALESCE(payload #>> '{body,vis}','private') = 'users'
                               AND u <> 'anonymous'))
                      AND pp_node_visible(path, kind)
                    ORDER BY path::text LIMIT 50);
      act := ARRAY(SELECT path::text
                     FROM pp_node_find_by(('data.u.' || tree_enc_label('bob'))::ltree,
                                          'title', 'bob own', 'datum', u,
                                          ('data.note.u.' || enc)::ltree, 50)
                    ORDER BY 1);
      cases := cases + 1;
      IF exp IS DISTINCT FROM act THEN
        bad := bad + 1;
        msg := msg || format(E'\n  find_by other-garden user=%s rls=%s wrapper=%s',
                             u, exp, act);
      END IF;

      -- 4d. children depth 1 in the routed list_children shape: own note
      --     garden, closed member space, another user's garden (denial).
      prefixes := ARRAY['data.note.u.' || enc,
                        'data.s.' || sp,
                        'data.u.' || tree_enc_label(
                          CASE WHEN u = 'alice' THEN 'bob' ELSE 'alice' END)];
      FOREACH pf IN ARRAY prefixes LOOP
        exp := ARRAY(SELECT path::text FROM tree_nodes n
                      WHERE n.path <@ pf::ltree AND n.path <> pf::ltree
                        AND (nlevel(n.path) = nlevel(pf::ltree) + 1
                             OR (nlevel(n.path) = nlevel(pf::ltree) + 2
                                 AND subpath(n.path, nlevel(pf::ltree), 1)::text = 'h'))
                        AND pp_node_visible(n.path, n.kind)
                      ORDER BY n.rank COLLATE "C" NULLS LAST, n.path::text LIMIT 1000);
        act := ARRAY(SELECT path::text FROM pp_node_list(pf::ltree, NULL, 1000, 1));
        cases := cases + 1;
        IF exp IS DISTINCT FROM act THEN
          bad := bad + 1;
          msg := msg || format(E'\n  children(routed) user=%s prefix=%s rls=%s wrapper=%s',
                               u, pf, exp, act);
        END IF;
      END LOOP;

  END LOOP;

  -- Explicit migration-055 anonymous floor check: declared-public type
  -- is visible to anonymous (and tree_is_seed_type is true), while
  -- undeclared private type stays hidden from anonymous.
  PERFORM set_config('pp.user', 'anonymous', true);
  IF NOT tree_is_seed_type('rls-pub-landmark') THEN
    bad := bad + 1;
    msg := msg || E'\n  055: tree_is_seed_type(rls-pub-landmark) expected true';
  END IF;
  IF tree_is_seed_type('rls-priv-secret') THEN
    bad := bad + 1;
    msg := msg || E'\n  055: tree_is_seed_type(rls-priv-secret) expected false';
  END IF;
  IF NOT EXISTS (
    SELECT 1 FROM pp_node_get(
      ('data.shared.' || tree_enc_label('rls-pub-landmark') || '.' || tree_uuid_label('11111111-1111-1111-1111-111111111111'::uuid))::ltree)
  ) THEN
    bad := bad + 1;
    msg := msg || E'\n  055: anonymous pp_node_get missed declared-public row at data.shared.<type>.<id>';
  END IF;
  IF EXISTS (
    SELECT 1 FROM pp_node_get(
      ('data.u.' || tree_enc_label('alice') || '.' || tree_enc_label('rls-priv-secret') || '.' || tree_uuid_label('22222222-2222-2222-2222-222222222222'::uuid))::ltree)
  ) THEN
    bad := bad + 1;
    msg := msg || E'\n  055: anonymous pp_node_get leaked undeclared private row at data.u.alice.<type>.<id>';
  END IF;
  cases := cases + 4;

  IF bad > 0 THEN
    RAISE EXCEPTION 'RLS EQUIVALENCE FAILED: % of % cases differ%s', bad, cases, msg;
  END IF;
  RAISE NOTICE 'RLS EQUIVALENCE OK: % cases, % users', cases, array_length(users, 1);
END $$;

RESET ROLE;
ROLLBACK;
