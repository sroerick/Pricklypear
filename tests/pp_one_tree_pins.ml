(** Regression pins for the one-tree chapter (borge/one-tree.borg).

    Holds the book/code invariants so neither the chapter's status nor the
    mechanisms behind tree-edges and migration-plan can silently drift:
      (a) pricklypear.borg#one-tree stays inlined and (status implemented);
      (b) borge/one-tree.borg project, section, tree-edges, and migration-plan
          stay (status implemented);
      (c) tree_store.ml carries :ref edge materialization (plan_ref_edges,
          diff_ref_edges, sync_ref_edges) and migration-plan phases +
          dry_run_tree_transform;
      (d) migration 055_tree_phase3_truth.sql carries package provenance in
          tree_nodes.payload, tree_function_defs, and tree_migration_status(),
          while staying strictly additive-only (never DROP scaffolding tables). *)

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let contains ~needle hay =
  let n = String.length needle in
  let h = String.length hay in
  let rec go i = i + n <= h && (String.equal (String.sub hay i n) needle || go (i + 1)) in
  n = 0 || go 0

let failures = ref 0

let check name hay needle =
  if not (contains ~needle hay) then begin
    incr failures;
    Printf.eprintf "FAIL %s: missing %S\n" name needle
  end

let check_absent name hay needle =
  if contains ~needle hay then begin
    incr failures;
    Printf.eprintf "FAIL %s: forbidden %S\n" name needle
  end

let () =
  let root = read "../pricklypear.borg" in
  check "pricklypear.borg" root "(inline borge/one-tree.borg)";
  check "pricklypear.borg" root
    {|(section one-tree
  (doc "Book chapter — ONE BIG TREE storage substrate + typed nodes; full text inlined from borge/one-tree.borg")
  (status implemented)|};

  let chapter = read "../borge/one-tree.borg" in
  check "borge/one-tree.borg" chapter
    {|(project pricklypear-one-tree
 (doc "Pricklypear book chapter: one-tree — ONE BIG TREE as the storage substrate, typed nodes for data modelling")
 (status implemented)|};
  check "borge/one-tree.borg" chapter
    {|(subsection tree-edges
   (doc "Links between nodes are first-class typed nodes — the graph is nodes AND edges")
   (status implemented)|};
  check "borge/one-tree.borg" chapter
    {|(subsection migration-plan
   (doc "Phased cutover: shadow tree → flip reads → projections derive → retire tables")
   (status implemented)|};

  let tree_store = read "../image/lib/tree_store.ml" in
  check "tree_store.ml" tree_store "let plan_ref_edges";
  check "tree_store.ml" tree_store "let diff_ref_edges";
  check "tree_store.ml" tree_store "let sync_ref_edges";
  check "tree_store.ml" tree_store "let migration_plan_phases";
  check "tree_store.ml" tree_store "let dry_run_tree_transform";

  let m055 = read "../migrations/055_tree_phase3_truth.sql" in
  check "055_tree_phase3_truth.sql" m055 "CREATE OR REPLACE VIEW tree_function_defs";
  check "055_tree_phase3_truth.sql" m055 "CREATE OR REPLACE FUNCTION tree_migration_status()";
  check "055_tree_phase3_truth.sql" m055
    "WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 55)";
  check_absent "055_tree_phase3_truth.sql" m055 "DROP TABLE";

  if !failures > 0 then exit 1
