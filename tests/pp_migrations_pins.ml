(** Regression pins for the migrations chapter (borge/migrations.borg).

    The chapter is SQL-as-spec: the image applies the migrations, the ledger
    is schema_migrations, and the policy is additive-only. No OCaml
    implements it, so what a test CAN hold is the substrate the chapter's
    promises stand on:

      (a) every migration file carries one parseable, unique version. The
          runner (scripts/dev.sh, and the promote script) walks
          migrations/[0-9][0-9][0-9]_*.sql in lexical order and SKIPS a file
          whose version is already recorded, so a duplicated version or a
          prefix that does not parse silently drops a migration;
      (b) applied-by-image: 001 creates the schema_migrations ledger and
          self-registers, and dev.sh applies in filename order gated on that
          ledger — the two halves of "applied, then recorded, then never
          re-applied";
      (c) additive-only: a field added to a shared table carries a DEFAULT
          (006's view_bindings.visibility), so an image still running old
          code keeps writing;
      (d) branching-interaction: type_defs carries the migration state the
          chapter validates against (migrated, schema_vers); dropping either
          column leaves the chapter describing a schema that is not there;
      (e) the chapter still names its three subsections and the root spec
          still inlines it, so the section cannot fall out of the book.

    The files are dune deps of this test, so they are copies in the build
    dir and these reads never touch the source tree. *)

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

let fail name msg =
  incr failures;
  Printf.eprintf "FAIL %s: %s\n" name msg

let check name hay needle =
  if not (contains ~needle hay) then
    fail name (Printf.sprintf "missing %S" needle)

let migration_files dir =
  match Sys.readdir dir with
  | names ->
    Array.to_list names
    |> List.filter (fun n -> Filename.check_suffix n ".sql")
    |> List.sort compare
  | exception Sys_error e ->
    fail "migrations/" (Printf.sprintf "cannot list %s: %s" dir e);
    []

let all_digits s =
  let ok = ref true in
  String.iter (fun c -> if not (c >= '0' && c <= '9') then ok := false) s;
  !ok

(* NNN_name.sql — dev.sh parses the prefix as $((10#NNN)), so exactly three
   digits and an underscore are what the runner can see. *)
let version_of name =
  if String.length name < 4 || name.[3] <> '_' then None
  else
    let digits = String.sub name 0 3 in
    if all_digits digits then Some (int_of_string digits) else None

let () =
  (* (a) one parseable version per file, and no version twice. *)
  let seen = Hashtbl.create 64 in
  List.iter
    (fun name ->
      match version_of name with
      | None -> fail "migrations/" (name ^ ": prefix is not NNN_")
      | Some v -> (
          match Hashtbl.find_opt seen v with
          | Some other ->
            fail "migrations/"
              (Printf.sprintf
                 "%s and %s share version %d; the version gate would skip one"
                 other name v)
          | None -> Hashtbl.add seen v name))
    (migration_files "../migrations");

  (* (b) the ledger, its first self-registration, and the gated apply loop. *)
  let m001 = read "../migrations/001_branches.sql" in
  check "migrations/001_branches.sql" m001
    "CREATE TABLE IF NOT EXISTS schema_migrations";
  check "migrations/001_branches.sql" m001
    "WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 1)";
  let dev = read "../scripts/dev.sh" in
  check "scripts/dev.sh" dev
    "SELECT coalesce(string_agg(version::text,','),'') FROM schema_migrations";
  check "scripts/dev.sh" dev
    "for m in \"$PP_ROOT/migrations\"/[0-9][0-9][0-9]_*.sql; do";
  check "scripts/dev.sh" dev "continue ;; esac";

  (* (c) additive-only: a new shared-table column is NOT NULL + DEFAULT. *)
  let m006 = read "../migrations/006_route_visibility.sql" in
  check "migrations/006_route_visibility.sql" m006
    "ADD COLUMN IF NOT EXISTS visibility text NOT NULL DEFAULT 'private'";

  (* (d) the per-type migration state the chapter validates against, plus 054
         mirror/view projection for migrated + schema_vers and user-plans seed. *)
  check "migrations/001_branches.sql" m001
    "migrated    boolean NOT NULL DEFAULT false";
  check "migrations/001_branches.sql" m001
    "schema_vers integer NOT NULL DEFAULT 1";
  let m054 = read "../migrations/054_type_schema_vers.sql" in
  check "migrations/054_type_schema_vers.sql" m054 "CREATE OR REPLACE VIEW tree_type_defs";
  check "migrations/054_type_schema_vers.sql" m054 "'schema_vers', NEW.schema_vers";
  check "migrations/054_type_schema_vers.sql" m054 "VALUES ('user-plans', 'system', true)";
  check "migrations/054_type_schema_vers.sql" m054
    "WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 54)";

  (* (e) the chapter keeps its subsections and stays inlined + implemented. *)
  let chapter = read "../borge/migrations.borg" in
  check "borge/migrations.borg" chapter "(subsection applied-by-image";
  check "borge/migrations.borg" chapter "(subsection additive-only";
  check "borge/migrations.borg" chapter "(subsection branching-interaction";
  check "borge/migrations.borg" chapter
    {|(subsection branching-interaction
   (doc "How migrations interact with branches")
   (status implemented)|};
  check "borge/migrations.borg" chapter "schema_vers";
  let root = read "../pricklypear.borg" in
  check "pricklypear.borg" root "(section migrations";
  check "pricklypear.borg" root
    {|(section migrations
  (doc "Book chapter — full text inlined from borge/migrations.borg")
  (status implemented)|};
  check "pricklypear.borg" root "(inline borge/migrations.borg)";

  if !failures > 0 then exit 1
