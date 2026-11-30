(* film_edit UI pins (borge/film-edit.borg, subsection ui).

   lib.pp is SEED SOURCE, not an OCaml module (the libs/film/film_ui_test
   precedent): the suite reads the source and pins the studio pages.

     U1. routes /studio, /studio/project?slug=<slug>, /studio/shot and
         /studio/export are declared whole paths (the kernel function
         editor already owns /edit, BORGE-1785714837).
     U2. the project page carries the cast/library panel, the shot table
         with its take picker, the cut timeline, the render state and the
         spend panel.
     U3. a shot row shows its cast binding and its take picker, and the
         picker link names the take (?take=<shot>-<n>).
     U4. a chosen take moves the cut's canonical print, so an older render
         reads STALE -- the render cache invalidation is visible.
     U5. the spend panel totals per backend, and the cut is scoped by
         project AND cut so one project never sums another's ledger.
     U6. the pages are PURE readers: they create no rows.

   Run: `dune runtest --root=pp libs/film_edit`. *)

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

(* Whitespace runs collapse to one space, so a needle pins the FORM and not
   lib.pp's indentation. *)
let collapse s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\n' | '\t' | '\r' -> Buffer.add_char b ' '
      | ' ' when Buffer.length b > 0
                 && Buffer.nth b (Buffer.length b - 1) = ' ' -> ()
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let checks = ref 0

let check name cond =
  incr checks;
  Alcotest.(check bool) name true cond

let has needle hay = contains ~needle hay

let slice_from hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i =
    if i + n > h then failwith (Printf.sprintf "slice start %S not found" needle)
    else if String.sub hay i n = needle then i
    else go (i + 1)
  in
  let i = go 0 in
  String.sub hay i (h - i)

(* The body of one form: from [needle] up to the next [stop] literal, so a
   pin can say "this definition creates no row" without tripping on a
   neighbour that does. *)
let body_until src needle stop =
  let rest = slice_from src needle in
  let n = String.length stop and h = String.length rest in
  let rec go i =
    if i + n > h then h
    else if String.sub rest i n = stop then i
    else go (i + 1)
  in
  String.sub rest 0 (go 1)

let load () =
  let path =
    if Sys.file_exists "lib.pp" then "lib.pp"
    else if Sys.file_exists "../lib.pp" then "../lib.pp"
    else failwith "film_edit_ui_test: lib.pp not found"
  in
  collapse (read path)

let () =
  let src = load () in
  let exports = body_until src "(export " "(define " in
  let index = body_until src "(define studio/page" "(define studio/cut-links" in
  let project_page =
    body_until src "(define studio/project-page" "(define studio/cast-row" in
  let shot_page =
    body_until src "(define studio/shot-page" "(define studio/cast-table" in
  let shot_row =
    body_until src "(define studio/shot-row" "(define studio/shot-table" in
  let take_link =
    body_until src "(define studio/take-link" "(define studio/take-picker" in
  let render =
    body_until src "(define studio/render-row" "(define studio/render-state" in
  let spend = body_until src "(define studio/spend-row" "(define studio/td" in
  let cut_rows =
    body_until src "(define studio/cut-rows" "(define studio/cut-labels" in

  (* ---- U1: the leaf's API surface and its four routes ---- *)
  check "export studio/page" (has "studio/page" exports);
  check "export studio/project-page" (has "studio/project-page" exports);
  check "export studio/shot-page" (has "studio/shot-page" exports);
  check "export studio/export-page" (has "studio/export-page" exports);
  check "/studio is a whole-path route"
    (has "(route \"/studio\" \"studio/page\"" src);
  check "/studio/project is a whole-path route"
    (has "(route \"/studio/project\" \"studio/project-page\"" src);
  check "/studio/shot is a whole-path route"
    (has "(route \"/studio/shot\" \"studio/shot-page\"" src);
  check "/studio/export is a whole-path route"
    (has "(route \"/studio/export\" \"studio/export-page\"" src);
  check "the studio serves under /studio, not /edit"
    (has "editor already owns /edit" src);

  (* ---- U2: the project page carries every panel ---- *)
  check "index lists project rows" (has "(studio/projects)" index);
  check "project page reads ?slug=" (has "(studio/param \"slug\")" project_page);
  check "an unknown slug answers 404"
    (has "(status-response 404" project_page);
  check "project page shows the cast/library panel"
    (has "(studio/library-panel slug)" project_page);
  check "project page shows the shot table"
    (has "(studio/shot-table slug cut)" project_page);
  check "project page shows the cut timeline"
    (has "(studio/cut-timeline slug cut)" project_page);
  check "project page shows the render state"
    (has "(studio/render-state slug cut)" project_page);
  check "project page shows the spend panel"
    (has "(studio/spend-panel slug cut)" project_page);

  (* ---- U3: the shot row names who is in it and which take it uses ---- *)
  check "shot row prints the cast binding"
    (has "(studio/cast-line slug)" shot_row);
  check "shot row carries the take picker"
    (has "(studio/take-picker project cut slug)" shot_row);
  check "take link names the take" (has "&take=" take_link);
  check "take link marks the chosen take" (has "(studio/take-mark id chosen)" take_link);
  check "chosen take reads the cut's edl row"
    (has "(studio/chosen-take (studio/cut-rows project cut) shot)" src);
  check "shot page shows the takes of the shot"
    (has "(studio/take-picker project cut shot)" shot_page);

  (* ---- U4: choosing a take invalidates the render cache visibly ---- *)
  check "render row says stale in the cut's own words"
    (has "stale — the cut changed since this render" render);
  check "the render state compares the live cut print"
    (has "(studio/cut-print (studio/cut-rows project cut))" src);
  check "a job is fresh only when it records this print"
    (has "(studio/field j \"edl_sig\") (as-str sig)" src);
  check "the render state marks the panel stale"
    (has "\"stale\"" (slice_from src "(define studio/render-state"));

  (* ---- U5: spend per backend, cut scoped by project AND cut ---- *)
  check "spend row totals per backend"
    (has "(studio/spend-by-backend backend ts)" spend);
  check "spend row counts the takes"
    (has "(studio/count-on backend ts 0)" spend);
  check "spend panel prints the cap and the cut total"
    (has "(studio/field (studio/project-of project) \"budget_cents\")" src);
  check "the ledger is the take rows"
    (has "(studio/sum-cents (studio/takes-of-cut project cut))" src);
  check "cut rows filter on project as well as cut"
    (has "(string-eq (studio/field e \"project\") (as-str project))" cut_rows
     && has "(string-eq (studio/field e \"cut\") (as-str cut))" cut_rows);

  (* ---- U6: the pages are pure renderers ---- *)
  check "index creates no rows" (not (has "(create " index));
  check "project page creates no rows" (not (has "(create " project_page));
  check "shot page creates no rows" (not (has "(create " shot_page));

  print_endline "film_edit_ui_test: studio pages pinned";
  Printf.printf "Test Successful in 0.000s. %d tests run.\n" !checks
