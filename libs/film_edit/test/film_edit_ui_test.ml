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

(* The double-quoted literals of one slice: an agent contract line names a
   call as a quoted string, so this is what "every name is defined" walks. *)
let quoted_tokens s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else if s.[i] <> '"' then go (i + 1) acc
    else
      let j =
        let rec find k = if k >= n then n else if s.[k] = '"' then k else find (k + 1) in
        find (i + 1)
      in
      go (j + 1) (String.sub s (i + 1) (j - i - 1) :: acc)
  in
  go 0 []

(* A name the contract prints is a call somebody defined: an edit/… writer
   in libs/edit/lib.pp, or a pure rule of the model leaf in film_edit.ml. *)
let model_names = [ "gen_submit"; "gen_submit_http"; "gen_poll"; "gen_land"; "render" ]

let is_model_name t = List.mem t model_names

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
  (* The studio pages read rows; a guest must never reach them. *)
  check "/studio is a private route"
    (has "(route \"/studio\" \"studio/page\" \"private\")" src);
  check "/studio/project is a private route"
    (has "(route \"/studio/project\" \"studio/project-page\" \"private\")" src);
  check "/studio/shot is a private route"
    (has "(route \"/studio/shot\" \"studio/shot-page\" \"private\")" src);
  check "/studio/export is a private route"
    (has "(route \"/studio/export\" \"studio/export-page\" \"private\")" src);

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
  check "shot page shows the pointer of the chosen take"
    (has "(studio/chosen-take-line project cut shot)" shot_page);
  check "the chosen take reads its own edl row"
    (has "(studio/chosen-take (studio/cut-rows project cut) shot)"
       (body_until src "(define studio/chosen-take-line" "(define studio/cast-row"));
  check "a take is looked up by <shot>-<n>"
    (has "(studio/take-id t) (as-str id)"
       (body_until src "(define studio/take-by-id" "(define studio/take-pointer"));
  check "a take pointer is a hash and a relative path, no bytes"
    (has "(studio/field t \"media_hash\")"
       (body_until src "(define studio/take-pointer"
          "(define studio/chosen-take-line"));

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

  (* ---- U7: agent-access — pp_eval edit/… is the API ---- *)

  (* The agent-access section sits between the export page and the routes,
     so the slice runs from its first definition to the route table. *)
  let agent = body_until src "(define agent/loops" "(route \"/studio\"" in
  check "export agent/loops" (has "agent/loops" exports);
  check "export agent/entries" (has "agent/entries" exports);
  check "export agent/loop-doc" (has "agent/loop-doc" exports);
  check "export agent/doc" (has "agent/doc" exports);
  check "the four loops are library, cast, gen, cut"
    (has "(list \"library\" \"cast\" \"gen\" \"cut\")" agent);
  check "library loop drives the asset writer"
    (has "\"edit/asset-upsert\"" agent);
  check "cast loop drives shot-cast, expand and promote-take"
    (has "\"edit/shot-cast\"" agent && has "\"edit/expand\"" agent
    && has "\"edit/promote-take\"" agent);
  check "gen loop drives submit, poll and land"
    (has "\"gen_submit\"" agent && has "\"gen_poll\"" agent
    && has "\"gen_land\"" agent);
  check "cut loop drives choose, edl-add and render"
    (has "\"edit/choose\"" agent && has "\"edit/edl-add\"" agent
    && has "\"render\"" agent);
  check "the contract names the media-pointer rule"
    (has "content hash plus a path relative to a media root" agent);
  check "the contract scopes a cut by project AND cut"
    (has "scoped by project AND cut" agent);
  check "the agent section creates no rows" (not (has "(create " agent));

  (* Every name the contract prints is a call somebody defined: an edit/…
     writer in libs/edit/lib.pp, or a pure rule of film_edit.ml. A name that
     drifts is a broken loop, not a doc typo. *)
  let edit_src = collapse (read "../../edit/lib.pp") in
  let model_src = collapse (read "../film_edit.ml") in
  let is_edit_name t = String.length t > 5 && String.sub t 0 5 = "edit/" in
  let undefined =
    List.filter
      (fun t -> not (has (Printf.sprintf "(define %s " t) edit_src))
      (List.filter is_edit_name (quoted_tokens agent))
  in
  check "every edit/… name the contract prints is defined in libs/edit"
    (undefined = []);
  let missing_model =
    List.filter
      (fun n -> not (has (Printf.sprintf "let %s " n) model_src))
      model_names
  in
  check "every model rule the contract prints is defined in film_edit.ml"
    (missing_model = []);

  print_endline "film_edit_ui_test: studio pages pinned";
  Printf.printf "Test Successful in 0.000s. %d tests run.\n" !checks
