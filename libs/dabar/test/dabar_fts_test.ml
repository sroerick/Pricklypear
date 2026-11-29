(* libs/dabar FTS pins (borge/dabar.borg, subsection search-fts).

   lib.pp is SEED SOURCE, not an OCaml module (the film_ingest_test
   precedent): the suite reads the source and asserts the ranked
   Postgres full-text search over verse text that the package exports.

     F1. term extraction: the query is lowercased, split on spaces and
         filtered -- function words (dabar/search-stopwords) and 1-char
         tokens carry no verse signal and are dropped.
     F2. candidates come from the image's FTS prim (find-text-fts) when
         it is exported, with the ILIKE find-text scan as the guard'ed
         fallback, so search never dies on an image without the prim.
     F3. scoring is phrase weight (3 per whole-phrase occurrence) plus
         term frequency plus a 2-point first-content-term bonus; hits
         are ordered best-first and capped at 40.
     F4. the panel is the results surface: it prints the ranked count,
         links every hit into the study view (/dabar?ref=) and is what
         the /dabar route renders for a non-empty q.

   Run: `dune runtest --root=pp libs/dabar`. *)

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

(* Whitespace runs collapse to one space, so a needle pins the FORM and not
   lib.pp's indentation (the film_shape_test helper). *)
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

let has needle hay = contains ~needle hay

let load () =
  let path =
    if Sys.file_exists "lib.pp" then "lib.pp"
    else if Sys.file_exists "../lib.pp" then "../lib.pp"
    else failwith "dabar_fts_test: lib.pp not found"
  in
  collapse (read path)

(* --- reference model of the ranked scan -------------------------------- *)

(* dabar/search-stopwords, kept in sync with lib.pp by the source pins. *)
let stopwords =
  [ "the"; "and"; "of"; "to"; "in"; "a"; "an"; "is"; "for"; "that"; "with";
    "on"; "but"; "not"; "him"; "her"; "his"; "was"; "were"; "be"; "he";
    "she"; "they"; "it" ]

let lower s = String.lowercase_ascii s

let words s =
  List.filter (fun t -> t <> "") (String.split_on_char ' ' (lower s))

let stopword t = String.length t < 2 || List.mem t stopwords

(* F1: the content terms of a query. *)
let terms q = List.filter (fun t -> not (stopword t)) (words q)

(* Non-overlapping, case-insensitive occurrences (dabar/count-occur). *)
let count_occur hay needle =
  let h = lower hay and n = lower needle in
  let ln = String.length n in
  if ln = 0 then 0
  else begin
    let rec go i acc =
      if i + ln > String.length h then acc
      else if String.sub h i ln = n then go (i + ln) (acc + 1)
      else go (i + 1) acc
    in
    go 0 0
  end

(* F3: 3 per whole-phrase occurrence + term frequency + 2 for the first
   content term (dabar/hit-score + dabar/score-loop). *)
let score text q ts =
  let text = lower text and ql = lower q in
  let rec loop i acc = function
    | [] -> acc
    | t :: rest ->
      let n = count_occur text t in
      loop (i + 1) (acc + (if n = 0 then 0 else n + if i = 0 then 2 else 0))
        rest
  in
  3 * count_occur text ql + loop 0 0 ts

(* dabar/dedupe-loop: first candidate per verse id wins. *)
let dedupe rows =
  let rec go seen acc = function
    | [] -> List.rev acc
    | (id, _) :: rest ->
      if List.mem id seen then go seen acc rest
      else go (id :: seen) ((List.hd ((id, List.nth rows 0) :: [])) :: acc) rest
  in
  let rec go2 seen acc = function
    | [] -> List.rev acc
    | ((id, _) as row) :: rest ->
      if List.mem id seen then go2 seen acc rest
      else go2 (id :: seen) (row :: acc) rest
  in
  ignore go;
  go2 [] [] rows

(* dabar/sort-hits: descending, stable on the candidate order. *)
let ranked q rows =
  let ts = terms q in
  let scored = List.map (fun ((id, text) as row) -> (score text q ts, row)) rows in
  let scored =
    List.stable_sort (fun (a, _) (b, _) -> compare b a) scored
  in
  ignore ts;
  List.map snd scored

let take n xs =
  let rec go n acc = function
    | [] -> List.rev acc
    | _ when n = 0 -> List.rev acc
    | x :: rest -> go (n - 1) (x :: acc) rest
  in
  go n [] xs

(* F3: the ordered cap. *)
let hits q rows = take 40 (ranked q rows)

let ids rs = List.map fst rs

(* --- checks ------------------------------------------------------------ *)

let source_pins src =
  (* F1: export + the stopword table and the split/filter pipeline. *)
  Alcotest.(check bool) "export dabar/search-stopwords"
    true (has "(define dabar/search-stopwords" src);
  Alcotest.(check bool) "stopwords include function words"
    true (has "\"the\" \"and\" \"of\" \"to\"" src);
  Alcotest.(check bool) "export dabar/search-terms"
    true (has "(define dabar/search-terms" src);
  Alcotest.(check bool) "terms split the lowercased query"
    true (has "(string-split (dabar/lower q) \" \")" src);
  Alcotest.(check bool) "1-char tokens dropped"
    true (has "(< (string-length t) 2)" src);

  (* F2: the FTS prim first, the ILIKE scan as the guard'ed fallback. *)
  Alcotest.(check bool) "export dabar/fts-find"
    true (has "(define dabar/fts-find" src);
  Alcotest.(check bool) "candidates ride find-text-fts"
    true (has "(find-text-fts (quote bible-verse) \"text\" (as-str term) 100)" src);
  Alcotest.(check bool) "fallback is the find-text scan"
    true
      (has
         "(guard (lambda (e) (find-text (quote bible-verse) \"text\" (as-str term) 100))"
         src);
  Alcotest.(check bool) "per-term candidates are unioned"
    true (has "(dabar/fts-scan (cdr terms) (append acc (dabar/fts-find (car terms))))" src);
  Alcotest.(check bool) "duplicate verses deduped"
    true (has "(define dabar/dedupe-loop" src);

  (* F3: phrase weight, term frequency, first-term bonus, ordered cap. *)
  Alcotest.(check bool) "phrase occurrence weighted 3"
    true (has "(* 3 (dabar/count-occur text (dabar/lower q)))" src);
  Alcotest.(check bool) "term frequency plus first-term bonus"
    true (has "(+ acc (if (= n 0) 0 (+ n (if (= i 0) 2 0))))" src);
  Alcotest.(check bool) "hits ordered descending"
    true (has "(> (car h) (car (car sorted)))" src);
  Alcotest.(check bool) "ranked scan capped at 40"
    true (has "(dabar/take 40 (dabar/rows-of" src);
  Alcotest.(check bool) "no-content query falls back to bible/search"
    true (has "(if (null? terms) (bible/search q)" src);

  (* F4: the panel surface and the route wiring. *)
  Alcotest.(check bool) "panel carries the dabar-fts class"
    true (has "(html/attr \"class\" \"bible-hits dabar-fts\")" src);
  Alcotest.(check bool) "panel reports the ranked count"
    true (has "ranked hits over verse text (best match first)" src);
  Alcotest.(check bool) "each hit links into the study view"
    true (has "(string-append \"/dabar?ref=\" (as-str (dict-get f \"ref\")))" src);
  Alcotest.(check bool) "route renders the FTS panel for q"
    true (has "(dabar/search-panel-fts q)" src)

let extraction () =
  Alcotest.(check (list string)) "stopwords and 1-char tokens dropped"
    [ "love"; "god" ] (terms "The love of God");
  Alcotest.(check (list string)) "query lowercased" [ "love" ] (terms "LOVE");
  Alcotest.(check (list string)) "all-stopword query has no terms" []
    (terms "the and of to in a");
  (* Three non-overlapping hits: "Love", "love", and the prefix of
     "loveliness" -- the scan advances past each match (dabar/count-from). *)
  Alcotest.(check int) "non-overlapping occurrences" 3
    (count_occur "Love love loveliness" "love")

let scoring () =
  let ts = terms "love enemies" in
  let phrase = score "love your enemies" "love enemies" ts in
  let single = score "love your neighbour" "love enemies" ts in
  Alcotest.(check bool) "phrase+first-term beats a single term" true
    (phrase > single);
  Alcotest.(check bool) "term frequency lifts a hit" true
    (score "love love" "love" [ "love" ] > score "love" "love" [ "love" ]);
  Alcotest.(check bool) "first content term gets the bonus" true
    (score "love" "love enemies" ts > score "enemies" "love enemies" ts)

let ordering () =
  let rows =
    [ ("v1", "the sheep"); ("v2", "love"); ("v3", "love love love");
      ("v4", "love your enemies"); ("v5", "love enemies") ]
  in
  let q = "love enemies" in
  (* Scores under F3 for q = "love enemies": v5 "love enemies" = 3 (whole
     phrase) + (1+2) + 1 = 7; v3 "love love love" = 0 + (3+2) + 0 = 5;
     v4 "love your enemies" = 0 + (1+2) + 1 = 4; v2 "love" = 3; v1 "the
     sheep" matches no content term and scores 0. Every candidate is kept,
     best first, and the phrase hit outranks raw term frequency. *)
  Alcotest.(check (list string)) "best match first"
    [ "v5"; "v3"; "v4"; "v2"; "v1" ] (ids (hits q rows));
  Alcotest.(check (list string)) "duplicate candidate keeps the first"
    [ "v1"; "v2" ]
    (ids (dedupe [ ("v1", "a"); ("v1", "b"); ("v2", "c") ]))

let cap () =
  let rows =
    List.init 50 (fun i -> (Printf.sprintf "v%02d" i, String.concat " " (List.init (i + 1) (fun _ -> "love"))))
  in
  let hs = hits "love" rows in
  Alcotest.(check int) "ordered cap is 40" 40 (List.length hs);
  Alcotest.(check string) "cap keeps the best hit" "v49" (List.hd (ids hs))

let () =
  let src = load () in
  Alcotest.run "dabar_fts"
    [ ( "source",
        [ Alcotest.test_case "search-fts is implemented in lib.pp" `Quick
            (fun () -> source_pins src) ] );
      ( "terms",
        [ Alcotest.test_case "term extraction" `Quick extraction ] );
      ( "rank",
        [ Alcotest.test_case "relevance scoring" `Quick scoring;
          Alcotest.test_case "best-first + dedupe" `Quick ordering;
          Alcotest.test_case "ordered cap" `Quick cap ] ) ]
