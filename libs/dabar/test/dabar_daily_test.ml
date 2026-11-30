(* libs/dabar daily-scripture pins (borge/dabar.borg, subsection
   daily-scripture).

   lib.pp is SEED SOURCE, not an OCaml module (the dabar_fts_test
   precedent): the suite reads the source and asserts the verse-of-the-day
   picker and the daily-note delivery that the package exports.

     D1. dabar/daily-ref is DETERMINISTIC and stateless: the day index is
         days since 1970-01-01 in image-local time, book ordinal = 1 + (n
         mod 66), the chapter walks the book's chapter count and the verse
         the chapter's verse count. Same ref all day for every user, a
         different ref tomorrow, nothing stored.
     D2. dabar/daily-deliver writes three things in one job: the verse text
         (bible/verse), an outline node in the daily note (slug
         daily-YYYY-MM-DD, the calendar convention) whose body carries a
         (bible BOOK C V) ref, and an ntfy push whose Click: is the dabar
         study URL (dabar/daily-click).
     D3. delivery is idempotent: the daily note's outline is checked for
         today's ref marker before appending, so a job re-fire is a no-op.

   Run: `dune runtest --root=pp libs/dabar`. *)

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

(* Whitespace runs collapse, so a needle pins the FORM and not lib.pp's
   indentation (the film_shape_test helper). *)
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

let index_of needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i =
    if i + n > h then None
    else if String.sub hay i n = needle then Some i
    else go (i + 1)
  in
  go 0

(* The slice of lib.pp between two anchors, so a pin can talk about ONE
   definition's body without tripping on the same form elsewhere. *)
let slice ~after ~before src =
  match (index_of after src, index_of before src) with
  | Some i, Some j when j > i ->
      String.sub src (i + String.length after) (j - i - String.length after)
  | _ -> ""

let load () =
  let path =
    if Sys.file_exists "lib.pp" then "lib.pp"
    else if Sys.file_exists "../lib.pp" then "../lib.pp"
    else failwith "dabar_daily_test: lib.pp not found"
  in
  collapse (read path)

(* --- D1: reference model of the deterministic picker ------------------- *)

let canon_books = 66
let chapter_count _book = 50
let verse_count _book _ch = 30

(* The day walk of dabar/daily-ref over a stand-in canon of 66 books. *)
let pick n =
  let book = 1 + (n mod canon_books) in
  let ch = 1 + (n / canon_books mod chapter_count book) in
  (book, ch, 1 + (n mod verse_count book ch))

let epoch_day = 20_000
let period = canon_books * chapter_count 1 * verse_count 1 1

let picker () =
  Alcotest.(check (triple int int int)) "same day, same ref"
    (pick epoch_day) (pick epoch_day);
  Alcotest.(check bool) "advances next day" true
    (pick epoch_day <> pick (epoch_day + 1));
  Alcotest.(check int) "book 66 closes the canon walk" 66
    (let b, _, _ = pick 65 in b);
  Alcotest.(check int) "the walk wraps back to book 1" 1
    (let b, _, _ = pick 66 in b);
  Alcotest.(check bool) "chapter moves on inside one book" true
    (let _, c1, _ = pick 66 and _, c2, _ = pick 132 in c1 <> c2);
  Alcotest.(check bool) "every verse lands inside its chapter" true
    (List.for_all
       (fun n ->
         let _, c, v = pick n in
         v >= 1 && v <= verse_count 1 c)
       (List.init 12 (fun i -> epoch_day + i)));
  Alcotest.(check bool) "the cycle repeats with no stored state" true
    (pick epoch_day = pick (epoch_day + period));
  Alcotest.(check bool) "every day of one canon lap is a distinct ref" true
    (let refs = List.init canon_books (fun i -> pick (epoch_day + i)) in
     List.length (List.sort_uniq compare refs) = canon_books);
  Alcotest.(check bool) "no day is ref-less: book/chapter/verse are all >= 1"
    true
    (List.for_all
       (fun n ->
         let b, c, v = pick n in
         b >= 1 && c >= 1 && v >= 1)
       (List.init 200 (fun i -> epoch_day + i)))

(* --- D2/D3: reference model of the daily-note delivery ------------------ *)

let starts_with ~prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

(* dabar/daily-ref's ref marker for one day: (bible BOOK C V). *)
let marker n =
  let b, c, v = pick n in
  Printf.sprintf "(bible %d %d %d)" b c v

(* dabar/daily-deliver's append: skip when a kid body already starts with
   today's marker (the dedupe check before outline/add-child-by-id). *)
let deliver bodies m =
  if List.exists (fun b -> starts_with ~prefix:m b) bodies then bodies
  else bodies @ [ m ^ "\n\nverse text\n" ]

let delivery () =
  let m = marker epoch_day in
  Alcotest.(check bool) "the node body is a (bible …) ref" true
    (starts_with ~prefix:"(bible " m);
  let once = deliver [] m in
  Alcotest.(check int) "first call appends one verse node" 1
    (List.length once);
  Alcotest.(check string) "the node body carries today's ref" m
    (String.sub (List.hd once) 0 (String.length m));
  Alcotest.(check int) "second call same day is a no-op" 1
    (List.length (deliver once m));
  Alcotest.(check int) "the next day appends a second node" 2
    (List.length (deliver once (marker (epoch_day + 1))))

(* --- source pins ------------------------------------------------------- *)

let source_pins src =
  (* D1: the stateless day walk. *)
  Alcotest.(check bool) "export dabar/daily-ref"
    true (has "(define dabar/daily-ref" src);
  Alcotest.(check bool) "consults the day index"
    true (has "(dabar/day-index)" src);
  Alcotest.(check bool) "day index is days since 1970-01-01"
    true
      (has "(lambda () (date-diff-days \"1970-01-01\" (date-today)))" src);
  Alcotest.(check bool) "book ordinal walks the canon"
    true (has "(bible/book-by-ordinal (+ 1 (mod n 66)))" src);
  Alcotest.(check bool) "chapter walks bible/chapter-count"
    true
      (has "(+ 1 (mod (quotient n 66) (bible/chapter-count book)))" src);
  Alcotest.(check bool) "verse count comes from the chapter"
    true (has "(bible/chapter book c)" src);
  Alcotest.(check bool) "verse walks the chapter's verse count"
    true (has "(list book c (if (<= vc 0) 1 (+ 1 (mod n vc))))" src);

  (* D2: the daily note + the ntfy push. *)
  Alcotest.(check bool) "export dabar/daily-deliver"
    true (has "(define dabar/daily-deliver" src);
  Alcotest.(check bool) "verse text via bible/verse"
    true (has "(bible/verse book c v)" src);
  Alcotest.(check bool) "the daily note slug is daily-YYYY-MM-DD"
    true (has "(string-append \"daily-\" day)" src);
  Alcotest.(check bool) "a fresh day starts from the empty outline"
    true (has "(notes/doc/empty-outline day)" src);
  Alcotest.(check bool) "an existing note is read back as an outline"
    true (has "(notes/doc/outline prev)" src);
  Alcotest.(check bool) "the verse lands as a root-level outline node"
    true (has "(outline/add-child-by-id tree \"root\" node)" src);
  Alcotest.(check bool) "the node body carries a (bible …) ref"
    true
      (has
         "(string-append \"(bible \" (as-str book) \" \" (as-str c) \" \" \
          (as-str v) \")\")"
         src);
  Alcotest.(check bool) "the note is upserted as a daily note"
    true (has "(notes/doc/upsert slug day new-tree \"daily\" \"note\" day)" src);
  Alcotest.(check bool) "the push carries the study Click:"
    true (has "(ntfy/send/click title text (dabar/daily-click book c v))" src);
  Alcotest.(check bool) "export dabar/daily-click"
    true (has "(define dabar/daily-click" src);
  Alcotest.(check bool) "the Click: is the dabar study URL"
    true
      (has
         "\"/dabar?book=\" (as-str book) \"&chapter=\" (as-str c) \"&verse=\" \
          (as-str v)"
         src);

  (* D3: the re-fire dedupe. *)
  Alcotest.(check bool) "export dabar/daily-has?"
    true (has "(define dabar/daily-has?" src);
  Alcotest.(check bool) "kids are scanned for the marker"
    true (has "(dabar/starts-with? (outline/body (car kids)) marker)" src);
  Alcotest.(check bool) "today's marker short-circuits the append"
    true
      (has
         "(if (dabar/daily-has? tree marker) (string-append \"already: \" \
          ref-str)"
         src);
  Alcotest.(check bool) "the marker leads the appended node body"
    true (has "(string-append marker \"\\n\\n\" text \"\\n\")" src);

  (* D1/D2/D3: the pins above say the forms exist SOMEWHERE in lib.pp. These
     slice the one definition each behaviour lives in, so a form that drifts
     into another fn (or the random Surprise control) stops counting. *)
  (* The slice stops before the trailing doc string: the prose names
     bible/random-row as the Surprise control, and the pin is about the
     definition's BODY, not its commentary. *)
  let ref_body =
    slice ~after:"(define dabar/daily-ref" ~before:"\"Verse-of-the-day as" src
  in
  Alcotest.(check bool) "the picker body is non-empty" true
    (String.length ref_body > 0);
  Alcotest.(check bool) "the picker body walks the canon ordinally"
    true (has "(bible/book-by-ordinal (+ 1 (mod n 66)))" ref_body);
  (* The docstring names bible/random-row as the Surprise control it is NOT,
     so pin the CALL form rather than the bare symbol. *)
  Alcotest.(check bool) "the picker body is the daily cycle, not the random row"
    false (has "(bible/random-row" ref_body);
  Alcotest.(check bool) "the picker body stores nothing"
    false (has "notes/doc/upsert" ref_body);

  let day_body =
    slice ~after:"(define dabar/day-index" ~before:"(define dabar/inter" src
  in
  Alcotest.(check bool) "the day index body is one date-diff over today"
    true (has "(date-diff-days \"1970-01-01\" (date-today))" day_body);

  let deliver_body =
    slice ~after:"(define dabar/daily-deliver" ~before:"(define dabar/daily-has-loop" src
  in
  Alcotest.(check bool) "the delivery body is non-empty" true
    (String.length deliver_body > 0);
  Alcotest.(check bool) "the delivery body resolves the day's ref"
    true (has "(dabar/daily-ref)" deliver_body);
  Alcotest.(check bool) "the delivery body reads the verse text"
    true (has "(bible/verse book c v)" deliver_body);
  Alcotest.(check bool) "the delivery body dedupes before appending"
    true (has "(dabar/daily-has? tree marker)" deliver_body);
  Alcotest.(check bool) "the delivery body appends to the daily note"
    true (has "(notes/doc/upsert slug day new-tree \"daily\" \"note\" day)" deliver_body);
  Alcotest.(check bool) "the delivery body pings ntfy with the study Click:"
    true (has "(ntfy/send/click title text (dabar/daily-click book c v))" deliver_body);
  Alcotest.(check bool) "a re-fire returns status instead of a second node"
    true (has "(string-append \"already: \" ref-str)" deliver_body)

let () =
  let src = load () in
  Alcotest.run "dabar_daily"
    [ ( "source",
        [ Alcotest.test_case "daily-scripture is implemented in lib.pp"
            `Quick (fun () -> source_pins src) ] );
      ("picker", [ Alcotest.test_case "deterministic day walk" `Quick picker ]);
      ( "delivery",
        [ Alcotest.test_case "append + idempotency" `Quick delivery ] ) ]
