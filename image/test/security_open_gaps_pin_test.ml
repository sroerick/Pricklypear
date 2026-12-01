(* Pinned-requirement guard for borge/security.borg#laws/open-gaps.

    The section's declared verification is a grep check: "no section claims a
    mechanism is built unless the cited module exists and is referenced by an
    (implements …) or a live prim". These static checks (no DB, no Eio, no
    decoders) make that check mechanical instead of a matter of the reader
    noticing:

    G1. Every path cited by an (implements …) line in the chapter exists on
        disk — a citation of a module that is not there is a claim, not a
        receipt.
    G2. No bullet of the §open-gaps queue names (with §) a subsection of this
        chapter whose status is [implemented] — a built mechanism is recorded
        in the chapter (agent note, implements line, subsection status), never
        left standing in the honest queue of what is still open.

    Needles are built by concatenation where they would otherwise match this
    file's own text. *)

(* The pp/ root (the directory holding pricklypear.borg). Dune runs the test
   from _build/default/image/test, but a plain `dune build @all` from the
   worktree root starts higher up, so accept both the pp/ root and its
   enclosing worktree root rather than assuming one cwd. *)
let rec repo_root n dir =
  if n > 20 then
    failwith "security_open_gaps_pin_test: repo root not found from cwd"
  else if Sys.file_exists (Filename.concat dir "pricklypear.borg") then dir
  else
    let nested = Filename.concat dir "pp" in
    if Sys.file_exists (Filename.concat nested "pricklypear.borg") then nested
    else if Filename.dirname dir = dir then
      failwith "security_open_gaps_pin_test: repo root not found from cwd"
    else repo_root (n + 1) (Filename.dirname dir)

let root = lazy (repo_root 0 (Sys.getcwd ()))

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let exists path = Sys.file_exists path

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

(* Index of NEEDLE at or after START, or -1. *)
let find_from hay needle start =
  let nh = String.length hay and nn = String.length needle in
  let rec go i =
    if i + nn > nh then -1
    else if String.sub hay i nn = needle then i
    else go (i + 1)
  in
  go start

let chapter = "borge/" ^ "security.borg"

let chapter_body () = read_file (Filename.concat (Lazy.force root) chapter)

(* --- G1: every (implements …) citation names a file that exists ---------- *)

let is_implements_marker body i =
  String.length body - i >= 12 && String.sub body i 12 = "(implements "

(* Tokens between the marker and the closing paren of an (implements …) line. *)
let implements_tokens body from until =
  let slice = String.sub body from (until - from) in
  String.split_on_char '"' slice
  |> List.map (fun s -> s)
  |> String.concat ""
  |> String.split_on_char '\n'
  |> List.concat_map (String.split_on_char ' ')
  |> List.concat_map (String.split_on_char '\t')
  |> List.filter (fun s -> s <> "" && String.contains s '/')
  |> List.filter (fun s -> not (String.contains s '('))

let implements_citations body =
  let n = String.length body in
  let rec go i acc =
    if i >= n then acc
    else if is_implements_marker body i then
      let j = i + 12 in
      let rec close k = if k >= n then n else if body.[k] = ')' then k else close (k + 1) in
      let stop = close j in
      go (stop + 1) (implements_tokens body j stop @ acc)
    else go (i + 1) acc
  in
  go 0 []

let test_implements_paths_exist () =
  let body = chapter_body () in
  let citations = implements_citations body in
  Alcotest.(check bool) (chapter ^ " cites at least one module") true
    (List.length citations > 0);
  List.iter
    (fun rel ->
      Alcotest.(check bool)
        (Printf.sprintf "%s: cited %S exists" chapter rel)
        true
        (exists (Filename.concat (Lazy.force root) rel)))
    citations

(* --- G2: no open-gaps bullet names an implemented subsection ------------- *)

let id_chars c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '/' -> true
  | _ -> false

let ids_after (line : string) : string list =
  let n = String.length line in
  let rec go i acc =
    if i >= n then List.rev acc
    else if line.[i] = '\xc2' && i + 1 < n && line.[i + 1] = '\xa7' then
      (* UTF-8 section sign: take the identifier that follows it. *)
      let rec take j = if j < n && id_chars line.[j] then take (j + 1) else j in
      let stop = take (i + 2) in
      if stop = i + 2 then go (i + 2) acc
      else
        let id = String.sub line (i + 2) (stop - (i + 2)) in
        let bare =
          match List.rev (String.split_on_char '/' id) with
          | last :: _ -> last
          | [] -> id
        in
        go stop (bare :: acc)
    else go (i + 1) acc
  in
  go 0 []

let status_of body id =
  let marker = "(sub" ^ "section " ^ id in
  let i = find_from body marker 0 in
  if i = -1 then None
  else
    let after = i + String.length marker in
    let bounded =
      String.length body > after
      &&
      let c = body.[after] in
      c = '\n' || c = ' ' || c = '\r'
    in
    if not bounded then None
    else
      let window_end = min (String.length body) (after + 4000) in
      let window = String.sub body after (window_end - after) in
      let s = find_from window ("(status " ^ "") 0 in
      if s = -1 then None
      else
        let start = s + String.length "(status " in
        let rec stop k =
          if k >= String.length window then k
          else
            match window.[k] with ')' | ' ' | '\n' | '\r' -> k | _ -> stop (k + 1)
        in
        let e = stop start in
        Some (String.sub window start (e - start))

let trimmed_lines (s : string) : string list =
  String.split_on_char '\n' s |> List.map String.trim

let test_open_gaps_lists_only_open_items () =
  let body = chapter_body () in
  let start = find_from body ("(section " ^ "open-gaps") 0 in
  Alcotest.(check bool) (chapter ^ " keeps the open-gaps section") true
    (start >= 0);
  let slice = String.sub body start (String.length body - start) in
  let bullets =
    trimmed_lines slice |> List.filter (fun l -> String.length l > 1 && l.[0] = '-')
  in
  Alcotest.(check bool) "the open-gaps queue has bullets" true
    (List.length bullets > 0);
  List.iter
    (fun bullet ->
      List.iter
        (fun id ->
          match status_of body id with
          | Some "implemented" ->
              failwith
                (Printf.sprintf
                   "%s §open-gaps still lists §%s, but that subsection's \
                    status is implemented (move it into the chapter's record)"
                   chapter id)
          | _ -> ())
        (ids_after bullet))
    bullets

let () =
  Alcotest.run "security-open-gaps-pin"
    [
      ( "pin",
        [
          Alcotest.test_case "G1 implements citations exist" `Quick
            test_implements_paths_exist;
          Alcotest.test_case "G2 open gaps lists only open items" `Quick
            test_open_gaps_lists_only_open_items;
        ] );
    ]
