(** Pricklypear Ukulele — real Nopales evaluation tests for borge/ukulele.borg:
      - #thesis      (every uke/next suggestion names move + input chord;
                      removing a style profile leaves the exact same candidate set)
      - #styles      (closed move-weight key validation with accepted-set error,
                      commutative + associative profile composition, pop reharmonize
                      ranks diatonic input first, explained edits)
      - #corpus      (Kadosh chart transition statistics reproduce exact transitions,
                      deterministic across reads, empty/deleted corpus falls back to
                      grammar-only with no stale counts, no derived data_rows type)
      - #faces       (/uke?frets=0000 Am7+C6 + lowest C, rev=1 ear-training hide/reveal,
                      /uke?prog=...&style=jazz reorders + names moves, arrange/shape/
                      solo/drill panels, byte-identical GETs, zero row writes)
      - #non-goals   (only ukepractice deftype, pure engine throws on DB/request prims,
                      usable explorer without style profiles)
      - #sequencing  (M1-M6 end-to-end purity + core mechanism verification) *)

open Pricklypear_lisp.Ast

module Eval = Pricklypear_lisp.Eval
module Env = Pricklypear_lisp.Env
module Reader = Pricklypear_lisp.Reader
module Control = Pricklypear_lisp.Control

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let strip_line_comments (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec go i in_str esc =
    if i >= len then Buffer.contents buf
    else
      let c = s.[i] in
      if in_str then (
        Buffer.add_char buf c;
        if esc then go (i + 1) true false
        else if c = '\\' then go (i + 1) true true
        else if c = '"' then go (i + 1) false false
        else go (i + 1) true false)
      else if c = '"' then (
        Buffer.add_char buf c;
        go (i + 1) true false)
      else if c = ';' then
        let rec skip j =
          if j >= len then len
          else if s.[j] = '\n' then (Buffer.add_char buf '\n'; j + 1)
          else skip (j + 1)
        in
        go (skip (i + 1)) false false
      else (
        Buffer.add_char buf c;
        go (i + 1) false false)
  in
  go 0 false false

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let str_of_atom = function
  | VStr s | VSymbol s -> s
  | v -> failwith ("expected string/symbol, got " ^ Reader.pp_value v)

let expect_vstr label = function
  | VStr s -> s
  | v -> Alcotest.failf "%s: expected VStr, got %s" label (Reader.pp_value v)

let expect_vint label = function
  | VInt n -> Int64.to_int n
  | v -> Alcotest.failf "%s: expected VInt, got %s" label (Reader.pp_value v)

let expect_vfloat label = function
  | VFloat f -> f
  | VInt n -> Int64.to_float n
  | v -> Alcotest.failf "%s: expected number, got %s" label (Reader.pp_value v)

let rec to_list = function
  | VNil -> []
  | VList xs -> xs
  | VPair (a, d) -> a :: to_list d
  | v -> Alcotest.failf "expected list, got %s" (Reader.pp_value v)

type harness = {
  eval_str : string -> value;
  deftypes : (string * string list) list ref;
  uke_deftypes : (string * string list) list ref;
  routes : (string * string) list ref;
  req_params : (string * string) list ref;
  req_hx : bool ref;
  song_rows : (string * string) list ref;
  forbid_io : bool ref;
  writes : int ref;
}

let make_harness () : harness =
  let prims = Eval.make_prim_table () in
  Prims_pure.install prims;
  let deftypes = ref [] in
  let uke_deftypes = ref [] in
  let loading_uke = ref false in
  let routes = ref [] in
  let req_params = ref [] in
  let req_hx = ref false in
  let song_rows = ref [] in
  let forbid_io = ref false in
  let writes = ref 0 in
  let reg name fn = Hashtbl.replace prims name fn in
  let check_io name =
    if !forbid_io then
      raise (Interp_error (Prim_error (name, "I/O prim forbidden in pure engine", "purity")))
  in
  reg "deftype" (fun args ->
      match args with
      | ty :: fields ->
          let tname = str_of_atom ty in
          let fnames = List.map str_of_atom fields in
          deftypes := (tname, fnames) :: !deftypes;
          if !loading_uke then uke_deftypes := (tname, fnames) :: !uke_deftypes;
          VStr ("defined type " ^ tname)
      | [] -> raise (Interp_error (Prim_error ("deftype", "bad args", "bad-args"))));
  reg "route" (fun args ->
      match args with
      | [ VStr path; VStr handler ] ->
          routes := (path, handler) :: !routes;
          VStr path
      | _ -> raise (Interp_error (Prim_error ("route", "bad args", "bad-args"))));
  reg "rows" (fun args ->
      check_io "rows";
      match args with
      | [ ty ] | [ ty; VInt _ ] ->
          if str_of_atom ty = "chordsong" then
            VList (List.map (fun (id, json) -> VPair (VStr id, VStr json)) !song_rows)
          else VList []
      | _ -> raise (Interp_error (Prim_error ("rows", "bad args", "bad-args"))));
  reg "create" (fun _ ->
      incr writes;
      raise (Interp_error (Prim_error ("create", "explorer must never write rows", "forbidden"))));
  reg "update" (fun _ ->
      incr writes;
      raise (Interp_error (Prim_error ("update", "explorer must never write rows", "forbidden"))));
  reg "update-field" (fun _ ->
      incr writes;
      raise (Interp_error (Prim_error ("update-field", "explorer must never write rows", "forbidden"))));
  reg "request-param" (fun args ->
      check_io "request-param";
      match args with
      | [ VStr k ] -> (
          match List.assoc_opt k !req_params with
          | Some v -> VStr v
          | None -> VNil)
      | _ -> VNil);
  reg "hx-request?" (fun _ ->
      check_io "hx-request?";
      VBool !req_hx);
  reg "current-author" (fun _ ->
      check_io "current-author";
      VStr "admin");
  reg "whoami" (fun _ ->
      check_io "whoami";
      VStr "admin");
  let env = Env.create () in
  Hashtbl.iter (fun name _ -> Env.define env name (VPrim name)) prims;
  List.iter
    (fun name -> Env.define env name (VPrim name))
    [ "apply"; "list/map"; "list/filter"; "list/foldl"; "list/foldr" ];
  let run expr =
    let budget = Eval.make_budget ~limit:2_000_000 () in
    Control.run_with_rim ~prims (fun () -> Eval.eval ~budget ~prims env expr)
  in
  let eval_str code =
    let forms = Reader.read_all (strip_line_comments code) in
    List.fold_left (fun _ f -> run f) VNil forms
  in
  let load_package path =
    let forms = Reader.read_all (strip_line_comments (read_file path)) in
    List.iter
      (fun form ->
        match form with
        | App (Var "package", _) -> ()
        | _ -> ignore (run form))
      forms
  in
  let libs_dir =
    if Sys.file_exists "../../std/lib.pp" then "../.."
    else if Sys.file_exists "libs/std/lib.pp" then "libs"
    else
      let rec up n d =
        if n > 10 then failwith "uke_test: libs/ directory not found"
        else
          let cand = Filename.concat d "libs" in
          if Sys.file_exists (Filename.concat cand "std/lib.pp") then cand
          else up (n + 1) (Filename.dirname d)
      in
      up 0 (Sys.getcwd ())
  in
  let lib_path pkg = Filename.concat (Filename.concat libs_dir pkg) "lib.pp" in
  load_package (lib_path "std");
  load_package (lib_path "html");
  load_package (lib_path "songs");
  loading_uke := true;
  load_package (lib_path "uke");
  loading_uke := false;
  { eval_str; deftypes; uke_deftypes; routes; req_params; req_hx; song_rows; forbid_io; writes }

let kadosh_chart =
  "key Am\nmeter 4/4\n\n[A]\n| Am | Dm | Am | Esus E |\n| Am | Dm | G | C |\n| Dm | Am | E7 | Am |\n"

(* ---- 1. thesis --------------------------------------------------------- *)

let test_thesis_provenance_and_profile_invariance () =
  let h = make_harness () in
  h.forbid_io := true;
  let moves =
    List.map (expect_vstr "move") (to_list (h.eval_str "uke/move-names"))
  in
  let cands =
    to_list
      (h.eval_str
         {|(uke/next (list (songs/parse-chord "Am") (songs/parse-chord "Dm")) (songs/parse-key "Am"))|})
  in
  Alcotest.(check bool) "non-empty candidates" true (List.length cands > 10);
  List.iter
    (fun c ->
      let fields = to_list c in
      Alcotest.(check bool) "at least 7 fields" true (List.length fields >= 7);
      let mv = expect_vstr "move" (List.nth fields 1) in
      let src = expect_vstr "input chord" (List.nth fields 6) in
      Alcotest.(check bool) ("move '" ^ mv ^ "' in grammar") true (List.mem mv moves);
      Alcotest.(check string) "names input chord Dm" "Dm" src)
    cands;
  (* Removing a style profile leaves the EXACT SAME candidate SET *)
  let cand_set expr =
    to_list (h.eval_str expr)
    |> List.map (fun c ->
           let fs = to_list c in
           (expect_vstr "glyph" (List.nth fs 0), expect_vstr "mv" (List.nth fs 1)))
    |> List.sort compare
  in
  let s_none =
    cand_set
      {|(uke/next-styled (list (songs/parse-chord "Am") (songs/parse-chord "Dm")) (songs/parse-key "Am") ())|}
  in
  let s_jazz =
    cand_set
      {|(uke/next-styled (list (songs/parse-chord "Am") (songs/parse-chord "Dm")) (songs/parse-key "Am") uke/style-jazz)|}
  in
  let s_math =
    cand_set
      {|(uke/next-styled (list (songs/parse-chord "Am") (songs/parse-chord "Dm")) (songs/parse-key "Am") uke/style-math-rock)|}
  in
  Alcotest.(check (list (pair string string)))
    "jazz has identical candidate set to unprofiled" s_none s_jazz;
  Alcotest.(check (list (pair string string)))
    "math-rock has identical candidate set to unprofiled" s_none s_math

(* ---- 2. styles --------------------------------------------------------- *)

let test_styles_validation_composition_and_reharmonize () =
  let h = make_harness () in
  h.forbid_io := true;
  (* Built-in profiles validate cleanly *)
  List.iter
    (fun s ->
      ignore (h.eval_str (Printf.sprintf {|(uke/validate-profile (uke/style %S))|} s)))
    [ "jazz"; "math-rock"; "worship"; "pop" ];
  (* Unknown move-weight key raises error naming both key and accepted set *)
  (match
     h.eval_str
       {|(uke/make-profile "bad" () (list (list "telepathy" 2.0)) () ())|}
   with
   | v -> Alcotest.failf "expected error for unknown move key, got %s" (Reader.pp_value v)
   | exception Interp_error (User_error (msg, _)) ->
       Alcotest.(check bool) "mentions unknown key" true
         (contains ~needle:"telepathy" msg);
       Alcotest.(check bool) "mentions accepted moves" true
         (contains ~needle:"diatonic" msg && contains ~needle:"tritone-sub" msg));
  (* Commutativity & associativity of profile composition on candidate scores *)
  let scores expr =
    to_list (h.eval_str expr)
    |> List.map (fun c ->
           let fs = to_list c in
           ( expect_vstr "glyph" (List.nth fs 0)
           , expect_vstr "mv" (List.nth fs 1)
           , Printf.sprintf "%.6f" (expect_vfloat "score" (List.nth fs 3)) ))
    |> List.sort compare
  in
  let jm =
    scores
      {|(uke/next-styled (list (songs/parse-chord "C") (songs/parse-chord "G7"))
          (songs/parse-key "C")
          (uke/compose-profiles uke/style-jazz uke/style-math-rock))|}
  in
  let mj =
    scores
      {|(uke/next-styled (list (songs/parse-chord "C") (songs/parse-chord "G7"))
          (songs/parse-key "C")
          (uke/compose-profiles uke/style-math-rock uke/style-jazz))|}
  in
  Alcotest.(check (list (triple string string string)))
    "compose jazz+math-rock is commutative on scores" jm mj;
  let assoc_l =
    scores
      {|(uke/next-styled (list (songs/parse-chord "C") (songs/parse-chord "G7"))
          (songs/parse-key "C")
          (uke/compose-profiles
            (uke/compose-profiles uke/style-jazz uke/style-math-rock)
            uke/style-worship))|}
  in
  let assoc_r =
    scores
      {|(uke/next-styled (list (songs/parse-chord "C") (songs/parse-chord "G7"))
          (songs/parse-key "C")
          (uke/compose-profiles
            uke/style-jazz
            (uke/compose-profiles uke/style-math-rock uke/style-worship)))|}
  in
  Alcotest.(check (list (triple string string string)))
    "compose is associative on scores" assoc_l assoc_r;
  (* Reharmonizing a diatonic four-bar under pop returns the input as highest-ranked *)
  let reharm_pop =
    to_list
      (h.eval_str
         {|(uke/reharmonize
             (list (songs/parse-chord "C") (songs/parse-chord "G")
                   (songs/parse-chord "Am") (songs/parse-chord "F"))
             uke/style-pop)|})
  in
  Alcotest.(check bool) "multiple reharm paths returned" true (List.length reharm_pop >= 2);
  let best = to_list (List.hd reharm_pop) in
  let best_chords =
    to_list (List.nth best 1)
    |> List.map (fun c ->
           expect_vstr "chord"
             (h.eval_str
                (Printf.sprintf "(songs/chord-str (quote %s))" (Reader.pp_value c))))
  in
  Alcotest.(check (list string)) "pop top path is input C G Am F"
    [ "C"; "G"; "Am"; "F" ] best_chords;
  Alcotest.(check int) "pop top path has 0 edits" 0 (List.length (to_list (List.nth best 2)));
  (* Alternative paths carry explicit (index from to move why) edit annotations *)
  let alt = to_list (List.nth reharm_pop 1) in
  let alt_edits = to_list (List.nth alt 2) in
  Alcotest.(check bool) "alternative carries at least 1 edit" true (List.length alt_edits >= 1);
  let e0 = to_list (List.hd alt_edits) in
  Alcotest.(check int) "edit has 5 fields (idx from to move why)" 5 (List.length e0)

(* ---- 3. corpus --------------------------------------------------------- *)

let test_corpus_kadosh_and_empty_fallback () =
  let h = make_harness () in
  h.forbid_io := true;
  let stats_expr =
    Printf.sprintf {|(uke/corpus-stats (list %S))|} kadosh_chart
  in
  let s1 = h.eval_str stats_expr in
  let s2 = h.eval_str stats_expr in
  Alcotest.(check string) "identical across two reads"
    (Reader.pp_value s1) (Reader.pp_value s2);
  let fs = to_list s1 in
  let total = expect_vint "total transitions" (List.nth fs 1) in
  (* 13 chord events in Kadosh sample -> 12 adjacent transitions *)
  Alcotest.(check int) "12 transitions in Kadosh sample" 12 total;
  (* Actual Kadosh transitions: i->iv (Am->Dm occurs twice), iv->i (Dm->Am twice) *)
  let c_i_iv =
    expect_vint "i->iv"
      (h.eval_str
         (Printf.sprintf
            {|(uke/corpus-roman-count (uke/corpus-stats (list %S)) "i" "iv")|}
            kadosh_chart))
  in
  Alcotest.(check int) "i -> iv count is 2" 2 c_i_iv;
  let c_iv_i =
    expect_vint "iv->i"
      (h.eval_str
         (Printf.sprintf
            {|(uke/corpus-roman-count (uke/corpus-stats (list %S)) "iv" "i")|}
            kadosh_chart))
  in
  Alcotest.(check int) "iv -> i count is 2" 2 c_iv_i;
  (* Deleting corpus rows -> empty stats, no stale counts, falls back to grammar-only *)
  let empty_stats = to_list (h.eval_str "(uke/corpus-stats (list))") in
  Alcotest.(check int) "empty corpus has 0 transitions" 0
    (expect_vint "empty total" (List.nth empty_stats 1));
  let order_of expr =
    to_list (h.eval_str expr)
    |> List.map (fun r -> expect_vstr "glyph" (List.hd (to_list r)))
  in
  let g_only =
    order_of
      {|(uke/next (list (songs/parse-chord "Am")) (songs/parse-key "Am"))|}
  in
  let c_empty =
    order_of
      {|(uke/next-with-corpus (list (songs/parse-chord "Am")) (songs/parse-key "Am") () (uke/corpus-stats (list)))|}
  in
  Alcotest.(check (list string)) "empty corpus matches grammar-only ranking" g_only c_empty

(* ---- 4. faces ---------------------------------------------------------- *)

let test_faces_explorer_panels_and_determinism () =
  let h = make_harness () in
  (* Route registered *)
  Alcotest.(check (option string)) "/uke route registered" (Some "uke/page")
    (List.assoc_opt "/uke" !(h.routes));
  (* Seed one chordsong row for corpus reads; explorer MUST NOT write any row *)
  h.song_rows :=
    [ ("cs-1", Yojson.Safe.to_string (`Assoc [ ("slug", `String "kadosh"); ("body", `String kadosh_chart) ])) ];
  (* 1. /uke?frets=0000 -> both Am7 and C6, diagram, marks C as actual lowest pitch *)
  h.req_hx := true;
  h.req_params := [ ("frets", "0000") ];
  let html1 = expect_vstr "frets=0000" (h.eval_str "(uke/page)") in
  let html2 = expect_vstr "frets=0000 repeat" (h.eval_str "(uke/page)") in
  Alcotest.(check string) "two identical GETs are byte-identical" html1 html2;
  Alcotest.(check bool) "renders Am7" true (contains ~needle:"Am7" html1);
  Alcotest.(check bool) "renders C6" true (contains ~needle:"C6" html1);
  Alcotest.(check bool) "marks C as actual lowest pitch" true
    (contains ~needle:"lowest: C (string C, midi 60)" html1);
  Alcotest.(check bool) "includes ambiguity chip" true
    (contains ~needle:"ambiguous" html1);
  (* 2. /uke?frets=0000&rev=1 -> ear-training hides names until reveal=1 *)
  h.req_params := [ ("frets", "0000"); ("rev", "1") ];
  let ear_hidden = expect_vstr "rev=1" (h.eval_str "(uke/page)") in
  Alcotest.(check bool) "hides Am7 before reveal" false (contains ~needle:"Am7" ear_hidden);
  Alcotest.(check bool) "shows reveal link" true (contains ~needle:"Reveal names" ear_hidden);
  h.req_params := [ ("frets", "0000"); ("rev", "1"); ("reveal", "1") ];
  let ear_shown = expect_vstr "reveal=1" (h.eval_str "(uke/page)") in
  Alcotest.(check bool) "shows Am7 after reveal" true (contains ~needle:"Am7" ear_shown);
  (* 3. /uke?prog=Am|Dm|Am|Esus&style=jazz reorders next-chord cards + names moves *)
  h.req_params := [ ("prog", "Am|Dm|Am|Esus") ];
  let prog_plain = expect_vstr "prog plain" (h.eval_str "(uke/page)") in
  h.req_params := [ ("prog", "Am|Dm|Am|Esus"); ("style", "jazz") ];
  let prog_jazz = expect_vstr "prog jazz" (h.eval_str "(uke/page)") in
  Alcotest.(check bool) "jazz reorders cards vs plain" true (prog_plain <> prog_jazz);
  Alcotest.(check bool) "labels move family" true (contains ~needle:"uke-move-" prog_jazz);
  Alcotest.(check bool) "labels grammar vs songbook prior" true
    (contains ~needle:"grammar " prog_jazz && contains ~needle:"songbook prior (" prog_jazz);
  (* 3b. /uke?prog=Am|Dm|Am|Esus&style=bogus falls back cleanly to unstyled ranking *)
  h.req_params := [ ("prog", "Am|Dm|Am|Esus"); ("style", "bogus") ];
  let prog_bogus = expect_vstr "prog bogus style" (h.eval_str "(uke/page)") in
  Alcotest.(check string) "bogus style query falls back identically to unstyled"
    prog_plain prog_bogus;
  (* 4. /uke?prog=C|Am|F|G&target=C -> arranged progression with total movement 10 *)
  h.req_params := [ ("prog", "C|Am|F|G"); ("target", "C") ];
  let arr_html = expect_vstr "arrange" (h.eval_str "(uke/page)") in
  Alcotest.(check bool) "total movement 10" true (contains ~needle:"total movement 10" arr_html);
  (* 5. /uke?shape=1212 -> neighborhood graph with self-loop on symmetric dim7 *)
  h.req_params := [ ("shape", "1212") ];
  let shape_html = expect_vstr "shape" (h.eval_str "(uke/page)") in
  Alcotest.(check bool) "dim7 slide self-loop shown" true
    (contains ~needle:"[self-loop]" shape_html);
  (* 6. /uke?drill=legato&seed=7&tempo=90 -> tab + tempo ladder *)
  h.req_params := [ ("drill", "legato"); ("seed", "7"); ("tempo", "90") ];
  let drill_html = expect_vstr "drill" (h.eval_str "(uke/page)") in
  Alcotest.(check bool) "tempo ladder starts at 90" true
    (contains ~needle:"tempo ladder: 90 100" drill_html);
  Alcotest.(check bool) "four-line tab present" true
    (contains ~needle:"G| " drill_html && contains ~needle:"A| " drill_html);
  (* 7. /uke?melody=...&chart=... -> solo tab + reconciliation *)
  h.req_params := [ ("melody", "C5 E5 G5"); ("chart", "key C\n[A]\n| C |\n") ];
  let solo_html = expect_vstr "solo" (h.eval_str "(uke/page)") in
  Alcotest.(check bool) "solo tab rendered" true (contains ~needle:"G| " solo_html);
  (* 8. XSS escaping across prog / frets / key query params + no double-escaping in strong *)
  let check_no_xss label html =
    Alcotest.(check bool) (label ^ ": no raw <script>") false
      (contains ~needle:"<script>" html);
    Alcotest.(check bool) (label ^ ": no raw <img") false
      (contains ~needle:"<img " html);
    Alcotest.(check bool) (label ^ ": no raw onerror=") false
      (contains ~needle:"onerror=" html)
  in
  h.req_params := [ ("prog", "<script>alert(1)</script>|Am"); ("key", {|"><img src=x onerror=1>|}) ];
  let xss_prog = expect_vstr "xss prog" (h.eval_str "(uke/page)") in
  check_no_xss "xss prog+key" xss_prog;
  Alcotest.(check bool) "escaped script text present" true
    (contains ~needle:"&lt;script&gt;alert(1)&lt;/script&gt;" xss_prog);
  h.req_params := [ ("frets", "<script>alert(1)</script>"); ("key", {|"><img src=x onerror=1>|}) ];
  let xss_frets = expect_vstr "xss frets" (h.eval_str "(uke/page)") in
  check_no_xss "xss frets+key" xss_frets;
  h.req_params := [ ("frets", "0000"); ("key", {|"><img src=x onerror=1>|}); ("rev", "1") ];
  let xss_rev = expect_vstr "xss rev" (h.eval_str "(uke/page)") in
  check_no_xss "xss rev+key" xss_rev;
  (* Zero double-escaping of html/strong (e.g. &amp;lt; never emitted) *)
  Alcotest.(check bool) "no double-escaped ampersand in frets=0000" false
    (contains ~needle:"&amp;" html1);
  (* Zero row writes across all explorer GET views *)
  Alcotest.(check int) "zero writes across all explorer GET views" 0 !(h.writes)

(* ---- 5. non-goals & core M1-M5 purity ---------------------------------- *)

let test_non_goals_purity_and_core_m1_m5 () =
  let h = make_harness () in
  (* Sole deftype declared by libs/uke is ukepractice *)
  let uke_types = List.map fst !(h.uke_deftypes) in
  Alcotest.(check (list string)) "only ukepractice deftype in libs/uke"
    [ "ukepractice" ] uke_types;
  (* Pure engine runs with ALL I/O prims throwing *)
  h.forbid_io := true;
  (* M1: 0000 -> Am7 & C6, 1212 -> 4 symmetric dim7s, 2000 lowest is 60 *)
  Alcotest.(check int) "lowest of (2 0 0 0) is 60 (C4)" 60
    (expect_vint "lowest" (h.eval_str "(uke/lowest (uke/midis (list 2 0 0 0)))"));
  let dim7s = to_list (h.eval_str {|(uke/names "1212")|}) in
  Alcotest.(check int) "1212 has 4 symmetric dim7 names" 4 (List.length dim7s);
  (* M3: C Am F G arrange cost = 10; C9 omits 5 *)
  Alcotest.(check int) "arrange C Am F G cost = 10" 10
    (expect_vint "cost"
       (h.eval_str
          {|(uke/arrange-cost (list (songs/parse-chord "C") (songs/parse-chord "Am")
                                    (songs/parse-chord "F") (songs/parse-chord "G")))|}));
  Alcotest.(check string) "C9 omits 5" "(5)"
    (Reader.pp_value (h.eval_str {|(uke/omitted (songs/parse-chord "C9"))|}));
  (* M5: deterministic drills *)
  let d1 = expect_vstr "d1" (h.eval_str {|(uke/drill-text (uke/drill-legato 7 6 "7/8" (songs/parse-key "C")))|}) in
  let d2 = expect_vstr "d2" (h.eval_str {|(uke/drill-text (uke/drill-legato 7 6 "7/8" (songs/parse-key "C")))|}) in
  Alcotest.(check string) "identical seed yields identical drill text" d1 d2;
  (* Usable pure explorer even with no style profiles *)
  let no_style_html =
    expect_vstr "pure explorer"
      (h.eval_str {|(uke/render-explorer (list (list "prog" "C|Am|F|G")) (list))|})
  in
  Alcotest.(check bool) "explorer works without styles or corpus" true
    (contains ~needle:"uke-next-card" no_style_html)

let () =
  Printexc.register_printer (function
    | Interp_error e -> Some ("Interp_error(" ^ pp_interp_error e ^ ")")
    | _ -> None);
  Alcotest.run "pricklypear-ukulele"
    [ ( "thesis"
      , [ ("uke/next names move + input chord; removing style keeps candidate set", `Quick,
           test_thesis_provenance_and_profile_invariance) ] )
    ; ( "styles"
      , [ ("profile key validation, commutative+associative compose, pop reharmonize", `Quick,
           test_styles_validation_composition_and_reharmonize) ] )
    ; ( "corpus"
      , [ ("Kadosh transitions, determinism, empty-corpus grammar fallback", `Quick,
           test_corpus_kadosh_and_empty_fallback) ] )
    ; ( "faces"
      , [ ("/uke explorer panels, ear-training, style toggles, byte-identical zero-write GETs", `Quick,
           test_faces_explorer_panels_and_determinism) ] )
    ; ( "non-goals"
      , [ ("sole ukepractice deftype, pure engine I/O isolation, core M1-M5 checks", `Quick,
           test_non_goals_purity_and_core_m1_m5) ] ) ]
