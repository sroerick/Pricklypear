(* libs/dabar FTS tests (borge/dabar.borg, subsection search-fts).

   Evaluates ../lib.pp directly through the real Nopales interpreter
   (Pricklypear_lisp + Prims_pure) with mock find-text-fts and find-text
   prims, verifying the actual Lisp code — not an OCaml shadow model:

     F1. dabar/count-occur matches at index 0 AND index > 0 (catches the
         old (substring hay i (+ i n)) bug where Nopales substring takes
         LENGTH, not end index), case-insensitively and non-overlapping.
     F2. dabar/search-terms lowercases, splits on spaces, and drops
         stopwords and 1-char tokens.
     F3. dabar/search / dabar/search-rank / dabar/fts-find call
         find-text-fts when present, fall back cleanly to find-text when
         find-text-fts is absent or raises, and fall back to bible/search
         when a query has no content terms.
     F4. Ranking scores whole-phrase hits (3x) + term frequency + first-term
         bonus (+2), dedupes duplicate verse ids keeping first, sorts
         best-first, and caps results at 40.
     F5. dabar/search-panel-fts renders the ranked count and /dabar?ref=
         study links in ranked order, and dabar/panel-for-request dispatches
         non-empty q to dabar/search-panel-fts.

   Run: `dune runtest --root=pp libs/dabar`. *)

open Pricklypear_lisp

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let strip_line_comments s =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec loop i in_str =
    if i >= len then Buffer.contents buf
    else
      let c = s.[i] in
      if in_str then begin
        Buffer.add_char buf c;
        if c = '\\' && i + 1 < len then begin
          Buffer.add_char buf s.[i + 1];
          loop (i + 2) true
        end else if c = '"' then loop (i + 1) false
        else loop (i + 1) true
      end else if c = '"' then begin
        Buffer.add_char buf c;
        loop (i + 1) true
      end else if c = ';' then
        let rec skip j =
          if j >= len || s.[j] = '\n' then j else skip (j + 1)
        in
        let j = skip i in
        if j < len then Buffer.add_char buf '\n';
        loop (if j < len then j + 1 else j) false
      else begin
        Buffer.add_char buf c;
        loop (i + 1) false
      end
  in
  loop 0 false

let load_lib_source () =
  let path =
    if Sys.file_exists "lib.pp" then "lib.pp"
    else if Sys.file_exists "../lib.pp" then "../lib.pp"
    else failwith "dabar_fts_test: lib.pp not found"
  in
  strip_line_comments (read_file path)

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let index_of ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i =
    if i + n > h then None
    else if String.sub hay i n = needle then Some i
    else go (i + 1)
  in
  go 0

(* Construct a (id . fields-json) pair matching Crud.find_text / find_text_fts. *)
let mk_row ~id ~ref_str ~text =
  let esc s =
    let b = Buffer.create (String.length s) in
    String.iter
      (function
        | '"' -> Buffer.add_string b "\\\""
        | '\\' -> Buffer.add_string b "\\\\"
        | c -> Buffer.add_char b c)
      s;
    Buffer.contents b
  in
  let json =
    Printf.sprintf {|{"ref":"%s","text":"%s"}|} (esc ref_str) (esc text)
  in
  Ast.VPair (Ast.VStr id, Ast.VStr json)

(* Extract the verse id list from any Nopales list (VList or VPair chain)
   of (id . fields) pairs. *)
let row_ids v =
  List.map
    (function
      | Ast.VPair (Ast.VStr id, _) -> id
      | other ->
          Alcotest.failf "expected (id . fields) pair, got %s"
            (Reader.pp_value other))
    (Prims_common.list_of_value v)

let string_list_of_val v =
  List.map
    (function
      | Ast.VStr s -> s
      | other ->
          Alcotest.failf "expected VStr, got %s" (Reader.pp_value other))
    (Prims_common.list_of_value v)

let int_of_val = function
  | Ast.VInt n -> Int64.to_int n
  | other -> Alcotest.failf "expected VInt, got %s" (Reader.pp_value other)

let str_of_val = function
  | Ast.VStr s -> s
  | other -> Alcotest.failf "expected VStr, got %s" (Reader.pp_value other)

type db_call = {
  type_arg : string;
  field_arg : string;
  query_arg : string;
  limit_arg : int;
}

let parse_db_call ~prim args =
  match args with
  | [ (Ast.VSymbol t | Ast.VStr t); Ast.VStr f; Ast.VStr q; Ast.VInt lim ] ->
      { type_arg = t; field_arg = f; query_arg = q; limit_arg = Int64.to_int lim }
  | _ ->
      Alcotest.failf "%s received unexpected args: [%s]" prim
        (String.concat "; " (List.map Reader.pp_value args))

(* Boot a real Nopales interpreter loaded with libs/dabar/lib.pp and the
   caller's mock DB/UI prims. *)
let make_env ?find_text_fts ?find_text ?bible_search ?request_param () =
  let prims = Eval.make_prim_table () in
  Prims_pure.install prims;
  (* (route path fn) is a top-level declaration at the bottom of lib.pp. *)
  Hashtbl.replace prims "route" (fun _ -> Ast.VNil);
  (match find_text_fts with
   | Some fn -> Hashtbl.replace prims "find-text-fts" fn
   | None -> ());
  (match find_text with
   | Some fn -> Hashtbl.replace prims "find-text" fn
   | None -> ());
  (match bible_search with
   | Some fn -> Hashtbl.replace prims "bible/search" fn
   | None ->
       Hashtbl.replace prims "bible/search" (fun _ -> Ast.VList []));
  (match request_param with
   | Some fn -> Hashtbl.replace prims "request-param" fn
   | None -> Hashtbl.replace prims "request-param" (fun _ -> Ast.VNil));
  (* Minimal HTML + bible/search-form stubs for testing dabar/search-panel-fts. *)
  Hashtbl.replace prims "html/join" (function
    | [ Ast.VList xs ] ->
        Ast.VStr
          (String.concat ""
             (List.map (function Ast.VStr s -> s | v -> Reader.pp_value v) xs))
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "html/attr" (function
    | [ Ast.VStr k; Ast.VStr v ] -> Ast.VStr (Printf.sprintf "%s=\"%s\"" k v)
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "html/h1" (function
    | [ Ast.VStr s ] -> Ast.VStr ("<h1>" ^ s ^ "</h1>")
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "html/p*" (function
    | [ Ast.VStr attrs; Ast.VStr body ] ->
        Ast.VStr (Printf.sprintf "<p %s>%s</p>" attrs body)
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "html/ul" (function
    | [ Ast.VStr attrs; Ast.VStr body ] ->
        Ast.VStr (Printf.sprintf "<ul %s>%s</ul>" attrs body)
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "html/li" (function
    | [ _attrs; Ast.VStr body ] -> Ast.VStr ("<li>" ^ body ^ "</li>")
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "html/a" (function
    | [ Ast.VStr href; Ast.VStr label ] ->
        Ast.VStr (Printf.sprintf "<a href=\"%s\">%s</a>" href label)
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "html/text" (function
    | [ Ast.VStr s ] -> Ast.VStr s
    | [ v ] -> Ast.VStr (Reader.pp_value v)
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "bible/search-form" (function
    | [ Ast.VStr q ] -> Ast.VStr (Printf.sprintf "<form q=\"%s\"></form>" q)
    | _ -> Ast.VStr "<form></form>");
  let env = Env.create () in
  Hashtbl.iter (fun name _ -> Env.define env name (Ast.VPrim name)) prims;
  let src = load_lib_source () in
  (try
     ignore
       (Control.run_with_rim ~prims (fun () ->
            Eval.read_eval_all_direct ~prims env src))
   with Reader.Reader_error (msg, line, col) ->
     Alcotest.failf "Reader_error at %d:%d: %s" line col msg);
  (prims, env)

let eval (prims, env) code =
  Control.run_with_rim ~prims (fun () ->
      Eval.eval_string_direct ~prims env ~budget:(Eval.make_budget ()) code)

(* --- tests ------------------------------------------------------------- *)

let test_count_occur () =
  let rt = make_env () in
  (* Index 0 match *)
  Alcotest.(check int) "match at index 0" 1
    (int_of_val (eval rt {|(dabar/count-occur "love" "love")|}));
  (* Index > 0 match: previously broken when substring received (+ i n) *)
  Alcotest.(check int) "single match at index > 0" 1
    (int_of_val
       (eval rt {|(dabar/count-occur "For God so loved the world" "love")|}));
  Alcotest.(check int) "multiple matches at index > 0" 2
    (int_of_val
       (eval rt {|(dabar/count-occur "abc love def love ghi" "love")|}));
  (* Mixed index 0 and index > 0, case-insensitive, non-overlapping *)
  Alcotest.(check int) "index 0 + index > 0 case-insensitive" 3
    (int_of_val
       (eval rt {|(dabar/count-occur "Love love loveliness" "love")|}));
  Alcotest.(check int) "non-overlapping advance" 2
    (int_of_val (eval rt {|(dabar/count-occur "aaaa" "aa")|}));
  Alcotest.(check int) "empty needle returns 0" 0
    (int_of_val (eval rt {|(dabar/count-occur "For God so loved" "")|}));
  Alcotest.(check int) "no match returns 0" 0
    (int_of_val (eval rt {|(dabar/count-occur "In the beginning" "love")|}))

let test_search_terms () =
  let rt = make_env () in
  Alcotest.(check (list string)) "stopwords and 1-char tokens dropped"
    [ "love"; "god" ]
    (string_list_of_val (eval rt {|(dabar/search-terms "The love of God")|}));
  Alcotest.(check (list string)) "lowercased"
    [ "love" ]
    (string_list_of_val (eval rt {|(dabar/search-terms "LOVE")|}));
  Alcotest.(check (list string)) "all-stopword query has no terms"
    []
    (string_list_of_val (eval rt {|(dabar/search-terms "the and of to in a")|}));
  Alcotest.(check (list string)) "extra spaces and 1-char tokens filtered"
    [ "grace"; "mercy" ]
    (string_list_of_val (eval rt {|(dabar/search-terms "  a  b  grace   mercy  ")|}))

let sample_corpus =
  [
    mk_row ~id:"v1" ~ref_str:"BSB:Psa:23:1" ~text:"The Lord is my shepherd";
    mk_row ~id:"v2" ~ref_str:"BSB:1Jo:4:8" ~text:"God is love";
    mk_row ~id:"v3" ~ref_str:"BSB:1Co:13:4" ~text:"Truly love love love endures";
    mk_row ~id:"v4" ~ref_str:"BSB:Mat:5:44" ~text:"I tell you, love your enemies";
    mk_row ~id:"v5" ~ref_str:"BSB:Luk:6:27" ~text:"Always love enemies with grace";
  ]

let matching_rows term =
  let needle = String.lowercase_ascii term in
  List.filter
    (function
      | Ast.VPair (_, Ast.VStr json) ->
          contains ~needle (String.lowercase_ascii json)
      | _ -> false)
    sample_corpus

let test_fts_prim_used_and_ranked () =
  let fts_calls = ref [] in
  let ilike_calls = ref [] in
  let rt =
    make_env
      ~find_text_fts:(fun args ->
        let c = parse_db_call ~prim:"find-text-fts" args in
        fts_calls := !fts_calls @ [ c ];
        Ast.VList (matching_rows c.query_arg))
      ~find_text:(fun args ->
        let c = parse_db_call ~prim:"find-text" args in
        ilike_calls := !ilike_calls @ [ c ];
        Ast.VList (matching_rows c.query_arg))
      ()
  in
  let res = eval rt {|(dabar/search "love enemies")|} in
  (* Verify find-text-fts was called for each content term and find-text was NOT *)
  Alcotest.(check int) "find-text-fts called twice (love, enemies)" 2
    (List.length !fts_calls);
  Alcotest.(check int) "find-text NOT called when find-text-fts succeeds" 0
    (List.length !ilike_calls);
  Alcotest.(check (list string)) "find-text-fts received content terms"
    [ "love"; "enemies" ]
    (List.map (fun c -> c.query_arg) !fts_calls);
  List.iter
    (fun c ->
      Alcotest.(check string) "type is bible-verse" "bible-verse" c.type_arg;
      Alcotest.(check string) "field is text" "text" c.field_arg;
      Alcotest.(check int) "limit is 100" 100 c.limit_arg)
    !fts_calls;
  (* Scores for q = "love enemies" (ALL matches at index > 0!):
       v5 "Always love enemies with grace" = 3 (phrase) + (1+2) + 1 = 7
       v3 "Truly love love love endures"   = 0 + (3+2) + 0 = 5
       v4 "I tell you, love your enemies"  = 0 + (1+2) + 1 = 4
       v2 "God is love"                    = 0 + (1+2) + 0 = 3
     Also v4 and v5 matched BOTH terms, proving dedupe keeps each id once! *)
  Alcotest.(check (list string)) "ranked best-first and deduped"
    [ "v5"; "v3"; "v4"; "v2" ] (row_ids res);
  (* dabar/search-rank agrees identically *)
  let res2 = eval rt {|(dabar/search-rank "love enemies")|} in
  Alcotest.(check (list string)) "dabar/search-rank matches dabar/search"
    [ "v5"; "v3"; "v4"; "v2" ] (row_ids res2)

let test_fallback_when_fts_absent () =
  let ilike_calls = ref [] in
  let rt =
    make_env
      (* No find-text-fts registered in this environment! *)
      ~find_text:(fun args ->
        let c = parse_db_call ~prim:"find-text" args in
        ilike_calls := !ilike_calls @ [ c ];
        Ast.VList (matching_rows c.query_arg))
      ()
  in
  let res = eval rt {|(dabar/search "love enemies")|} in
  Alcotest.(check int) "find-text fallback called for both terms" 2
    (List.length !ilike_calls);
  Alcotest.(check (list string)) "fallback query terms"
    [ "love"; "enemies" ]
    (List.map (fun c -> c.query_arg) !ilike_calls);
  Alcotest.(check (list string)) "fallback still ranks best-first"
    [ "v5"; "v3"; "v4"; "v2" ] (row_ids res)

let test_fallback_when_fts_errors () =
  let fts_tried = ref 0 in
  let ilike_calls = ref [] in
  let rt =
    make_env
      ~find_text_fts:(fun _args ->
        incr fts_tried;
        raise (Ast.Interp_error (Ast.Prim_error ("find-text-fts", "unavailable", "failed"))))
      ~find_text:(fun args ->
        let c = parse_db_call ~prim:"find-text" args in
        ilike_calls := !ilike_calls @ [ c ];
        Ast.VList (matching_rows c.query_arg))
      ()
  in
  let res = eval rt {|(dabar/fts-find "love")|} in
  Alcotest.(check int) "find-text-fts attempted once" 1 !fts_tried;
  Alcotest.(check int) "find-text fallback called once" 1 (List.length !ilike_calls);
  Alcotest.(check (list string)) "fallback returns matching rows"
    [ "v2"; "v3"; "v4"; "v5" ] (row_ids res)

let test_stopword_only_falls_back_to_bible_search () =
  let bible_q = ref None in
  let fts_calls = ref 0 in
  let rt =
    make_env
      ~find_text_fts:(fun _ -> incr fts_calls; Ast.VList [])
      ~bible_search:(function
        | [ Ast.VStr q ] ->
            bible_q := Some q;
            Ast.VList [ mk_row ~id:"fallback-1" ~ref_str:"BSB:Gen:1:1" ~text:"In the beginning" ]
        | _ -> Ast.VList [])
      ()
  in
  let res = eval rt {|(dabar/search "the and of")|} in
  Alcotest.(check int) "find-text-fts skipped for all-stopword query" 0 !fts_calls;
  Alcotest.(check (option string)) "delegated to bible/search"
    (Some "the and of") !bible_q;
  Alcotest.(check (list string)) "returns bible/search rows"
    [ "fallback-1" ] (row_ids res)

let test_ordered_cap_40 () =
  let fifty_rows =
    List.init 50 (fun i ->
        let reps = String.concat " " (List.init (i + 1) (fun _ -> "love")) in
        mk_row
          ~id:(Printf.sprintf "v%02d" i)
          ~ref_str:(Printf.sprintf "BSB:Psa:119:%d" (i + 1))
          ~text:("prefix " ^ reps))
  in
  let rt =
    make_env ~find_text_fts:(fun _ -> Ast.VList fifty_rows) ()
  in
  let ids = row_ids (eval rt {|(dabar/search "love")|}) in
  Alcotest.(check int) "capped at 40 hits" 40 (List.length ids);
  Alcotest.(check string) "highest-scoring verse is first" "v49" (List.hd ids);
  Alcotest.(check string) "40th hit is v10" "v10" (List.nth ids 39)

let test_panel_and_route_wiring () =
  let rt =
    make_env
      ~find_text_fts:(fun args ->
        let c = parse_db_call ~prim:"find-text-fts" args in
        Ast.VList (matching_rows c.query_arg))
      ~request_param:(function
        | [ Ast.VStr "q" ] -> Ast.VStr "love enemies"
        | _ -> Ast.VNil)
      ()
  in
  let html = str_of_val (eval rt {|(dabar/panel-for-request)|}) in
  Alcotest.(check bool) "panel carries dabar-fts class" true
    (contains ~needle:"bible-hits dabar-fts" html);
  Alcotest.(check bool) "panel prints ranked hit count" true
    (contains ~needle:"4 ranked hits over verse text (best match first)" html);
  Alcotest.(check bool) "panel links hits into /dabar?ref=" true
    (contains ~needle:"/dabar?ref=BSB:Luk:6:27" html);
  match
    ( index_of ~needle:"/dabar?ref=BSB:Luk:6:27" html,
      index_of ~needle:"/dabar?ref=BSB:1Jo:4:8" html )
  with
  | Some best, Some worst ->
      Alcotest.(check bool) "best match rendered before lowest match" true
        (best < worst)
  | _ -> Alcotest.fail "expected both BSB:Luk:6:27 and BSB:1Jo:4:8 in rendered HTML"

let () =
  Alcotest.run "dabar_fts"
    [
      ( "count-occur",
        [ Alcotest.test_case "index 0 and index > 0 substring counting" `Quick
            test_count_occur ] );
      ( "terms",
        [ Alcotest.test_case "term extraction via real Nopales" `Quick
            test_search_terms ] );
      ( "dispatch",
        [ Alcotest.test_case "uses find-text-fts when present and ranks hits"
            `Quick test_fts_prim_used_and_ranked;
          Alcotest.test_case "falls back to find-text when find-text-fts absent"
            `Quick test_fallback_when_fts_absent;
          Alcotest.test_case "falls back to find-text when find-text-fts errors"
            `Quick test_fallback_when_fts_errors;
          Alcotest.test_case "all-stopword query falls back to bible/search"
            `Quick test_stopword_only_falls_back_to_bible_search ] );
      ( "rank",
        [ Alcotest.test_case "40-hit ordered cap over 50 mid-string rows" `Quick
            test_ordered_cap_40;
          Alcotest.test_case "panel rendering and /dabar?q= route dispatch" `Quick
            test_panel_and_route_wiring ] );
    ]
