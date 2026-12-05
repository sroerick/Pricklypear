(* libs/workout-ksf-cjc render-assert tests (borge/workout-ksf-cjc.borg).

   Evaluates ../lib.pp directly through the real Nopales interpreter
   (Pricklypear_lisp + Prims_pure) with the real std + html libraries and
   mock workout/* data helpers, verifying:

     W1. Package manifest parses as `workout-ksf-cjc` exporting `agenda`.
     W2. Top-level `(route "/workout/cjc" "workout-ksf-cjc/agenda" "private")`
         registers cleanly on load.
     W3. `(workout-ksf-cjc/agenda)` returns a render-html value containing:
         - the current program name (`KSF — CJC block @ 20kg`),
         - a `60/60` target reference line,
         - the what's-next section (history-based, empty-history, and
           in-progress resume modes),
         - the chart node (`<canvas id="cjcChart"`, Chart.js, quoted CSV),
         - unescaped links to the log flow (`/workout/log`, `/workout`,
           and `/workout/run?id=...` when an active KSF session exists).
     W4. Composes with `workout/*`: filters only `ksf` sessions, caps recent
         list at 8 sessions, and orders chart data chronologically.

   Run: `dune runtest --root=pp libs/workout-ksf-cjc`. *)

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

let find_file candidates =
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None ->
      Alcotest.failf "file not found; tried: %s" (String.concat ", " candidates)

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let count_occurrences ~needle hay =
  let n = String.length needle and h = String.length hay in
  if n = 0 then 0
  else
    let rec go i acc =
      if i + n > h then acc
      else if String.sub hay i n = needle then go (i + n) (acc + 1)
      else go (i + 1) acc
    in
    go 0 0

type mock_session = {
  id : string;
  date : string;
  program : string;
  sets_done : int;
}

let json_esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let mk_session_pair (s : mock_session) : Ast.value =
  let json =
    Printf.sprintf {|{"date":"%s","program":"%s"}|}
      (json_esc s.date) (json_esc s.program)
  in
  Ast.VPair (Ast.VStr s.id, Ast.VStr json)

let load_forms_into ~prims env src =
  let clean = strip_line_comments src in
  let forms =
    try Reader.read_all clean
    with Reader.Reader_error (msg, line, col) ->
      Alcotest.failf "Reader_error at %d:%d: %s" line col msg
  in
  Control.run_with_rim ~prims (fun () ->
      List.iter
        (fun form ->
          match form with
          | Ast.App (Ast.Var "package", _) -> ()
          | _ ->
              ignore
                (Eval.eval ~prims ~budget:(Eval.make_budget ()) env form))
        forms)

let make_env ?(sessions : mock_session list = [])
    ?(in_progress : string option = None) () =
  let prims = Eval.make_prim_table () in
  Prims_pure.install prims;
  let routes : (string * string * string) list ref = ref [] in
  Hashtbl.replace prims "route" (function
    | [ Ast.VStr path; Ast.VStr handler; Ast.VStr vis ] ->
        routes := (path, handler, vis) :: !routes;
        Ast.VNil
    | [ Ast.VStr path; Ast.VStr handler ] ->
        routes := (path, handler, "private") :: !routes;
        Ast.VNil
    | args ->
        Alcotest.failf "unexpected route args: [%s]"
          (String.concat "; " (List.map Reader.pp_value args)));
  (* Mock the parent `workout/*` composition surface. *)
  let by_id = Hashtbl.create 16 in
  List.iter (fun s -> Hashtbl.replace by_id s.id s) sessions;
  Hashtbl.replace prims "workout/sessions-sorted" (fun _ ->
      Ast.VList (List.map mk_session_pair sessions));
  Hashtbl.replace prims "workout/session-program" (function
    | [ v ] -> Prims_pure.prim_dict_get [ v; Ast.VStr "program" ]
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "workout/session-date" (function
    | [ v ] -> Prims_pure.prim_dict_get [ v; Ast.VStr "date" ]
    | _ -> Ast.VStr "");
  Hashtbl.replace prims "workout/session-in-progress" (function
    | [ Ast.VStr prog ] when prog = "ksf" ->
        (match in_progress with Some id -> Ast.VStr id | None -> Ast.VNil)
    | _ -> Ast.VNil);
  Hashtbl.replace prims "workout/parse-session-doc" (function
    | [ Ast.VStr id ] ->
        (match Hashtbl.find_opt by_id id with
         | Some s ->
             Ast.VStr
               (Printf.sprintf {|{"progress":{"sets_done":"%d"}}|} s.sets_done)
         | None -> Ast.VStr {|{"progress":{"sets_done":"0"}}|})
    | _ -> Ast.VStr "{}");
  Hashtbl.replace prims "workout/doc-progress" (function
    | [ doc ] -> Prims_pure.prim_dict_get [ doc; Ast.VStr "progress" ]
    | _ -> Ast.VStr "{}");
  Hashtbl.replace prims "workout/as-int" (function
    | [ Ast.VInt n ] -> Ast.VInt n
    | [ Ast.VStr s ] ->
        (match Int64.of_string_opt (String.trim s) with
         | Some n -> Ast.VInt n
         | None -> Ast.VInt 0L)
    | _ -> Ast.VInt 0L);
  Hashtbl.replace prims "workout/join-csv" (function
    | [ xs ] ->
        let ss =
          List.map
            (fun v -> Prims_common.coerce_str ~ctx:"join-csv" v)
            (Prims_common.list_of_value xs)
        in
        Ast.VStr (String.concat "," ss)
    | _ -> Ast.VStr "");
  let env = Env.create () in
  Hashtbl.iter (fun name _ -> Env.define env name (Ast.VPrim name)) prims;
  let std_path = find_file [ "../../std/lib.pp"; "libs/std/lib.pp" ] in
  let html_path = find_file [ "../../html/lib.pp"; "libs/html/lib.pp" ] in
  let cjc_path = find_file [ "../lib.pp"; "libs/workout-ksf-cjc/lib.pp" ] in
  load_forms_into ~prims env (read_file std_path);
  load_forms_into ~prims env (read_file html_path);
  load_forms_into ~prims env (read_file cjc_path);
  (prims, env, !routes)

let eval (prims, env, _) code =
  Control.run_with_rim ~prims (fun () ->
      Eval.eval_string_direct ~prims env ~budget:(Eval.make_budget ()) code)

let html_of_val v =
  match Prims_pure.is_raw_html v with
  | Some s -> s
  | None ->
      Alcotest.failf "expected render-html sentinel, got %s"
        (Reader.pp_value v)

(* --- tests ------------------------------------------------------------- *)

let test_manifest_and_route () =
  let cjc_path = find_file [ "../lib.pp"; "libs/workout-ksf-cjc/lib.pp" ] in
  let src = read_file cjc_path in
  (match Package_manifest.parse_source src with
   | Ok (Some m) ->
       Alcotest.(check string) "package name" "workout-ksf-cjc" m.name;
       Alcotest.(check bool) "exports agenda" true
         (List.mem "agenda" m.exports)
   | Ok None -> Alcotest.fail "expected (package workout-ksf-cjc ...) manifest"
   | Error e -> Alcotest.failf "manifest parse failed: %s" e);
  let _, _, routes = make_env () in
  Alcotest.(check bool) "registers private /workout/cjc route" true
    (List.mem ("/workout/cjc", "workout-ksf-cjc/agenda", "private") routes)

let sample_sessions =
  [ { id = "s10"; date = "2026-10-18"; program = "ksf"; sets_done = 54 }
  ; { id = "s09"; date = "2026-10-16"; program = "ksf"; sets_done = 50 }
  ; { id = "other1"; date = "2026-10-15"; program = "ksk"; sets_done = 99 }
  ; { id = "s08"; date = "2026-10-14"; program = "ksf"; sets_done = 48 }
  ; { id = "s07"; date = "2026-10-11"; program = "ksf"; sets_done = 46 }
  ; { id = "s06"; date = "2026-10-09"; program = "ksf"; sets_done = 44 }
  ; { id = "other2"; date = "2026-10-08"; program = "free"; sets_done = 10 }
  ; { id = "s05"; date = "2026-10-07"; program = "ksf"; sets_done = 42 }
  ; { id = "s04"; date = "2026-10-04"; program = "ksf"; sets_done = 40 }
  ; { id = "s03"; date = "2026-10-02"; program = "ksf"; sets_done = 38 }
  ; { id = "s02"; date = "2026-09-30"; program = "ksf"; sets_done = 36 }
  ; { id = "s01"; date = "2026-09-28"; program = "ksf"; sets_done = 34 }
  ]

let test_agenda_render_assert () =
  let rt = make_env ~sessions:sample_sessions () in
  let html = html_of_val (eval rt "(workout-ksf-cjc/agenda)") in
  (* 1. Program name + 60/60 target reference *)
  Alcotest.(check bool) "contains program name" true
    (contains ~needle:"KSF — CJC block @ 20kg" html);
  Alcotest.(check bool) "contains 60/60 target line" true
    (contains ~needle:"60/60" html);
  (* 2. What's next from history *)
  Alcotest.(check bool) "contains what's next heading" true
    (contains ~needle:"What's next" html);
  Alcotest.(check bool) "mentions last session progress in next block" true
    (contains ~needle:"54/60" html);
  (* 3. Recent 8 KSF sessions (filters non-KSF and caps at 8) *)
  Alcotest.(check int) "exactly 8 recent session list items" 8
    (count_occurrences ~needle:"/workout/session?id=" html);
  Alcotest.(check bool) "includes newest KSF session s10" true
    (contains ~needle:"/workout/session?id=s10" html);
  Alcotest.(check bool) "includes 8th KSF session s03" true
    (contains ~needle:"/workout/session?id=s03" html);
  Alcotest.(check bool) "drops 9th KSF session s02 from recent list" false
    (contains ~needle:"/workout/session?id=s02" html);
  Alcotest.(check bool) "filters out non-KSF sessions" false
    (contains ~needle:"other1" html || contains ~needle:"other2" html);
  (* 4. Chart node + quoted chronological CSV *)
  Alcotest.(check bool) "contains canvas chart node" true
    (contains ~needle:"<canvas id=\"cjcChart\"" html);
  Alcotest.(check bool) "contains Chart.js init" true
    (contains ~needle:"new Chart(" html);
  Alcotest.(check bool) "chart CSV is JSON-quoted and chronological" true
    (contains ~needle:"var raw=\"2026-09-28:34," html
     && contains ~needle:",2026-10-18:54\";" html);
  (* 5. Unescaped log-flow links + escaped anchor text *)
  Alcotest.(check bool) "links to /workout/log" true
    (contains ~needle:"href=\"/workout/log\"" html);
  Alcotest.(check bool) "links to /workout" true
    (contains ~needle:"href=\"/workout\"" html);
  Alcotest.(check bool) "home link text is HTML-escaped" true
    (contains ~needle:"&lt;- Workout home" html);
  Alcotest.(check bool) "anchors are NOT HTML-escaped" false
    (contains ~needle:"&lt;a " html)

let test_agenda_in_progress_resume () =
  let rt =
    make_env ~sessions:sample_sessions ~in_progress:(Some "s10") ()
  in
  let html = html_of_val (eval rt "(workout-ksf-cjc/agenda)") in
  Alcotest.(check bool) "links to active KSF run flow" true
    (contains ~needle:"href=\"/workout/run?id=s10\"" html);
  Alcotest.(check bool) "shows in-progress sets count" true
    (contains ~needle:"54/60" html);
  Alcotest.(check bool) "still links to quick log" true
    (contains ~needle:"href=\"/workout/log\"" html)

let test_agenda_empty_history () =
  let rt = make_env ~sessions:[] () in
  let html = html_of_val (eval rt "(workout-ksf-cjc/agenda)") in
  Alcotest.(check bool) "program name present on empty history" true
    (contains ~needle:"KSF — CJC block @ 20kg" html);
  Alcotest.(check bool) "60/60 target present on empty history" true
    (contains ~needle:"60/60" html);
  Alcotest.(check bool) "empty state message shown" true
    (contains ~needle:"No KSF sessions logged yet." html);
  Alcotest.(check bool) "chart still present with empty raw" true
    (contains ~needle:"<canvas id=\"cjcChart\"" html
     && contains ~needle:"var raw=\"\";" html);
  Alcotest.(check bool) "log link present on empty history" true
    (contains ~needle:"href=\"/workout/log\"" html)

let test_agenda_cleared_60_branch () =
  let sessions =
    [ { id = "s-clear"; date = "2026-10-20"; program = "ksf"; sets_done = 60 } ]
  in
  let rt = make_env ~sessions () in
  let html = html_of_val (eval rt "(workout-ksf-cjc/agenda)") in
  Alcotest.(check bool) "cleared >= 60 branch rendered in what's next" true
    (contains ~needle:"Cleared 60/60 on 2026-10-20" html)

let test_agenda_xss_escaping () =
  let evil_date = "2026-10-18'\"\\</script><script>alert(1)</script>" in
  let sessions =
    [ { id = "s-xss"; date = evil_date; program = "ksf"; sets_done = 42 } ]
  in
  let rt = make_env ~sessions () in
  let html = html_of_val (eval rt "(workout-ksf-cjc/agenda)") in
  (* Only the two legitimate closing script tags (Chart.js CDN + inline) may exist. *)
  Alcotest.(check int) "no raw </script> breakout in HTML" 2
    (count_occurrences ~needle:"</script>" html);
  Alcotest.(check bool) "inline script escapes < as \\u003c" true
    (contains ~needle:"\\u003c/script>" html);
  Alcotest.(check bool) "inline script escapes double-quote and backslash" true
    (contains ~needle:"'\\\"\\\\\\u003c/script>" html)

let () =
  Alcotest.run "workout_ksf_cjc"
    [ ( "manifest-and-route"
      , [ Alcotest.test_case "package manifest & private route" `Quick
            test_manifest_and_route ] )
    ; ( "render-assert"
      , [ Alcotest.test_case "agenda with history (8-cap, chart, 60/60, log link)"
            `Quick test_agenda_render_assert
        ; Alcotest.test_case "agenda with in-progress KSF session" `Quick
            test_agenda_in_progress_resume
        ; Alcotest.test_case "agenda with empty history" `Quick
            test_agenda_empty_history
        ; Alcotest.test_case "agenda cleared >= 60 next-session branch" `Quick
            test_agenda_cleared_60_branch
        ; Alcotest.test_case "agenda escapes adversarial script payload (no XSS)" `Quick
            test_agenda_xss_escaping ] ) ]
