(** Behavioral tests for pp/borge/songs.borg (#program-authority,
    #rendering, #sequencing, #non-goals).

    Loads the REAL Nopales packages (libs/std, libs/html, libs/songs) into
    Pricklypear_lisp.Eval with Primitives.make_with_defaults + the real
    Example_eval sandbox engine + in-memory chordsong store (no DB). *)

open Pricklypear_lisp.Ast

let contains_sub hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  m = 0 || go 0

let find_pp_dir () =
  let rec up n dir =
    if n > 10 then failwith "songs_chapter_test: pp dir not found"
    else
      let direct = Filename.concat dir "libs/songs/lib.pp" in
      let nested = Filename.concat dir "pp/libs/songs/lib.pp" in
      if Sys.file_exists direct then dir
      else if Sys.file_exists nested then Filename.concat dir "pp"
      else up (n + 1) (Filename.dirname dir)
  in
  up 0 (Sys.getcwd ())

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let str_of_atom = function
  | VStr s | VSymbol s -> s
  | VNil -> ""
  | v -> Pricklypear_lisp.Reader.pp_value v

type harness = {
  prims : Pricklypear_image_lib.Primitives.t;
  env : Pricklypear_lisp.Ast.env;
  eval_in : string -> value;
  song_rows : (string * string) list ref;
  req_method : string ref;
  req_params : (string * string) list ref;
  deftypes : string list ref;
}

let make_harness () : harness =
  let pp_dir = find_pp_dir () in
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  let song_rows = ref [] in
  let req_method = ref "GET" in
  let req_params = ref [] in
  let deftypes = ref [] in
  let next_id = ref 1 in
  let reg name fn = Hashtbl.replace prims name fn in
  (* Register representative WriteDb/Net/Ai prims on the FULL table so we
     can prove Example_eval refuses them inside `form program`. *)
  reg "deftype" (fun args ->
      match args with
      | ty :: _ ->
          let t = str_of_atom ty in
          deftypes := t :: !deftypes;
          VStr ("defined type " ^ t)
      | [] -> raise (Interp_error (Prim_error ("deftype", "bad args", "bad-args"))));
  reg "route" (fun _ -> VStr "ok");
  reg "rows" (fun args ->
      match args with
      | [ ty ] | [ ty; VInt _ ] ->
          if str_of_atom ty = "chordsong" then
            VList (List.map (fun (id, json) -> VPair (VStr id, VStr json)) !song_rows)
          else VList []
      | _ -> VList []);
  reg "create" (fun args ->
      match args with
      | [ ty; VStr fields ] ->
          let id = Printf.sprintf "row-%d" !next_id in
          incr next_id;
          if str_of_atom ty = "chordsong" then
            song_rows := (id, fields) :: !song_rows;
          VStr id
      | _ -> raise (Interp_error (Prim_error ("create", "bad args", "bad-args"))));
  reg "update" (fun args ->
      match args with
      | [ ty; VStr id; VStr fields ] ->
          if str_of_atom ty = "chordsong" then
            song_rows :=
              (id, fields) :: List.filter (fun (k, _) -> k <> id) !song_rows;
          VStr id
      | _ -> raise (Interp_error (Prim_error ("update", "bad args", "bad-args"))));
  reg "delete" (fun _ -> VStr "deleted");
  reg "http-get" (fun _ -> VStr "net-called");
  reg "llm-chat" (fun _ -> VStr "ai-called");
  reg "request-method" (fun _ -> VStr !req_method);
  reg "request-param" (fun args ->
      match args with
      | [ k ] -> (
          match List.assoc_opt (str_of_atom k) !req_params with
          | Some v -> VStr v
          | None -> VNil)
      | _ -> VNil);
  reg "whoami" (fun _ -> VStr "admin");
  reg "current-author" (fun _ -> VStr "admin");

  let env = Pricklypear_lisp.Env.create () in
  let loaded_bindings = ref [] in
  let known_fn_ref = ref (fun _ -> None) in

  (* Real sandboxed evaluator matching image/lib/session.ml's example-eval. *)
  reg "example-eval" (fun args ->
      match args with
      | [ VStr src ] | [ VSymbol src ] -> (
          try
            let v =
              Pricklypear_image_lib.Example_eval.eval_source
                ~env ~full_prims:prims ~known_fn:!known_fn_ref
                ~limit:150_000 src
            in
            VStr (Pricklypear_lisp.Reader.pp_value v)
          with Pricklypear_image_lib.Example_eval.Refused reason ->
            raise
              (Interp_error
                 (User_error ("example-eval: refused: " ^ reason, "denied"))))
      | _ ->
          raise
            (Interp_error
               (Prim_error ("example-eval", "need 1 source string", "bad-args"))));

  Hashtbl.iter (fun name _ -> Pricklypear_lisp.Env.define env name (VPrim name)) prims;
  List.iter
    (fun name -> Pricklypear_lisp.Env.define env name (VPrim name))
    [ "apply"; "list/map"; "list/filter"; "list/foldl"; "list/foldr" ];

  let eval_expr expr =
    let budget = Pricklypear_lisp.Eval.make_budget ~limit:2_000_000 () in
    Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
        Pricklypear_lisp.Eval.eval ~budget
          ~prims:Pricklypear_lisp.Eval.empty_prims env expr)
  in
  let load_pkg rel =
    let src = read_file (Filename.concat pp_dir rel) in
    let clean = Pricklypear_image_lib.Loader.strip_line_comments src in
    let forms = Pricklypear_lisp.Reader.read_all clean in
    List.iter
      (fun form ->
        match form with
        | App (Var "package", _) -> ()
        | Define (name, body) ->
            loaded_bindings := (name, body) :: !loaded_bindings;
            ignore (eval_expr form)
        | App (Var "define", [ Var name; body ])
        | App (Var "define", [ Var name; body; _ ]) ->
            loaded_bindings := (name, body) :: !loaded_bindings;
            ignore (eval_expr form)
        | _ -> ignore (eval_expr form))
      forms
  in
  load_pkg "libs/std/lib.pp";
  load_pkg "libs/html/lib.pp";
  load_pkg "libs/songs/lib.pp";
  known_fn_ref := Pricklypear_lisp.Effect.known_fn_of_bindings !loaded_bindings;

  let eval_in code =
    try
      let clean = Pricklypear_image_lib.Loader.strip_line_comments code in
      let forms = Pricklypear_lisp.Reader.read_all clean in
      List.fold_left (fun _ f -> eval_expr f) VNil forms
    with Interp_error e ->
      Alcotest.failf "Interp_error: %s\n  in: %s"
        (Pricklypear_lisp.Ast.pp_interp_error e) code
  in
  { prims; env; eval_in; song_rows; req_method; req_params; deftypes }

let expect_vstr label = function
  | VStr s -> s
  | v -> Alcotest.failf "%s: expected VStr, got %s" label (Pricklypear_lisp.Reader.pp_value v)

let expect_vbool label = function
  | VBool b -> b
  | VNil -> false
  | v -> Alcotest.failf "%s: expected VBool, got %s" label (Pricklypear_lisp.Reader.pp_value v)

let expect_vint label = function
  | VInt n -> Int64.to_int n
  | v -> Alcotest.failf "%s: expected VInt, got %s" label (Pricklypear_lisp.Reader.pp_value v)

let nq (s : string) : string =
  (* Quote as a Nopales string literal via Yojson escaping. *)
  Yojson.Safe.to_string (`String s)

let kadosh_chart =
{|key Am
meter 4/4
tempo 70

[Verse: Kadosh — Hebrew]
| Am  Dm  Am  Esus/A |
Kadosh, kadosh, kadosh.
| Am  Dm  Am  Esus/A |
Kadosh, kadosh, kadosh.
| Am  G  Em  Am  |
Adonai Elohim tz'va'ot,
| Am  G  Em  Am  Esus/A |
Adonai Elohim tz'va'ot.

[Verse: Santo — Spanish]
| Am  Dm  Am  Esus/A |
Santo, santo, santo.
| Am  Dm  Am  Esus/A |
Santo, santo, santo.
| Am  G  Em  Am  Esus/A |
Señor, nuestro Dios de poder —
| Am  G  Em  Am  A |
Señor, nuestro Dios de poder.

[Chorus key A]
| A  G  D  A |
Quien fue y quien es y quien ha de venir.
| A  G  D  A |
Quien fue y quien es y quien ha de venir.
| A  G  D  A |
Asher hayah, v'hoveh v'yavo —
| A  G  D  A |
Asher hayah, v'hoveh v'yavo.|}

let kadosh_equivalent_program =
{|form program
(let* ((kam (songs/parse-key "Am"))
       (ka (songs/parse-key "A"))
       (m44 (list 4 4))
       (bar-evs
         (lambda (glyphs)
           (letrec ((go (lambda (xs tick)
                          (if (null? xs)
                            (list)
                            (cons (list (songs/parse-chord (car xs)) tick 48)
                                  (go (cdr xs) (+ tick 48)))))))
             (go glyphs 0))))
       (v1-bars (bar-evs (list "Am" "Dm" "Am" "Esus/A"
                               "Am" "Dm" "Am" "Esus/A"
                               "Am" "G" "Em" "Am"
                               "Am" "G" "Em" "Am" "Esus/A")))
       (v2-bars (bar-evs (list "Am" "Dm" "Am" "Esus/A"
                               "Am" "Dm" "Am" "Esus/A"
                               "Am" "G" "Em" "Am" "Esus/A"
                               "Am" "G" "Em" "Am" "A")))
       (ch-bars (bar-evs (list "A" "G" "D" "A"
                               "A" "G" "D" "A"
                               "A" "G" "D" "A"
                               "A" "G" "D" "A")))
       (v1-txt (list "Kadosh, kadosh, kadosh."
                     "Kadosh, kadosh, kadosh."
                     "Adonai Elohim tz'va'ot,"
                     "Adonai Elohim tz'va'ot."))
       (v2-txt (list "Santo, santo, santo."
                     "Santo, santo, santo."
                     "Señor, nuestro Dios de poder —"
                     "Señor, nuestro Dios de poder."))
       (ch-txt (list "Quien fue y quien es y quien ha de venir."
                     "Quien fue y quien es y quien ha de venir."
                     "Asher hayah, v'hoveh v'yavo —"
                     "Asher hayah, v'hoveh v'yavo.")))
  (list
    (list ka m44 70)
    (list
      (list "Verse: Kadosh — Hebrew" kam m44 70 v1-bars v1-txt (list))
      (list "Verse: Santo — Spanish" kam m44 70 v2-bars v2-txt (list))
      (list "Chorus" ka m44 70 ch-bars ch-txt (list)))))|}

(* ---- 1. program-authority ---------------------------------------------- *)

let test_program_authority_honesty_and_roundtrip () =
  let h = make_harness () in
  let eq_score =
    expect_vbool "parse(chart)==eval(program)"
      (h.eval_in
         (Printf.sprintf
            "(equal? (songs/score %s) (songs/score %s))"
            (nq kadosh_chart) (nq kadosh_equivalent_program)))
  in
  Alcotest.(check bool) "chart and constant program yield equal scores" true eq_score;

  let roundtrip =
    expect_vbool "native reader round-trip"
      (h.eval_in
         (Printf.sprintf
            "(let ((s (songs/score %s))) (equal? (read-string (str s)) s))"
            (nq kadosh_chart)))
  in
  Alcotest.(check bool) "native reader round-trips score (proper lists only)" true roundtrip;

  let eq_perf =
    expect_vbool "perform(chart)==perform(program)"
      (h.eval_in
         (Printf.sprintf
            "(equal? (songs/perform (songs/score %s) (songs/directives-default))
                     (songs/perform (songs/score %s) (songs/directives-default)))"
            (nq kadosh_chart) (nq kadosh_equivalent_program)))
  in
  Alcotest.(check bool) "performance IR equal across chart and program" true eq_perf

let test_program_sandbox_refusals () =
  let h = make_harness () in
  let check_refused label prog =
    let res =
      expect_vstr label
        (h.eval_in
           (Printf.sprintf
              "(let ((r (songs/score-or-error %s)))
                 (if (and (pair? r) (string-eq (car r) \"error\"))
                   (nth r 1)
                   \"UNEXPECTED-OK\"))"
              (nq prog)))
    in
    Alcotest.(check bool) (label ^ " refused") false (res = "UNEXPECTED-OK");
    Alcotest.(check bool) (label ^ " mentions refusal/error") true
      (contains_sub res "refused" || contains_sub res "denied"
       || contains_sub res "example-eval" || contains_sub res "unknown")
  in
  check_refused "WriteDb create"
    "form program\n(create (quote chordsong) \"{}\")";
  check_refused "Net http-get"
    "form program\n(http-get \"https://example.com\")";
  check_refused "Ai llm-chat"
    "form program\n(llm-chat \"hello\")";
  check_refused "Forbidden define"
    "form program\n(define x 42)";
  check_refused "Runaway recursion"
    "form program\n(letrec ((loop (lambda (n) (loop (+ n 1))))) (loop 0))";

  (* Verify /songs?fmt=show returns {"ok":false,"error":...} on 200 *)
  let resp =
    expect_vstr "manifest-response refused"
      (h.eval_in
         (Printf.sprintf
            "(songs/manifest-response %s)"
            (nq "form program\n(http-get \"https://example.com\")")))
  in
  Alcotest.(check bool) "manifest-response carries ok:false" true
    (contains_sub resp "\"ok\":false");

  (* Verify /songs?slug=bad-prog renders book-style could-not-run error *)
  ignore
    (h.eval_in
       (Printf.sprintf
          "(songs/save \"bad-prog\" \"Bad\" %s)"
          (nq "form program\n(letrec ((f (lambda (n) (f (+ n 1))))) (f 0))")));
  h.req_params := [ ("slug", "bad-prog") ];
  let html = expect_vstr "chart-page on runaway" (h.eval_in "(songs/page)") in
  Alcotest.(check bool) "chart-page renders could not run" true
    (contains_sub html "could not run:");

  (* Verify songs/validate checks form program and rejects unknown form *)
  let val_ok =
    expect_vint "validate valid program"
      (h.eval_in "(length (songs/validate \"form program\\n(songs/parse \\\"key C\\\\n[A]\\\\n| C |\\\")\"))")
  in
  Alcotest.(check int) "valid program has 0 validation errors" 0 val_ok;
  let val_bad =
    expect_vint "validate refused program"
      (h.eval_in "(length (songs/validate \"form program\\n(create (quote chordsong) \\\"{}\\\")\"))")
  in
  Alcotest.(check int) "refused program has 1 validation error" 1 val_bad;
  let val_unk =
    expect_vint "validate unknown form"
      (h.eval_in "(length (songs/validate \"form bogus\\n| C |\"))")
  in
  Alcotest.(check int) "unknown form has 1 validation error" 1 val_unk

let test_nondet_and_lazy_windowing () =
  let h = make_harness () in
  let nd_json =
    expect_vstr "nondet manifest"
      (h.eval_in
         (Printf.sprintf
            "(songs/manifest-json %s)"
            (nq "form program :nondet human-rubato\n(songs/parse \"key C\\n[A]\\n| C |\")")))
  in
  let j = Yojson.Safe.from_string nd_json in
  let open Yojson.Safe.Util in
  Alcotest.(check bool) "nondet true" true (j |> member "nondet" |> to_bool);
  Alcotest.(check string) "nondet_reason recorded" "human-rubato"
    (j |> member "nondet_reason" |> to_string);

  (* Infinite lazy generative stream via delay/force — window [2, 6) returns
     exactly 4 bars without materializing the infinite stream. *)
  let lazy_prog =
{|form program
(let* ((kc (songs/parse-key "C"))
       (chords (list "C" "Am" "F" "G"))
       (bars (songs/lazy-bars
               (lambda (i)
                 (let ((g (nth chords (songs/fmod i 4))))
                   (list (songs/parse-chord g) (* i 48) 48))))))
  (list
    (list kc (list 4 4) 120)
    (list (list "Gen" kc (list 4 4) 120 bars (list) (list)))))|}
  in
  let win_manifest =
    expect_vstr "lazy window manifest"
      (h.eval_in
         (Printf.sprintf
            "(json-emit (songs/manifest-window %s (songs/directives-default) 2 6))"
            (nq lazy_prog)))
  in
  let mj = Yojson.Safe.from_string win_manifest in
  let win_obj = mj |> member "window" in
  Alcotest.(check int) "window.start" 2 (win_obj |> member "start" |> to_int);
  Alcotest.(check int) "window.end" 6 (win_obj |> member "end" |> to_int);
  let evs =
    mj |> member "performance" |> member "sections" |> index 0 |> member "events" |> to_list
  in
  Alcotest.(check int) "4 bars materialized in window [2, 6)" 4 (List.length evs);
  let chords_out = List.map (fun e -> e |> member "chord" |> to_string) evs in
  Alcotest.(check (list string)) "bars 2..5 are F G C Am"
    [ "F"; "G"; "C"; "Am" ] chords_out

let test_perform_directives_and_patch_registry () =
  let h = make_harness () in
  let p1 =
    expect_vstr "perform with directives seed 7"
      (h.eval_in
         (Printf.sprintf
            "(let ((dirs (list
                          (list \"seed\" 7)
                          (list \"tempo\" 92)
                          (list \"dyn\" 0.65)
                          (list \"artic\" \"staccato\")
                          (list \"strum\" (list (cons \"dir\" \"up\") (cons \"spread_ms\" 24)))
                          (list \"microtime\" 15)
                          (list \"patch\" \"guitar/default\"))))
               (json-emit (songs/manifest-value %s dirs)))"
            (nq kadosh_chart)))
  in
  let p2 =
    expect_vstr "perform with directives seed 7 again"
      (h.eval_in
         (Printf.sprintf
            "(let ((dirs (list
                          (list \"seed\" 7)
                          (list \"tempo\" 92)
                          (list \"dyn\" 0.65)
                          (list \"artic\" \"staccato\")
                          (list \"strum\" (list (cons \"dir\" \"up\") (cons \"spread_ms\" 24)))
                          (list \"microtime\" 15)
                          (list \"patch\" \"guitar/default\"))))
               (json-emit (songs/manifest-value %s dirs)))"
            (nq kadosh_chart)))
  in
  Alcotest.(check string) "seeded directives produce byte-identical manifest" p1 p2;

  let j = Yojson.Safe.from_string p1 in
  let open Yojson.Safe.Util in
  let perf = j |> member "performance" in
  Alcotest.(check int) "tempo directive applied" 92 (perf |> member "tempo" |> to_int);
  let ev0 = perf |> member "sections" |> index 0 |> member "events" |> index 0 in
  Alcotest.(check (float 1e-6)) "dyn directive" 0.65 (ev0 |> member "dyn" |> to_float);
  Alcotest.(check string) "artic directive" "staccato" (ev0 |> member "artic" |> to_string);
  Alcotest.(check string) "strum dir" "up" (ev0 |> member "strum" |> member "dir" |> to_string);
  Alcotest.(check int) "strum spread_ms" 24 (ev0 |> member "strum" |> member "spread_ms" |> to_int);
  let mt = ev0 |> member "microtime_ms" |> to_int in
  Alcotest.(check bool) "microtime within [-15, 15]" true (mt >= -15 && mt <= 15);

  (* Patch registry generalizing chordsvoicing *)
  let prog0 = j |> member "programs" |> index 0 in
  Alcotest.(check string) "patch id in manifest" "guitar/default"
    (prog0 |> member "patch" |> to_string);
  Alcotest.(check string) "patch descriptor family" "plucked-string"
    (prog0 |> member "descriptor" |> member "family" |> to_string);

  let uke_esus =
    expect_vstr "uke Esus/A voicing via patch registry"
      (h.eval_in
         "(songs/patch-voicing (songs/patch-get \"uke/default\") (songs/parse-chord \"Esus/A\"))")
  in
  Alcotest.(check string) "uke patch voicing Esus/A -> 4400" "4400" uke_esus;

  let custom_v =
    expect_vstr "custom patch from chordsvoicing rows"
      (h.eval_in
         "(let* ((p (songs/patch-from-voicings \"mandolin/default\" \"mandolin\" \"plucked-string\"
                     (list \"G3\" \"D4\" \"A4\" \"E5\")
                     (list (list \"attack_ms\" 6) (list \"decay_ms\" 900))
                     (list (list \"Am\" \"2200\"))))
                 (reg (songs/patch-register (songs/patches) p)))
            (songs/patch-voicing (songs/patch-get-in reg \"mandolin/default\") (songs/parse-chord \"Am\")))")
  in
  Alcotest.(check string) "custom registered patch resolves voicing" "2200" custom_v

(* ---- 2. rendering ------------------------------------------------------ *)

let test_kadosh_manifest_determinism_and_spelling () =
  let h = make_harness () in
  let m1 =
    expect_vstr "kadosh manifest 1"
      (h.eval_in (Printf.sprintf "(json-emit (songs/manifest %s))" (nq kadosh_chart)))
  in
  let m2 =
    expect_vstr "kadosh manifest 2"
      (h.eval_in (Printf.sprintf "(json-emit (songs/manifest %s))" (nq kadosh_chart)))
  in
  Alcotest.(check string) "two Kadosh manifest builds are byte-identical" m1 m2;

  let j = Yojson.Safe.from_string m1 in
  let open Yojson.Safe.Util in
  let secs = j |> member "performance" |> member "sections" |> to_list in
  Alcotest.(check int) "3 sections in Kadosh" 3 (List.length secs);

  (* Verse 1 (index 0): Esus/A carries bass "A" and sequential start 0 *)
  let v1 = List.nth secs 0 in
  Alcotest.(check int) "verse 1 start 0" 0 (v1 |> member "start" |> to_int);
  let v1_evs = v1 |> member "events" |> to_list in
  let esus = List.nth v1_evs 3 in
  Alcotest.(check string) "verse 1 bar 4 is Esus/A" "Esus/A" (esus |> member "chord" |> to_string);
  Alcotest.(check string) "Esus/A carries A-bass" "A" (esus |> member "bass" |> to_string);

  (* Verse 2 (index 1): sequential offset = 17 bars * 48 ticks = 816 *)
  let v2 = List.nth secs 1 in
  Alcotest.(check int) "verse 2 sequential start 816" 816 (v2 |> member "start" |> to_int);

  (* Chorus (index 2): key A, G chord spells G-natural ["G"; "B"; "D"] *)
  let ch = List.nth secs 2 in
  Alcotest.(check string) "chorus key A" "A" (ch |> member "key" |> to_string);
  Alcotest.(check int) "chorus sequential start 1680" 1680 (ch |> member "start" |> to_int);
  let ch_evs = ch |> member "events" |> to_list in
  let g_ev = List.nth ch_evs 1 in
  Alcotest.(check string) "chorus bar 2 is G" "G" (g_ev |> member "chord" |> to_string);
  let g_tones = g_ev |> member "tones" |> to_list |> List.map to_string in
  Alcotest.(check (list string)) "mixolydian G spells G-natural (not G#)"
    [ "G"; "B"; "D" ] g_tones

let test_bake_directive_content_hash_and_cache () =
  let h = make_harness () in
  let chart_with_bake = "bake Chorus\n" ^ kadosh_chart in
  (* First render against empty cache -> miss, exact Chorus subtree baked *)
  let r1 =
    expect_vstr "bake first render"
      (h.eval_in
         (Printf.sprintf
            "(let ((res (songs/manifest-cached %s (songs/directives-default) \"{}\")))
               (json-emit (list (cons \"manifest\" (nth res 0))
                                (cons \"cache\" (nth res 1))
                                (cons \"stats\" (nth res 2)))))"
            (nq chart_with_bake)))
  in
  let open Yojson.Safe.Util in
  let j1 = Yojson.Safe.from_string r1 in
  let m1 = j1 |> member "manifest" in
  let bakes1 = m1 |> member "bakes" |> to_list in
  Alcotest.(check int) "exactly 1 tagged subtree baked" 1 (List.length bakes1);
  let b1 = List.nth bakes1 0 in
  Alcotest.(check string) "baked target is Chorus" "Chorus" (b1 |> member "target" |> to_string);
  Alcotest.(check bool) "first render is cache miss" false (b1 |> member "cache_hit" |> to_bool);
  Alcotest.(check int) "stats hits=0" 0 (j1 |> member "stats" |> member "hits" |> to_int);
  Alcotest.(check int) "stats misses=1" 1 (j1 |> member "stats" |> member "misses" |> to_int);
  let sha1 = b1 |> member "sha256" |> to_string in
  Alcotest.(check int) "sha256 is 64 hex chars" 64 (String.length sha1);
  Alcotest.(check string) "ref uses sha256:<hex>" ("sha256:" ^ sha1)
    (b1 |> member "ref" |> to_string);
  let ch_evs = b1 |> member "subtree" |> member "events" |> to_list in
  Alcotest.(check int) "baked Chorus has 16 chord events (not 51)" 16 (List.length ch_evs);
  let cache1 = j1 |> member "cache" |> Yojson.Safe.to_string in

  (* Second render of UNCHANGED subtree with cache1 -> cache hit! *)
  let r2 =
    expect_vstr "bake second render unchanged"
      (h.eval_in
         (Printf.sprintf
            "(let ((res (songs/manifest-cached %s (songs/directives-default) %s)))
               (json-emit (list (cons \"manifest\" (nth res 0))
                                (cons \"stats\" (nth res 2)))))"
            (nq chart_with_bake) (nq cache1)))
  in
  let j2 = Yojson.Safe.from_string r2 in
  let b2 = j2 |> member "manifest" |> member "bakes" |> index 0 in
  Alcotest.(check bool) "unchanged subtree is cache hit" true (b2 |> member "cache_hit" |> to_bool);
  Alcotest.(check string) "unchanged subtree sha256 identical" sha1
    (b2 |> member "sha256" |> to_string);
  Alcotest.(check int) "stats hits=1" 1 (j2 |> member "stats" |> member "hits" |> to_int);
  Alcotest.(check int) "stats misses=0" 0 (j2 |> member "stats" |> member "misses" |> to_int);

  (* Third render with CHANGED Chorus subtree -> cache miss and new sha256! *)
  let replace_once s pat repl =
    let n = String.length s and m = String.length pat in
    let rec find i =
      if i + m > n then None
      else if String.sub s i m = pat then Some i
      else find (i + 1)
    in
    match find 0 with
    | Some i -> String.sub s 0 i ^ repl ^ String.sub s (i + m) (n - i - m)
    | None -> Alcotest.fail "pattern not found"
  in
  let changed_chart = replace_once chart_with_bake "| A  G  D  A |" "| A  F#m  D  A |" in
  let r3 =
    expect_vstr "bake third render changed"
      (h.eval_in
         (Printf.sprintf
            "(let ((res (songs/manifest-cached %s (songs/directives-default) %s)))
               (json-emit (list (cons \"manifest\" (nth res 0))
                                (cons \"stats\" (nth res 2)))))"
            (nq changed_chart) (nq cache1)))
  in
  let j3 = Yojson.Safe.from_string r3 in
  let b3 = j3 |> member "manifest" |> member "bakes" |> index 0 in
  Alcotest.(check bool) "changed subtree is cache miss" false (b3 |> member "cache_hit" |> to_bool);
  Alcotest.(check bool) "changed subtree has new sha256" true
    (sha1 <> (b3 |> member "sha256" |> to_string));
  Alcotest.(check int) "stats hits=0 on change" 0 (j3 |> member "stats" |> member "hits" |> to_int);
  Alcotest.(check int) "stats misses=1 on change" 1 (j3 |> member "stats" |> member "misses" |> to_int);

  (* Fourth render: mutate UNTAGGED Verse while keeping Chorus unchanged -> cache hit! *)
  let verse_changed = replace_once chart_with_bake "| Am  Dm  Am  Esus/A |" "| Am  F  C  G |" in
  let r4 =
    expect_vstr "bake fourth render verse changed"
      (h.eval_in
         (Printf.sprintf
            "(let ((res (songs/manifest-cached %s (songs/directives-default) %s)))
               (json-emit (list (cons \"manifest\" (nth res 0))
                                (cons \"stats\" (nth res 2)))))"
            (nq verse_changed) (nq cache1)))
  in
  let j4 = Yojson.Safe.from_string r4 in
  let b4 = j4 |> member "manifest" |> member "bakes" |> index 0 in
  Alcotest.(check bool) "untagged verse change still hits Chorus bake cache" true
    (b4 |> member "cache_hit" |> to_bool);
  Alcotest.(check string) "Chorus sha256 unchanged when verse changes" sha1
    (b4 |> member "sha256" |> to_string);

  (* Program-form (songs/bake id subtree) tag renders only the tagged subtree *)
  let prog_bake =
{|form program
(let ((kam (songs/parse-key "Am"))
      (ka (songs/parse-key "A"))
      (m44 (list 4 4)))
  (list
    (list kam m44 70)
    (list
      (list "Verse" kam m44 70 (list (list (songs/parse-chord "Am") 0 48)) (list) (list))
      (songs/bake "chorus-tex"
        (list "Chorus" ka m44 70 (list (list (songs/parse-chord "G") 0 48)) (list) (list))))))|}
  in
  let rp =
    expect_vstr "program songs/bake"
      (h.eval_in
         (Printf.sprintf
            "(json-emit (songs/manifest-value %s (songs/directives-default)))"
            (nq prog_bake)))
  in
  let jp = Yojson.Safe.from_string rp in
  let bp = jp |> member "bakes" |> to_list in
  Alcotest.(check int) "program (songs/bake) emits 1 bake" 1 (List.length bp);
  Alcotest.(check string) "program bake id preserved" "chorus-tex"
    ((List.nth bp 0) |> member "id" |> to_string);
  Alcotest.(check string) "program bake target is Chorus" "Chorus"
    ((List.nth bp 0) |> member "target" |> to_string)

(* Binary SMF parser to verify real MThd / MTrk / VLQ / events (no mocks). *)
let u16_be s off = (Char.code s.[off] lsl 8) lor Char.code s.[off + 1]
let u24_be s off =
  (Char.code s.[off] lsl 16) lor (Char.code s.[off + 1] lsl 8) lor Char.code s.[off + 2]
let u32_be s off =
  (Char.code s.[off] lsl 24) lor (Char.code s.[off + 1] lsl 16)
  lor (Char.code s.[off + 2] lsl 8) lor Char.code s.[off + 3]

let read_vlq s off limit =
  let rec go i acc =
    if i >= limit then failwith "truncated SMF VLQ"
    else
      let b = Char.code s.[i] in
      let acc' = (acc lsl 7) lor (b land 0x7f) in
      if b land 0x80 = 0 then (acc', i + 1) else go (i + 1) acc'
  in
  go off 0

let parse_smf_tracks (bytes : string) =
  let len = String.length bytes in
  Alcotest.(check bool) "SMF at least 14 bytes" true (len >= 14);
  Alcotest.(check string) "MThd magic" "MThd" (String.sub bytes 0 4);
  Alcotest.(check int) "MThd length 6" 6 (u32_be bytes 4);
  let fmt = u16_be bytes 8 in
  let ntrks = u16_be bytes 10 in
  let div = u16_be bytes 12 in
  let rec read_tracks off idx acc =
    if idx = ntrks then (
      Alcotest.(check int) "exact EOF after all MTrk chunks" len off;
      List.rev acc)
    else (
      Alcotest.(check bool) "track header fits" true (off + 8 <= len);
      Alcotest.(check string) "MTrk magic" "MTrk" (String.sub bytes off 4);
      let tlen = u32_be bytes (off + 4) in
      let tstart = off + 8 in
      let tend = tstart + tlen in
      Alcotest.(check bool) "track body fits" true (tend <= len);
      (* Walk every event inside the track to verify VLQ + EOT termination. *)
      let tempos = ref [] in
      let note_ons = ref [] in
      let saw_eot = ref false in
      let rec walk p =
        if p >= tend then ()
        else
          let _delta, p1 = read_vlq bytes p tend in
          let status = Char.code bytes.[p1] in
          if status = 0xFF then (
            let meta_type = Char.code bytes.[p1 + 1] in
            let mlen, p2 = read_vlq bytes (p1 + 2) tend in
            if meta_type = 0x51 && mlen = 3 then
              tempos := u24_be bytes p2 :: !tempos
            else if meta_type = 0x2F && mlen = 0 then
              saw_eot := true;
            walk (p2 + mlen))
          else if status land 0xF0 = 0x90 then (
            let pitch = Char.code bytes.[p1 + 1] in
            let vel = Char.code bytes.[p1 + 2] in
            note_ons := (pitch, vel) :: !note_ons;
            walk (p1 + 3))
          else if status land 0xF0 = 0x80 then
            walk (p1 + 3)
          else
            Alcotest.failf "unexpected MIDI status 0x%02x at offset %d" status p1
      in
      walk tstart;
      Alcotest.(check bool) "track terminated with End-of-Track FF 2F 00" true !saw_eot;
      read_tracks tend (idx + 1) ((List.rev !tempos, List.rev !note_ons) :: acc))
  in
  (fmt, ntrks, div, read_tracks 14 0 [])

let test_smf_midi_export_and_loss_report () =
  let h = make_harness () in
  let dirs_code =
    {|(list (list "seed" 3)
            (list "dyn" 0.8)
            (list "artic" "legato")
            (list "strum" (list (cons "dir" "down") (cons "spread_ms" 18)))
            (list "microtime" 12)
            (list "patch" "uke/default"))|}
  in
  let bytes =
    expect_vstr "midi bytes"
      (h.eval_in
         (Printf.sprintf
            "(cdr (assoc \"bytes\" (songs/midi-export %s %s)))"
            (nq kadosh_chart) dirs_code))
  in
  let fmt, ntrks, div, tracks = parse_smf_tracks bytes in
  Alcotest.(check int) "SMF Format 1" 1 fmt;
  Alcotest.(check int) "2 tracks (conductor + chords)" 2 ntrks;
  Alcotest.(check int) "480 PPQN" 480 div;
  let tempos, _ = List.nth tracks 0 in
  Alcotest.(check bool) "conductor has tempo event for 70 BPM (857143 us)" true
    (List.mem 857143 tempos);
  let _, chord_ons = List.nth tracks 1 in
  (* G4 = 67 (mixolydian G in Chorus), A3 = 57 (Esus/A bass), velocity 102 *)
  Alcotest.(check bool) "MIDI notes carry G-natural (67)" true
    (List.exists (fun (p, v) -> p = 67 && v = 102) chord_ons);
  Alcotest.(check bool) "MIDI notes carry Esus/A bass (A3 = 57)" true
    (List.exists (fun (p, v) -> p = 57 && v = 102) chord_ons);

  (* Also test chart with m: melody -> 3 tracks *)
  let mel_chart = "key Am\nmeter 4/4\ntempo 70\n\n[V]\n| Am |\nm: Bb4 C5 D5\n" in
  let mel_bytes =
    expect_vstr "midi melody bytes"
      (h.eval_in (Printf.sprintf "(songs/midi-bytes %s)" (nq mel_chart)))
  in
  let _, mel_ntrks, _, mel_tracks = parse_smf_tracks mel_bytes in
  Alcotest.(check int) "3 tracks when melody present" 3 mel_ntrks;
  let _, mel_ons = List.nth mel_tracks 2 in
  (* Bb4=70, C5=72, D5=74 *)
  Alcotest.(check (list int)) "melody pitches Bb4 C5 D5" [ 70; 72; 74 ]
    (List.map fst mel_ons);

  (* Verify written loss report names every dropped/lossy feature *)
  let report_json =
    expect_vstr "loss report json"
      (h.eval_in
         (Printf.sprintf
            "(let ((e (songs/midi-export %s %s)))
               (json-emit (list (cons \"loss_report\" (cdr (assoc \"loss_report\" e)))
                                (cons \"loss_report_text\" (cdr (assoc \"loss_report_text\" e))))))"
            (nq kadosh_chart) dirs_code))
  in
  let rj = Yojson.Safe.from_string report_json in
  let open Yojson.Safe.Util in
  let lr = rj |> member "loss_report" in
  let txt = rj |> member "loss_report_text" |> to_string in
  List.iter
    (fun k ->
      Alcotest.(check bool) ("loss_report has key " ^ k) true (lr |> member k <> `Null);
      Alcotest.(check bool) ("loss_report_text names " ^ k) true (contains_sub txt k))
    [ "articulation"; "strum"; "microtime"; "dynamics"; "spelled_pitch"; "patch_capability" ];
  Alcotest.(check int) "articulation affected=51" 51
    (lr |> member "articulation" |> member "affected_events" |> to_int);
  Alcotest.(check int) "strum affected=51" 51
    (lr |> member "strum" |> member "affected_events" |> to_int);
  Alcotest.(check bool) "microtime affected > 0" true
    ((lr |> member "microtime" |> member "affected_events" |> to_int) > 0);

  (* Verify ?fmt=midi route returns audio/midi bytes-response *)
  ignore (h.eval_in (Printf.sprintf "(songs/save \"kadosh\" \"Kadosh\" %s)" (nq kadosh_chart)));
  h.req_params := [ ("slug", "kadosh"); ("fmt", "midi") ];
  let resp = h.eval_in "(songs/page)" in
  match Pricklypear_image_lib.Primitives.is_bytes resp with
  | Some (ctype, _max_age, body) ->
      Alcotest.(check string) "midi route content-type" "audio/midi" ctype;
      Alcotest.(check string) "midi route header MThd" "MThd" (String.sub body 0 4)
  | None -> Alcotest.fail "expected bytes-response for ?fmt=midi"

(* ---- 3. non-goals ------------------------------------------------------ *)

let test_non_goals_no_audio_playback_prims () =
  let h = make_harness () in
  let forbidden_audio_prims =
    [ "audio-play"; "audio-out"; "pcm-play"; "play-wav"; "play-midi";
      "synth-render"; "audio-worklet"; "sound-out"; "dsp-render"; "mix-audio" ]
  in
  List.iter
    (fun name ->
      Alcotest.(check bool) (name ^ " absent from prim table") false
        (Hashtbl.mem h.prims name);
      Alcotest.(check bool) (name ^ " absent from Effect.pure_prims") false
        (List.mem name Pricklypear_lisp.Effect.pure_prims))
    forbidden_audio_prims;
  (* Verify libs/songs/lib.pp defines zero deftypes for projections *)
  Alcotest.(check (list string)) "no derived projection deftypes" [] !(h.deftypes)

let () =
  Alcotest.run "songs-chapter"
    [ ( "program-authority",
        [ Alcotest.test_case "chart vs program honesty + native reader round-trip" `Quick
            test_program_authority_honesty_and_roundtrip
        ; Alcotest.test_case "sandbox refuses WriteDb/Net/Ai/define/runaway" `Quick
            test_program_sandbox_refusals
        ; Alcotest.test_case "nondet reason & lazy delay/force windowing" `Quick
            test_nondet_and_lazy_windowing
        ; Alcotest.test_case "perform directives & patch registry" `Quick
            test_perform_directives_and_patch_registry
        ] )
    ; ( "rendering",
        [ Alcotest.test_case "Kadosh manifest determinism, G-natural & Esus/A bass" `Quick
            test_kadosh_manifest_determinism_and_spelling
        ; Alcotest.test_case "bake subtree sha256 & cache hit/miss" `Quick
            test_bake_directive_content_hash_and_cache
        ; Alcotest.test_case "SMF/MIDI export binary parse & loss report" `Quick
            test_smf_midi_export_and_loss_report
        ] )
    ; ( "non-goals",
        [ Alcotest.test_case "zero kernel audio-playback prims or derived rows" `Quick
            test_non_goals_no_audio_playback_prims
        ] )
    ]
