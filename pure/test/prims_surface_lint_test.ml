(* jobs.borg#jobs/non-goals — surface lint over the full Nopales prim &
   special-form surface.

   The chapter's first hard edge: "NO guest-visible fibers, promises, or
   await. Host owns concurrency; guests see rows." Jobs are the async
   story, so the guest language must NOT grow a call-shaped async surface.

   This is a mechanical lint over the REAL runtime tables:
   - [Prims_pure.catalog_names] (frozen pure catalog installed on every host)
   - every capability bucket in [Pricklypear_lisp.Effect] ([pure_prims],
     [read_db_prims], [write_db_prims], [branch_prims], [publish_prims],
     [html_prims], [net_prims], [ai_prims]), which [Session.make] enforces at
     boot to classify 100% of registered image primitives (incl. all job prims)
   - [Pricklypear_lisp.Eval.special_form_names] and [Special_forms.catalog]
   - [Pricklypear_lisp.Effect.eff_of_string] (no async/fiber/promise/await eff)

   Every name is split into lowercase alphanumeric segments and checked
   against the banned async vocabulary. A future prim or special form added
   anywhere in the runtime is caught here without touching this test. *)

let segments (name : string) : string list =
  let n = String.length name in
  let out = ref [] and buf = Buffer.create 16 in
  let flush () =
    if Buffer.length buf > 0 then (
      out := Buffer.contents buf :: !out;
      Buffer.clear buf)
  in
  for i = 0 to n - 1 do
    let c = Char.lowercase_ascii name.[i] in
    if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then
      Buffer.add_char buf c
    else flush ()
  done;
  flush ();
  List.rev !out

(* The banned async vocabulary (jobs/non-goals: "NO guest-visible fibers,
   promises, or await" / "no guest async/fibers/await"). *)
let banned =
  [ "async"
  ; "await"
  ; "awaits"
  ; "promise"
  ; "promises"
  ; "fiber"
  ; "fibers"
  ; "fibre"
  ; "fibres"
  ]

let offending (names : string list) : string list =
  List.filter_map
    (fun name ->
      let segs = segments name in
      if List.exists (fun s -> List.mem s banned) segs then Some name else None)
    names

let effect_prim_names () =
  let module E = Pricklypear_lisp.Effect in
  List.concat
    [ E.pure_prims
    ; E.read_db_prims
    ; E.write_db_prims
    ; E.branch_prims
    ; E.publish_prims
    ; E.html_prims
    ; E.net_prims
    ; E.ai_prims
    ]

let prim_names () =
  List.sort_uniq String.compare (Prims_pure.catalog_names @ effect_prim_names ())

let special_form_names () =
  let doc_names =
    List.map
      (fun (e : Pricklypear_lisp.Special_forms.entry) -> e.name)
      Pricklypear_lisp.Special_forms.catalog
  in
  List.sort_uniq String.compare
    (Pricklypear_lisp.Eval.special_form_names @ doc_names)

let report kind names =
  match offending names with
  | [] -> ()
  | bad ->
      Alcotest.failf
        "%s exposes banned async vocabulary (async/await/promise/fiber) in %s — \
         jobs.borg#jobs/non-goals says guests see ROWS, not suspension \
         (the runner is a host fiber; the primitive is submit-job/job-status)"
        kind (String.concat ", " (List.map (fun s -> "\"" ^ s ^ "\"") bad))

let test_prim_surface_is_async_free () =
  let pure = Prims_pure.catalog_names in
  let eff = effect_prim_names () in
  let all = prim_names () in
  Alcotest.(check bool) "pure prim catalog is non-empty" true (pure <> []);
  Alcotest.(check bool) "effect prim catalog is non-empty" true (eff <> []);
  report "pure + image effect prim table" all

let test_special_forms_are_async_free () =
  let eval_forms = Pricklypear_lisp.Eval.special_form_names in
  let names = special_form_names () in
  Alcotest.(check bool) "Eval.special_form_names is non-empty" true
    (eval_forms <> []);
  report "special forms" names;
  List.iter
    (fun eff_name ->
      Alcotest.(check bool)
        (Printf.sprintf "Effect.eff_of_string rejects %s" eff_name)
        true
        (Pricklypear_lisp.Effect.eff_of_string eff_name = None))
    banned

(* The real job prims in [Effect.read_db_prims] / [Effect.write_db_prims] ARE
   the sanctioned data-shaped async surface (rows/ids, never suspension
   objects). Verify they exist in the real tables and pass the lint, AND pin
   the segmenter against smuggled async names so the lint cannot go vacuous. *)
let test_job_prims_are_row_shaped () =
  let eff_prims = effect_prim_names () in
  let expected_job_prims =
    [ "submit-job"
    ; "submit-job-at"
    ; "job-status"
    ; "jobs"
    ; "cancel-job"
    ; "schedule"
    ; "unschedule"
    ; "schedules"
    ; "claim-job"
    ; "job-release"
    ; "job-heartbeat"
    ; "job-finish"
    ]
  in
  List.iter
    (fun p ->
      Alcotest.(check bool) (Printf.sprintf "real job prim %s classified" p)
        true (List.mem p eff_prims))
    expected_job_prims;
  Alcotest.(check (list string))
    "real job prims have zero banned segments" []
    (offending expected_job_prims);
  Alcotest.(check (list string))
    "segmenter splits hyphenated job names" [ "submit"; "job" ]
    (segments "submit-job");
  Alcotest.(check (list string))
    "segmenter splits slashed names" [ "job"; "status" ]
    (segments "job/status");
  Alcotest.(check (list string))
    "segmenter flags smuggled async/await/promise/fiber"
    [ "await-job"; "job-await"; "make-promise"; "fiber?"; "async-eval" ]
    (offending
       [ "await-job"
       ; "job-await"
       ; "make-promise"
       ; "fiber?"
       ; "async-eval"
       ; "submit-job"
       ])

let () =
  Alcotest.run "pricklypear-jobs-non-goals"
    [ ( "jobs/non-goals: no guest async surface"
      , [ ( "prim-table-async-free"
          , `Quick
          , test_prim_surface_is_async_free )
        ; ( "special-forms-async-free"
          , `Quick
          , test_special_forms_are_async_free )
        ; ("job-prims-row-shaped", `Quick, test_job_prims_are_row_shaped)
        ] ) ]
