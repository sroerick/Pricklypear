(* jobs.borg#jobs/non-goals — surface lint over the Nopales prim table.

   The chapter's first hard edge: "NO guest-visible fibers, promises, or
   await. Host owns concurrency; guests see rows." Jobs are the async
   story, so the guest language must NOT grow a call-shaped async surface.

   This is a mechanical lint, not a behavioural test: every registered
   prim name (the frozen pure catalog, the one list every host installs —
   image/client/agent/remote) and every special-form name is split into
   lowercase word segments ([await-job], [job/await], [make-promise],
   [fiber?] all yield their word), and no segment may be one of the
   banned async vocabulary words. A future prim added to the catalog is
   caught here without touching this test.

   Cross-ref: lisp-interpreter.effects (no async effect exists in [eff]);
   jobs.borg#jobs.runner (the runner fiber is host-side Eio, never a
   guest binding). *)

open Pricklypear_lisp.Ast

(* Word segments of an identifier: split on every non-alphanumeric char
   (`-`, `/`, `?`, `*`, `<`, `=`, `+`, …) so `string<?` yields
   ["string"], and `dict-get` yields ["dict"; "get"]. *)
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
   promises, or await"). Singular/plural + the OCaml-ish synonyms a
   reviewer might sneak in under a Nopales name. *)
let banned = [ "await"; "awaits"; "promise"; "promises"; "fiber"; "fibers"; "fibre"; "fibres" ]

let offending (names : string list) : string list =
  List.filter_map
    (fun name ->
      let segs = segments name in
      if List.exists (fun s -> List.mem s banned) segs then Some name else None)
    names

let prim_names () = Prims_pure.catalog_names

let special_form_names () =
  List.map (fun (e : Pricklypear_lisp.Special_forms.entry) -> e.name)
    Pricklypear_lisp.Special_forms.catalog

let report kind names =
  match offending names with
  | [] -> ()
  | bad ->
      Alcotest.failf
        "%s exposes banned async vocabulary (await/promise/fiber) in %s — \
         jobs.borg#jobs/non-goals says guests see ROWS, not suspension \
         (the runner is a host fiber; the primitive is submit-job/job-status)"
        kind (String.concat ", " (List.map (fun s -> "\"" ^ s ^ "\"") bad))

let test_prim_surface_is_async_free () =
  let names = prim_names () in
  Alcotest.(check bool) "pure prim catalog is non-empty" true (names <> []);
  report "prim table" names

let test_special_forms_are_async_free () =
  let names = special_form_names () in
  Alcotest.(check bool)
    "special-form catalog is non-empty (lint would otherwise be vacuous)" true
    (names <> []);
  report "special forms" names

(* The job-shaped prims (submit-job / job-status / cancel-job, image-side)
   ARE the sanctioned async surface: they take and return data (rows/ids),
   never a suspension object. This case pins the SEGMENTER so a renamed
   helper cannot silently stop matching — a vacuous lint is worse than no
   lint. *)
let test_job_prims_are_row_shaped () =
  Alcotest.(check (list string))
    "segmenter splits job-shaped names"
    [ "submit"; "job" ] (segments "submit-job");
  Alcotest.(check (list string)) "segmenter splits slashed names"
    [ "job"; "status" ] (segments "job/status");
  Alcotest.(check bool) "segmenter flags a smuggled await" true
    (offending [ "job-await" ] = [ "job-await" ]);
  Alcotest.(check bool) "segmenter flags a smuggled promise" true
    (offending [ "make-promise" ] = [ "make-promise" ]);
  Alcotest.(check bool) "segmenter flags a smuggled fiber" true
    (offending [ "fiber?" ] = [ "fiber?" ])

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
