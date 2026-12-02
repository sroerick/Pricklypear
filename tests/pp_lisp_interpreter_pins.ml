(** Regression pins for the lisp-interpreter section (pp/pricklypear.borg#lisp-interpreter).

    The section is the requirement for the chapter borge/lisp-interpreter.borg:
    it declares that the chapter is inlined whole and that the project gate
    verifies it.  An OCaml test cannot evaluate the book or run the evaluator,
    so it holds the things that CAN rot silently:

      (a) the requirement still inlines the chapter (the only link between
          pp/pricklypear.borg#lisp-interpreter and the chapter text) and still
          declares itself implemented;
      (b) the chapter still states the laws the shipped code rests on — the
          pure prim layer is one concern per module, objects decode to ALISTS
          (no VDict), the boundary rule that a prim hands parsed values across
          and not strings-to-re-parse, and its consumer half (BODY BOUNDARY),
          plus the core-freeze slow-change rule and the conformance guard;
      (c) the subsection set whose code the gate builds stays named, and the
          (implements ...) surfaces stay named;
      (d) the work the chapter still tracks (package-vendor, the in-progress
          second package root) stays named as open, so the section's status
          cannot go green by losing the reconcile worklist it delegated to the
          chapter.

    The files are dune deps of this test, so these reads are copies in the
    build dir and never touch the source tree. *)

let read path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let contains ~needle hay =
  let n = String.length needle in
  let h = String.length hay in
  let rec go i = i + n <= h && (String.equal (String.sub hay i n) needle || go (i + 1)) in
  n = 0 || go 0

let failures = ref 0

let check name hay needle =
  if not (contains ~needle hay) then begin
    incr failures;
    Printf.eprintf "FAIL %s: missing %S\n" name needle
  end

let () =
  let borg = read "../borge/lisp-interpreter.borg" in
  (* (a) the requirement inlines the chapter and declares itself implemented. *)
  let req = read "../pricklypear.borg" in
  check "pricklypear.borg" req "(inline borge/lisp-interpreter.borg)";
  check "pricklypear.borg" req
    {|(doc "Book chapter — full text inlined from borge/lisp-interpreter.borg")
  (status implemented)|};
  (* (b) the laws the shipped code rests on. *)
  check "lisp-interpreter.borg" borg
    "Pure interpreter for Nopales (a Scheme-flavored Lisp-1), AST-as-source, primitives layer";
  check "lisp-interpreter.borg" borg "SLOW-CHANGE RULE. A core change is one of";
  check "lisp-interpreter.borg" borg "conformance guards semantics";
  check "lisp-interpreter.borg" borg "The shared PURE prim layer";
  check "lisp-interpreter.borg" borg "Still NO VDict value type.";
  check "lisp-interpreter.borg" borg
    "BOUNDARY RULE (applies to every prim; tree reads first):";
  check "lisp-interpreter.borg" borg
    "BODY BOUNDARY — THE CONSUMER HALF OF THE SAME RULE";
  (* (c) the subsections whose code the gate builds. *)
  check "lisp-interpreter.borg" borg "(subsection language-roadmap";
  check "lisp-interpreter.borg" borg "(subsection core-freeze";
  check "lisp-interpreter.borg" borg "(subsection conformance";
  check "lisp-interpreter.borg" borg "(subsection ast";
  check "lisp-interpreter.borg" borg "(subsection ast-diff";
  check "lisp-interpreter.borg" borg "(subsection symbols";
  check "lisp-interpreter.borg" borg "(subsection errors-and-locations";
  check "lisp-interpreter.borg" borg "(subsection reader";
  check "lisp-interpreter.borg" borg "(subsection eval";
  check "lisp-interpreter.borg" borg "(subsection macros";
  check "lisp-interpreter.borg" borg "(subsection primitives";
  check "lisp-interpreter.borg" borg "(subsection pure-prim-modules";
  check "lisp-interpreter.borg" borg "(subsection json-values-alist";
  check "lisp-interpreter.borg" borg "(subsection effects";
  check "lisp-interpreter.borg" borg "(subsection binding-sugar";
  check "lisp-interpreter.borg" borg "(subsection optional-rest-args";
  check "lisp-interpreter.borg" borg "(subsection define-docstring";
  check "lisp-interpreter.borg" borg "(subsection match";
  check "lisp-interpreter.borg" borg "(subsection math";
  check "lisp-interpreter.borg" borg "(subsection std-library";
  check "lisp-interpreter.borg" borg "(subsection capability-enforcement";
  check "lisp-interpreter.borg" borg "(subsection package-surface";
  check "lisp-interpreter.borg" borg "(subsection package-manifest";
  check "lisp-interpreter.borg" borg "(subsection function-observability";
  check "lisp-interpreter.borg" borg "(subsection lazy-env-thunks";
  (* the implementer-facing surface the built subsections claim. *)
  check "lisp-interpreter.borg" borg
    "(implements lisp/test/conformance_test.ml borge/lisp-interpreter.borg)";
  check "lisp-interpreter.borg" borg
    "(implements lisp/lib/env.ml lisp/lib/eval.ml lisp/lib/budget.ml lisp/lib/pattern.ml)";
  check "lisp-interpreter.borg" borg
    "(implements lisp/lib/effect.ml lisp/lib/eval.ml pure/prims_pure.ml)";
  check "lisp-interpreter.borg" borg
    "(implements lisp/lib/route_gate.ml lisp/lib/effect.ml image/lib/session.ml)";
  check "lisp-interpreter.borg" borg
    "(implements pure/prims_json.ml lisp/lib/ast.ml)";
  check "lisp-interpreter.borg" borg
    "(implements pure/prims_common.ml pure/prims_num.ml pure/prims_list.ml pure/prims_string.ml pure/prims_json.ml pure/prims_html.ml pure/prims_mime.ml pure/wire_codec.ml)";
  (* (d) the still-open work stays named in the book: the section may not go
     green by dropping the partials it delegates to the chapter. *)
  check "lisp-interpreter.borg" borg
    {|(subsection package-vendor
   (doc "External Nopales packages as a second root: a pinned vendor lock, materialized libs/<pkg>-shaped trees, and a loader/seed search path")
   (status in-progress)|};
  if !failures > 0 then exit 1
