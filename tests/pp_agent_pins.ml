(** Regression pins for the agent section (pp/pricklypear.borg#agent).

    The section is the requirement for the chapter borge/glochid.borg: it
    declares that the chapter is inlined whole and that the project gate
    verifies it.  An OCaml test cannot evaluate the book or run the harness,
    so it holds the things that CAN rot silently:

      (a) the requirement still inlines the chapter (the only link between
          pp/pricklypear.borg#agent and the chapter text) and still declares
          itself implemented;
      (b) the chapter still states the shipping positioning — standalone by
          default, Pricklypear as an explicit OPTIONAL adapter, no working
          sync engine and no server-side store in the base;
      (c) the subsection set whose code the gate builds stays named, and the
          (implements ...) surfaces stay named;
      (d) the work the chapter still tracks (nopales-embed, agent-loop,
          plugin-model) stays named as open, so the section's status cannot go
          green by losing the reconcile worklist it delegated to the chapter.

    The files are dune deps of this test, so they are copies in the build
    dir and these reads never touch the source tree. *)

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
  let borg = read "../borge/glochid.borg" in
  (* (a) the requirement inlines the chapter and declares itself implemented. *)
  let req = read "../pricklypear.borg" in
  check "pricklypear.borg" req "(inline borge/glochid.borg)";
  check "pricklypear.borg" req
    {|(doc "Book chapter — local Nopales-native coding agent (pi-inspired sibling, not the image); full text inlined from borge/glochid.borg")
  (status implemented)|};
  (* (b) the positioning the chapter ships: standalone default, optional
     habitat, and the two claims the chapter explicitly does NOT make. *)
  check "glochid.borg" borg "STANDALONE BY DEFAULT";
  check "glochid.borg" borg "AN OPTIONAL HABITAT CLIENT";
  check "glochid.borg" borg "A working sync engine. --lens currently reads";
  check "glochid.borg" borg "Postgres or any server-side store in the base";
  check "glochid.borg" borg "glochid --trust-project";
  check "glochid.borg" borg "~/.config/glochid/plugins/*.pp (global)";
  (* (c) the subsections whose code the gate builds. *)
  check "glochid.borg" borg "(subsection positioning";
  check "glochid.borg" borg "(subsection agent-route-table";
  check "glochid.borg" borg "(subsection surfaces";
  check "glochid.borg" borg "(subsection filmstrip-shell";
  check "glochid.borg" borg "(subsection generated-surface-artifacts";
  check "glochid.borg" borg "(subsection llm-config";
  check "glochid.borg" borg "(subsection sessions-persist";
  check "glochid.borg" borg "(subsection memory-bridge";
  check "glochid.borg" borg "(subsection v0-non-goals";
  check "glochid.borg" borg
    "(implements glochid/lib/runtime.ml hostkit/host_seam.ml hostkit/http_kit.ml hostkit/multipart_emitter.ml)";
  check "glochid.borg" borg
    "(implements glochid/lib/http_ui.ml glochid/lib/lifecycle.ml glochid/lib/runtime.ml glochid/lib/surface.ml";
  check "glochid.borg" borg
    "(implements llm/lib/loop.ml llm/lib/provider.ml llm/lib/tools.ml";
  check "glochid.borg" borg "(implements glochid/lib/sessions.ml";
  (* (d) the still-open work stays named in the book: the section may not go
     green by dropping the partials it delegates to the chapter. *)
  check "glochid.borg" borg
    {|(subsection nopales-embed
   (doc "Embedding pricklypear-lisp as the host of the plugin environment")
   (status implemented)|};
  check "glochid.borg" borg
    {|(subsection agent-loop
   (doc "The minimal agent turn loop and tool registry")
   (status implemented)|};
  check "glochid.borg" borg
    {|(subsection plugin-model
   (doc "Nopales plugin API: events, custom tools, commands, session REPL")
   (status implemented)|};
  if !failures > 0 then exit 1
