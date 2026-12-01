(** Regression pins for the branching chapter (borge/branching.borg).

    The chapter is pp/pricklypear.borg's (section branching) requirement: it
    is inlined whole, and its built subsections are the ones the kernel
    actually ships (branch_algebra.ml, branch_push.ml, the checkpoint family
    behind store_checkpoints.ml).  An OCaml test cannot evaluate the book, so
    it holds the three things that CAN rot silently:

      (a) the requirement still inlines the chapter (the only link between
          pp/pricklypear.borg#branching and the chapter text);
      (b) the chapter still states the law that makes the storage model
          coherent — branches are for CODE, not data — and still carries the
          subsections whose code the gate builds;
      (c) the surfaces named by the chapter's (implements ...) lines stay
          named, so a load-bearing prim cannot be dropped from the book
          unnoticed.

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
  let borg = read "../borge/branching.borg" in
  (* (a) the requirement inlines the chapter. *)
  let req = read "../pricklypear.borg" in
  check "pricklypear.borg" req "(inline borge/branching.borg)";
  (* the section-level requirement is the chapter's declared state: it goes
     green only while the section still declares itself implemented. *)
  check "pricklypear.borg" req
    {|(doc "Book chapter — full text inlined from borge/branching.borg")
  (status implemented)|};
  (* (b) the storage law and the subsections whose code the gate builds. *)
  check "branching.borg" borg "branches are for CODE, not data";
  check "branching.borg" borg "(subsection branch-resolved-reads";
  check "branching.borg" borg "(subsection branch-ops";
  check "branching.borg" borg "(subsection checkpoints";
  check "branching.borg" borg "(subsection shared-data-spaces";
  check "branching.borg" borg "(subsection sharing-grants";
  check "branching.borg" borg "(subsection vault-authority";
  (* the still-open work stays named in the book: a chapter may not lose its
     partial sections silently, they are the reconcile's worklist. *)
  check "branching.borg" borg "(subsection schema-authority";
  check "branching.borg" borg "(subsection ast-nodes";
  (* (c) the implementer-facing surface the branch-ops subsection claims. *)
  check "branching.borg" borg
    "(implements image/lib/branch_algebra.ml image/lib/branch_push.ml";
  if !failures > 0 then exit 1
