(** Behavioral unit tests for the full PADS contract (pp/borge/pads.borg).

    Loads the REAL Nopales packages (libs/std, libs/html, libs/structed,
    libs/layout, libs/hello, libs/pads) into the real Nopales evaluator
    backed by Primitives.make_with_defaults + Prims_hyper.register_pure_prims
    (soup/* prims). Zero DB required.

    Verifies every subsection of pp/borge/pads.borg#pads-contract:
      1. vocabulary-tiers   — Tier 1/2/3 quarantine, Clay sizing algebra,
                              align, flow, raw escape hatch, ANSI ignoring
                              hx-* transport attrs, quarantine-check catching
                              h1..h6 fossils / transport leaks / pixel geometry.
      2. text-runs          — inline primitives inside text-run stream, no
                              tier-2 boxes inside text-run, renderer-supplied
                              measure-fn, stream wrapping, no pixel geometry.
      3. value-and-constructors — 3 layers (pads/make, variadic pad, defmacro
                              pads/el with hiccup div.class splitting verified
                              via macroexpand-1), implicit string leaves, list
                              splicing, proper-list kids, stable node ids, and
                              day-one libs/structed editing round-trips.
      4. ops-contract       — 4 edit verbs (replace/insert-at/remove/move),
                              immutability, id preservation across replace,
                              cycle guard on move, pads/diff-trees round-trip
                              law, web htmx swap lowering (verified against
                              soup/parse + soup/apply-parts!), scene JSON
                              lowering, and ANSI repaint patch lowering.
      5. layers-modality    — 3 z-bands (base/float/scrim), float primitive +
                              3 anchor specs (event-point/element-id/viewport),
                              modal event-router scope (dispatch/swallow/
                              dismiss), Plan 9 (label . event) menus, and
                              ephemeral state outside the pad tree.
      6. renderer-dialects  — pads/render-html byte-identity on hello/view vs
                              hello/page, smoke_pads_hello fixture duel, and
                              pads/layout-card-pad vs layout/card (with
                              hyper/expect-style soup assertions), fragment
                              interop, pads/render-ansi (rows -> char columns
                              with Clay distribution + quarantine), and
                              pads/render-scene JSON dialect v0 determinism.
      7. drift-proofing     — pads/verify green/red + soup/diff, pads/verify-all
                              aggregate report, pads/port-gate?, and twin-pane
                              drift-as-rendering output. *)

open Pricklypear_lisp.Ast

let contains_sub hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  m = 0 || go 0

let find_libs_dir () =
  let rec up n dir =
    if n > 10 then failwith "pads_contract_test: not found: libs/pads/lib.pp"
    else
      let direct = Filename.concat dir "libs" in
      let nested = Filename.concat (Filename.concat dir "pp") "libs" in
      if Sys.file_exists (Filename.concat direct "pads/lib.pp") then direct
      else if Sys.file_exists (Filename.concat nested "pads/lib.pp") then nested
      else up (n + 1) (Filename.dirname dir)
  in
  up 0 (Sys.getcwd ())

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let drop_package_form src =
  src
  |> Pricklypear_image_lib.Loader.strip_line_comments
  |> Pricklypear_lisp.Reader.read_all
  |> List.filter (function App (Var "package", _) -> false | _ -> true)
  |> List.map Pricklypear_lisp.Reader.pp_expr
  |> String.concat "\n"

type harness = {
  prims : Pricklypear_image_lib.Primitives.t;
  env : Pricklypear_lisp.Ast.env;
}

let eval_in (h : harness) (code : string) : value =
  try
    Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
        Pricklypear_lisp.Eval.eval_string_direct
          ~prims:Pricklypear_lisp.Eval.empty_prims h.env
          ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:2_000_000 ())
          code)
  with Pricklypear_lisp.Ast.Interp_error e ->
    Alcotest.failf "Interp_error: %s\n  in: %s"
      (Pricklypear_lisp.Ast.pp_interp_error e) code

let eval_str (h : harness) (code : string) : string =
  match eval_in h code with
  | VStr s -> s
  | v -> Alcotest.failf "expected VStr, got %s" (Pricklypear_lisp.Reader.pp_value v)

let eval_bool (h : harness) (code : string) : bool =
  match eval_in h code with
  | VBool b -> b
  | VNil -> false
  | v -> Alcotest.failf "expected VBool, got %s" (Pricklypear_lisp.Reader.pp_value v)

let eval_pp (h : harness) (code : string) : string =
  Pricklypear_lisp.Reader.pp_value (eval_in h code)

let load_pkg (h : harness) libs_dir pkg =
  let path = Filename.concat (Filename.concat libs_dir pkg) "lib.pp" in
  let src = drop_package_form (read_file path) in
  let forms = Pricklypear_lisp.Reader.read_all src in
  Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
      List.iter
        (fun expr ->
          ignore
            (Pricklypear_lisp.Eval.eval
               ~prims:Pricklypear_lisp.Eval.empty_prims h.env
               ~budget:(Pricklypear_lisp.Eval.make_budget ~limit:2_000_000 ())
               expr))
        forms)

let make_harness () =
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  Pricklypear_image_lib.Prims_hyper.register_pure_prims prims;
  let env = Pricklypear_lisp.Env.create () in
  Hashtbl.iter
    (fun name _ -> Pricklypear_lisp.Env.define env name (VPrim name))
    prims;
  let h = { prims; env } in
  let libs_dir = find_libs_dir () in
  List.iter (load_pkg h libs_dir)
    [ "std"; "html"; "structed"; "layout"; "pads"; "hello" ];
  h

(* Lazy shared harness — all pads functions are pure, so sharing avoids
   re-parsing libs/ on every test case while staying isolated via local lets. *)
let shared_harness = lazy (make_harness ())
let h () = Lazy.force shared_harness

(* ====================================================================
   1. vocabulary-tiers
   ==================================================================== *)

let test_vocabulary_tiers () =
  let h = h () in
  (* Tier 1 classification *)
  List.iter
    (fun tag ->
      Alcotest.(check string) ("tier-1: " ^ tag) "tier-1"
        (eval_pp h (Printf.sprintf "(pads/tier-of (quote %s))" tag)))
    [ "heading"; "para"; "link"; "list"; "code"; "table"; "image"; "emphasis"; "text-run" ];
  (* Tier 2 classification *)
  List.iter
    (fun tag ->
      Alcotest.(check string) ("tier-2: " ^ tag) "tier-2"
        (eval_pp h (Printf.sprintf "(pads/tier-of (quote %s))" tag)))
    [ "row"; "column"; "flow"; "float" ];
  (* Escape hatch *)
  Alcotest.(check string) "raw is escape-hatch" "escape-hatch"
    (eval_pp h "(pads/tier-of (quote raw))");
  (* HTML h1..h6 fossils are NOT tier-1 and fail quarantine *)
  Alcotest.(check string) "h1 unknown tier" "unknown"
    (eval_pp h "(pads/tier-of (quote h1))");
  let fossil_errs =
    eval_pp h {|(pads/quarantine-check (pad (quote h2) (list) "fossil"))|}
  in
  Alcotest.(check bool) "quarantine flags h2 fossil" true
    (contains_sub fossil_errs "html-heading-fossil:h2");
  (* Attr namespaces *)
  Alcotest.(check string) "href is semantic" "semantic"
    (eval_pp h "(pads/attr-namespace (quote href))");
  Alcotest.(check string) "level is semantic" "semantic"
    (eval_pp h "(pads/attr-namespace (quote level))");
  Alcotest.(check string) "class is presentation" "presentation"
    (eval_pp h "(pads/attr-namespace (quote class))");
  Alcotest.(check string) "on is transport" "transport"
    (eval_pp h "(pads/attr-namespace (quote on))");
  Alcotest.(check string) "html is transport" "transport"
    (eval_pp h "(pads/attr-namespace (quote html))");
  (* Clay sizing algebra *)
  Alcotest.(check bool) "fit valid" true (eval_bool h "(pads/size-valid? (quote fit))");
  Alcotest.(check bool) "(fit) valid" true (eval_bool h "(pads/size-valid? (list (quote fit)))");
  Alcotest.(check bool) "(grow 1) valid" true (eval_bool h "(pads/size-valid? (list (quote grow) 1))");
  Alcotest.(check bool) "(fixed 240) valid" true (eval_bool h "(pads/size-valid? (list (quote fixed) 240))");
  Alcotest.(check bool) "negative fixed rejected" false
    (eval_bool h "(pads/size-valid? (list (quote fixed) -5))");
  Alcotest.(check bool) "unknown size rejected" false
    (eval_bool h "(pads/size-valid? (list (quote percent) 50))");
  (* Quarantine: clean tree with Tier 1 + Tier 2 + Tier 3 namespaced transport passes *)
  Alcotest.(check string) "clean tiered tree passes quarantine" "()"
    (eval_pp h
       {|(pads/quarantine-check
           (pad (quote column)
             (list (cons (quote gap) "8")
                   (cons (quote padding) "12")
                   (cons (quote align) (quote center))
                   (cons (quote size) (list (quote grow) 1))
                   (cons (quote class) "panel")
                   (cons (quote on) (list (cons (quote submit) "/save")))
                   (cons (quote html) (list (cons (quote hx-swap) "outerHTML"))))
             (pad (quote heading) (list (cons (quote level) 2)) "Notes")
             (pad (quote flow) (list (cons (quote wrap) #t) (cons (quote gap) "4"))
               (pad (quote para) (list) "Hello")
               (pad (quote raw) (list (cons (quote tag) "details")) "More"))))|});
  (* Quarantine catches top-level hx-* transport leaks *)
  let leak_errs =
    eval_pp h
      {|(pads/quarantine-check
          (pad (quote row) (list (cons (quote hx-swap) "innerHTML")) "x"))|}
  in
  Alcotest.(check bool) "top-level hx-swap flagged as transport leak" true
    (contains_sub leak_errs "transport-leak:hx-swap");
  (* Quarantine catches raw missing tag *)
  let raw_errs =
    eval_pp h {|(pads/quarantine-check (pad (quote raw) (list) "x"))|}
  in
  Alcotest.(check bool) "raw without tag flagged" true
    (contains_sub raw_errs "raw-missing-tag");
  (* HTML rendering honors Tier 3 transport attrs + flow + align + all Tier 1 tags *)
  let html =
    eval_str h
      {|(pads/render-html
          (pad (quote flow)
            (list (cons (quote gap) "6")
                  (cons (quote align) (quote center))
                  (cons (quote html) (list (cons (quote hx-swap) "outerHTML")))
                  (cons (quote on) (list (cons (quote submit) "/x"))))
            (pad (quote para) (list) "Body")
            (pad (quote list) (list (cons (quote ordered) #t))
              (pad (quote item) (list) "First")
              (pad (quote item) (list) "Second"))
            (pad (quote code) (list (cons (quote block) #t) (cons (quote lang) "lisp")) "(+ 1 2)")
            (pad (quote table) (list)
              (pad (quote table-row) (list)
                (pad (quote table-head) (list) "K")
                (pad (quote table-cell) (list) "V")))
            (pad (quote image) (list (cons (quote src) "/a.png") (cons (quote alt) "pic")))
            (pad (quote emphasis) (list (cons (quote strong) #t)) "Bold")))|}
  in
  Alcotest.(check bool) "flow flex-wrap:wrap" true (contains_sub html "flex-wrap:wrap");
  Alcotest.(check bool) "align-items:center" true (contains_sub html "align-items:center");
  Alcotest.(check bool) "hx-swap rendered in HTML" true (contains_sub html {|hx-swap="outerHTML"|});
  Alcotest.(check bool) "on submit lowered" true (contains_sub html {|data-pad-on-submit="/x"|});
  Alcotest.(check bool) "ordered list" true (contains_sub html "<ol>");
  Alcotest.(check bool) "block code pre" true (contains_sub html {|<pre><code class="language-lisp">(+ 1 2)</code></pre>|});
  Alcotest.(check bool) "table th/td" true (contains_sub html "<th>K</th><td>V</td>");
  Alcotest.(check bool) "image void" true (contains_sub html {|<img src="/a.png" alt="pic">|});
  Alcotest.(check bool) "strong emphasis" true (contains_sub html "<strong>Bold</strong>");
  (* ANSI quarantine proof: adding html/hx-* and class does NOT change ANSI output *)
  let ansi_plain =
    eval_str h
      {|(pads/render-ansi
          (pad (quote column) (list)
            (pad (quote heading) (list (cons (quote level) 2)) "Title")
            (pad (quote para) (list) "Body text"))
          60)|}
  in
  let ansi_with_web =
    eval_str h
      {|(pads/render-ansi
          (pad (quote column)
            (list (cons (quote class) "card shadow")
                  (cons (quote html) (list (cons (quote hx-post) "/save") (cons (quote hx-swap) "outerHTML"))))
            (pad (quote heading) (list (cons (quote level) 2) (cons (quote class) "hdr")) "Title")
            (pad (quote para) (list (cons (quote html) (list (cons (quote hx-trigger) "click")))) "Body text"))
          60)|}
  in
  Alcotest.(check string) "ANSI ignores hx-* and class (quarantine holds)"
    ansi_plain ansi_with_web

(* ====================================================================
   2. text-runs
   ==================================================================== *)

let test_text_runs () =
  let h = h () in
  (* Inline primitives live inside a text-run stream *)
  let run_expr =
    {|(pads/text-run (list)
        "See "
        (pad (quote link) (list (cons (quote href) "/docs")) "the guide")
        " and run "
        (pad (quote code) (list) "(pad ...)")
        " "
        (pad (quote badge) (list (cons (quote tone) "ok")) "stable")
        " "
        (pad (quote emphasis) (list) "now"))|}
  in
  Alcotest.(check bool) "valid text-run" true
    (eval_bool h (Printf.sprintf "(pads/text-run-valid? %s)" run_expr));
  Alcotest.(check bool) "no pixel geometry in text-run" false
    (eval_bool h (Printf.sprintf "(pads/has-pixel-geometry? %s)" run_expr));
  let html = eval_str h (Printf.sprintf "(pads/render-html %s)" run_expr) in
  Alcotest.(check string) "inline stream HTML (no box divs around inline spans)"
    {|See <a href="/docs">the guide</a> and run <code>(pad ...)</code> <span class="badge badge-ok">stable</span> <em>now</em>|}
    html;
  (* Box inside text-run is rejected by text-run-valid? and quarantine-check *)
  let bad_run =
    {|(pads/text-run (list) "oops" (pad (quote row) (list) "box"))|}
  in
  Alcotest.(check bool) "row inside text-run invalid" false
    (eval_bool h (Printf.sprintf "(pads/text-run-valid? %s)" bad_run));
  Alcotest.(check bool) "quarantine flags box in text-run" true
    (contains_sub (eval_pp h (Printf.sprintf "(pads/quarantine-check %s)" bad_run))
       "text-run-contains-box");
  (* Pixel geometry forbidden in tree *)
  let geom_tree =
    {|(pad (quote para) (list (cons (quote px-width) 320)) "measured?")|}
  in
  Alcotest.(check bool) "pixel geometry detected" true
    (eval_bool h (Printf.sprintf "(pads/has-pixel-geometry? %s)" geom_tree));
  Alcotest.(check bool) "quarantine flags pixel geometry" true
    (contains_sub (eval_pp h (Printf.sprintf "(pads/quarantine-check %s)" geom_tree))
       "pixel-geometry:px-width");
  (* Renderer owns measurement via measure-fn *)
  Alcotest.(check string) "cell measure-fn counts chars" "11"
    (eval_pp h {|(pads/text-run-measure (pads/text-run (list) "hello " (pad (quote emphasis) (list) "world")) string-length)|});
  Alcotest.(check string) "8px bitmap font advance measure-fn" "88"
    (eval_pp h {|(pads/text-run-measure (pads/text-run (list) "hello " (pad (quote emphasis) (list) "world")) (lambda (s) (* 8 (string-length s))))|});
  (* Stream line-breaking at renderer max-width *)
  let wrapped =
    eval_pp h
      {|(pads/text-run-wrap
          (pads/text-run (list) "one two " (pad (quote emphasis) (list) "three four") " five")
          10)|}
  in
  Alcotest.(check string) "text-run stream breaks cleanly at 10 cols"
    {|("one two" "three four" "five")|}
    wrapped

(* ====================================================================
   3. value-and-constructors (+ structed day-one handshake)
   ==================================================================== *)

let test_value_and_constructors () =
  let h = h () in
  (* Layer 1: positional pads/make *)
  let l1 =
    eval_pp h
      {|(pads/make (quote row) (list (cons (quote gap) "8")) (list "hi" (pads/make (quote para) (list) (list "there"))))|}
  in
  (* Layer 2: variadic pad *)
  let l2 =
    eval_pp h
      {|(pad (quote row) (list (cons (quote gap) "8")) "hi" (pad (quote para) (list) "there"))|}
  in
  (* Layer 3: defmacro pads/el with bare symbols *)
  let l3 =
    eval_pp h
      {|(pads/el row (list (cons (quote gap) "8")) "hi" (pads/el para (list) "there"))|}
  in
  Alcotest.(check string) "Layer 1 = Layer 2" l1 l2;
  Alcotest.(check string) "Layer 2 = Layer 3" l2 l3;
  (* Layer 3 macroexpand-1 proves hiccup div.card.active splitting at expand time *)
  let expanded =
    eval_pp h {|(macroexpand-1 (pads/el div.card.active (list (cons (quote id) "c1")) "Notes"))|}
  in
  Alcotest.(check bool) "macroexpand-1 emits Layer 2 (pad ...)" true
    (contains_sub expanded "(pad (quote div)");
  Alcotest.(check bool) "macroexpand-1 splits hiccup classes" true
    (contains_sub expanded {|(pads/merge-class "card active"|});
  (* Evaluating hiccup macro merges with existing class attr cleanly *)
  let hiccup_html =
    eval_str h
      {|(pads/render-html
          (pads/el row.card.primary (list (cons (quote class) "extra") (cons (quote gap) "4"))
            "Hello"))|}
  in
  Alcotest.(check bool) "hiccup classes merged" true
    (contains_sub hiccup_html {|class="card primary extra"|});
  Alcotest.(check bool) "hiccup row flex style" true
    (contains_sub hiccup_html {|style="display:flex;flex-direction:row;gap:4px"|});
  (* List splicing & nil dropping *)
  let spliced =
    eval_pp h
      {|(pads/node-kids
          (pad (quote column) (list)
            (list (pad (quote text) (list) "a") (pad (quote text) (list) "b"))
            (quote ())
            "tail"))|}
  in
  Alcotest.(check string) "kids spliced + nil dropped + proper list"
    {|((text () "a") (text () "b") "tail")|}
    spliced;
  (* Stable node ids: assign-ids preserves explicit ids and stamps missing ones *)
  Alcotest.(check string) "explicit id preserved, missing stamped"
    {|("root" "keep-me" "root/1")|}
    (eval_pp h
       {|(let ((t (pads/assign-ids
                    (pad (quote column) (list (cons (quote id) "root"))
                      (pad (quote para) (list (cons (quote id) "keep-me")) "A")
                      (pad (quote para) (list) "B")))))
           (list (pads/node-id t)
                 (pads/node-id (nth (pads/node-kids t) 0))
                 (pads/node-id (nth (pads/node-kids t) 1))))|});
  (* Day-one structed handshake: slurp-forward / barf-forward / transpose / round-trips *)
  let structed_ok =
    eval_bool h
      {|(let ((t (pad (quote column) (list (cons (quote id) "root"))
                   (pad (quote row) (list (cons (quote id) "a"))
                     (pad (quote text) (list (cons (quote id) "a1")) "one"))
                   (pad (quote row) (list (cons (quote id) "b"))
                     (pad (quote text) (list (cons (quote id) "b1")) "two")))))
          (let ((st (pads/to-structed t)))
            (let ((slurped-res (structed/slurp-forward pads/structed-get-kids pads/structed-set-kids st "a")))
              (let ((slurped-pad (pads/from-structed (car slurped-res))))
                ;; After slurp-forward on "a", root has 1 kid ("a"), and "a" has 2 kids ("a1", "b")
                (and (= (length (pads/node-kids slurped-pad)) 1)
                     (= (length (pads/node-kids (nth (pads/node-kids slurped-pad) 0))) 2)
                     ;; Roundtrip slurp + barf restores original tree
                     (not (null? (structed/roundtrip-slurp-barf pads/structed-get-kids pads/structed-set-kids st "a")))
                     ;; Transpose swaps "a" and "b"
                     (let ((tr (pads/from-structed
                                 (car (structed/transpose pads/structed-get-kids pads/structed-set-kids st "a")))))
                       (and (string-eq (pads/node-id (nth (pads/node-kids tr) 0)) "b")
                            (string-eq (pads/node-id (nth (pads/node-kids tr) 1)) "a"))))))))|}
  in
  Alcotest.(check bool) "structed slurp/barf/roundtrip/transpose work on pad trees"
    true structed_ok

(* ====================================================================
   4. ops-contract
   ==================================================================== *)

let test_ops_contract () =
  let h = h () in
  (* Data shapes of the 4 verbs *)
  Alcotest.(check string) "replace op shape"
    {|(replace "n1" (para () "new"))|}
    (eval_pp h {|(pads/op-replace "n1" (pad (quote para) (list) "new"))|});
  Alcotest.(check string) "insert-at op shape"
    {|(insert-at "root" 1 (para () "mid"))|}
    (eval_pp h {|(pads/op-insert-at "root" 1 (pad (quote para) (list) "mid"))|});
  Alcotest.(check string) "remove op shape"
    {|(remove "n2")|}
    (eval_pp h {|(pads/op-remove "n2")|});
  Alcotest.(check string) "move op shape"
    {|(move "n1" "box2" 0)|}
    (eval_pp h {|(pads/op-move "n1" "box2" 0)|});
  (* Immutable apply-op for all 4 verbs + id preservation on replace + cycle guard on move *)
  let ops_ok =
    eval_bool h
      {|(let ((t0 (pad (quote column) (list (cons (quote id) "root"))
                    (pad (quote row) (list (cons (quote id) "r1"))
                      (pad (quote para) (list (cons (quote id) "p1")) "old"))
                    (pad (quote row) (list (cons (quote id) "r2"))))))
          ;; 1. replace preserves stable id "p1" even when replacement omits id
          (let ((t1 (pads/apply-op t0 (pads/op-replace "p1" (pad (quote para) (list) "fresh")))))
            ;; 2. insert-at inserts p2 at index 0 of r1
            (let ((t2 (pads/apply-op t1 (pads/op-insert-at "r1" 0 (pad (quote para) (list (cons (quote id) "p2")) "first")))))
              ;; 3. move p1 into r2 at index 0
              (let ((t3 (pads/apply-op t2 (pads/op-move "p1" "r2" 0))))
                ;; 4. remove p2 from r1
                (let ((t4 (pads/apply-op t3 (pads/op-remove "p2"))))
                  ;; 5. illegal cyclic move (moving root into r2) is a safe no-op
                  (let ((t5 (pads/apply-op t4 (pads/op-move "root" "r2" 0))))
                    (and
                      ;; Original t0 untouched (immutability)
                      (string-eq (pads/text-content (pads/find-by-id t0 "p1")) "old")
                      ;; t1 replaced text AND preserved id "p1"
                      (string-eq (pads/text-content (pads/find-by-id t1 "p1")) "fresh")
                      (string-eq (pads/node-id (pads/find-by-id t1 "p1")) "p1")
                      ;; t3 moved p1 into r2
                      (= (length (pads/node-kids (pads/find-by-id t3 "r2"))) 1)
                      (string-eq (pads/node-id (nth (pads/node-kids (pads/find-by-id t3 "r2")) 0)) "p1")
                      ;; t4 removed p2
                      (not (pads/find-by-id t4 "p2"))
                      ;; t5 cycle move was no-op
                      (equal? t4 t5))))))))|}
  in
  Alcotest.(check bool) "all 4 ops + immutability + id preservation + cycle guard"
    true ops_ok;
  (* Tree diff -> ops round-trip law: apply-ops t1 (diff-trees t1 t2) = t2 *)
  let diff_ok =
    eval_bool h
      {|(let ((t1 (pad (quote column) (list (cons (quote id) "root"))
                    (pad (quote para) (list (cons (quote id) "a")) "A")
                    (pad (quote para) (list (cons (quote id) "b")) "B")
                    (pad (quote para) (list (cons (quote id) "c")) "C")))
              (t2 (pad (quote column) (list (cons (quote id) "root"))
                    (pad (quote para) (list (cons (quote id) "c")) "C-updated")
                    (pad (quote para) (list (cons (quote id) "d")) "D")
                    (pad (quote para) (list (cons (quote id) "a")) "A"))))
          (let ((ops (pads/diff-trees t1 t2)))
            (and (> (length ops) 0)
                 (equal? (pads/apply-ops t1 ops) t2))))|}
  in
  Alcotest.(check bool) "diff-trees emits ops that round-trip t1 -> t2" true diff_ok;
  (* Web lowering: op->html-swap applied via soup/apply-parts! matches rendered tree *)
  let web_sync_ok =
    eval_bool h
      {|(let ((t0 (pad (quote column) (list (cons (quote id) "root"))
                    (pad (quote para) (list (cons (quote id) "p1")) "before")
                    (pad (quote para) (list (cons (quote id) "p2")) "drop-me"))))
          (let ((op1 (pads/op-replace "p1" (pad (quote para) (list (cons (quote id) "p1")) "after")))
                (op2 (pads/op-remove "p2")))
            (let ((page (soup/parse (pads/render-html t0))))
              (begin
                (soup/apply-parts! page (list (pads/op->html-swap op1) (pads/op->html-swap op2)))
                (let ((expected (soup/parse (pads/render-html (pads/apply-ops t0 (list op1 op2))))))
                  (string-eq (soup/diff page expected) "no changes"))))))|}
  in
  Alcotest.(check bool) "web htmx swap lowering matches model apply-ops via soup/diff"
    true web_sync_ok;
  (* Native scene JSON lowering parses cleanly as JSON for all 4 verbs *)
  List.iter
    (fun (label, expr, expected_op) ->
      let json_s = eval_str h expr in
      let j = Yojson.Safe.from_string json_s in
      let op_field = Yojson.Safe.Util.(j |> member "op" |> to_string) in
      Alcotest.(check string) ("scene op json: " ^ label) expected_op op_field)
    [ ("replace", {|(pads/op->scene-json (pads/op-replace "p1" (pad (quote para) (list) "hi")))|}, "replace")
    ; ("insert-at", {|(pads/op->scene-json (pads/op-insert-at "root" 0 (pad (quote para) (list) "hi")))|}, "insert-at")
    ; ("remove", {|(pads/op->scene-json (pads/op-remove "p2"))|}, "remove")
    ; ("move", {|(pads/op->scene-json (pads/op-move "p1" "r2" 1))|}, "move")
    ];
  (* Terminal ANSI lowering repaints cleanly *)
  let ansi_frame =
    eval_str h
      {|(let ((t0 (pad (quote column) (list (cons (quote id) "root"))
                    (pad (quote para) (list (cons (quote id) "p1")) "old"))))
          (pads/attr (quote frame)
            (pads/op->ansi-patch t0 (pads/op-replace "p1" (pad (quote para) (list) "updated")) 40)))|}
  in
  Alcotest.(check bool) "ANSI patch frame reflects updated text" true
    (contains_sub ansi_frame "updated")

(* ====================================================================
   5. layers-modality
   ==================================================================== *)

let test_layers_modality () =
  let h = h () in
  (* Three z-bands & rank order *)
  Alcotest.(check string) "3 z-bands" "(base float scrim)" (eval_pp h "pads/z-bands");
  Alcotest.(check bool) "base < float < scrim" true
    (eval_bool h
       {|(and (< (pads/z-band-rank (quote base)) (pads/z-band-rank (quote float)))
              (< (pads/z-band-rank (quote float)) (pads/z-band-rank (quote scrim))))|});
  (* Anchor validation & server-placeable rule *)
  Alcotest.(check bool) "event-point valid + server-placeable" true
    (eval_bool h
       {|(let ((a (list (quote event-point) 120 240)))
           (and (pads/anchor-valid? a) (pads/anchor-server-placeable? a)))|});
  Alcotest.(check bool) "element-id valid + NOT server-placeable (web CSS anchor)" true
    (eval_bool h
       {|(let ((a (list (quote element-id) "btn-1" (quote bottom-start))))
           (and (pads/anchor-valid? a) (not (pads/anchor-server-placeable? a))))|});
  Alcotest.(check bool) "viewport valid + server-placeable" true
    (eval_bool h
       {|(let ((a (list (quote viewport) (quote center))))
           (and (pads/anchor-valid? a) (pads/anchor-server-placeable? a)))|});
  Alcotest.(check bool) "bogus anchor rejected" false
    (eval_bool h {|(pads/anchor-valid? (list (quote bogus) 1))|});
  (* Modal is an EVENT-ROUTER SCOPE: dispatch inside, swallow outside, dismiss on eat-or-dismiss *)
  let routing_ok =
    eval_bool h
      {|(let ((tree-no-modal
                (pad (quote column) (list (cons (quote id) "root"))
                  (pad (quote para) (list (cons (quote id) "bg-btn")) "bg")))
              (tree-modal
                (pad (quote column) (list (cons (quote id) "root"))
                  (pad (quote para) (list (cons (quote id) "bg-btn")) "bg")
                  (pads/modal "dlg-1" (list (cons (quote anchor) (list (quote viewport) (quote center))))
                    (pad (quote para) (list (cons (quote id) "dlg-ok")) "OK"))))
              (tree-dismiss-modal
                (pad (quote column) (list (cons (quote id) "root"))
                  (pad (quote para) (list (cons (quote id) "bg-btn")) "bg")
                  (pads/modal "dlg-2" (list (cons (quote dismiss-on-outside) #t))
                    (pad (quote para) (list (cons (quote id) "dlg-ok2")) "OK")))))
          (let ((r-free (pads/route-event tree-no-modal (list (cons (quote target) "bg-btn"))))
                (r-in   (pads/route-event tree-modal (list (cons (quote target) "dlg-ok"))))
                (r-out  (pads/route-event tree-modal (list (cons (quote target) "bg-btn"))))
                (r-dis  (pads/route-event tree-dismiss-modal (list (cons (quote target) "bg-btn")))))
            (and (equal? (car r-free) (quote dispatch))
                 (string-eq (pads/active-modal-id tree-modal) "dlg-1")
                 (equal? (car r-in) (quote dispatch))
                 (equal? (car r-out) (quote swallowed))
                 (string-eq (nth r-out 1) "dlg-1")
                 (equal? (car r-dis) (quote dismiss))
                 (string-eq (nth r-dis 1) "dlg-2"))))|}
  in
  Alcotest.(check bool) "modal event router: dispatch / swallow / rio eat-or-dismiss"
    true routing_ok;
  (* Z-band partitioning *)
  Alcotest.(check string) "layers partition counts (base=2, float=1, scrim=1)"
    "(2 1 1)"
    (eval_pp h
       {|(let ((t (pad (quote column) (list (cons (quote id) "root"))
                    (pad (quote para) (list (cons (quote id) "p")) "content")
                    (pads/float (list (cons (quote id) "tip") (cons (quote anchor) (list (quote event-point) 10 20))) "hint")
                    (pads/modal "m1" (list) "dialog"))))
           (let ((parts (pads/layers-partition t)))
             (list (length (pads/attr (quote base) parts))
                   (length (pads/attr (quote float) parts))
                   (length (pads/attr (quote scrim) parts)))))|});
  (* Plan 9 shaped menus: (label . event) alists -> plumbing event *)
  let menu_ok =
    eval_bool h
      {|(let ((entries (list (cons "Cut" "/edit/cut") (cons "Paste" "/edit/paste"))))
          (let ((m (pads/menu "ctx-menu" (list (quote event-point) 40 80) entries)))
            (and (equal? (pads/node-tag m) (quote float))
                 (string-eq (pads/menu-choose entries "Cut") "/edit/cut")
                 (not (pads/menu-choose entries "Missing"))
                 (string-contains? (pads/render-html m) "left:40px;top:80px"))))|}
  in
  Alcotest.(check bool) "Plan 9 menu construction + event plumbing + cursor placement"
    true menu_ok;
  (* Ephemeral state rule: lives outside pad tree, survives replacement, prunes removed ids *)
  let eph_ok =
    eval_bool h
      {|(let ((t0 (pad (quote column) (list (cons (quote id) "root"))
                    (pad (quote para) (list (cons (quote id) "n1")) "keep")
                    (pad (quote para) (list (cons (quote id) "n2")) "gone"))))
          (let ((s1 (pads/ephemeral-set (pads/ephemeral-empty) "n1" (quote scroll) 140)))
            (let ((s2 (pads/ephemeral-set s1 "n2" (quote focus) #t)))
              ;; Replace n1 (id survives!) and remove n2
              (let ((t1 (pads/apply-ops t0
                          (list (pads/op-replace "n1" (pad (quote para) (list) "updated"))
                                (pads/op-remove "n2")))))
                (let ((s3 (pads/ephemeral-prune s2 t1)))
                  (and (= (pads/ephemeral-get s3 "n1" (quote scroll)) 140)
                       (not (pads/ephemeral-get s3 "n2" (quote focus)))
                       (pads/tree-clean-of-ephemeral? t1)
                       ;; Leaking focus into tree is caught
                       (not (pads/tree-clean-of-ephemeral?
                              (pad (quote para) (list (cons (quote focus) #t)) "bad")))))))))|}
  in
  Alcotest.(check bool) "ephemeral state outside tree + prune + leak detection"
    true eph_ok

(* ====================================================================
   6. renderer-dialects (HTML, ANSI, Scene)
   ==================================================================== *)

let test_renderer_dialects () =
  let h = h () in
  (* 6a. HTML byte-identity: hello/view vs hello/page (V1 oracle) *)
  Alcotest.(check bool) "hello/view byte-identical to hello/page" true
    (eval_bool h
       {|(string-eq
           (pads/render-html (hello/view))
           (pads/strip-html-sentinel (hello/page)))|});
  (* 6a. HTML byte-identity: exact smoke_pads_hello.py fixture duel *)
  let duel_ok =
    eval_bool h
      {|(let ((fixture (lambda ()
                (pad (quote column) (list (cons (quote gap) "8"))
                  (pad (quote heading) (list (cons (quote level) "2")) "Head & <b>gone</b>")
                  (pad (quote text) (list (cons (quote class) "c") (cons (quote size) (list (quote grow) 1))) "body \"q\" <i>")
                  (pad (quote link) (list (cons (quote href) "/x")) "go")
                  (pad (quote raw) (list (cons (quote tag) "details") (cons (quote open) "open")) "raw body")
                  (pad "span" (list (cons (quote class) "x")) "span kid")
                  (pad (quote row) (list)
                    (list (pad (quote text) (list) "spliced-a")
                          (pad (quote text) (list (cons (quote size) (list (quote fixed) 120))) "spliced-b"))
                    (quote ())
                    "tail"))))
              (legacy (lambda ()
                (html/tag "div" (html/attr "style" "display:flex;flex-direction:column;gap:8px")
                  (html/join (list
                    (html/tag "h2" "" (html/text "Head & <b>gone</b>"))
                    (html/tag "div" (html/attrs (list (html/attr "class" "c") (html/attr "style" "flex:1"))) (html/text "body \"q\" <i>"))
                    (html/tag "a" (html/attr "href" "/x") (html/text "go"))
                    (html/tag "details" (html/attr "open" "open") (html/text "raw body"))
                    (html/tag "span" (html/attr "class" "x") (html/text "span kid"))
                    (html/tag "div" (html/attr "style" "display:flex;flex-direction:row")
                      (html/join (list
                        (html/text "spliced-a")
                        (html/tag "div" (html/attr "style" "flex:0 0 120px") (html/text "spliced-b"))
                        (html/text "tail"))))))))))
          (string-eq (pads/render-html (fixture)) (legacy)))|}
  in
  Alcotest.(check bool) "smoke_pads_hello fixture duel byte-identical" true duel_ok;
  (* 6a. HTML byte-identity: layout/card port (pads.borg adoption step 1 + hyper/expect check) *)
  let card_legacy = eval_str h {|(layout/card "Welcome & <Hi>" (html/p "Intro"))|} in
  let card_pads = eval_str h {|(pads/render-html (pads/layout-card-pad "Welcome & <Hi>" (html/p "Intro")))|} in
  Alcotest.(check string) "layout/card byte-identical to pads/layout-card-pad"
    card_legacy card_pads;
  (* Verify via soup/select + soup/text (hyper/expect shape) *)
  Alcotest.(check string) "soup/select h3.layout-card-title text"
    "Welcome & <Hi>"
    (eval_str h
       {|(let ((p (soup/parse (pads/render-html (pads/layout-card-pad "Welcome & <Hi>" (html/p "Intro"))))))
           (soup/text (car (soup/select p "h3.layout-card-title"))))|});
  (* Fragment-level interop: legacy HTML strings + pad trees side-by-side *)
  let joined =
    eval_str h
      {|(pads/join-fragments
          (list (html/h1 (html/text "Legacy"))
                (pad (quote para) (list) "Pads")))|}
  in
  Alcotest.(check bool) "fragment interop combines legacy + pads" true
    (contains_sub joined "<h1>Legacy</h1>" && contains_sub joined "<p>Pads</p>");
  (* 6b. ANSI terminal dialect: rows become character columns + sel/dim hints *)
  let ansi_row =
    eval_str h
      {|(pads/render-ansi
          (pad (quote column) (list)
            (pad (quote heading) (list (cons (quote level) 1)) "Dashboard")
            (pad (quote row) (list (cons (quote gap) "4"))
              (pad (quote text) (list (cons (quote size) (list (quote fixed) 12)) (cons (quote sel) "1")) "Left")
              (pad (quote text) (list (cons (quote size) (list (quote grow) 1)) (cons (quote dim) "1")) "Right")))
          40)|}
  in
  let lines = String.split_on_char '\n' ansi_row in
  Alcotest.(check int) "heading + 1 horizontal row line" 2 (List.length lines);
  Alcotest.(check bool) "heading bold ANSI" true (contains_sub (List.nth lines 0) "# Dashboard");
  Alcotest.(check bool) "row puts Left and Right on same terminal line" true
    (contains_sub (List.nth lines 1) "Left" && contains_sub (List.nth lines 1) "Right");
  Alcotest.(check bool) "sel accent + dim muted ANSI codes emitted" true
    (contains_sub (List.nth lines 1) "\027[1;36m" && contains_sub (List.nth lines 1) "\027[2m");
  (* 6c. Scene dialect v0: hello/scene JSON shape + determinism + sel/dim pass-through *)
  let scene1 = eval_str h "(hello/scene)" in
  let scene2 = eval_str h "(hello/scene)" in
  Alcotest.(check string) "hello/scene deterministic" scene1 scene2;
  let j = Yojson.Safe.from_string scene1 in
  let open Yojson.Safe.Util in
  Alcotest.(check int) "scene version 0" 0 (j |> member "version" |> to_int);
  let root = j |> member "root" in
  Alcotest.(check string) "root kind column" "column" (root |> member "kind" |> to_string);
  Alcotest.(check string) "root id 0" "0" (root |> member "id" |> to_string);
  let kids = root |> member "kids" |> to_list in
  Alcotest.(check int) "3 root kids" 3 (List.length kids);
  let row_kids = List.nth kids 2 |> member "kids" |> to_list in
  Alcotest.(check string) "fixed:240 size grammar" "fixed:240"
    (List.nth row_kids 0 |> member "attrs" |> member "size" |> to_string);
  Alcotest.(check string) "grow:1 size grammar" "grow:1"
    (List.nth row_kids 1 |> member "attrs" |> member "size" |> to_string);
  (* sel/dim pass-through hints in scene JSON *)
  let hint_scene =
    eval_str h
      {|(pads/render-scene (pad (quote text) (list (cons (quote sel) "1") (cons (quote dim) "1")) "hi"))|}
    |> Yojson.Safe.from_string
  in
  Alcotest.(check string) "scene sel pass-through" "1"
    (hint_scene |> member "root" |> member "attrs" |> member "sel" |> to_string);
  Alcotest.(check string) "scene dim pass-through" "1"
    (hint_scene |> member "root" |> member "attrs" |> member "dim" |> to_string)

(* ====================================================================
   7. drift-proofing
   ==================================================================== *)

let test_drift_proofing () =
  let h = h () in
  (* Single route green on byte-identical hello/view + layout/card *)
  Alcotest.(check bool) "hello route green & passes port gate" true
    (eval_bool h
       {|(let ((r (pads/verify "/hello" (hello/page) (hello/view))))
           (and (string-eq (pads/attr (quote status) r) "green")
                (pads/attr (quote byte-identical) r)
                (string-eq (pads/attr (quote diff) r) "no changes")
                (pads/port-gate? r)))|});
  Alcotest.(check bool) "welcome layout/card green & passes port gate" true
    (eval_bool h
       {|(let ((r (pads/verify "/welcome"
                    (layout/card "Notes" (html/p "Body"))
                    (pads/layout-card-pad "Notes" (html/p "Body")))))
           (and (string-eq (pads/attr (quote status) r) "green")
                (pads/port-gate? r)))|});
  (* Single route red when outputs drift — port gate refuses! *)
  let red_report_ok =
    eval_bool h
      {|(let ((r (pads/verify "/drifted"
                   (html/tag "div" (html/attr "id" "x") "legacy")
                   (pad (quote column) (list (cons (quote id) "x")) "changed"))))
          (and (string-eq (pads/attr (quote status) r) "red")
               (not (pads/attr (quote byte-identical) r))
               (not (pads/port-gate? r))
               (not (string-eq (pads/attr (quote diff) r) "no changes"))))|}
  in
  Alcotest.(check bool) "drifted route is red, carries soup/diff, fails port gate"
    true red_report_ok;
  (* pads/verify-all over multiple view_bindings: all-green vs mixed red/green *)
  let all_green =
    eval_bool h
      {|(let ((rep (pads/verify-all
                     (list (list "/hello" hello/page hello/view)
                           (list "/welcome"
                                 (lambda () (layout/card "Hello" (html/p "World")))
                                 (lambda () (pads/layout-card-pad "Hello" (html/p "World"))))))))
          (and (pads/attr (quote ok) rep)
               (= (pads/attr (quote green) rep) 2)
               (= (pads/attr (quote red) rep) 0)
               (= (pads/attr (quote total) rep) 2)
               (pads/port-gate? rep)))|}
  in
  Alcotest.(check bool) "pads/verify-all all-green summary" true all_green;
  let mixed =
    eval_bool h
      {|(let ((rep (pads/verify-all
                     (list (list "/hello" hello/page hello/view)
                           (list "/bad" "<p>old</p>" (pad (quote para) (list) "new"))))))
          (and (not (pads/attr (quote ok) rep))
               (= (pads/attr (quote green) rep) 1)
               (= (pads/attr (quote red) rep) 1)
               (not (pads/port-gate? rep))))|}
  in
  Alcotest.(check bool) "pads/verify-all fails port gate when any route is red"
    true mixed;
  (* Twin-pane drift-as-rendering renders both sides + diff badge *)
  let twin_html =
    eval_str h
      {|(pads/render-html
          (pads/render-twin-pane "/hello" (hello/page) (hello/view)))|}
  in
  Alcotest.(check bool) "twin-pane contains badge + legacy + pads panes" true
    (contains_sub twin_html "pads-twin-pane"
     && contains_sub twin_html "badge-green"
     && contains_sub twin_html "pads-twin-legacy"
     && contains_sub twin_html "pads-twin-pads"
     && contains_sub twin_html "no changes")

(* ====================================================================
   8. Seed-source hygiene (S1/S4/S5/S7/S8) on libs/pads/lib.pp
   ==================================================================== *)

let test_seed_source_hygiene () =
  let libs_dir = find_libs_dir () in
  let src = read_file (Filename.concat libs_dir "pads/lib.pp") in
  let forms =
    Pricklypear_lisp.Reader.read_all
      (Pricklypear_image_lib.Loader.strip_line_comments src)
  in
  let allowed =
    [ "define"; "defmacro"; "route"; "deftype"; "package"; "export"; "public-route" ]
  in
  let kernel = Pricklypear_lisp.Eval.kernel_special_names in
  let binds =
    List.filter_map
      (function
        | App (Var ("define" | "defmacro"), Var n :: _) -> Some n
        | App (Var ("define" | "defmacro"), App (Var n, _) :: _) -> Some n
        | _ -> None)
      forms
  in
  (* S1: no kernel special form defined *)
  List.iter
    (fun n ->
      Alcotest.(check bool) ("S1 not kernel special: " ^ n) false
        (List.mem n kernel))
    binds;
  (* S4/S5: no duplicate json/xml escaper *)
  List.iter
    (fun n ->
      let lo = String.lowercase_ascii n in
      Alcotest.(check bool) ("S4 no json escaper copy: " ^ n) false
        (contains_sub lo "json-esc");
      Alcotest.(check bool) ("S5 no escape-xml copy: " ^ n) false
        (contains_sub lo "escape-xml"))
    binds;
  (* S7: no bare top-level forms *)
  List.iter
    (fun form ->
      let ok =
        match form with
        | App (Var head, _) -> List.mem head allowed
        | Lit (VStr _) -> true
        | _ -> false
      in
      Alcotest.(check bool)
        ("S7 valid top-level form: " ^ Pricklypear_lisp.Reader.pp_expr form)
        true ok)
    forms;
  (* S8: no define-time calls to file-local siblings *)
  let rec refs ~owner acc = function
    | Var v when v <> owner && List.mem v binds -> v :: acc
    | App (Var ("lambda" | "quote" | "delay" | "define" | "defmacro"), _) -> acc
    | App (Var v, args) when v <> owner && List.mem v binds ->
        List.fold_left (refs ~owner) (v :: acc) args
    | App (f, args) -> List.fold_left (refs ~owner) acc (f :: args)
    | Let (_, e, b) -> refs ~owner (refs ~owner acc e) b
    | Letrec (bs, b) ->
        List.fold_left (refs ~owner) (refs ~owner acc b) (List.map snd bs)
    | If (c, t, e) -> refs ~owner (refs ~owner (refs ~owner acc c) t) e
    | Seq (a, b) -> refs ~owner (refs ~owner acc a) b
    | Prim (_, args) -> List.fold_left (refs ~owner) acc args
    | Lambda _ | Quote _ | Lit _ | Define _ | Var _ -> acc
  in
  List.iter
    (function
      | App (Var "define", Var owner :: body) ->
          let rs = List.fold_left (refs ~owner) [] body in
          Alcotest.(check (list string))
            ("S8 no define-time sibling refs in " ^ owner) [] rs
      | _ -> ())
    forms

let () =
  Alcotest.run "pads_contract"
    [ ( "pads-contract"
      , [ Alcotest.test_case "vocabulary-tiers" `Quick test_vocabulary_tiers
        ; Alcotest.test_case "text-runs" `Quick test_text_runs
        ; Alcotest.test_case "value-and-constructors" `Quick test_value_and_constructors
        ; Alcotest.test_case "ops-contract" `Quick test_ops_contract
        ; Alcotest.test_case "layers-modality" `Quick test_layers_modality
        ; Alcotest.test_case "renderer-dialects" `Quick test_renderer_dialects
        ; Alcotest.test_case "drift-proofing" `Quick test_drift_proofing
        ; Alcotest.test_case "seed-source-hygiene" `Quick test_seed_source_hygiene
        ] )
    ]
