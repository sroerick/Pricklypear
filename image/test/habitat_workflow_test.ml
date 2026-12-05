(** Offline no-DB Alcotest suite for borge/habitat-workflow.borg:
    - habitat-workflow/gen-drift:
        1. Direction A (unreviewed-code): binding gen > section gen;
        2. Direction B (unimplemented-intent): section gen > every owned
           binding gen (or unbuilt binding);
        3. Synced & mixed binding edge cases;
        4. Bumpers staleness notice on define (prioritized within notice_budget,
           suppressed by quiet-mode / suppress_refresh_on_define, never changes
           define's return value);
        5. (spec/drift pkg) prim classification (ReadDb) and anonymous gate;
    - habitat-workflow/temporal-log + live Nopales libs/spec/lib.pp evaluation:
        6. /book/<pkg> declarative chapter rendering omits log/ children;
        7. Temporal log rendering lists log/ children in ascending gen order;
        8. A section with NO log children renders cleanly and keeps the
           tree-time as-of read substrate (tree/get :gen / gen-read) wired;
        9. /spec health rows exclude log/ child text from binding counts and
           coverage, and display unreviewed-code / unimplemented-intent badges. *)

module D = Pricklypear_image_lib.Habitat_drift
module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module E = Pricklypear_lisp.Effect
module Ast = Pricklypear_lisp.Ast

let main_id = "00000000-0000-0000-0000-000000000001"

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let contains ~needle hay =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let index_of ~needle hay =
  let nh = String.length hay and nn = String.length needle in
  let rec go i =
    if i + nn > nh then None
    else if String.sub hay i nn = needle then Some i
    else go (i + 1)
  in
  go 0

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let make_session ~username =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name:(username ^ "/personal")
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

let call_prim t name args =
  let prims = t.S.eval_state.prims in
  let env = t.S.eval_state.env in
  Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
      Pricklypear_lisp.Eval.eval
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        ~prims:Pricklypear_lisp.Eval.empty_prims env
        (Ast.App (Ast.Var name, List.map (fun v -> Ast.Lit v) args)))

(* ---- 1. Gen-drift pure algebra ----------------------------------------- *)

let test_gen_drift_classification () =
  (* Direction A (cross-clock!): binding has SMALL branch gen=3 but was written
     AFTER the spec section (tree gen=50000, s_at=1000.0 vs b_at=2000.0).
     Must classify as Unreviewed_code, NOT Unimplemented_intent! *)
  let sec_a : D.section_ref =
    {
      s_id = "f1";
      s_title = "Add flow";
      s_gen = 50000L;
      s_at = 1000.0;
      s_bindings =
        [
          { b_name = "todo/add"; b_gen = Some 3L; b_at = Some 2000.0 };
          { b_name = "todo/render"; b_gen = Some 2L; b_at = Some 1000.0 };
        ];
    }
  in
  let res_a = D.classify_section sec_a in
  (match res_a.sd_direction with
   | D.Unreviewed_code [ ("todo/add", 3L) ] -> ()
   | _ -> Alcotest.fail "expected Unreviewed_code [(todo/add, 3)] across clocks");

  (* Direction B (cross-clock!): spec section edited AFTER every owned binding
     even though binding branch gen=999 > section tree gen=35. *)
  let sec_b : D.section_ref =
    {
      s_id = "f2";
      s_title = "Archive flow";
      s_gen = 35L;
      s_at = 3000.0;
      s_bindings =
        [
          { b_name = "todo/archive"; b_gen = Some 999L; b_at = Some 1200.0 };
          { b_name = "todo/list"; b_gen = Some 500L; b_at = Some 2000.0 };
        ];
    }
  in
  let res_b = D.classify_section sec_b in
  (match res_b.sd_direction with
   | D.Unimplemented_intent 35L -> ()
   | _ -> Alcotest.fail "expected Unimplemented_intent 35");

  (* Direction B also covers unbuilt (missing) owned bindings *)
  let sec_unbuilt : D.section_ref =
    {
      s_id = "f3";
      s_title = "Planned export";
      s_gen = 18L;
      s_at = 1500.0;
      s_bindings = [ { b_name = "todo/export-csv"; b_gen = None; b_at = None } ];
    }
  in
  (match (D.classify_section sec_unbuilt).sd_direction with
   | D.Unimplemented_intent 18L -> ()
   | _ -> Alcotest.fail "expected Unimplemented_intent 18 for unbuilt binding");

  (* Synced: binding timestamp equals section timestamp, none newer *)
  let sec_sync : D.section_ref =
    {
      s_id = "f4";
      s_title = "Synced flow";
      s_gen = 25L;
      s_at = 2500.0;
      s_bindings =
        [
          { b_name = "todo/get"; b_gen = Some 4L; b_at = Some 2500.0 };
          { b_name = "todo/fmt"; b_gen = Some 2L; b_at = Some 1000.0 };
        ];
    }
  in
  (match (D.classify_section sec_sync).sd_direction with
   | D.Synced -> ()
   | _ -> Alcotest.fail "expected Synced");

  (* Package rollup counts *)
  let pkg = D.classify_package ~pkg:"todo" [ sec_a; sec_b; sec_sync ] in
  Alcotest.(check int) "unreviewed_count" 1 pkg.unreviewed_count;
  Alcotest.(check int) "unimplemented_count" 1 pkg.unimplemented_count;

  (* Lisp alist round-trip *)
  let v = D.drift_to_lisp_value pkg in
  let s = Pricklypear_lisp.Reader.pp_value v in
  Alcotest.(check bool) "alist has unreviewed-code" true
    (contains ~needle:"unreviewed-code" s);
  Alcotest.(check bool) "alist has unimplemented-intent" true
    (contains ~needle:"unimplemented-intent" s)

(* ---- 2. Bumpers staleness notice on define ----------------------------- *)

let test_bumpers_staleness_notice () =
  with_eio (fun () ->
      (* Pure staleness_notice check across disjoint clocks *)
      Alcotest.(check bool) "no notice when binding_at <= section_at" true
        (D.staleness_notice ~binding:"todo/add" ~binding_gen:50L
           ~binding_at:1000.0 ~section_title:"FLOWS" ~section_gen:10L
           ~section_at:1000.0
         = None);
      let warn =
        match
          D.staleness_notice ~binding:"todo/add" ~binding_gen:3L
            ~binding_at:2000.0 ~section_title:"Add flow" ~section_gen:50000L
            ~section_at:1000.0
        with
        | Some w -> w
        | None -> Alcotest.fail "expected staleness notice across clocks"
      in
      Alcotest.(check string) "notice kind is warn" "warn" warn.E.kind;
      Alcotest.(check bool) "notice cites branch gen 3 and tree gen 50000" true
        (contains ~needle:"branch gen 3" warn.E.text
         && contains ~needle:"tree gen 50000" warn.E.text);

      (* Session notice buffer: warn prioritized ahead of tip inside budget=2 *)
      let t = make_session ~username:"alice" in
      let body = Pricklypear_lisp.Reader.read_one "(lambda (x) x)" in
      S.notice_define_with_staleness t ~name:"todo/add" ~body ~doc:None
        ~staleness:(Some warn);
      let drained = S.take_notices t in
      Alcotest.(check int) "respects notice_budget=2" 2 (List.length drained);
      Alcotest.(check bool) "staleness warn surfaced on eval envelope" true
        (List.exists
           (fun (n : Wire_codec.notice) ->
             n.kind = "warn" && contains ~needle:"branch gen 3" n.text)
           drained);

      (* Suppressed during bulk load / seed window *)
      t.S.ui_shell.suppress_refresh_on_define <- true;
      S.notice_define_with_staleness t ~name:"todo/add" ~body ~doc:None
        ~staleness:(Some warn);
      Alcotest.(check int) "suppressed during bulk load" 0
        (List.length (S.take_notices t));
      t.S.ui_shell.suppress_refresh_on_define <- false;

      (* Quiet mode: durable_quiet suppresses notice_define staleness lookup &
         eval_one still returns the exact same define return value (VNil). *)
      t.S.durable_quiet <- true;
      Alcotest.(check bool) "durable_quiet active" true (S.durable_quiet t);
      let ret = S.eval_one t "(define todo/quiet-fn (lambda (x) (+ x 1)))" in
      Alcotest.(check string) "define return value unchanged" "#<lambda>"
        (Pricklypear_lisp.Reader.pp_value ret))

(* ---- 3. (spec/drift pkg) prim classification & anonymous gate ---------- *)

let test_spec_drift_prim () =
  let fx = E.strict_prim_effects "spec/drift" in
  Alcotest.(check bool) "spec/drift is ReadDb" true (E.EffSet.mem E.ReadDb fx);
  Alcotest.(check bool) "spec/drift is NOT WriteDb" false
    (E.EffSet.mem E.WriteDb fx);
  let fx_lg = E.strict_prim_effects "spec/log-gens" in
  Alcotest.(check bool) "spec/log-gens is ReadDb" true
    (E.EffSet.mem E.ReadDb fx_lg);
  Alcotest.(check bool) "spec/log-gens is NOT WriteDb" false
    (E.EffSet.mem E.WriteDb fx_lg);
  with_eio (fun () ->
      let anon = make_session ~username:"anonymous" in
      (match call_prim anon "spec/drift" [ Ast.VStr "todo" ] with
       | v ->
           Alcotest.fail
             ("expected anon denial, got " ^ Pricklypear_lisp.Reader.pp_value v)
       | exception Ast.Interp_error (Ast.User_error (m, _)) ->
           Alcotest.(check string) "anon denied"
             "spec/drift: denied for anonymous" m
       | exception e ->
           Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e));
      (match call_prim anon "spec/log-gens" [ Ast.VStr "todo" ] with
       | v ->
           Alcotest.fail
             ("expected anon denial for spec/log-gens, got "
              ^ Pricklypear_lisp.Reader.pp_value v)
       | exception Ast.Interp_error (Ast.User_error (m, _)) ->
           Alcotest.(check string) "spec/log-gens anon denied"
             "spec/log-gens: denied for anonymous" m
       | exception e ->
           Alcotest.fail ("unexpected exn: " ^ Printexc.to_string e));
      let alice = make_session ~username:"alice" in
      let res = call_prim alice "spec/drift" [ Ast.VStr "todo" ] in
      let pp = Pricklypear_lisp.Reader.pp_value res in
      Alcotest.(check bool) "authed no-DB returns drift alist" true
        (contains ~needle:"unreviewed-count" pp
         && contains ~needle:"unimplemented-count" pp);
      let lg = call_prim alice "spec/log-gens" [ Ast.VStr "todo" ] in
      Alcotest.(check string) "authed no-DB spec/log-gens returns empty list"
        "()" (Pricklypear_lisp.Reader.pp_value lg))

(* ---- 4. Temporal-log pure OCaml algebra -------------------------------- *)

let test_temporal_log_pure () =
  Alcotest.(check bool) "log-* id recognized" true
    (D.is_log_node ~id:"log-10" ~title:"note" ~kind:"");
  Alcotest.(check bool) "log/ title recognized" true
    (D.is_log_node ~id:"n1" ~title:"log/2026-10" ~kind:"");
  Alcotest.(check bool) "kind=log recognized" true
    (D.is_log_node ~id:"n2" ~title:"session note" ~kind:"log");
  Alcotest.(check bool) "normal section NOT log" false
    (D.is_log_node ~id:"s1" ~title:"FLOWS" ~kind:"");

  let outline : D.outline_node =
    {
      id = "root";
      title = "spec/todo";
      body = "Todo package intent.";
      todo = "";
      gen = 1L;
      kids =
        [
          {
            id = "flows";
            title = "FLOWS";
            body = "";
            todo = "";
            gen = 2L;
            kids =
              [
                {
                  id = "f1";
                  title = "1. Add";
                  body = "todo/add -> todo/render";
                  todo = "";
                  gen = 5L;
                  kids =
                    [
                      {
                        id = "log-30";
                        title = "log-later";
                        body = "Refactored todo/phantom-log-only";
                        todo = "log";
                        gen = 30L;
                        kids = [];
                      };
                      {
                        id = "log-10";
                        title = "log-earlier";
                        body = "First attempt at todo/add";
                        todo = "log";
                        gen = 10L;
                        kids = [];
                      };
                    ];
                };
                {
                  id = "log-20";
                  title = "log/middle";
                  body = "Middle timeline note";
                  todo = "";
                  gen = 20L;
                  kids = [];
                };
              ];
          };
        ];
    }
  in
  let decl = D.filter_declarative_outline outline in
  let decl_text = D.outline_text_excluding_logs outline in
  Alcotest.(check bool) "declarative text keeps todo/add" true
    (contains ~needle:"todo/add" decl_text);
  Alcotest.(check bool) "declarative text excludes log/ child text" false
    (contains ~needle:"todo/phantom-log-only" decl_text);
  Alcotest.(check bool) "declarative text excludes log-earlier" false
    (contains ~needle:"First attempt" decl_text);
  let flows_decl = List.hd decl.kids in
  Alcotest.(check int) "FLOWS declarative kids omits log-20" 1
    (List.length flows_decl.kids);
  let f1_decl = List.hd flows_decl.kids in
  Alcotest.(check int) "f1 declarative kids omits log-30 and log-10" 0
    (List.length f1_decl.kids);

  let logs = D.collect_log_entries_ascending outline in
  Alcotest.(check (list int64)) "temporal log sorted ascending by gen"
    [ 10L; 20L; 30L ]
    (List.map (fun (e : D.log_entry) -> e.le_gen) logs);

  (* Finding 5 regression: partition_heading_rows MUST exclude nested
     descendants under a log/ heading (even if the descendant's own title/id
     does not start with log-). *)
  let flat_rows : D.heading_row list =
    [
      {
        h_path = "data.note.u.alice.n1.flows";
        h_id = "flows";
        h_title = "FLOWS";
        h_body = "todo/add";
        h_todo = "";
        h_gen = 5L;
        h_at = 100.0;
      };
      {
        h_path = "data.note.u.alice.n1.flows.log_1";
        h_id = "log-entry";
        h_title = "log/session-1";
        h_body = "Note body";
        h_todo = "log";
        h_gen = 10L;
        h_at = 200.0;
      };
      {
        h_path = "data.note.u.alice.n1.flows.log_1.sub_detail";
        h_id = "detail-1";
        h_title = "Nested detail under log";
        h_body = "Mentions todo/phantom-nested";
        h_todo = "";
        h_gen = 11L;
        h_at = 210.0;
      };
      {
        h_path = "data.note.u.alice.n1.flows.log_1.sub_detail.deep";
        h_id = "deep-1";
        h_title = "Deep child";
        h_body = "Mentions todo/deep-phantom";
        h_todo = "";
        h_gen = 12L;
        h_at = 220.0;
      };
    ]
  in
  let decl_rows, log_rows = D.partition_heading_rows flat_rows in
  Alcotest.(check (list string))
    "declarative rows exclude log/ AND all nested descendants"
    [ "flows" ]
    (List.map (fun (r : D.heading_row) -> r.h_id) decl_rows);
  Alcotest.(check (list string))
    "log rows capture top-level log heading only"
    [ "log-entry" ]
    (List.map (fun (r : D.heading_row) -> r.h_id) log_rows)

(* ---- 5. Live Nopales libs/spec/lib.pp evaluation (no DB!) -------------- *)

let find_pp_root () =
  let rec go n dir =
    if n > 10 then failwith "habitat_workflow_test: could not locate libs/spec/lib.pp"
    else if Sys.file_exists (Filename.concat dir "libs/spec/lib.pp") then dir
    else
      let nested = Filename.concat dir "pp" in
      if Sys.file_exists (Filename.concat nested "libs/spec/lib.pp") then nested
      else go (n + 1) (Filename.dirname dir)
  in
  go 0 (Sys.getcwd ())

let load_pp (t : S.t) (rel : string) : unit =
  let path =
    if Sys.file_exists rel then rel
    else if Sys.file_exists ("../../" ^ rel) then "../../" ^ rel
    else Filename.concat (find_pp_root ()) rel
  in
  let src = read_file path in
  match S.load_string t src with
  | Ok _ -> ()
  | Error e -> Alcotest.failf "load %s failed: %s" path e

let eval_str (t : S.t) (src : string) : string =
  match S.eval_one t src with
  | Ast.VStr s -> s
  | v -> Pricklypear_lisp.Reader.pp_value v

let test_libs_spec_book_and_health () =
  with_eio (fun () ->
      let t = make_session ~username:"alice" in
      t.S.ui_shell.suppress_refresh_on_define <- true;
      load_pp t "libs/std/lib.pp";
      load_pp t "libs/html/lib.pp";
      load_pp t "libs/outline/lib.pp";
      load_pp t "libs/spec/lib.pp";

      (* Pin that the tree-time as-of read prims are registered on the session
         so sections WITHOUT log children still answer as-of reads via tree-time. *)
      Alcotest.(check bool) "tree/get prim registered" true
        (Pricklypear_image_lib.Primitives.lookup t.S.eval_state.prims "tree/get"
         <> None);
      Alcotest.(check bool) "gen-read prim registered" true
        (Pricklypear_image_lib.Primitives.lookup t.S.eval_state.prims "gen-read"
         <> None);

      (* Stub DB-backed introspection prims in-memory so libs/spec runs
         end-to-end without Postgres. *)
      let prims = t.S.eval_state.prims in
      let known_fns = [ "todo/add"; "todo/render"; "todo/unmentioned" ] in
      Pricklypear_image_lib.Primitives.register prims "function-source"
        (function
          | [ Ast.VStr n ] when List.mem n known_fns -> Ast.VStr "(lambda (x) x)"
          | _ -> Ast.VNil);
      Pricklypear_image_lib.Primitives.register prims "function-doc"
        (function
          | [ Ast.VStr n ] when List.mem n known_fns -> Ast.VStr "documented"
          | _ -> Ast.VNil);
      Pricklypear_image_lib.Primitives.register prims "package-exports"
        (function
          | [ Ast.VStr "todo" ] -> Ast.VList (List.map (fun s -> Ast.VStr s) known_fns)
          | _ -> Ast.VList []);
      Pricklypear_image_lib.Primitives.register prims "package-bindings"
        (function
          | [ Ast.VStr "todo" ] -> Ast.VList (List.map (fun s -> Ast.VStr s) known_fns)
          | _ -> Ast.VList []);

      (* Build a spec/todo outline WITH out-of-order log/ children whose text
         mentions both a broken phantom binding (todo/log-only-broken) AND
         todo/unmentioned — NEITHER may pollute declarative book view or
         spec-health counts/coverage! *)
      (match
         S.load_string t
           {|
             (define test-outline
               (outline/node* "root" "spec/todo" "Declarative overview." ""
                 (list
                   (outline/node* "flows" "FLOWS" "" ""
                     (list
                       (outline/node* "f1" "1. Add flow" "todo/add -> todo/render" ""
                         (list
                           (list "log-30" "log-second" "Tried todo/log-only-broken and todo/unmentioned" "log" (list) 30)
                           (list "log-5"  "log-first"  "Initial note at gen 5" "log" (list) 5)))
                       (list "log-12" "log/mid" "Middle log mentioning todo/log-only-broken" "" (list) 12)))
                   (outline/node* "dec" "DECISIONS" "Pure render." "" (list)))))
             (define notes/doc/get
               (lambda (slug)
                 (if (string-eq slug "spec/todo")
                     (list "doc-1" "spec/todo" "spec/todo" test-outline)
                     ())))
           |}
       with
       | Ok _ -> ()
       | Error e -> Alcotest.fail ("load test fixture failed: " ^ e));

      (* 1. Declarative /book rendering OMITS log/ children completely! *)
      let chapter_html = eval_str t "(spec/outline-chapter-html test-outline 0)" in
      Alcotest.(check bool) "chapter renders declarative title" true
        (contains ~needle:"1. Add flow" chapter_html);
      Alcotest.(check bool) "chapter inlines todo/add" true
        (contains ~needle:"todo/add" chapter_html);
      Alcotest.(check bool) "chapter omits log-first" false
        (contains ~needle:"log-first" chapter_html);
      Alcotest.(check bool) "chapter omits log-second" false
        (contains ~needle:"log-second" chapter_html);
      Alcotest.(check bool) "chapter omits log/mid" false
        (contains ~needle:"log/mid" chapter_html);
      Alcotest.(check bool) "chapter omits log body text" false
        (contains ~needle:"todo/log-only-broken" chapter_html);

      (* 2. Temporal log rendering lists log/ children in ASCENDING gen order! *)
      let log_html = eval_str t "(spec/book-log-html test-outline)" in
      let i5 = index_of ~needle:"gen 5" log_html in
      let i12 = index_of ~needle:"gen 12" log_html in
      let i30 = index_of ~needle:"gen 30" log_html in
      (match (i5, i12, i30) with
       | Some a, Some b, Some c ->
           Alcotest.(check bool) "gen 5 < gen 12 < gen 30 in temporal log" true
             (a < b && b < c)
       | _ ->
           Alcotest.fail
             ("temporal log missing gen 5/12/30 entries: " ^ log_html));

      (* 2b. Finding 7 regression: 5-slot outline nodes (exact notes/doc/get
         shape with NO 6th slot and non-numeric IDs) resolve real tree_versions
         gens via (spec/log-gens pkg) and sort ascending! *)
      Pricklypear_image_lib.Primitives.register prims "spec/log-gens"
        (function
          | [ Ast.VStr "todo" ] ->
              Ast.VList
                [
                  Ast.VList [ Ast.VStr "log-gamma"; Ast.VInt 99L ];
                  Ast.VList [ Ast.VStr "log-alpha"; Ast.VInt 7L ];
                  Ast.VList [ Ast.VStr "log-beta"; Ast.VInt 42L ];
                ]
          | _ -> Ast.VList []);
      (match
         S.load_string t
           {|
             (define five-slot-outline
               (outline/node* "root" "spec/todo" "Overview" ""
                 (list
                   (outline/node* "flows" "FLOWS" "todo/add" ""
                     (list
                       (outline/node* "log-gamma" "log-third" "At gen 99" "log" (list))
                       (outline/node* "log-alpha" "log-first" "At gen 7" "log" (list))
                       (outline/node* "log-beta"  "log-second" "At gen 42" "log" (list)))))))
           |}
       with
       | Ok _ -> ()
       | Error e -> Alcotest.fail ("load five-slot fixture failed: " ^ e));
      let live_log_html =
        eval_str t "(spec/book-log-html-for \"todo\" five-slot-outline)"
      in
      let g7 = index_of ~needle:"gen 7" live_log_html in
      let g42 = index_of ~needle:"gen 42" live_log_html in
      let g99 = index_of ~needle:"gen 99" live_log_html in
      (match (g7, g42, g99) with
       | Some a, Some b, Some c ->
           Alcotest.(check bool)
             "5-slot notes/doc/get nodes sort by live (spec/log-gens) ascending"
             true (a < b && b < c)
       | _ ->
           Alcotest.fail
             ("live spec/log-gens missing gen 7/42/99: " ^ live_log_html));

      (* 3. Section with NO log children still renders cleanly and points to
         tree-time as-of reads. *)
      let no_log_html =
        eval_str t
          "(spec/book-log-html (outline/node* \"r\" \"spec/clean\" \"Body\" \"\" (list)))"
      in
      Alcotest.(check bool) "no-log doc mentions tree-time tree/get :gen" true
        (contains ~needle:"(tree/get path :gen N)" no_log_html);

      (* 4. Spec-health EXCLUDES log/ child text from binding counts & coverage! *)
      let doc_text = eval_str t "(spec/doc-text \"todo\")" in
      Alcotest.(check bool) "doc-text excludes log-only binding" false
        (contains ~needle:"todo/log-only-broken" doc_text);
      Alcotest.(check bool) "doc-text excludes todo/unmentioned from log child"
        false
        (contains ~needle:"todo/unmentioned" doc_text);
      let flow_holes =
        eval_str t "(spec/flows-missing-count (spec/flows-resolve \"todo\"))"
      in
      Alcotest.(check string) "log/ broken ref does not create flow hole" "0"
        flow_holes;
      let unack = eval_str t "(count (spec/unacknowledged \"todo\" \"\"))" in
      Alcotest.(check string)
        "todo/unmentioned stays unacknowledged despite mention inside log child"
        "1" unack;

      (* 5. /spec health row renders unreviewed-code and unimplemented-intent! *)
      let row_unrev =
        eval_str t "(spec/health-row-html (list \"todo\" 0 0 0 2 0))"
      in
      Alcotest.(check bool) "/spec row shows unreviewed-code" true
        (contains ~needle:"unreviewed-code (2)" row_unrev);
      Alcotest.(check bool) "/spec row marks drift status" true
        (contains ~needle:"<td>drift</td>" row_unrev);
      let row_unimp =
        eval_str t "(spec/health-row-html (list \"todo\" 0 0 0 0 3))"
      in
      Alcotest.(check bool) "/spec row shows unimplemented-intent" true
        (contains ~needle:"unimplemented-intent (3)" row_unimp))

let () =
  Alcotest.run "habitat-workflow"
    [
      ( "gen-drift",
        [
          Alcotest.test_case "Direction A, Direction B, Synced & alist" `Quick
            test_gen_drift_classification;
          Alcotest.test_case "bumpers staleness notice on define & quiet-mode"
            `Quick test_bumpers_staleness_notice;
          Alcotest.test_case "(spec/drift pkg) prim classification & anon gate"
            `Quick test_spec_drift_prim;
        ] );
      ( "temporal-log",
        [
          Alcotest.test_case "pure log/ filtering & ascending gen sort" `Quick
            test_temporal_log_pure;
          Alcotest.test_case "libs/spec /book, temporal log & /spec health"
            `Quick test_libs_spec_book_and_health;
        ] );
    ]
