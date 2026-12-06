(** Unit tests for the function editor's Text | Structure toggle and the AST
    structure view (borge/structural-editing.borg#structural-editing/ast-structure-view).

    Covers:
      T1. TOGGLE — the same function_defs row offers Text and Structure; the
          toggle links to ?view=structure, marks the active view, and safely
          encodes special function names (like ? and /).
      T2. ADDRESSING — every node carries data-path in root-to-leaf "0.2.1" wire
          form, quoted literals stay opaque leaves, and paths are layout-
          independent (identical across inline and vertical renders).
      T3. PRETTY-PRINT — atoms and short forms render INLINE on one line
          [(+ 1 2)], [(dict-get u "name")]; define/lambda/let bodies and
          over-budget lists break vertical with derived indentation; atom
          leaves are contenteditable and string leaves keep raw inner text.
      T4. ESCAPING / XSS — HTML metacharacters in string leaves, symbols,
          function names, and selection attributes are escaped cleanly.
      T5. OPS & SELECTION — structed vocabulary over per-constructor accessors
          round-trips (slurp-forward/barf-forward, slurp-backward/barf-backward,
          wrap/splice with and without head), raise/transpose work accurately,
          selection paths track target moves, and all ops are total.
      T6. ATOM EDITS — transactional and type-aware (string accepts raw spaces
          and parens; symbol/int/float/bool/nil reject invalid/retyped text and
          preserve the old AST unchanged).
      T7. WIRE & AUTH/CSRF — op_response_html carries #ast-structure and
          hx-swap-oob #ast-selected-path, /edit/<name> routes GET/POST, and
          /edit/* remains hard-private + same-origin guarded. *)

open Pricklypear_image_lib
module Ast = Pricklypear_lisp.Ast
module Reader = Pricklypear_lisp.Reader

let parse (s : string) : Ast.expr =
  match Reader.read_all s with
  | [ e ] -> e
  | _ -> failwith ("test: not one expr: " ^ s)

let html_of ?(budget = 40) (s : string) : string =
  Ast_structure.structure_html ~budget (parse s)

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let count hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i acc =
    if i + nn > nh then acc
    else if String.sub hay i nn = needle then go (i + 1) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0

(* ---- T1: the toggle over the same row ---- *)

let test_toggle () =
  let t = Pure_html.to_string (Ast_structure.toggle ~name:"inc" ~view:"text") in
  Alcotest.(check bool) "text view links to the row's edit page" true
    (contains t "/edit/inc");
  Alcotest.(check bool) "text view offers ?view=structure" true
    (contains t "/edit/inc?view=structure");
  Alcotest.(check bool) "text view marks text active" true
    (contains t "ast-view-text active");
  let s =
    Pure_html.to_string (Ast_structure.toggle ~name:"inc" ~view:"structure")
  in
  Alcotest.(check bool) "structure view marks structure active" true
    (contains s "ast-view-structure active");
  Alcotest.(check bool) "structure view keeps a way back to text" true
    (contains s "ast-view-text");
  (* Predicate names with ? and / are percent-encoded before ?view=structure *)
  let pred =
    Pure_html.to_string
      (Ast_structure.toggle ~name:"todo/open?" ~view:"structure")
  in
  Alcotest.(check bool) "predicate ? encoded in href" true
    (contains pred "/edit/todo%2Fopen%3F?view=structure")

(* ---- T2: data-path addressing ---- *)

let test_data_path_every_node () =
  let h = html_of "(+ 1 2)" in
  (* root form "" + head "+" ("0") + arg "1" ("1") + arg "2" ("2") *)
  Alcotest.(check int) "one data-path per node (form + head + 2 args)" 4
    (count h "data-path");
  Alcotest.(check bool) "root carries data-path (empty attr)" true
    (contains h "data-path>");
  Alcotest.(check bool) "head is addressed at 0" true
    (contains h "data-path=\"0\"");
  Alcotest.(check bool) "arg 1 is addressed at 1" true
    (contains h "data-path=\"1\"");
  Alcotest.(check bool) "arg 2 is addressed at 2" true
    (contains h "data-path=\"2\"")

let test_path_wire_form () =
  Alcotest.(check (list int)) "empty path" []
    (Option.get (Ast_structure.path_of_string ""));
  Alcotest.(check (list int)) "0.2.1" [ 0; 2; 1 ]
    (Option.get (Ast_structure.path_of_string "0.2.1"));
  Alcotest.(check string) "round-trips" "0.2.1"
    (Ast_structure.path_string [ 0; 2; 1 ]);
  Alcotest.(check bool) "junk is not a path" true
    (Ast_structure.path_of_string "0.x.1" = None);
  Alcotest.(check bool) "negative index is not a path" true
    (Ast_structure.path_of_string "0.-1" = None);
  (* nested addressing in root-to-leaf order: (+ 1 (mul 2 3)) -> inner form is 2,
     its children are 2.0, 2.1, 2.2. *)
  let h = html_of "(+ 1 (* 2 3))" in
  Alcotest.(check bool) "nested head path is 2.0" true
    (contains h "data-path=\"2.0\"");
  Alcotest.(check bool) "nested arg path is 2.1" true
    (contains h "data-path=\"2.1\"");
  Alcotest.(check bool) "nested arg path is 2.2" true
    (contains h "data-path=\"2.2\"");
  Alcotest.(check bool) "path is NOT reversed to 0.2" false
    (contains h "data-path=\"0.2\"")

let test_quote_opaque_leaf () =
  let h_reader = html_of "(list '(1 2))" in
  (* list (0) + '(1 2) opaque leaf (1) + root ("") = 3 nodes *)
  Alcotest.(check int) "quoted reader form is opaque (no child paths)" 3
    (count h_reader "data-path");
  Alcotest.(check bool) "quote leaf tagged ast-quote" true
    (contains h_reader "ast-quote");
  let q_ast =
    Ast.App
      (Ast.Var "list", [ Ast.Quote (Ast.App (Ast.Var "a", [ Ast.Var "b" ])) ])
  in
  let h_ast = Ast_structure.structure_html q_ast in
  Alcotest.(check int) "Ast.Quote is also opaque (3 nodes)" 3
    (count h_ast "data-path");
  Alcotest.(check bool) "quote leaf is not contenteditable" false
    (contains (Ast_structure.structure_html (Ast.Quote (Ast.Var "x")))
       "contenteditable")

let test_paths_layout_independent () =
  let src = "(+ 1 (* 2 3))" in
  let h_inline = Ast_structure.structure_html ~budget:400 (parse src) in
  let h_vert = Ast_structure.structure_html ~budget:0 (parse src) in
  Alcotest.(check int) "same node count inline vs vertical"
    (count h_inline "data-path") (count h_vert "data-path");
  Alcotest.(check bool) "inline has root data-path" true
    (contains h_inline "data-path>");
  Alcotest.(check bool) "vertical has root data-path" true
    (contains h_vert "data-path>");
  List.iter
    (fun p ->
      let attr = Printf.sprintf "data-path=\"%s\"" p in
      Alcotest.(check bool) ("inline has " ^ p) true (contains h_inline attr);
      Alcotest.(check bool) ("vertical has " ^ p) true (contains h_vert attr))
    [ "0"; "1"; "2"; "2.0"; "2.1"; "2.2" ];
  Alcotest.(check bool) "inline render has no newline" false
    (contains h_inline "\n  ");
  Alcotest.(check bool) "vertical render breaks" true
    (contains h_vert "\n  ")

(* ---- T3: pretty-print inline vs vertical ---- *)

let test_short_form_inline () =
  let h = html_of "(+ 1 2)" in
  Alcotest.(check bool) "short form is inline" true
    (contains h "ast-node ast-inline");
  Alcotest.(check bool) "no vertical class on a short form" false
    (contains h "ast-vertical");
  Alcotest.(check bool) "no derived newlines" false (contains h "\n  ");
  let h2 = html_of "(dict-get u \"name\")" in
  Alcotest.(check bool) "short call with string fits inline" true
    (contains h2 "ast-node ast-inline");
  Alcotest.(check bool) "short call does not break vertical" false
    (contains h2 "ast-vertical")

let test_define_body_vertical () =
  (* form-aware convention: define and lambda break vertical, while (+ x 1)
     inside the lambda body stays horizontal inline. *)
  let h = html_of "(define f (lambda (x) (+ x 1)))" in
  Alcotest.(check bool) "define/lambda breaks vertical by convention" true
    (contains h "ast-vertical");
  Alcotest.(check bool) "short operator application inside stays inline" true
    (contains h "ast-inline");
  Alcotest.(check bool) "vertical children are indented" true
    (contains h "\n  ");
  (* Evaluated Ast.Define / Ast.Lambda constructors also break vertical *)
  let ast_fn =
    Ast.Define
      ( "f",
        Ast.Lambda ([ "x" ], Ast.App (Ast.Var "+", [ Ast.Var "x"; Ast.Lit (Ast.VInt 1L) ]))
      )
  in
  let h_ast = Ast_structure.structure_html ast_fn in
  Alcotest.(check bool) "Ast.Define/Lambda breaks vertical" true
    (contains h_ast "ast-vertical");
  Alcotest.(check bool) "Ast.App inside Ast.Lambda stays inline" true
    (contains h_ast "ast-inline")

let test_over_budget_vertical () =
  let src = "(+ 1111111111111111111111 2222222222222222222222 333333333)" in
  Alcotest.(check bool) "over-budget list breaks vertical" true
    (contains (html_of ~budget:20 src) "ast-vertical");
  Alcotest.(check bool) "same list fits inline at a wide budget" true
    (contains (html_of ~budget:400 src) "ast-inline")

let test_atom_leaves_editable () =
  let h = html_of "(lambda (x) x)" in
  Alcotest.(check bool) "atom leaves are contenteditable" true
    (contains h "contenteditable=\"true\"");
  Alcotest.(check bool) "atom leaf class" true (contains h "ast-leaf");
  Alcotest.(check bool) "atom-type attribute" true
    (contains h "data-atom-type=\"symbol\"");
  (* String leaf puts raw text inside editable span, with outer quotes outside *)
  let hs = html_of "(f \"hello world\")" in
  Alcotest.(check bool) "string leaf tagged atom-string" true
    (contains hs "data-atom-type=\"string\"");
  Alcotest.(check bool) "string leaf holds raw inner text without outer quotes"
    true
    (contains hs ">hello world</span>")

(* ---- T4: HTML escaping / XSS negative cases ---- *)

let test_html_escaping_xss () =
  let xss_str =
    Ast.App
      ( Ast.Var "say",
        [ Ast.Lit (Ast.VStr "<script>alert(\"xss\")</script>") ] )
  in
  let h = Ast_structure.structure_html ~name:"fn\" onmouseover=\"alert(1)" xss_str in
  Alcotest.(check bool) "raw <script> tag never emitted" false
    (contains h "<script>");
  Alcotest.(check bool) "escaped &lt;script&gt; emitted" true
    (contains h "&lt;script&gt;");
  Alcotest.(check bool) "attribute breakout in fn name escaped" false
    (contains h "data-fn-name=\"fn\" onmouseover=");
  let tog =
    Pure_html.to_string
      (Ast_structure.toggle ~name:"a\"><script>x</script>" ~view:"structure")
  in
  Alcotest.(check bool) "toggle escapes malicious function name" false
    (contains tog "<script>");
  let oob =
    Ast_structure.op_response_html ~name:"inc" (parse "(+ 1 2)")
      ~selected:"0\"><script>x</script>"
  in
  Alcotest.(check bool) "OOB selection escapes malicious value" false
    (contains oob "<script>")

(* ---- T5: structural ops + selection ---- *)

let show (e : Ast.expr) : string = Reader.pp_expr_flat e

let test_slurp_forward_then_barf () =
  let e = parse "(a (b c) d)" in
  (* target at [1] is (b c); next sibling at [2] is d *)
  let s, sel_s = Ast_structure.slurp_forward_sel e [ 1 ] in
  Alcotest.(check string) "sibling absorbed as last child" "(a (b c d))" (show s);
  Alcotest.(check (list int)) "slurp-forward keeps selection on target" [ 1 ]
    sel_s;
  let b, sel_b = Ast_structure.barf_forward_sel s [ 1 ] in
  Alcotest.(check string) "barf-forward restores the tree" "(a (b c) d)"
    (show b);
  Alcotest.(check (list int)) "barf-forward keeps selection on target" [ 1 ]
    sel_b

let test_slurp_backward_then_barf () =
  let e = parse "(a (b c) d)" in
  let s, sel_s = Ast_structure.slurp_backward_sel e [ 1 ] in
  Alcotest.(check string) "prev sibling absorbed as first child" "((a b c) d)"
    (show s);
  Alcotest.(check (list int)) "slurp-backward tracks shifted index" [ 0 ] sel_s;
  let b, sel_b = Ast_structure.barf_backward_sel s sel_s in
  Alcotest.(check string) "barf-backward restores the tree" "(a (b c) d)"
    (show b);
  Alcotest.(check (list int)) "barf-backward tracks shifted index" [ 1 ] sel_b

let test_wrap_splice_roundtrip () =
  let e = parse "(a b)" in
  (* wrap without head creates a fresh 1-element list (a), splice restores *)
  let w0 = Ast_structure.wrap e [ 0 ] in
  Alcotest.(check string) "wrap without head gives ((a) b)" "((a) b)" (show w0);
  let s0 = Ast_structure.splice w0 [ 0 ] in
  Alcotest.(check string) "splice lifts sole child back" "(a b)" (show s0);
  (* wrap with head "f" on arg [1] gives (a (f b)); splice lifts f and b *)
  let w1 = Ast_structure.wrap ~head:"f" e [ 1 ] in
  Alcotest.(check string) "wrap with head gives (a (f b))" "(a (f b))" (show w1);
  let s1, sel1 = Ast_structure.splice_sel w1 [ 1 ] in
  Alcotest.(check string) "splice lifts children in order" "(a f b)" (show s1);
  Alcotest.(check (list int)) "splice selects first lifted child" [ 1 ] sel1;
  (* invalid wrap heads are refused cleanly as no-ops *)
  List.iter
    (fun bad_head ->
      Alcotest.(check string) ("invalid wrap head rejected: " ^ bad_head)
        "(a b)"
        (show (Ast_structure.wrap ~head:bad_head e [ 1 ])))
    [ "f x"; "("; "123"; "\"s\""; "(a b)" ]

let test_split_join_roundtrip () =
  let e = parse "(list (a b c d) z)" in
  let sp, sel_sp =
    Ast_structure.apply_op_sel ~op:"split" ~target:"1" ~arg:"2" e
  in
  Alcotest.(check string) "split at index 2 splits list into two siblings"
    "(list (a b) (c d) z)" (show sp);
  Alcotest.(check (list int)) "split selects first half" [ 1 ]
    (Option.get (Ast_structure.path_of_string sel_sp));
  let jn, sel_jn =
    Ast_structure.apply_op_sel ~op:"join" ~target:sel_sp sp
  in
  Alcotest.(check string) "join merges adjacent lists back to identity"
    "(list (a b c d) z)" (show jn);
  Alcotest.(check string) "join keeps selection on merged list" "1" sel_jn;
  (* default midpoint split (empty arg) on 2-elem list *)
  let e2 = parse "(list (a b))" in
  Alcotest.(check string) "default split on 2-elem list" "(list (a) (b))"
    (show (Ast_structure.apply_op ~op:"split" ~target:"1" e2));
  (* negative cases: bad pos, 1-elem list, join with atom or at end -> identity *)
  Alcotest.(check string) "split with out-of-range pos is identity"
    "(list (a b c d) z)"
    (show (Ast_structure.apply_op ~op:"split" ~target:"1" ~arg:"9" e));
  Alcotest.(check string) "split with non-numeric pos is identity"
    "(list (a b c d) z)"
    (show (Ast_structure.apply_op ~op:"split" ~target:"1" ~arg:"abc" e));
  Alcotest.(check string) "join with atom sibling is identity"
    "(list (a b c d) z)"
    (show (Ast_structure.apply_op ~op:"join" ~target:"1" e));
  Alcotest.(check string) "split on root is identity" "(list (a b c d) z)"
    (show (Ast_structure.apply_op ~op:"split" ~target:"" ~arg:"1" e))

let test_transpose_and_raise () =
  let e = parse "(a b c)" in
  let t0, sel0 = Ast_structure.transpose_sel e [ 0 ] in
  Alcotest.(check string) "transpose swaps with next" "(b a c)" (show t0);
  Alcotest.(check (list int)) "transpose tracks target to [1]" [ 1 ] sel0;
  let t2, sel2 = Ast_structure.transpose_sel e [ 2 ] in
  Alcotest.(check string) "transpose at end swaps with prev" "(a c b)" (show t2);
  Alcotest.(check (list int)) "transpose at end tracks target to [1]" [ 1 ]
    sel2;
  let nested = parse "(a (b c))" in
  let r, sel_r = Ast_structure.raise_node_sel nested [ 1; 0 ] in
  Alcotest.(check string) "raise replaces parent with target" "(a b)" (show r);
  Alcotest.(check (list int)) "raise moves selection to parent slot" [ 1 ] sel_r

let test_ops_total () =
  let e = parse "(a b)" in
  List.iter
    (fun op ->
      let e', sel' = Ast_structure.apply_op_sel ~op ~target:"9.9" e in
      Alcotest.(check string) (op ^ " on bad target is identity") "(a b)"
        (show e');
      Alcotest.(check string) (op ^ " on bad target keeps selection") "9.9" sel')
    [ "slurp-forward"
    ; "slurp-backward"
    ; "barf-forward"
    ; "barf-backward"
    ; "wrap"
    ; "splice"
    ; "raise"
    ; "transpose"
    ];
  let unk, unk_sel = Ast_structure.apply_op_sel ~op:"no-such-op" ~target:"1" e in
  Alcotest.(check string) "unknown op re-renders unchanged" "(a b)" (show unk);
  Alcotest.(check string) "unknown op keeps selection" "1" unk_sel;
  Alcotest.(check string) "root raise is identity" "(a b)"
    (show (Ast_structure.apply_op ~op:"raise" ~target:"" e));
  Alcotest.(check string) "direct child of root raise is identity" "(a b)"
    (show (Ast_structure.apply_op ~op:"raise" ~target:"0" e));
  Alcotest.(check string) "barf on a leaf is identity" "(a b)"
    (show (Ast_structure.apply_op ~op:"barf-forward" ~target:"0" e));
  (* Arity guard: splicing a 2-child form into an Ast.If (fixed arity 3) is
     rejected cleanly and returns input unchanged. *)
  let fixed = Ast.If (Ast.Var "c", parse "(f x)", Ast.Var "e") in
  Alcotest.(check bool) "arity-breaking splice is identity" true
    (Ast_structure.splice fixed [ 1 ] = fixed);
  (* Quoted literal children cannot be targeted *)
  let q = parse "(list '(1 2))" in
  Alcotest.(check string) "op inside opaque quote is identity" "(list (quote (1 2)))"
    (show (Ast_structure.apply_op ~op:"barf-forward" ~target:"1.0" q))

let test_op_roundtrip_through_wire () =
  let e = parse "(+ (list 1) 2)" in
  let s, sel_s =
    Ast_structure.apply_op_sel ~op:"slurp-forward" ~target:"1" e
  in
  Alcotest.(check string) "slurp via the op wire" "(+ (list 1 2))" (show s);
  Alcotest.(check string) "selection stays on slurping form" "1" sel_s;
  let back, sel_b =
    Ast_structure.apply_op_sel ~op:"barf-forward" ~target:sel_s s
  in
  Alcotest.(check string) "barf via the op wire" "(+ (list 1) 2)" (show back);
  Alcotest.(check string) "selection stays on barfing form" "1" sel_b;
  (* wrap with no head + splice roundtrips to identity through the wire *)
  let w, sel_w = Ast_structure.apply_op_sel ~op:"wrap" ~target:"2" e in
  Alcotest.(check string) "wrap no-head via wire" "(+ (list 1) (2))" (show w);
  let u, sel_u = Ast_structure.apply_op_sel ~op:"splice" ~target:sel_w w in
  Alcotest.(check string) "splice via wire restores tree" "(+ (list 1) 2)"
    (show u);
  Alcotest.(check string) "selection lands on lifted child" "2" sel_u

(* ---- T6: type-aware set-atom ---- *)

let test_set_atom_type_aware () =
  let e = parse "(f \"a\" x 1 #t)" in
  let str =
    Option.get (Ast_structure.set_atom e [ 1 ] ~text:"raw (x) \"y\" <z>")
  in
  Alcotest.(check string) "string leaf takes raw text with spaces and parens"
    "(f \"raw (x) \\\"y\\\" <z>\" x 1 #t)" (show str);
  Alcotest.(check bool) "unparseable symbol keeps old value" true
    (Ast_structure.set_atom e [ 2 ] ~text:"(a b)" = None);
  Alcotest.(check bool) "empty symbol keeps old value" true
    (Ast_structure.set_atom e [ 2 ] ~text:"   " = None);
  Alcotest.(check bool) "multi-atom symbol keeps old value" true
    (Ast_structure.set_atom e [ 2 ] ~text:"a b" = None);
  Alcotest.(check string) "symbol leaf accepts valid symbol" "(f \"a\" y 1 #t)"
    (show (Option.get (Ast_structure.set_atom e [ 2 ] ~text:"y")));
  Alcotest.(check bool) "symbol leaf rejects number (no silent retype)" true
    (Ast_structure.set_atom e [ 2 ] ~text:"42" = None);
  Alcotest.(check string) "number leaf accepts a number" "(f \"a\" x 2 #t)"
    (show (Option.get (Ast_structure.set_atom e [ 3 ] ~text:"2")));
  Alcotest.(check bool) "number leaf rejects a symbol (no silent retype)" true
    (Ast_structure.set_atom e [ 3 ] ~text:"two" = None);
  Alcotest.(check string) "bool leaf accepts #f" "(f \"a\" x 1 #f)"
    (show (Option.get (Ast_structure.set_atom e [ 4 ] ~text:"#f")));
  Alcotest.(check bool) "bool leaf rejects non-bool" true
    (Ast_structure.set_atom e [ 4 ] ~text:"true" = None);
  (* through the op wire, an invalid edit re-renders the tree unchanged *)
  Alcotest.(check string) "invalid set-atom is identity on the tree"
    "(f \"a\" x 1 #t)"
    (show (Ast_structure.apply_op ~op:"set-atom" ~target:"3" ~arg:"two" e))

(* ---- T7: OOB op wire + /edit route & auth/CSRF ---- *)

let test_op_response_and_routes () =
  let e = parse "(+ 1 2)" in
  let resp =
    Ast_structure.op_response_html ~name:"inc" e ~selected:"1"
  in
  Alcotest.(check bool) "op response carries #ast-structure" true
    (contains resp "id=\"ast-structure\"");
  Alcotest.(check bool) "op response carries data-op-url" true
    (contains resp "data-op-url=\"/edit/inc\"");
  Alcotest.(check bool) "op response carries data-hx-swap-oob" true
    (contains resp "data-hx-swap-oob=\"true\"");
  Alcotest.(check bool) "op response carries selected path value" true
    (contains resp "value=\"1\"");
  (* Browser script selector matches emitted OOB attribute and restores focus *)
  Alcotest.(check bool) "structure_js matches data-hx-swap-oob" true
    (contains Ast_structure.structure_js
       "#ast-selected-path[hx-swap-oob], #ast-selected-path[data-hx-swap-oob]");
  Alcotest.(check bool) "structure_js restores focus on selected node" true
    (contains Ast_structure.structure_js ".focus(");
  let controls =
    String.concat "" (List.map Pure_html.to_string (Ast_structure.editor_controls ()))
  in
  Alcotest.(check bool) "toolbar exposes split op" true
    (contains controls "data-ast-op=\"split\"");
  Alcotest.(check bool) "toolbar exposes join op" true
    (contains controls "data-ast-op=\"join\"");
  (* Root-level flush (flush_path = "") applies before structural op *)
  let flushed_root, root_sel =
    Ast_structure.apply_op_with_flush ~flush_path:"" ~flush_text:"new-sym"
      ~op:"noop" ~target:"" (Ast.Var "old-sym")
  in
  Alcotest.(check string) "root-level flush updates root atom" "new-sym"
    (show flushed_root);
  Alcotest.(check string) "root-level flush keeps root selection" "" root_sel;
  (* Child flush before structural op preserves leaf edit across re-render *)
  let flushed_tree, _ =
    Ast_structure.apply_op_with_flush ~flush_path:"2" ~flush_text:"99"
      ~op:"slurp-forward" ~target:"1" (parse "(+ (list 1) 2)")
  in
  Alcotest.(check string) "child flush applied before slurp" "(+ (list 1 99))"
    (show flushed_tree);
  (* Route wiring + auth/CSRF invariants on /edit/<name> *)
  (match Http.find_route `GET "/edit/inc" with
  | Some r -> Alcotest.(check string) "GET /edit/inc routes to editor-get" "editor-get" r.Http.name
  | None -> Alcotest.fail "no GET /edit/inc route");
  (match Http.find_route `POST "/edit/inc" with
  | Some r -> Alcotest.(check string) "POST /edit/inc routes to edit-save" "edit-save" r.Http.name
  | None -> Alcotest.fail "no POST /edit/inc route");
  Alcotest.(check bool) "/edit/inc is hard-private (auth required)" true
    (Http_core.is_system_hard_private "/edit/inc");
  Alcotest.(check bool) "cross-origin POST /edit/inc rejected" false
    (Http_core.same_origin_ok
       [ ("host", "pp.example"); ("origin", "https://evil.example") ]);
  Alcotest.(check bool) "same-origin POST /edit/inc allowed" true
    (Http_core.same_origin_ok
       [ ("host", "pp.example"); ("origin", "https://pp.example") ])

let () =
  Alcotest.run "ast-structure-view"
    [
      ( "toggle",
        [ Alcotest.test_case "Text | Structure" `Quick test_toggle ] );
      ( "addressing",
        [
          Alcotest.test_case "data-path on every node" `Quick
            test_data_path_every_node;
          Alcotest.test_case "wire form" `Quick test_path_wire_form;
          Alcotest.test_case "quote opaque leaf" `Quick test_quote_opaque_leaf;
          Alcotest.test_case "layout independent" `Quick
            test_paths_layout_independent;
        ] );
      ( "pretty-print",
        [
          Alcotest.test_case "short form inline" `Quick test_short_form_inline;
          Alcotest.test_case "define body vertical" `Quick
            test_define_body_vertical;
          Alcotest.test_case "over-budget vertical" `Quick
            test_over_budget_vertical;
          Alcotest.test_case "atom leaves editable" `Quick
            test_atom_leaves_editable;
        ] );
      ( "escaping",
        [ Alcotest.test_case "HTML escaping / XSS" `Quick test_html_escaping_xss ]
      );
      ( "ops",
        [
          Alcotest.test_case "slurp/barf forward" `Quick
            test_slurp_forward_then_barf;
          Alcotest.test_case "slurp/barf backward" `Quick
            test_slurp_backward_then_barf;
          Alcotest.test_case "wrap then splice" `Quick
            test_wrap_splice_roundtrip;
          Alcotest.test_case "split then join" `Quick
            test_split_join_roundtrip;
          Alcotest.test_case "transpose/raise" `Quick test_transpose_and_raise;
          Alcotest.test_case "total" `Quick test_ops_total;
          Alcotest.test_case "op wire roundtrip" `Quick
            test_op_roundtrip_through_wire;
          Alcotest.test_case "set-atom type aware" `Quick
            test_set_atom_type_aware;
        ] );
      ( "wire",
        [
          Alcotest.test_case "op response + edit route/auth/CSRF" `Quick
            test_op_response_and_routes;
        ] );
    ]
