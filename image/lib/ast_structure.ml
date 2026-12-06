(** AST structure view for the function editor's Text | Structure toggle
    (borge/structural-editing.borg#structural-editing/ast-structure-view).

    This is the render and op-protocol half of the structural-editing chapter
    applied to the function editor: the SAME [function_defs] row the Text view
    edits, shown as addressable nested HTML instead of a textarea.

    LAYOUT IS A PRETTY-PRINT, NOT AN OUTLINE. One node per line would make
    [(+ 1 2)] taller than it is wide, so the renderer is a width-budgeted,
    form-aware pretty-printer:

    - atoms, and lists that fit inside the width budget, render INLINE on one
      line: [(+ 1 2)], [(dict-get u "name")];
    - a list breaks vertical when it overflows the budget, or by form-aware
      convention (define / lambda / let / letrec / cond / seq bodies one form
      per line);
    - vertical children indent by depth. All whitespace is DERIVED here, never
      stored — the AST carries no layout bytes.

    ADDRESSING IS LAYOUT-INDEPENDENT. Every node carries [data-path] (the same
    abstract-identity choice as the outline's row addressing): a node keeps the
    same path whether its children flowed horizontally or vertically, so the op
    protocol does not care which layout rendered it.

    CHILD ACCESS IS PER CONSTRUCTOR. The AST is an expr tree (App / Lambda /
    Let / If / Quote ...), not a tree of VLists, so the subexpressions in
    reader/surface order are defined per constructor: App -> head then args;
    Prim -> args; If -> test, then, else; Seq -> a, b; Let -> value, body;
    Letrec -> binding values, body; Lambda -> body; Define -> value. Quoted
    literals are OPAQUE LEAVES in v1 — no descending into quoted data.

    STRUCTURAL OPS reuse the structed vocabulary over those accessors
    (slurp / barf / wrap / splice / raise / transpose) and return
    [(tree', selection')] so selection stays anchored on the edited target.
    Every op is TOTAL: unknown op, unknown path, missing sibling, or a node
    shape that cannot be rebuilt returns the tree and selection unchanged. *)

open Pure_html
module Ast = Pricklypear_lisp.Ast
module Reader = Pricklypear_lisp.Reader

(* ------------------------------------------------------------------ *)
(* Addressing: an int list path, rendered as the "0.2.1" wire form.    *)
(* ------------------------------------------------------------------ *)

let path_string (path : int list) : string =
  String.concat "." (List.map string_of_int path)

let path_of_string (s : string) : int list option =
  if String.trim s = "" then Some []
  else
    let rec go acc = function
      | [] -> Some (List.rev acc)
      | p :: rest -> (
          match int_of_string_opt (String.trim p) with
          | Some n when n >= 0 -> go (n :: acc) rest
          | _ -> None)
    in
    go [] (String.split_on_char '.' s)

let is_quote_expr (e : Ast.expr) : bool =
  match e with
  | Ast.Quote _ -> true
  | Ast.App (Ast.Var "quote", [ _ ]) -> true
  | _ -> false

(* ------------------------------------------------------------------ *)
(* Per-constructor child table (reader/surface order).                 *)
(* ------------------------------------------------------------------ *)

let kids_of (e : Ast.expr) : Ast.expr list =
  if is_quote_expr e then []
  else
    match e with
    | Ast.Var _ | Ast.Lit _ | Ast.Quote _ -> []
    | Ast.App (f, args) -> f :: args
    | Ast.Prim (_, args) -> args
    | Ast.If (t, th, el) -> [ t; th; el ]
    | Ast.Seq (a, b) -> [ a; b ]
    | Ast.Let (_, v, b) -> [ v; b ]
    | Ast.Letrec (bs, b) -> List.map snd bs @ [ b ]
    | Ast.Lambda (_, b) -> [ b ]
    | Ast.Define (_, b) -> [ b ]

(* Rebuild a node around a new child list. [None] when the constructor has no
   child list (leaf, opaque quote) or the arity does not match — callers treat
   that as "this op does not apply here", never as an error. *)
let rebuild (e : Ast.expr) (kids : Ast.expr list) : Ast.expr option =
  if is_quote_expr e then None
  else
    match e with
    | Ast.Var _ | Ast.Lit _ | Ast.Quote _ -> None
    | Ast.App _ -> (
        match kids with
        | [] -> None
        | f :: args -> Some (Ast.App (f, args)))
    | Ast.Prim (n, _) -> Some (Ast.Prim (n, kids))
    | Ast.If _ -> (
        match kids with
        | [ t; th; el ] -> Some (Ast.If (t, th, el))
        | _ -> None)
    | Ast.Seq _ -> (
        match kids with
        | [ a; b ] -> Some (Ast.Seq (a, b))
        | _ -> None)
    | Ast.Let (n, _, _) -> (
        match kids with
        | [ v; b ] -> Some (Ast.Let (n, v, b))
        | _ -> None)
    | Ast.Letrec (bs, _) -> (
        let n = List.length bs in
        match kids with
        | _ when List.length kids = n + 1 ->
            let vals = List.filteri (fun i _ -> i < n) kids in
            let body = List.nth kids n in
            Some
              (Ast.Letrec
                 (List.map2 (fun (nm, _) v -> (nm, v)) bs vals, body))
        | _ -> None)
    | Ast.Lambda (ps, _) -> (
        match kids with [ b ] -> Some (Ast.Lambda (ps, b)) | _ -> None)
    | Ast.Define (n, _) -> (
        match kids with [ b ] -> Some (Ast.Define (n, b)) | _ -> None)

(* ------------------------------------------------------------------ *)
(* Layout decision.                                                    *)
(* ------------------------------------------------------------------ *)

type layout = Inline | Vertical

let default_budget = 40

(* Conventions that break vertical regardless of width: the form's body is a
   sequence of forms and reads one per line. Matches both evaluated AST nodes
   and reader-level App forms. *)
let form_head (e : Ast.expr) : bool =
  match e with
  | Ast.Define _ | Ast.Lambda _ | Ast.Let _ | Ast.Letrec _ | Ast.Seq _ -> true
  | Ast.App
      ( Ast.Var ("define" | "lambda" | "let" | "letrec" | "cond" | "seq"),
        _ ) ->
      true
  | _ -> false

let layout_of ?(budget = default_budget) ~(depth : int) (e : Ast.expr) : layout =
  let _ = depth in
  if is_quote_expr e then Inline
  else
    match e with
    | Ast.Var _ | Ast.Lit _ -> Inline
    | _ ->
        if kids_of e = [] then Inline
        else if String.length (Reader.pp_expr_flat e) > budget then Vertical
        else if form_head e then Vertical
        else Inline

(* ------------------------------------------------------------------ *)
(* Rendering.                                                          *)
(* ------------------------------------------------------------------ *)

type part = S of string | K of int | K_inline of int

let indent (depth : int) : string = String.make (depth * 2) ' '

let rec trim_right (s : string) : string =
  let n = String.length s in
  if n = 0 then s
  else if s.[n - 1] = ' ' || s.[n - 1] = '\t' then
    trim_right (String.sub s 0 (n - 1))
  else s

let atom_class (e : Ast.expr) : string =
  match e with
  | Ast.Var _ -> "atom-symbol"
  | Ast.Lit (Ast.VStr _) -> "atom-string"
  | Ast.Lit (Ast.VInt _) | Ast.Lit (Ast.VFloat _) -> "atom-number"
  | Ast.Lit (Ast.VBool _) -> "atom-bool"
  | Ast.Lit Ast.VNil -> "atom-nil"
  | Ast.Lit (Ast.VSymbol _) -> "atom-symbol"
  | Ast.Lit _ -> "atom-other"
  | _ when is_quote_expr e -> "atom-quote"
  | _ -> "atom-form"

let atom_type_name (e : Ast.expr) : string =
  match e with
  | Ast.Var _ | Ast.Lit (Ast.VSymbol _) -> "symbol"
  | Ast.Lit (Ast.VStr _) -> "string"
  | Ast.Lit (Ast.VInt _) | Ast.Lit (Ast.VFloat _) -> "number"
  | Ast.Lit (Ast.VBool _) -> "bool"
  | Ast.Lit Ast.VNil -> "nil"
  | Ast.Lit _ -> "other"
  | _ when is_quote_expr e -> "quote"
  | _ -> "form"

let atom_text (e : Ast.expr) : string =
  match e with
  | Ast.Var s -> s
  | Ast.Lit (Ast.VStr s) -> s
  | Ast.Lit v -> Reader.pp_value v
  | _ -> Reader.pp_expr_flat e

let kid_list (n : int) : part list =
  List.concat
    (List.init n (fun i -> if i = 0 then [ K i ] else [ S " "; K i ]))

let app_kid_list (n : int) : part list =
  List.concat
    (List.init n (fun i ->
         if i = 0 then [ K_inline 0 ] else [ S " "; K i ]))

let spaced (parts : part list) : part list = S " " :: parts

let parts_of (e : Ast.expr) : part list =
  match e with
  | Ast.Var _ | Ast.Lit _ | Ast.Quote _ -> []
  | Ast.App (_, args) ->
      S "(" :: (app_kid_list (1 + List.length args) @ [ S ")" ])
  | Ast.Prim (n, args) ->
      (if args = [] then [ S ("(prim " ^ n) ] else [ S ("(prim " ^ n); S " " ])
      @ (kid_list (List.length args) @ [ S ")" ])
  | Ast.If _ -> [ S "(if" ] @ (spaced (kid_list 3) @ [ S ")" ])
  | Ast.Seq _ -> [ S "(seq" ] @ (spaced (kid_list 2) @ [ S ")" ])
  | Ast.Define (n, _) ->
      [ S ("(define " ^ n) ] @ (spaced (kid_list 1) @ [ S ")" ])
  | Ast.Lambda (ps, _) ->
      let params = String.concat " " ps in
      [ S ("(lambda (" ^ params ^ ")") ] @ (spaced (kid_list 1) @ [ S ")" ])
  | Ast.Let (n, _, _) ->
      [ S ("(let ((" ^ n) ]
      @ (spaced (kid_list 1) @ ([ S "))" ] @ (spaced [ K 1 ] @ [ S ")" ])))
  | Ast.Letrec (bs, _) ->
      let n = List.length bs in
      let bindings =
        List.concat
          (List.mapi
             (fun i (nm, _) ->
               (if i = 0 then [] else [ S " " ])
               @ [ S ("(" ^ nm ^ " "); K i; S ")" ])
             bs)
      in
      [ S "(letrec (" ] @ (bindings @ ([ S ")" ] @ (spaced [ K n ] @ [ S ")" ])))

let rec render ?(budget = default_budget) ~(depth : int) ~(path : int list)
    (e : Ast.expr) : node =
  if is_quote_expr e then
    (* Quoted literals are OPAQUE LEAVES in v1 — no descending into data. *)
    HTML.span
      [ HTML.class_ "ast-node ast-leaf ast-quote %s" (atom_class e)
      ; string_attr "data-path" "%s" (path_string path)
      ; string_attr "data-atom-type" "%s" (atom_type_name e) ]
      [ txt "%s" (Reader.pp_expr_flat e) ]
  else
    let kids = kids_of e in
    match e with
    | Ast.Lit (Ast.VStr s) ->
        (* String leaves hold raw text inside the editable span; outer quotes
           are non-editable delimiters so blur-commit never double-quotes. *)
        HTML.span
          [ HTML.class_ "ast-string-wrap" ]
          [ txt "\""
          ; HTML.span
              [ HTML.class_ "ast-node ast-leaf %s" (atom_class e)
              ; string_attr "data-path" "%s" (path_string path)
              ; string_attr "data-atom-type" "%s" (atom_type_name e)
              ; string_attr "contenteditable" "%s" "true" ]
              [ txt "%s" s ]
          ; txt "\"" ]
    | Ast.Var _ | Ast.Lit _ ->
        (* ATOM LEAVES ARE THE ONLY EDITABLE THING: you type inside atoms; you
           never type structure. *)
        HTML.span
          [ HTML.class_ "ast-node ast-leaf %s" (atom_class e)
          ; string_attr "data-path" "%s" (path_string path)
          ; string_attr "data-atom-type" "%s" (atom_type_name e)
          ; string_attr "contenteditable" "%s" "true" ]
          [ txt "%s" (atom_text e) ]
    | _ ->
        let vertical = layout_of ~budget ~depth e = Vertical in
        let cls =
          if vertical then "ast-node ast-vertical" else "ast-node ast-inline"
        in
        let render_kid i ~break_line =
          match List.nth_opt kids i with
          | None -> []
          | Some kid ->
              let node =
                render ~budget
                  ~depth:(if vertical then depth + 1 else depth)
                  ~path:(path @ [ i ]) kid
              in
              if vertical && break_line then
                [ txt "\n"; txt "%s" (indent (depth + 1)); node ]
              else [ node ]
        in
        let nodes =
          List.concat_map
            (fun part ->
              match part with
              | S s ->
                  let s = if vertical then trim_right s else s in
                  if s = "" then [] else [ txt "%s" s ]
              | K i -> render_kid i ~break_line:true
              | K_inline i -> render_kid i ~break_line:false)
            (parts_of e)
        in
        HTML.span
          [ HTML.class_ "%s" cls
          ; string_attr "tabindex" "%s" "-1"
          ; string_attr "data-path" "%s" (path_string path) ]
          nodes

let node_of_expr ?(budget = default_budget) ?(name = "") (e : Ast.expr) : node
    =
  let attrs =
    [ HTML.id "ast-structure"; HTML.class_ "ast-structure bb-source" ]
    @
    if name = "" then []
    else
      [ string_attr "data-fn-name" "%s" name
      ; string_attr "data-op-url" "%s" (Packages.edit_href name) ]
  in
  HTML.pre attrs [ txt ""; render ~budget ~depth:0 ~path:[] e ]

let structure_html ?(budget = default_budget) ?(name = "") (e : Ast.expr) :
    string =
  Pure_html.to_string (node_of_expr ~budget ~name e)

let selected_oob_input (selected : string) : node =
  HTML.input
    [ HTML.type_ "hidden"
    ; HTML.id "ast-selected-path"
    ; HTML.name "target"
    ; HTML.value "%s" selected
    ; Hx.swap_oob "true" ]

let op_response_html ?(budget = default_budget) ~(name : string)
    (e : Ast.expr) ~(selected : string) : string =
  Pure_html.to_string (node_of_expr ~budget ~name e)
  ^ Pure_html.to_string (selected_oob_input selected)

(* ------------------------------------------------------------------ *)
(* The Text | Structure toggle over the same function_defs row.         *)
(* ------------------------------------------------------------------ *)

let toggle ~(name : string) ~(view : string) : node =
  let structure = view = "structure" in
  let base = Packages.edit_href name in
  HTML.nav
    [ HTML.class_ "ast-view-toggle"
    ; string_attr "data-view" "%s" (if structure then "structure" else "text")
    ]
    [ HTML.a
        [ HTML.href "%s" base
        ; HTML.class_
            (if structure then "btn ast-view-text"
             else "btn ast-view-text active") ]
        [ txt "Text" ];
      txt " ";
      HTML.a
        [ HTML.href "%s" (base ^ "?view=structure")
        ; HTML.class_
            (if structure then "btn ast-view-structure active"
             else "btn ast-view-structure") ]
        [ txt "Structure" ] ]

(* ------------------------------------------------------------------ *)
(* Client shell for Structure view (toolbar, selection, blur, chords). *)
(* ------------------------------------------------------------------ *)

let structure_css =
  ".ast-view-toggle{display:flex;gap:.4rem;margin:.4rem 0 .6rem}"
  ^ ".ast-view-toggle .btn.active{background:#1a1a1a;color:#f7f5ef;font-weight:700}"
  ^ ".ast-toolbar{display:flex;flex-wrap:wrap;gap:.35rem;align-items:center;margin:.4rem 0 .6rem}"
  ^ ".ast-toolbar button{padding:.22rem .55rem;font-size:.85rem}"
  ^ ".ast-toolbar input{width:7rem;padding:.2rem .4rem;font-size:.85rem}"
  ^ ".ast-node{border-radius:2px;cursor:pointer}"
  ^ ".ast-node.is-selected{outline:2px solid #0b7285;background:#e3fafc}"
  ^ ".ast-leaf{background:#f8f9fa;padding:0 2px;border-bottom:1px dotted #adb5bd}"
  ^ ".ast-leaf.atom-string{color:#2b8a3e}"
  ^ ".ast-leaf.atom-number{color:#d9480f}"
  ^ ".ast-leaf.atom-bool,.ast-leaf.atom-nil{color:#5f3dc4}"
  ^ ".ast-quote{color:#862e9c;background:#f8f0fc;padding:0 2px}"

let structure_js =
  "(function(){"
  ^ "var root=document.getElementById('ast-structure');"
  ^ "if(!root)return;"
  ^ "var opUrl=root.getAttribute('data-op-url')||window.location.pathname;"
  ^ "var inFlight=false,dirtyLeaf=null;"
  ^ "var CHORDS={"
  ^ "'Alt+ArrowRight':'slurp-forward',"
  ^ "'Alt+ArrowLeft':'barf-forward',"
  ^ "'Alt+Shift+ArrowRight':'slurp-backward',"
  ^ "'Alt+Shift+ArrowLeft':'barf-backward',"
  ^ "'Alt+ArrowUp':'raise',"
  ^ "'Alt+ArrowDown':'transpose'"
  ^ "};"
  ^ "function curRoot(){return document.getElementById('ast-structure');}"
  ^ "function selPath(){var el=document.getElementById('ast-selected-path');return el?el.value:'';}"
  ^ "function findNode(p){var r=curRoot();if(!r)return null;"
  ^ "var all=r.querySelectorAll('.ast-node[data-path]');"
  ^ "for(var i=0;i<all.length;i++){if(all[i].getAttribute('data-path')===p)return all[i];}return null;}"
  ^ "function setSel(p,shouldFocus){"
  ^ "var r=curRoot();if(!r)return;"
  ^ "var hid=document.getElementById('ast-selected-path');if(hid)hid.value=p;"
  ^ "var lab=document.getElementById('ast-selected-label');"
  ^ "if(lab)lab.textContent=(p===''?'(root)':p);"
  ^ "r.querySelectorAll('.ast-node.is-selected').forEach(function(n){n.classList.remove('is-selected');});"
  ^ "var node=findNode(p);if(node){node.classList.add('is-selected');"
  ^ "if(shouldFocus&&node.focus){try{node.focus({preventScroll:true});}catch(_e){node.focus();}}}"
  ^ "}"
  ^ "function applyResponse(html){"
  ^ "var doc=new DOMParser().parseFromString(html,'text/html');"
  ^ "var neo=doc.getElementById('ast-structure');"
  ^ "var cur=curRoot();"
  ^ "if(neo&&cur){if(window.Idiomorph){Idiomorph.morph(cur,neo);}else{cur.outerHTML=neo.outerHTML;}}"
  ^ "var oob=doc.querySelector('#ast-selected-path[hx-swap-oob], #ast-selected-path[data-hx-swap-oob]');"
  ^ "var nextP=oob?oob.getAttribute('value'):selPath();"
  ^ "if(nextP!==null&&nextP!==undefined)setSel(nextP,true);"
  ^ "}"
  ^ "function sendOp(op,target,arg){"
  ^ "if(inFlight)return;inFlight=true;"
  ^ "var params=new URLSearchParams();"
  ^ "params.set('op',op);params.set('target',target);"
  ^ "if(arg!==undefined&&arg!==null)params.set('arg',arg);"
  ^ "if(dirtyLeaf&&dirtyLeaf.getAttribute){"
  ^ "var fp=dirtyLeaf.getAttribute('data-path');"
  ^ "if(fp!==null&&!(op==='set-atom'&&fp===target)){"
  ^ "params.set('flush_path',fp);params.set('flush_text',dirtyLeaf.innerText);}"
  ^ "dirtyLeaf=null;}"
  ^ "fetch(opUrl,{method:'POST',credentials:'same-origin',"
  ^ "headers:{'Content-Type':'application/x-www-form-urlencoded','x-pp-csrf':'1'},"
  ^ "body:params.toString()})"
  ^ ".then(function(r){return r.text();})"
  ^ ".then(function(html){applyResponse(html);})"
  ^ ".finally(function(){inFlight=false;});"
  ^ "}"
  ^ "var ed=document.getElementById('editor-root');if(!ed)return;"
  ^ "ed.addEventListener('click',function(e){"
  ^ "var btn=e.target.closest&&e.target.closest('[data-ast-op]');"
  ^ "if(btn){e.preventDefault();var op=btn.getAttribute('data-ast-op');"
  ^ "var arg='';if(op==='wrap'){var h=document.getElementById('ast-wrap-head');arg=h?h.value:'';}"
  ^ "else if(op==='split'){var sp=document.getElementById('ast-split-pos');arg=sp?sp.value:'';}"
  ^ "sendOp(op,selPath(),arg);return;}"
  ^ "var n=e.target.closest&&e.target.closest('.ast-node[data-path]');"
  ^ "if(n){e.stopPropagation();setSel(n.getAttribute('data-path'),false);}"
  ^ "});"
  ^ "ed.addEventListener('focusin',function(e){"
  ^ "var n=e.target.closest&&e.target.closest('.ast-node[data-path]');"
  ^ "if(n)setSel(n.getAttribute('data-path'),false);"
  ^ "});"
  ^ "ed.addEventListener('input',function(e){"
  ^ "var l=e.target.closest&&e.target.closest('.ast-leaf[contenteditable=\"true\"]');"
  ^ "if(l)dirtyLeaf=l;"
  ^ "});"
  ^ "ed.addEventListener('blur',function(e){"
  ^ "var l=e.target.closest&&e.target.closest('.ast-leaf[contenteditable=\"true\"]');"
  ^ "if(l&&dirtyLeaf===l){dirtyLeaf=null;sendOp('set-atom',l.getAttribute('data-path'),l.innerText);}"
  ^ "},true);"
  ^ "document.addEventListener('keydown',function(e){"
  ^ "if(e.isComposing||!e.altKey)return;"
  ^ "var curEd=document.getElementById('editor-root');"
  ^ "if(!curEd||!curEd.contains(document.activeElement)&&document.activeElement!==document.body)return;"
  ^ "var chord=(e.altKey?'Alt+':'')+(e.shiftKey?'Shift+':'')+e.key;"
  ^ "var op=CHORDS[chord];"
  ^ "if(op){e.preventDefault();sendOp(op,selPath(),'');}"
  ^ "},true);"
  ^ "setSel('',false);"
  ^ "})();"

let editor_controls () : node list =
  let op_btn op label =
    HTML.button
      [ HTML.type_ "button"
      ; HTML.class_ "btn secondary"
      ; string_attr "data-ast-op" "%s" op ]
      [ txt "%s" label ]
  in
  [ HTML.style [] "%s" structure_css
  ; HTML.input
      [ HTML.type_ "hidden"
      ; HTML.id "ast-selected-path"
      ; HTML.name "target"
      ; HTML.value "" ]
  ; HTML.div [ HTML.class_ "ast-toolbar" ]
      [ HTML.span [ HTML.class_ "muted" ] [ txt "sel: " ]
      ; HTML.code [ HTML.id "ast-selected-label" ] [ txt "(root)" ]
      ; op_btn "slurp-forward" "Slurp >"
      ; op_btn "barf-forward" "Barf <"
      ; op_btn "slurp-backward" "< Slurp"
      ; op_btn "barf-backward" "> Barf"
      ; op_btn "splice" "Splice"
      ; op_btn "raise" "Raise"
      ; op_btn "transpose" "Transpose"
      ; op_btn "join" "Join"
      ; HTML.input
          [ HTML.type_ "text"
          ; HTML.id "ast-split-pos"
          ; HTML.placeholder "split pos" ]
      ; op_btn "split" "Split"
      ; HTML.input
          [ HTML.type_ "text"
          ; HTML.id "ast-wrap-head"
          ; HTML.placeholder "wrap head" ]
      ; op_btn "wrap" "Wrap" ] ]

let editor_script () : node = HTML.script [] "%s" structure_js

(* ------------------------------------------------------------------ *)
(* Structural ops over the per-constructor child table.                *)
(* ------------------------------------------------------------------ *)

let replace_at (lst : Ast.expr list) (i : int) (v : Ast.expr) : Ast.expr list =
  List.mapi (fun j x -> if j = i then v else x) lst

let remove_at (lst : Ast.expr list) (i : int) : Ast.expr list =
  List.filteri (fun j _ -> j <> i) lst

let insert_at (lst : Ast.expr list) (i : int) (v : Ast.expr) : Ast.expr list =
  List.filteri (fun j _ -> j < i) lst
  @ (v :: List.filteri (fun j _ -> j >= i) lst)

let insert_list_at (lst : Ast.expr list) (i : int) (vs : Ast.expr list) :
    Ast.expr list =
  List.filteri (fun j _ -> j < i) lst
  @ vs
  @ List.filteri (fun j _ -> j >= i) lst

let split_last (path : int list) : (int list * int) option =
  match List.rev path with
  | [] -> None
  | i :: rest -> Some (List.rev rest, i)

(* Apply [f] to the node at [path]. [None] means "no such node" (or a shape
   that cannot be rebuilt) and the caller keeps the original tree. *)
let rec update_at (e : Ast.expr) (path : int list)
    (f : Ast.expr -> Ast.expr option) : Ast.expr option =
  match path with
  | [] -> f e
  | i :: rest -> (
      let kids = kids_of e in
      match List.nth_opt kids i with
      | None -> None
      | Some kid -> (
          match update_at kid rest f with
          | None -> None
          | Some kid' ->
              rebuild e (List.mapi (fun j k -> if j = i then kid' else k) kids)))

let update_kids_with_sel (e : Ast.expr) (path : int list)
    (f : Ast.expr list -> (Ast.expr list * int list) option) (default_sel : int list) :
    Ast.expr * int list =
  let res = ref None in
  let tree' =
    update_at e path (fun node ->
        match f (kids_of node) with
        | None -> None
        | Some (kids', sel') -> (
            match rebuild node kids' with
            | None -> None
            | Some node' ->
                res := Some sel';
                Some node'))
  in
  match (tree', !res) with
  | Some e', Some sel' -> (e', sel')
  | _ -> (e, default_sel)

let append_kid (target : Ast.expr) (kid : Ast.expr) : Ast.expr option =
  rebuild target (kids_of target @ [ kid ])

let prepend_kid (target : Ast.expr) (kid : Ast.expr) : Ast.expr option =
  rebuild target (kid :: kids_of target)

let pop_kid (target : Ast.expr) : (Ast.expr * Ast.expr) option =
  let ks = kids_of target in
  let n = List.length ks in
  if n = 0 then None
  else
    let last = List.nth ks (n - 1) in
    match rebuild target (List.filteri (fun i _ -> i < n - 1) ks) with
    | Some t' -> Some (t', last)
    | None -> None

let shift_kid (target : Ast.expr) : (Ast.expr * Ast.expr) option =
  match kids_of target with
  | [] -> None
  | first :: rest -> (
      match rebuild target rest with Some t' -> Some (t', first) | None -> None)

(* target absorbs its next sibling as its new last child *)
let slurp_forward_sel (e : Ast.expr) (path : int list) : Ast.expr * int list =
  match split_last path with
  | None -> (e, path)
  | Some (parent, i) ->
      update_kids_with_sel e parent
        (fun kids ->
          match (List.nth_opt kids i, List.nth_opt kids (i + 1)) with
          | Some target, Some next -> (
              match append_kid target next with
              | Some t' -> Some (remove_at (replace_at kids i t') (i + 1), path)
              | None -> None)
          | _ -> None)
        path

let slurp_forward (e : Ast.expr) (path : int list) : Ast.expr =
  fst (slurp_forward_sel e path)

(* target absorbs its prev sibling as its new first child *)
let slurp_backward_sel (e : Ast.expr) (path : int list) : Ast.expr * int list =
  match split_last path with
  | None -> (e, path)
  | Some (parent, i) ->
      update_kids_with_sel e parent
        (fun kids ->
          if i <= 0 then None
          else
            match (List.nth_opt kids (i - 1), List.nth_opt kids i) with
            | Some prev, Some target -> (
                match prepend_kid target prev with
                | Some t' ->
                    Some
                      ( replace_at (remove_at kids (i - 1)) (i - 1) t',
                        parent @ [ i - 1 ] )
                | None -> None)
            | _ -> None)
        path

let slurp_backward (e : Ast.expr) (path : int list) : Ast.expr =
  fst (slurp_backward_sel e path)

(* target's last child becomes its next sibling *)
let barf_forward_sel (e : Ast.expr) (path : int list) : Ast.expr * int list =
  match split_last path with
  | None -> (e, path)
  | Some (parent, i) ->
      update_kids_with_sel e parent
        (fun kids ->
          match List.nth_opt kids i with
          | None -> None
          | Some target -> (
              match pop_kid target with
              | Some (t', last) ->
                  Some (insert_at (replace_at kids i t') (i + 1) last, path)
              | None -> None))
        path

let barf_forward (e : Ast.expr) (path : int list) : Ast.expr =
  fst (barf_forward_sel e path)

(* target's first child becomes its prev sibling *)
let barf_backward_sel (e : Ast.expr) (path : int list) : Ast.expr * int list =
  match split_last path with
  | None -> (e, path)
  | Some (parent, i) ->
      update_kids_with_sel e parent
        (fun kids ->
          match List.nth_opt kids i with
          | None -> None
          | Some target -> (
              match shift_kid target with
              | Some (t', first) ->
                  Some
                    ( insert_at (replace_at kids i t') i first,
                      parent @ [ i + 1 ] )
              | None -> None))
        path

let barf_backward (e : Ast.expr) (path : int list) : Ast.expr =
  fst (barf_backward_sel e path)

(* target swaps with its next sibling (or prev sibling at the end) *)
let transpose_sel (e : Ast.expr) (path : int list) : Ast.expr * int list =
  match split_last path with
  | None -> (e, path)
  | Some (parent, i) ->
      update_kids_with_sel e parent
        (fun kids ->
          let n = List.length kids in
          if n < 2 || i < 0 || i >= n then None
          else
            let j = if i + 1 < n then i + 1 else i - 1 in
            match (List.nth_opt kids i, List.nth_opt kids j) with
            | Some a, Some b ->
                Some
                  ( replace_at (replace_at kids i b) j a,
                    parent @ [ j ] )
            | _ -> None)
        path

let transpose (e : Ast.expr) (path : int list) : Ast.expr =
  fst (transpose_sel e path)

(* Validate optional wrap head: empty -> None (1-element list (x));
   non-empty -> must read as a single Var symbol, else invalid (no-op). *)
let valid_wrap_head (head : string) : string option option =
  let head = String.trim head in
  if head = "" then Some None
  else
    match Reader.read_all head with
    | [ Ast.Var sym ] when sym <> "" -> Some (Some sym)
    | _ -> None
    | exception _ -> None

(* target becomes the sole child of a fresh node; the optional head atom lets
   the expr domain wrap without needing an empty head: (wrap t "f") on x ->
   (f x); with no head it wraps in a one-element list (x). *)
let wrap ?(head = "") (e : Ast.expr) (path : int list) : Ast.expr =
  match valid_wrap_head head with
  | None -> e
  | Some head_opt ->
      let make_wrap t =
        match head_opt with
        | None -> Ast.App (t, [])
        | Some sym -> Ast.App (Ast.Var sym, [ t ])
      in
      (match update_at e path (fun t -> Some (make_wrap t)) with
       | Some e' -> e'
       | None -> e)

(* Split a list container at child index [pos] (defaults to midpoint when
   empty) into two adjacent sibling lists; returns (tree', first_half_path). *)
let split_sel ?(pos = "") (e : Ast.expr) (path : int list) : Ast.expr * int list
    =
  match split_last path with
  | None -> (e, path)
  | Some (parent, i) ->
      update_kids_with_sel e parent
        (fun kids ->
          match List.nth_opt kids i with
          | None -> None
          | Some target -> (
              let t_kids = kids_of target in
              let n = List.length t_kids in
              if n < 2 || rebuild target t_kids = None then None
              else
                let k_opt =
                  let p = String.trim pos in
                  if p = "" then Some (n / 2) else int_of_string_opt p
                in
                match k_opt with
                | Some k when k >= 1 && k < n -> (
                    let before = List.filteri (fun j _ -> j < k) t_kids in
                    let after = List.filteri (fun j _ -> j >= k) t_kids in
                    match (rebuild target before, rebuild target after) with
                    | Some left, Some right ->
                        let out =
                          insert_list_at (remove_at kids i) i [ left; right ]
                        in
                        Some (out, path)
                    | _ -> None)
                | _ -> None))
        path

let split ?(pos = "") (e : Ast.expr) (path : int list) : Ast.expr =
  fst (split_sel ~pos e path)

(* Join a list container with its next sibling list into one list; returns
   (tree', path). *)
let join_sel (e : Ast.expr) (path : int list) : Ast.expr * int list =
  match split_last path with
  | None -> (e, path)
  | Some (parent, i) ->
      update_kids_with_sel e parent
        (fun kids ->
          match (List.nth_opt kids i, List.nth_opt kids (i + 1)) with
          | Some target, Some next -> (
              let tk = kids_of target and nk = kids_of next in
              if tk = [] || nk = [] || rebuild next nk = None then None
              else
                match rebuild target (tk @ nk) with
                | None -> None
                | Some merged ->
                    Some (remove_at (replace_at kids i merged) (i + 1), path))
          | _ -> None)
        path

let join (e : Ast.expr) (path : int list) : Ast.expr = fst (join_sel e path)

(* target removed; its children take its place, in order *)
let splice_sel (e : Ast.expr) (path : int list) : Ast.expr * int list =
  match split_last path with
  | None -> (e, path)
  | Some (parent, i) ->
      update_kids_with_sel e parent
        (fun kids ->
          if i < 0 || i >= List.length kids then None
          else
            let target = List.nth kids i in
            match kids_of target with
            | [] -> None
            | lifted ->
                let expected = List.length kids - 1 + List.length lifted in
                let out = insert_list_at (remove_at kids i) i lifted in
                if List.length out <> expected then None else Some (out, path))
        path

let splice (e : Ast.expr) (path : int list) : Ast.expr =
  fst (splice_sel e path)

(* target replaces its parent (root guard: raising the root or a direct child
   of root is identity) *)
let raise_node_sel (e : Ast.expr) (path : int list) : Ast.expr * int list =
  match split_last path with
  | None -> (e, path)
  | Some (parent_path, i) -> (
      match split_last parent_path with
      | None -> (e, path)
      | Some (grandparent, pi) ->
          update_kids_with_sel e grandparent
            (fun kids ->
              match List.nth_opt kids pi with
              | None -> None
              | Some parent -> (
                  match List.nth_opt (kids_of parent) i with
                  | None -> None
                  | Some target -> Some (replace_at kids pi target, parent_path)))
            path)

let raise_node (e : Ast.expr) (path : int list) : Ast.expr =
  fst (raise_node_sel e path)

(* ------------------------------------------------------------------ *)
(* Atom edits: transactional and type-aware.                           *)
(* ------------------------------------------------------------------ *)

let single_expr (text : string) : Ast.expr option =
  match Reader.read_all (String.trim text) with
  | [ e ] -> Some e
  | _ -> None
  | exception _ -> None

(* Blur sends set-atom {path, text}. The text is accepted RAW for string
   leaves (spaces and parens are data, not syntax); symbol / number / bool
   leaves must read back as exactly one atom of a COMPATIBLE shape, else the
   old value is kept. Converting a leaf's type is an explicit op, never a side
   effect of editing text. *)
let atom_of_text ~(old : Ast.expr) (text : string) : Ast.expr option =
  match old with
  | Ast.Lit (Ast.VStr _) -> Some (Ast.Lit (Ast.VStr text))
  | Ast.Var _ -> (
      match single_expr text with
      | Some (Ast.Var s) when s <> "" -> Some (Ast.Var s)
      | _ -> None)
  | Ast.Lit (Ast.VSymbol _) -> (
      match single_expr text with
      | Some (Ast.Var s) when s <> "" -> Some (Ast.Lit (Ast.VSymbol s))
      | _ -> None)
  | Ast.Lit (Ast.VInt _) -> (
      match single_expr text with
      | Some (Ast.Lit (Ast.VInt n)) -> Some (Ast.Lit (Ast.VInt n))
      | _ -> None)
  | Ast.Lit (Ast.VFloat _) -> (
      match single_expr text with
      | Some (Ast.Lit (Ast.VFloat f)) -> Some (Ast.Lit (Ast.VFloat f))
      | Some (Ast.Lit (Ast.VInt n)) ->
          Some (Ast.Lit (Ast.VFloat (Int64.to_float n)))
      | _ -> None)
  | Ast.Lit (Ast.VBool _) -> (
      match single_expr text with
      | Some (Ast.Lit (Ast.VBool b)) -> Some (Ast.Lit (Ast.VBool b))
      | _ -> None)
  | Ast.Lit Ast.VNil -> (
      match single_expr text with
      | Some (Ast.Lit Ast.VNil) -> Some (Ast.Lit Ast.VNil)
      | _ -> None)
  | _ -> None

let set_atom (e : Ast.expr) (path : int list) ~(text : string) : Ast.expr option
    =
  update_at e path (fun old -> atom_of_text ~old text)

(* ------------------------------------------------------------------ *)
(* The op wire: (op, target, args) -> (tree, selection). Total.        *)
(* ------------------------------------------------------------------ *)

let apply_op_sel ?(arg = "") ~(op : string) ~(target : string) (e : Ast.expr) :
    Ast.expr * string =
  match path_of_string target with
  | None -> (e, target)
  | Some path -> (
      let e', sel' =
        match String.lowercase_ascii (String.trim op) with
        | "slurp-forward" | "slurp" -> slurp_forward_sel e path
        | "slurp-backward" -> slurp_backward_sel e path
        | "barf-forward" | "barf" -> barf_forward_sel e path
        | "barf-backward" -> barf_backward_sel e path
        | "wrap" -> (wrap ~head:arg e path, path)
        | "splice" -> splice_sel e path
        | "raise" -> raise_node_sel e path
        | "transpose" -> transpose_sel e path
        | "split" -> split_sel ~pos:arg e path
        | "join" -> join_sel e path
        | "set-atom" -> (
            match set_atom e path ~text:arg with
            | Some e' -> (e', path)
            | None -> (e, path))
        | _ -> (e, path)
      in
      (e', path_string sel'))

let apply_op ?(arg = "") ~(op : string) ~(target : string) (e : Ast.expr) :
    Ast.expr =
  fst (apply_op_sel ~arg ~op ~target e)

(* Flush any pending leaf edit (even at root path "") before applying [op]. *)
let apply_op_with_flush ?(flush_path : string option)
    ?(flush_text : string option) ?(arg = "") ~(op : string) ~(target : string)
    (e : Ast.expr) : Ast.expr * string =
  let expr_flushed =
    match (flush_path, flush_text) with
    | Some fp, Some ft ->
        let fp = String.trim fp in
        let op_norm = String.lowercase_ascii (String.trim op) in
        if not (String.equal op_norm "set-atom" && String.equal fp target) then
          fst (apply_op_sel ~arg:ft ~op:"set-atom" ~target:fp e)
        else e
    | _ -> e
  in
  apply_op_sel ~arg ~op ~target expr_flushed
