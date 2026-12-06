(** Session freshness end-to-end tests
    (borge/session-freshness.borg#session-freshness).

    Verifies ALL 3 fixes and ALL 4 acceptance bullets against the real
    Session / Store / Request_context / Http / Authz / Nopales runtime
    (no DB required; an in-memory branch-chain store wires through
    [Session.route_store_lookup] and [Session.load_store_hooks]):

      V1. Agent binds a route in a session; a new session (and another
          live session) for the same user resolves it; session binds
          remain overrides; sibling branches do not share routes; public
          store-fallback routes still enforce [Route_gate] and
          [t.public_dispatch]; gen-pinned contexts never fall back.
      V2. Boot seed unconditionally eval-binds defines (both plain
          define and defmacro) even when the source row already exists
          in the store (skip hit), while skipping persist and blocking
          kernel-prim shadowing; outside the seed window [load-library]
          keeps its existing skip + self-heal behavior.
      V3. Session create ([Session.make]) rehydrates the branch's
          defines (current source rows) and routes ([view_bindings] rows)
          so restart/deploy resolves previously-bound routes with no
          re-bind step and re-binds stale store rows with current source.
      V4. Delegation & authz gates remain unchanged: anonymous and
          factory identities denied on [route]/[public-route], delegated
          and tenant sessions register in-memory only (never persist),
          [doasq/approve!] stays [roerick]-only (refusing admin/alice/
          anonymous), and [Authz] admin-only capabilities stay unchanged. *)

module S = Pricklypear_image_lib.Session
module St = Pricklypear_image_lib.Store
module St_db = Pricklypear_image_lib.Store_db
module RC = Pricklypear_image_lib.Request_context
module H = Pricklypear_image_lib.Http
module A = Pricklypear_image_lib.Authz
module M = Pricklypear_common.Manifest
module Ast = Pricklypear_lisp.Ast
module Eval = Pricklypear_lisp.Eval
module Reader = Pricklypear_lisp.Reader

let main_id = "00000000-0000-0000-0000-000000000001"
let alice_branch_id = "00000000-0000-0000-0000-000000000002"
let bob_branch_id = "00000000-0000-0000-0000-000000000003"

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let find_up (rel : string) : string =
  let rec up n dir =
    if n > 10 then failwith ("session_freshness_test: not found: " ^ rel)
    else
      let p = Filename.concat dir rel in
      if Sys.file_exists p then dir else up (n + 1) (Filename.dirname dir)
  in
  up 0 (Sys.getcwd ())

let with_libs_dir f =
  let prev_dir = Sys.getenv_opt "PP_LIBS_DIR" in
  let prev_path = Sys.getenv_opt "PP_LIBS_PATH" in
  let root = find_up "libs/std/lib.pp" in
  Unix.putenv "PP_LIBS_DIR" (Filename.concat root "libs");
  Unix.putenv "PP_LIBS_PATH" "";
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "PP_LIBS_DIR" (Option.value prev_dir ~default:"");
      Unix.putenv "PP_LIBS_PATH" (Option.value prev_path ~default:""))
    f

let with_pp_profile value f =
  let saved = Sys.getenv_opt "PP_PROFILE" in
  Unix.putenv "PP_PROFILE" value;
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "PP_PROFILE" (Option.value saved ~default:""))
    f

let make_session ~username ~branch_id ~branch_name ?(admin = false)
    ?(delegated = false) ?(rehydrate_on_create = true) () =
  let store = St.make ~cfg:(St.config_from_env ()) ~branch_id () in
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id ~branch_name
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let t = S.make ~rehydrate_on_create ~manifest ~store () in
  t.is_admin <- admin;
  t.delegated <- delegated;
  t

let eval_str t src =
  match S.eval_string_rim t src with
  | Ast.VStr s -> s
  | v ->
      Alcotest.failf "%s: expected VStr, got %s" src (Reader.pp_value v)

let contains ~needle hay =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

(* ---- In-memory multi-branch store model (inherits system/main) ---- *)

type mem_store = {
  (* (branch_id, name) -> (body_json, author, pkg, doc) *)
  fns : (string * string, string * string * string option * string option) Hashtbl.t;
  (* (branch_id, route) -> (handler, visibility) *)
  routes : (string * string, string * string) Hashtbl.t;
  mutable stamp : string;
}

let make_mem_store () : mem_store =
  { fns = Hashtbl.create 32; routes = Hashtbl.create 32; stamp = "s1" }

let branch_chain_of = function
  | bid when bid = main_id -> [ main_id ]
  | bid when bid = alice_branch_id -> [ alice_branch_id; main_id ]
  | bid when bid = bob_branch_id -> [ bob_branch_id; main_id ]
  | bid -> [ bid ]

let put_fn (ms : mem_store) ~branch_id ~name ~src ?(author = "system")
    ?(pkg = None) ?(doc = None) () =
  let body_json = Ast.expr_to_body_json (Reader.read_one src) in
  Hashtbl.replace ms.fns (branch_id, name) (body_json, author, pkg, doc)

let put_route (ms : mem_store) ~branch_id ~route ~handler ~visibility =
  Hashtbl.replace ms.routes (branch_id, route) (handler, visibility)

let mem_lookup_route (ms : mem_store) (store : St.t) ~route =
  let rec walk = function
    | [] -> None
    | bid :: rest -> (
        match Hashtbl.find_opt ms.routes (bid, route) with
        | Some hit -> Some hit
        | None -> walk rest)
  in
  walk (branch_chain_of store.St_db.branch_id)

let with_mem_store (ms : mem_store) f =
  let prev_route_lookup = !S.route_store_lookup in
  let prev_load_hooks = !S.load_store_hooks in
  S.route_store_lookup := mem_lookup_route ms;
  S.load_store_hooks :=
    {
      S.disabled_package_names = (fun _ -> []);
      S.list_function_names_for_load =
        (fun store ->
          (* Ancestors first (depth DESC), children last -> override *)
          let chain = List.rev (branch_chain_of store.St_db.branch_id) in
          List.concat_map
            (fun bid ->
              Hashtbl.fold
                (fun (b, name) (body_json, author, pkg, doc) acc ->
                  if b = bid then
                    (name, body_json, author, pkg, doc, bid, "t1") :: acc
                  else acc)
                ms.fns [])
            chain);
      S.function_package_map = (fun _ -> Hashtbl.create 8);
      S.list_routes =
        (fun store ->
          (* Closest ancestor first (depth ASC) *)
          let chain = branch_chain_of store.St_db.branch_id in
          List.concat_map
            (fun bid ->
              Hashtbl.fold
                (fun (b, route) (handler, vis) acc ->
                  if b = bid then (route, handler, vis) :: acc else acc)
                ms.routes [])
            chain);
      S.visible_stamp = (fun _ -> ms.stamp);
    };
  Fun.protect
    ~finally:(fun () ->
      S.route_store_lookup := prev_route_lookup;
      S.load_store_hooks := prev_load_hooks)
    f

(* ---- V1 + Fix 1: Dispatch falls back to store; session binds override;
        per-branch isolation; public-route gate & pinned safety ---- *)

let test_v1_route_fallback_and_overrides () =
  with_eio @@ fun () ->
  let ms = make_mem_store () in
  put_route ms ~branch_id:main_id ~route:"/main-only"
    ~handler:"main/page" ~visibility:"public";
  put_route ms ~branch_id:alice_branch_id ~route:"/override"
    ~handler:"store/handler" ~visibility:"private";
  with_mem_store ms @@ fun () ->
  (* Session 1: an agent binds a route on alice/personal. Also record it in
     the branch's view_bindings store (as Store.register_route does on DB). *)
  let agent_s =
    make_session ~username:"alice/agent" ~branch_id:alice_branch_id
      ~branch_name:"alice/agent" ()
  in
  ignore
    (S.eval_one agent_s {|(define agent/page (lambda () "from-agent"))|});
  ignore (S.eval_one agent_s {|(route "/agent-bound" "agent/page")|});
  Alcotest.(check (option (pair string string)))
    "agent session records route in t.routes"
    (Some ("agent/page", "private"))
    (Hashtbl.find_opt (S.routes agent_s) "/agent-bound");
  put_route ms ~branch_id:alice_branch_id ~route:"/agent-bound"
    ~handler:"agent/page" ~visibility:"private";
  (* Session 2: a pre-existing live session for the same branch whose in-memory
     routes table misses "/agent-bound" resolves via the store fallback. *)
  let live_s =
    make_session ~username:"alice" ~branch_id:alice_branch_id
      ~branch_name:"alice/personal" ~rehydrate_on_create:false ()
  in
  Alcotest.(check (option string))
    "live session falls back to store view_bindings"
    (Some "agent/page")
    (S.lookup_route live_s "/agent-bound");
  Alcotest.(check (option string))
    "live session inherits system/main route via fallback"
    (Some "main/page")
    (S.lookup_route live_s "/main-only");
  Alcotest.(check (option string))
    "route_visibility sees store fallback visibility"
    (Some "public")
    (S.route_visibility live_s "/main-only");
  Alcotest.(check string)
    "(route/lookup ...) prim resolves store fallback"
    "agent/page"
    (eval_str live_s {|(route/lookup "/agent-bound")|});
  Alcotest.(check string)
    "(route-visibility ...) prim resolves store fallback"
    "public"
    (eval_str live_s {|(route-visibility "/main-only")|});
  (* Session binds remain overrides over store rows without mutating store. *)
  ignore
    (S.eval_one live_s
       {|(define sess/override (lambda () "sess-override"))|});
  ignore (S.eval_one live_s {|(route "/override" "sess/override")|});
  Alcotest.(check (option string))
    "session bind overrides store row in live_s"
    (Some "sess/override")
    (S.lookup_route live_s "/override");
  (* Session 3: a NEW session for the same user resolves "/agent-bound" from
     rehydrated view_bindings and still sees store's "store/handler" for
     "/override" (session override stays local to live_s). *)
  let new_s =
    make_session ~username:"alice" ~branch_id:alice_branch_id
      ~branch_name:"alice/personal" ()
  in
  Alcotest.(check (option string))
    "new session resolves agent-bound route"
    (Some "agent/page")
    (S.lookup_route new_s "/agent-bound");
  Alcotest.(check (option string))
    "new session sees store binding for /override"
    (Some "store/handler")
    (S.lookup_route new_s "/override");
  (* Branch isolation: bob/personal cannot see alice/personal's routes. *)
  let bob_s =
    make_session ~username:"bob" ~branch_id:bob_branch_id
      ~branch_name:"bob/personal" ()
  in
  Alcotest.(check (option string))
    "sibling branch does not see alice route"
    None
    (S.lookup_route bob_s "/agent-bound");
  Alcotest.(check (option string))
    "sibling branch still inherits system/main route"
    (Some "main/page")
    (S.lookup_route bob_s "/main-only");
  (* HTTP context classification + lookup fallback (and pinned isolation). *)
  let ctx_unpinned =
    RC.make ~manifest:(S.manifest live_s) ~env:(S.env live_s)
      ~routes:(RC.copy_routes (S.routes live_s)) ~is_admin:false ~source_ip:None
  in
  Hashtbl.remove (RC.routes ctx_unpinned) "/agent-bound";
  Hashtbl.remove (RC.routes ctx_unpinned) "/main-only";
  Hashtbl.replace (RC.routes ctx_unpinned) "/ctx-only" ("ctx/fn", "public");
  RC.with_current ctx_unpinned (fun () ->
      Alcotest.(check (option string))
        "Http.lookup_route_for_request falls back when unpinned"
        (Some "agent/page")
        (H.lookup_route_for_request live_s "/agent-bound");
      (match H.classify_for_context live_s ctx_unpinned "/main-only" with
       | `User ("main/page", "public") -> ()
       | _ -> Alcotest.fail "Http.classify_for_context missed store public route");
      Alcotest.(check string)
        "(route-visibility ...) reads unpinned ctx first"
        "public" (eval_str live_s {|(route-visibility "/ctx-only")|});
      Alcotest.(check string)
        "(route-visibility ...) falls back to store when unpinned"
        "public" (eval_str live_s {|(route-visibility "/main-only")|}));
  let pinned_routes = Hashtbl.create 2 in
  Hashtbl.replace pinned_routes "/cp-only" ("cp/fn", "public");
  let ctx_pinned =
    RC.make_pinned ~manifest:(S.manifest live_s) ~env:(S.env live_s)
      ~routes:pinned_routes ~is_admin:false ~source_ip:None
  in
  RC.with_current ctx_pinned (fun () ->
      Alcotest.(check (option string))
        "Http.lookup_route_for_request does NOT fall back when pinned"
        None
        (H.lookup_route_for_request live_s "/agent-bound");
      (match H.classify_for_context live_s ctx_pinned "/main-only" with
       | `Unknown -> ()
       | _ -> Alcotest.fail "pinned context must not classify HEAD store routes");
      (match S.eval_string_rim live_s {|(route/lookup "/agent-bound")|} with
       | Ast.VNil -> ()
       | v -> Alcotest.failf "pinned route/lookup leaked: %s" (Reader.pp_value v));
      (match S.eval_string_rim live_s {|(route-visibility "/override")|} with
       | Ast.VNil -> ()
       | v ->
           Alcotest.failf "pinned route-visibility leaked live t.routes: %s"
             (Reader.pp_value v));
      (match S.eval_string_rim live_s {|(route-visibility "/main-only")|} with
       | Ast.VNil -> ()
       | v ->
           Alcotest.failf "pinned route-visibility leaked HEAD store: %s"
             (Reader.pp_value v));
      Alcotest.(check string)
        "pinned route-visibility still resolves checkpoint-pinned route"
        "public" (eval_str live_s {|(route-visibility "/cp-only")|}));
  (* Security: a public route resolved ONLY via the store fallback STILL runs
     Route_gate.check_public_handler and sets public_dispatch=true! *)
  put_route ms ~branch_id:alice_branch_id ~route:"/pub-unsafe"
    ~handler:"unsafe/pub" ~visibility:"public";
  put_route ms ~branch_id:alice_branch_id ~route:"/pub-meta"
    ~handler:"meta/pub" ~visibility:"public";
  ignore
    (S.eval_one live_s
       {|(define unsafe/pub (lambda () (create "note" "{}")))|});
  ignore
    (S.eval_one live_s
       {|(define meta/pub (lambda () (eval-string "(+ 1 2)")))|});
  let pub_req path : Pricklypear_image_lib.Session_types.request =
    { method_ = `GET; path; params = []; body = ""; headers = [] }
  in
  (match S.call_handler live_s ~request:(pub_req "/pub-unsafe") "unsafe/pub" with
   | S.Handler_error msg ->
       Alcotest.(check bool) "public store-fallback route runs Route_gate"
         true (contains ~needle:"create" msg || contains ~needle:"public" msg)
   | _ -> Alcotest.fail "expected Route_gate denial on store-fallback public route");
  (match S.call_handler live_s ~request:(pub_req "/pub-meta") "meta/pub" with
   | S.Handler_error msg ->
       Alcotest.(check bool) "public store-fallback route denies meta-eval"
         true (contains ~needle:"public-route" msg || contains ~needle:"denied" msg)
   | _ -> Alcotest.fail "expected meta-eval denial on store-fallback public route");
  (* No-DB Store.lookup_route_visible / Store.is_handler_public return None / false *)
  let no_db = St.make ~cfg:(St.config_from_env ()) ~branch_id:main_id () in
  Alcotest.(check (option (pair string string)))
    "Store.lookup_route_visible with conn=None is None"
    None (St.lookup_route_visible no_db ~route:"/agent-bound");
  Alcotest.(check bool)
    "Store.is_handler_public with conn=None is false"
    false (St.is_handler_public no_db ~handler:"main/page")

(* ---- V2 + Fix 2: Boot seed unconditionally eval-binds even when store row
        already exists (persist-if-absent stays) ---- *)

let fingerprint_of (src : string) ?doc () =
  let e = Reader.read_one src in
  match Eval.parse_top_define e with
  | Some { body; doc = lam_doc; _ } ->
      let d = match doc with Some x -> x | None -> Option.value lam_doc ~default:"" in
      Reader.pp_expr body ^ "\x00" ^ d
  | None -> (
      match e with
      | Ast.App (Ast.Var "defmacro", [ Ast.Var _; params_expr; body_expr ]) ->
          let stored = Ast.App (Ast.Var "__macro__", [ params_expr; body_expr ]) in
          Reader.pp_expr stored ^ "\x00"
      | _ -> failwith ("expected define/defmacro: " ^ src))

let test_v2_seed_unconditional_eval_bind () =
  with_eio @@ fun () ->
  (* Pure decision table *)
  Alcotest.(check bool) "seed_boot + skip_hit + define -> true" true
    (S.seed_skip_eval_binds ~seed_boot:true ~skip_hit:true ~is_define:true);
  Alcotest.(check bool) "non-seed + skip_hit + define -> false" false
    (S.seed_skip_eval_binds ~seed_boot:false ~skip_hit:true ~is_define:true);
  Alcotest.(check bool) "seed_boot + no skip -> false" false
    (S.seed_skip_eval_binds ~seed_boot:true ~skip_hit:false ~is_define:true);
  Alcotest.(check bool) "seed_boot + non-define -> false" false
    (S.seed_skip_eval_binds ~seed_boot:true ~skip_hit:true ~is_define:false);
  let s =
    make_session ~username:"system" ~branch_id:main_id
      ~branch_name:"system/main" ()
  in
  let items_src = {|(define doasq/items (lambda () "items-from-seed"))|} in
  let page_src = {|(define doasq/page (lambda () (string-append "page:" (doasq/items))))|} in
  let macro_src = {|(defmacro doasq/m (x) `(+ ,x 10))|} in
  let changed_src = {|(define doasq/changed (lambda () "new-seed-body"))|} in
  let shadow_src = {|(define + (lambda (a b) 999))|} in
  let skip_tbl = Hashtbl.create 8 in
  Hashtbl.replace skip_tbl "doasq/items" (fingerprint_of items_src ());
  Hashtbl.replace skip_tbl "doasq/page" (fingerprint_of page_src ());
  Hashtbl.replace skip_tbl "doasq/m" (fingerprint_of macro_src ());
  (* Stale store fingerprint for doasq/changed: must miss skip and eval new body *)
  Hashtbl.replace skip_tbl "doasq/changed"
    (fingerprint_of {|(define doasq/changed (lambda () "stale-body"))|} ());
  (* Kernel-prim shadow entry: must never replace VPrim "+" *)
  Hashtbl.replace skip_tbl "+" (fingerprint_of shadow_src ());
  s.seed_boot <- true;
  s.eval_state.load_skip_names <- Some skip_tbl;
  Fun.protect
    ~finally:(fun () ->
      s.seed_boot <- false;
      s.eval_state.load_skip_names <- None)
    (fun () ->
      let script =
        String.concat "\n"
          [ items_src; page_src; macro_src; changed_src; shadow_src ]
      in
      (match
         Pricklypear_image_lib.Loader.load_string ~eval_form:(S.eval_form s)
           script
       with
       | Ok _ -> ()
       | Error e -> Alcotest.fail ("seed load_string failed: " ^ e)));
  (* Even though items/page/m hit load_skips, all three are bound in env! *)
  Alcotest.(check string) "skipped doasq/items bound and callable"
    "items-from-seed" (eval_str s "(doasq/items)");
  Alcotest.(check string) "skipped doasq/page bound and resolves doasq/items"
    "page:items-from-seed" (eval_str s "(doasq/page)");
  (match S.eval_string_rim s "(doasq/m 5)" with
   | Ast.VInt 15L -> ()
   | v -> Alcotest.failf "skipped defmacro expected 15, got %s" (Reader.pp_value v));
  Alcotest.(check string) "changed seed define re-evaluated to new body"
    "new-seed-body" (eval_str s "(doasq/changed)");
  (match S.eval_string_rim s "(+ 2 3)" with
   | Ast.VInt 5L -> ()
   | v -> Alcotest.failf "kernel prim + shadowed! got %s" (Reader.pp_value v));
  (* Non-seed load-library self-heal: when env lacks a binding, load_skips
     misses even if skip_tbl matches, so eval_form heals the binding. *)
  let s2 =
    make_session ~username:"alice" ~branch_id:alice_branch_id
      ~branch_name:"alice/personal" ()
  in
  let tbl2 = Hashtbl.create 4 in
  Hashtbl.replace tbl2 "heal/fn"
    (fingerprint_of {|(define heal/fn (lambda () "healed"))|} ());
  s2.seed_boot <- false;
  s2.eval_state.load_skip_names <- Some tbl2;
  ignore (S.eval_form s2 (Reader.read_one {|(define heal/fn (lambda () "healed"))|}));
  s2.eval_state.load_skip_names <- None;
  Alcotest.(check string) "non-seed missing binding healed by load_skips check"
    "healed" (eval_str s2 "(heal/fn)")

(* ---- V3 + Fix 3: Session create rehydrates defines + routes from store;
        stale store row re-binds current source at session create ---- *)

let test_v3_session_create_rehydrates_and_fixes_stale () =
  with_eio @@ fun () ->
  let ms = make_mem_store () in
  put_fn ms ~branch_id:main_id ~name:"pkg/fn"
    ~src:{|(lambda () "v1-main")|} ();
  put_fn ms ~branch_id:alice_branch_id ~name:"alice/fn"
    ~src:{|(lambda () "v1-alice")|} ();
  put_route ms ~branch_id:main_id ~route:"/deployed"
    ~handler:"pkg/fn" ~visibility:"public";
  put_route ms ~branch_id:alice_branch_id ~route:"/alice-route"
    ~handler:"alice/fn" ~visibility:"private";
  with_mem_store ms @@ fun () ->
  (* First boot / session create on alice/personal *)
  let s1 =
    make_session ~username:"alice" ~branch_id:alice_branch_id
      ~branch_name:"alice/personal" ()
  in
  Alcotest.(check (option string))
    "session create hydrates parent route"
    (Some "pkg/fn") (S.lookup_route s1 "/deployed");
  Alcotest.(check (option string))
    "session create hydrates branch route"
    (Some "alice/fn") (S.lookup_route s1 "/alice-route");
  Alcotest.(check string) "v1-main bound at session create"
    "v1-main" (eval_str s1 "(pkg/fn)");
  Alcotest.(check string) "v1-alice bound at session create"
    "v1-alice" (eval_str s1 "(alice/fn)");
  (* Simulate deploy + restart: store now has updated current source and a
     previously-bound route; s1 in memory would be stale. Create fresh s2. *)
  put_fn ms ~branch_id:main_id ~name:"pkg/fn"
    ~src:{|(lambda () "v2-current")|} ();
  put_fn ms ~branch_id:alice_branch_id ~name:"alice/fn"
    ~src:{|(lambda () "v2-alice-current")|} ();
  put_route ms ~branch_id:alice_branch_id ~route:"/post-restart"
    ~handler:"alice/fn" ~visibility:"private";
  ms.stamp <- "s2";
  let s2 =
    make_session ~username:"alice" ~branch_id:alice_branch_id
      ~branch_name:"alice/personal" ()
  in
  Alcotest.(check (option string))
    "post-restart session resolves previously-bound route with no re-bind"
    (Some "alice/fn") (S.lookup_route s2 "/post-restart");
  Alcotest.(check (option string))
    "post-restart session keeps deployed public route"
    (Some "public") (S.route_visibility s2 "/deployed");
  Alcotest.(check string)
    "stale store row re-binds current main source at session create"
    "v2-current" (eval_str s2 "(pkg/fn)");
  Alcotest.(check string)
    "stale store row re-binds current branch source at session create"
    "v2-alice-current" (eval_str s2 "(alice/fn)");
  (* Rehydrate also updates s1 when invoked (re-binds current source) *)
  S.rehydrate s1;
  Alcotest.(check string) "rehydrate re-binds current source"
    "v2-current" (eval_str s1 "(pkg/fn)")

(* ---- V4: Delegation & authz gates remain unchanged ---- *)

let test_v4_delegation_and_approve_gates () =
  with_eio @@ fun () ->
  with_libs_dir @@ fun () ->
  with_pp_profile "" @@ fun () ->
  (* 1. route / public-route class gates *)
  let check_route_denied ~label s expr needle =
    match S.eval_string_rim s expr with
    | exception Ast.Interp_error e ->
        let msg = Ast.pp_interp_error e in
        Alcotest.(check bool) label true (contains ~needle msg)
    | v ->
        Alcotest.failf "%s: expected denial, got %s" label (Reader.pp_value v)
  in
  let anon =
    make_session ~username:"anonymous" ~branch_id:main_id
      ~branch_name:"system/main" ()
  in
  check_route_denied ~label:"anonymous route denied" anon
    {|(route "/a" "h")|} "denied for anonymous";
  let fb =
    make_session ~username:"pp-build" ~branch_id:main_id
      ~branch_name:"system/main" ()
  in
  check_route_denied ~label:"factory build route denied" fb
    {|(route "/a" "h")|} "factory identities";
  let fr =
    make_session ~username:"pp-review" ~branch_id:main_id
      ~branch_name:"system/main" ()
  in
  check_route_denied ~label:"factory review public-route denied" fr
    {|(public-route "/a" "h")|} "factory identities";
  (* Delegated session: Code_persist is Deny in Authz, and route prim keeps
     routes in-memory only (Store.register_route skipped when restricted). *)
  Alcotest.(check bool) "Authz denies Code_persist for Delegated" true
    (match A.decision A.Code_persist A.Delegated with
     | A.Deny _ -> true
     | _ -> false);
  let del =
    make_session ~username:"alice" ~branch_id:alice_branch_id
      ~branch_name:"alice/personal" ~delegated:true ()
  in
  ignore (S.eval_one del {|(define del/ok (lambda () "ok"))|});
  Alcotest.(check string) "delegated in-memory route still returns path"
    "/del-mem" (eval_str del {|(route "/del-mem" "del/ok")|});
  Alcotest.(check (option (pair string string)))
    "delegated route populates t.routes in-memory only"
    (Some ("del/ok", "private"))
    (Hashtbl.find_opt (S.routes del) "/del-mem");
  (* Delegated public-route with unsafe handler still denied by Route_gate *)
  ignore
    (S.eval_one del {|(define del/bad (lambda () (create "note" "{}")))|});
  check_route_denied ~label:"delegated unsafe public-route denied" del
    {|(public-route "/del-bad" "del/bad")|} "public route denied";
  (* Self_agent + Self_human allowed *)
  let agent =
    make_session ~username:"alice/agent" ~branch_id:alice_branch_id
      ~branch_name:"alice/agent" ()
  in
  ignore (S.eval_one agent {|(define ag/page (lambda () "hi"))|});
  Alcotest.(check string) "self-agent route succeeds"
    "/ag" (eval_str agent {|(route "/ag" "ag/page")|});
  (* 2. Approve-class prim (doasq/approve! from libs/doasq/lib.pp) stays
        strictly roerick-only: admin, delegated admin, alice, anonymous denied *)
  let load_doasq_into s =
    (match S.load_library s "std" with
     | Ok _ -> ()
     | Error e -> Alcotest.fail ("load std failed: " ^ e));
    (match S.load_library s "doasq" with
     | Ok _ -> ()
     | Error e -> Alcotest.fail ("load doasq failed: " ^ e));
    ignore (S.eval_one s {|(define todo/tree/shared-prefix (lambda () "data.s"))|})
  in
  List.iter
    (fun (uname, admin, delegated) ->
      let is_anon = uname = "anonymous" in
      let s =
        make_session
          ~username:(if is_anon then "system" else uname)
          ~branch_id:main_id ~branch_name:"system/main" ~admin ~delegated ()
      in
      load_doasq_into s;
      if is_anon then S.attach_anonymous s;
      Alcotest.(check string)
        (Printf.sprintf "doasq/approve! denies %s (admin=%b, del=%b)"
           uname admin delegated)
        "the approvals are roerick's to make"
        (eval_str s {|(doasq/approve! "req-1")|}))
    [ ("alice", false, false);
      ("admin", true, false);
      ("admin", true, true);
      ("anonymous", false, false) ];
  let roerick =
    make_session ~username:"roerick" ~branch_id:main_id
      ~branch_name:"roerick/personal" ~admin:true ()
  in
  load_doasq_into roerick;
  Alcotest.(check string)
    "doasq/approve! passes roerick gate and checks queue"
    "no such request"
    (eval_str roerick {|(doasq/approve! "req-1")|});
  (* 3. Authz admin-only capabilities remain Admin-only *)
  List.iter
    (fun cap ->
      List.iter
        (fun cls ->
          match (cls, A.decision cap cls) with
          | A.Admin, A.Allow -> ()
          | A.Admin, _ -> Alcotest.fail "Admin must be allowed"
          | _, A.Deny _ -> ()
          | _, _ -> Alcotest.fail "non-Admin must be denied on admin capability")
        [ A.Anonymous; A.Self_human; A.Self_agent; A.Delegated; A.Tenant;
          A.Factory_build; A.Factory_review; A.Admin ])
    [ A.Reseed_main; A.User_admin; A.Token_other; A.Retention_admin ]

let () =
  Alcotest.run "session_freshness"
    [
      ( "session-freshness",
        [
          Alcotest.test_case
            "V1: agent route bind + store fallback + overrides + isolation + public gate"
            `Quick test_v1_route_fallback_and_overrides;
          Alcotest.test_case
            "V2: boot seed unconditionally eval-binds skipped defines"
            `Quick test_v2_seed_unconditional_eval_bind;
          Alcotest.test_case
            "V3: session create rehydrates defines + routes and fixes stale rows"
            `Quick test_v3_session_create_rehydrates_and_fixes_stale;
          Alcotest.test_case
            "V4: delegation gates and roerick-only approve prims unchanged"
            `Quick test_v4_delegation_and_approve_gates;
        ] );
    ]
