(* face hosts (auth.branch-faces) + origin-authenticated-verbs:
   - {face}.{user}.{base} host grammar (closed reserved set: agent, dev)
   - ?at=<cp-name> query parsing + XSS-safe stub / checkpoint-missing HTML
   - private-path confinement matrix (Host_garden + Host_userbranch verbatim)
   - pure read ?at=<cp-name> gen-pinned lens via Session.build_at_gen_context
     (function bodies at checkpoint vs head, added-after absent, removed-after
      present, route visibility/handler at checkpoint, kernel-prim shadow
      blocked, live session env & routes unmutated)
   - origin-authenticated-verbs same_origin_ok predicate *)

module H = Pricklypear_image_lib.Http_core
module S = Pricklypear_image_lib.Session
module RC = Pricklypear_image_lib.Request_context
module CP = Pricklypear_image_lib.Store_checkpoints
module M = Pricklypear_common.Manifest
module Ast = Pricklypear_lisp.Ast

let main_id = "00000000-0000-0000-0000-000000000001"

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let with_base_domain base f =
  let had = Sys.getenv_opt "PP_BASE_DOMAIN" in
  let () =
    match base with
    | Some b -> Unix.putenv "PP_BASE_DOMAIN" b
    | None -> Unix.putenv "PP_BASE_DOMAIN" "" in
  Fun.protect
    ~finally:(fun () ->
      match had with
      | Some v -> Unix.putenv "PP_BASE_DOMAIN" v
      | None -> Unix.putenv "PP_BASE_DOMAIN" "")
    f

let headers h = [ ("host", h) ]

let is_garden n = function
  | H.Host_garden g -> String.equal g n
  | _ -> false

let is_userbranch u f = function
  | H.Host_userbranch (a, b) -> String.equal a u && String.equal b f
  | _ -> false

let contains ~needle hay =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

let test_grammar () =
  with_base_domain (Some "example.com") (fun () ->
      Alcotest.(check bool) "garden unchanged" true
        (is_garden "alice" (H.classify_host (headers "alice.example.com")));
      Alcotest.(check bool) "apex" true
        (match H.classify_host (headers "example.com") with
         | H.Host_apex -> true
         | _ -> false);
      Alcotest.(check bool) "agent face parses" true
        (is_userbranch "alice" "agent"
           (H.classify_host (headers "agent.alice.example.com")));
      Alcotest.(check bool) "dev face parses" true
        (is_userbranch "alice" "dev"
           (H.classify_host (headers "dev.alice.example.com")));
      Alcotest.(check bool) "unreserved label unknown" true
        (match H.classify_host (headers "evil.alice.example.com") with
         | H.Host_unknown -> true
         | _ -> false);
      Alcotest.(check bool) "three labels unknown" true
        (match H.classify_host (headers "x.y.alice.example.com") with
         | H.Host_unknown -> true
         | _ -> false);
      Alcotest.(check bool) "bad username unknown" true
        (match H.classify_host (headers "agent.bad_.example.com") with
         | H.Host_unknown -> true
         | _ -> false));
  with_base_domain None (fun () ->
      Alcotest.(check bool) "legacy when base unset" true
        (match H.classify_host (headers "agent.alice.example.com") with
         | H.Host_legacy -> true
         | _ -> false))

let test_at_param_and_pages () =
  Alcotest.(check (option string)) "no query -> None" None
    (H.face_at_param "/page");
  Alcotest.(check (option string)) "empty ?at= -> None" None
    (H.face_at_param "/page?at=");
  Alcotest.(check (option string)) "valid ?at=cp-1" (Some "before-lens-rework")
    (H.face_at_param "/page?foo=1&at=before-lens-rework&bar=2");
  Alcotest.(check (option string)) "trimmed ?at=" (Some "cp-2")
    (H.face_at_param "/?at=%20cp-2%20");
  let stub = H.face_stub_html "alice/agent" in
  Alcotest.(check bool) "stub mentions branch ref" true
    (contains ~needle:"alice/agent is not on the image yet" stub);
  let missing =
    H.face_checkpoint_missing_html ~branch_ref:"alice/agent"
      ~cp_name:"<script>alert(1)</script>"
  in
  Alcotest.(check bool) "missing checkpoint escapes HTML" false
    (contains ~needle:"<script>" missing);
  Alcotest.(check bool) "missing checkpoint mentions branch" true
    (contains ~needle:"alice/agent" missing)

let test_private_confinement () =
  let base = Some "example.com" in
  let check msg expect ~host_mode ~path_private ~username =
    Alcotest.(check bool) msg expect
      (H.face_private_mismatch ~host_mode ~base_domain:base ~path_private
         ~username)
  in
  (* Owner browsing own face or garden -> allowed *)
  check "owner on own agent face private path passes" false
    ~host_mode:(H.Host_userbranch ("alice", "agent")) ~path_private:true
    ~username:"alice";
  check "owner on own dev face private path passes" false
    ~host_mode:(H.Host_userbranch ("alice", "dev")) ~path_private:true
    ~username:"alice";
  check "owner on own garden private path passes" false
    ~host_mode:(H.Host_garden "alice") ~path_private:true ~username:"alice";
  (* Logged-in non-owner on private path -> bounced (mismatch = true) *)
  check "bob on alice agent face private path bounced" true
    ~host_mode:(H.Host_userbranch ("alice", "agent")) ~path_private:true
    ~username:"bob";
  check "bob on alice dev face private path bounced" true
    ~host_mode:(H.Host_userbranch ("alice", "dev")) ~path_private:true
    ~username:"bob";
  check "bob on alice garden private path bounced" true
    ~host_mode:(H.Host_garden "alice") ~path_private:true ~username:"bob";
  (* Public routes on a face -> allowed for visitor and anonymous *)
  check "bob on alice agent face public route passes" false
    ~host_mode:(H.Host_userbranch ("alice", "agent")) ~path_private:false
    ~username:"bob";
  check "anonymous on alice agent face public route passes" false
    ~host_mode:(H.Host_userbranch ("alice", "agent")) ~path_private:false
    ~username:"anonymous";
  (* Unknown host when PP_BASE_DOMAIN set -> rejected *)
  check "unknown host rejected when base domain set" true
    ~host_mode:H.Host_unknown ~path_private:false ~username:"alice"

let make_no_db_session ~username ~branch_name =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id ~branch_name
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

let expr_json_of_src (src : string) : string =
  Yojson.Safe.to_string (Ast.expr_to_json (Pricklypear_lisp.Reader.read_one src))

let fn_pin ~name ~src ~author : CP.pin_row =
  let body_json = expr_json_of_src src in
  let payload =
    Printf.sprintf {|{"v":1,"kind":"fn","author":"%s","body":%s}|} author
      body_json
  in
  { CP.p_kind = "fn"; p_name = name; p_hash = "h-" ^ name; p_payload = payload }

let route_pin ~route ~handler ~visibility : CP.pin_row =
  let payload =
    Printf.sprintf
      {|{"v":1,"kind":"route","body":{"route":"%s","handler":"%s","visibility":"%s"}}|}
      route handler visibility
  in
  {
    CP.p_kind = "route";
    p_name = route;
    p_hash = "hr-" ^ route;
    p_payload = payload;
  }

let test_at_gen_checkpoint_rendering () =
  with_eio (fun () ->
      let session =
        make_no_db_session ~username:"alice" ~branch_name:"alice/agent"
      in
      (* Put HEAD bindings and routes directly on the live session. *)
      ignore
        (S.eval_one session
           "(define demo/page (lambda () \"HEAD-v2\"))");
      ignore
        (S.eval_one session
           "(define demo/only-at-head (lambda () \"after-cp\"))");
      Hashtbl.replace (S.routes session) "/demo" ("demo/page", "public");
      Hashtbl.replace (S.routes session) "/head-only"
        ("demo/only-at-head", "public");
      Hashtbl.replace (S.routes session) "/secret" ("demo/page", "public");

      (* Parent branch (system/main) has an inherited helper and route. *)
      let parent_defs =
        [
          ( "demo/inherited",
            expr_json_of_src "(lambda () \"from-main\")",
            "system" );
        ]
      in
      let parent_routes = [ ("/base", "demo/inherited", "public") ] in

      (* Checkpoint cp1 captured BEFORE head rewrote demo/page, added
         demo/only-at-head, removed demo/removed-later, and opened /secret.
         Also includes:
         - /old-pub (public at cp1, REMOVED at HEAD) pointing to a handler that
           invokes WriteDb (create): MUST still trigger Route_gate under cp_ctx!
         - demo/calls-head (calling demo/only-at-head, which exists on HEAD
           only): MUST fail unbound under pinned cp_ctx, never healing HEAD! *)
      let cp_pins =
        [
          fn_pin ~name:"demo/page" ~src:"(lambda () \"CP1-v1\")" ~author:"alice";
          fn_pin ~name:"demo/removed-later"
            ~src:"(lambda () \"existed-at-cp1\")" ~author:"alice";
          fn_pin ~name:"demo/old-pub-write"
            ~src:"(lambda () (create \"item\" \"{}\"))" ~author:"alice";
          fn_pin ~name:"demo/calls-head"
            ~src:"(lambda () (demo/only-at-head))" ~author:"alice";
          (* Attempt to shadow a kernel prim in a checkpoint pin — must be ignored! *)
          fn_pin ~name:"+" ~src:"(lambda (a b) 999)" ~author:"alice";
          route_pin ~route:"/demo" ~handler:"demo/page" ~visibility:"public";
          route_pin ~route:"/old-pub" ~handler:"demo/old-pub-write"
            ~visibility:"public";
          route_pin ~route:"/secret" ~handler:"demo/page" ~visibility:"private";
        ]
      in

      let cp_ctx =
        S.build_at_gen_context session ~parent_defs ~parent_routes ~cp_pins
          ~source_ip:(Some "127.0.0.1") ()
      in
      Alcotest.(check bool) "cp_ctx is marked pinned" true
        (RC.is_pinned cp_ctx);

      (* 1. Inside cp_ctx, /demo evaluates to CP1-v1 (differing from head HEAD-v2). *)
      RC.with_current cp_ctx (fun () ->
          (match S.call_handler session "demo/page" with
           | S.Handler_ok (Ast.VStr s) ->
               Alcotest.(check string) "checkpoint handler renders CP1-v1"
                 "CP1-v1" s
           | _ -> Alcotest.fail "expected Handler_ok CP1-v1");
          (* Inherited parent binding still resolves. *)
          (match S.call_handler session "demo/inherited" with
           | S.Handler_ok (Ast.VStr s) ->
               Alcotest.(check string) "parent binding inherited" "from-main" s
           | _ -> Alcotest.fail "expected inherited binding");
          (* Binding removed after cp1 still resolves at cp1. *)
          (match S.call_handler session "demo/removed-later" with
           | S.Handler_ok (Ast.VStr s) ->
               Alcotest.(check string) "removed-later binding present at cp1"
                 "existed-at-cp1" s
           | _ -> Alcotest.fail "expected demo/removed-later at cp1");
          (* Binding added after cp1 is ABSENT at cp1. *)
          (match S.call_handler session "demo/only-at-head" with
           | S.Handler_unbound -> ()
           | _ -> Alcotest.fail "head-only binding must be unbound at cp1");
          (* Finding 1 regression: /old-pub was public at cp1 (not in live HEAD
             t.routes at all), so call_handler MUST read Request_context.routes
             and reject its WriteDb handler via Route_gate! *)
          (match S.call_handler session "demo/old-pub-write" with
           | S.Handler_error msg ->
               Alcotest.(check bool)
                 "checkpoint-public route gated by Route_gate" true
                 (contains ~needle:"denied" (String.lowercase_ascii msg)
                  || contains ~needle:"public" (String.lowercase_ascii msg)
                  || contains ~needle:"write" (String.lowercase_ascii msg))
           | S.Handler_ok v ->
               Alcotest.fail
                 ("checkpoint-public WriteDb handler bypassed gate: "
                  ^ Pricklypear_lisp.Reader.pp_value v)
           | _ -> Alcotest.fail "expected Handler_error from Route_gate");
          (* Finding 2 regression: cp1 handler calling a HEAD-only helper MUST
             stay unbound — heal_unbound_binding must NOT leak live HEAD env! *)
          (match S.call_handler session "demo/calls-head" with
           | S.Handler_error msg ->
               Alcotest.(check bool) "pinned ctx rejects HEAD-only callee" true
                 (contains ~needle:"demo/only-at-head" msg)
           | S.Handler_ok v ->
               Alcotest.fail
                 ("pinned ctx leaked HEAD binding via heal_unbound_binding: "
                  ^ Pricklypear_lisp.Reader.pp_value v)
           | _ -> Alcotest.fail "expected Handler_error for unbound HEAD callee");
          (* Kernel prim '+' could NOT be shadowed by cp_pins. *)
          let sum =
            Pricklypear_image_lib.Control_rim.run
              ~prims:session.S.eval_state.prims (fun () ->
                Pricklypear_lisp.Eval.eval
                  ~budget:(Pricklypear_lisp.Eval.make_budget ())
                  ~prims:Pricklypear_lisp.Eval.empty_prims (RC.env cp_ctx)
                  (Pricklypear_lisp.Reader.read_one "(+ 2 3)"))
          in
          Alcotest.(check string) "kernel prim + unshadowed" "5"
            (Pricklypear_lisp.Reader.pp_value sum));

      (* 2. Route classification at cp1 reflects cp1 visibility & existence. *)
      let cp_routes = RC.routes cp_ctx in
      Alcotest.(check bool) "/demo public at cp1" true
        (H.classify_path_with_routes cp_routes "/demo"
         = `User ("demo/page", "public"));
      Alcotest.(check bool) "/secret stays private at cp1 despite head public"
        true
        (H.classify_path_with_routes cp_routes "/secret"
         = `User ("demo/page", "private"));
      Alcotest.(check bool) "/head-only absent (Unknown) at cp1" true
        (H.classify_path_with_routes cp_routes "/head-only" = `Unknown);
      Alcotest.(check bool) "/base inherited from parent" true
        (H.classify_path_with_routes cp_routes "/base"
         = `User ("demo/inherited", "public"));

      (* 3. Pure read guarantee: live HEAD session env and routes are UNMUTATED! *)
      (match S.call_handler session "demo/page" with
       | S.Handler_ok (Ast.VStr s) ->
           Alcotest.(check string) "live head still renders HEAD-v2" "HEAD-v2" s
       | _ -> Alcotest.fail "live head handler corrupted");
      Alcotest.(check bool) "live head route /head-only still intact" true
        (Hashtbl.mem (S.routes session) "/head-only"))

let test_same_origin () =
  let check name expect hdrs =
    Alcotest.(check bool) name expect (H.same_origin_ok hdrs)
  in
  check "same-origin passes" true
    [ ("host", "agent.alice.example.com");
      ("origin", "https://agent.alice.example.com") ];
  check "cross-origin rejected" false
    [ ("host", "agent.alice.example.com"); ("origin", "https://evil.example") ];
  check "no origin and no referer rejected" false
    [ ("host", "agent.alice.example.com") ];
  check "referer fallback same-host passes" true
    [ ("host", "agent.alice.example.com");
      ("referer", "https://agent.alice.example.com/page") ];
  check "port stripped both sides" true
    [ ("host", "127.0.0.1:18080"); ("origin", "http://127.0.0.1:18080") ];
  check "host case-insensitive" true
    [ ("host", "Agent.Alice.Example.com");
      ("origin", "https://agent.alice.example.com") ];
  check "null origin rejected" false
    [ ("host", "agent.alice.example.com"); ("origin", "null") ]

let () =
  Alcotest.run "face-hosts"
    [
      ( "grammar",
        [
          Alcotest.test_case "reserved-label grammar" `Quick test_grammar;
          Alcotest.test_case "?at= param and HTML pages" `Quick
            test_at_param_and_pages;
        ] );
      ( "confinement",
        [
          Alcotest.test_case "private-path face & garden confinement" `Quick
            test_private_confinement;
        ] );
      ( "gen-pinned",
        [
          Alcotest.test_case "?at=<cp-name> pure-read checkpoint rendering"
            `Quick test_at_gen_checkpoint_rendering;
        ] );
      ( "origin",
        [
          Alcotest.test_case "origin-authenticated verbs" `Quick
            test_same_origin;
        ] );
    ]
