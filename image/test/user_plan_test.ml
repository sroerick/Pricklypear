(** Behavioral unit tests for borge/multi-user.borg#multi-user/user-plan.

    Loads the REAL libs/std, libs/html, and libs/plan packages through
    Loader.load_string into a Nopales interpreter backed by an in-memory
    multi-user store/space simulation that enforces:
      - post-013 per-author confinement: rows are visible ONLY to their
        author UNLESS their type was admitted to an open space;
      - admin-only space-admit (matching kernel_admin on real space-admit);
      - real DB author attribution via rows-author.

    Verifies:
      1. (deftype 'user-plan 'username 'body 'updated_at) and /plan, /plans,
         /profile routes register cleanly on load.
      2. Pre-seeded admission (migration 054): two non-admin users (alice,
         bob) write and read each other's plans with no admin intervention.
      3. Non-admin-first retry recovery: when space-admit fails for a
         non-admin first writer creating "user-plans", a later admin write
         still attempts space-admit (never poisoned by space-exists?) and
         restores cross-user visibility.
      4. Author-spoofing rejection: bob forging a user-plan row claiming
         username="alice" is ignored by (plan-of "alice"), (plan-list), and
         GET /u/alice because rows-author enforces author = fields.username.
      5. HTML rendering: GET /u/alice renders plan + updated_at with single
         HTML escaping (no double-escaping), empty plan shows the friendly
         placeholder, and /plans links to /u/alice. *)

open Pricklypear_lisp.Ast

let contains_sub hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  m = 0 || go 0

let find_up rel =
  let rec up n dir =
    if n > 10 then failwith ("user_plan_test: not found: " ^ rel)
    else
      let p = Filename.concat dir rel in
      if Sys.file_exists p then dir else up (n + 1) (Filename.dirname dir)
  in
  up 0 (Sys.getcwd ())

let real_libs_dir () =
  Filename.concat (find_up "libs/plan/lib.pp") "libs"

let drop_package_form src =
  src
  |> Pricklypear_image_lib.Loader.strip_line_comments
  |> Pricklypear_lisp.Reader.read_all
  |> List.filter (function App (Var "package", _) -> false | _ -> true)
  |> List.map Pricklypear_lisp.Reader.pp_expr
  |> String.concat "\n"

type row = {
  id : string;
  type_name : string;
  author : string;
  space : string option;
  mutable fields : string;
}

type harness = {
  prims : Pricklypear_image_lib.Primitives.t;
  env : Pricklypear_lisp.Ast.env;
  whoami : string ref;
  is_admin : bool ref;
  req_method : string ref;
  req_path : string ref;
  req_params : (string * string) list ref;
  types : (string, string list) Hashtbl.t;
  routes : (string, string) Hashtbl.t;
  open_spaces : (string, bool) Hashtbl.t;
  admitted : (string, string) Hashtbl.t;
  rows : row list ref;
  next_id : int ref;
}

let make_harness ?(preseed_space = true) () =
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  let env = Pricklypear_lisp.Env.create () in
  let whoami = ref "alice" in
  let is_admin = ref false in
  let req_method = ref "GET" in
  let req_path = ref "/plan" in
  let req_params = ref [] in
  let types = Hashtbl.create 8 in
  let routes = Hashtbl.create 8 in
  let open_spaces = Hashtbl.create 8 in
  let admitted = Hashtbl.create 8 in
  if preseed_space then (
    (* Mirrors migration 054_type_schema_vers.sql seed *)
    Hashtbl.replace open_spaces "user-plans" true;
    Hashtbl.replace admitted "user-plan" "user-plans");
  let rows = ref [] in
  let next_id = ref 0 in
  let str_arg = function
    | VStr s | VSymbol s -> s
    | v -> Pricklypear_lisp.Reader.pp_value v
  in
  let visible_rows type_name =
    let caller = !whoami in
    let visible r =
      r.type_name = type_name
      && (r.author = caller
          ||
          match r.space with
          | Some sp ->
              caller <> "anonymous"
              && Option.value ~default:false
                   (Hashtbl.find_opt open_spaces sp)
          | None -> false)
    in
    List.filter visible !rows
  in
  let reg name fn =
    Pricklypear_image_lib.Primitives.register_sync prims name fn
  in
  reg "whoami" (fun _ -> VStr !whoami);
  reg "request-method" (fun _ -> VStr !req_method);
  reg "request-path" (fun _ -> VStr !req_path);
  reg "request-param" (fun args ->
      match args with
      | [ k ] -> (
          match List.assoc_opt (str_arg k) !req_params with
          | Some v -> VStr v
          | None -> VStr "")
      | _ -> VStr "");
  reg "hx-request?" (fun _ -> VBool false);
  reg "render-html" (fun args ->
      match args with [ v ] -> VStr (str_arg v) | _ -> VStr "");
  reg "redirect" (fun args ->
      match args with [ v ] -> VStr ("REDIRECT:" ^ str_arg v) | _ -> VStr "");
  reg "deftype" (fun args ->
      match args with
      | t :: fs ->
          let tname = str_arg t in
          Hashtbl.replace types tname (List.map str_arg fs);
          VStr ("defined type " ^ tname)
      | [] -> VNil);
  reg "route" (fun args ->
      match args with
      | [ p; h ] ->
          let path = str_arg p in
          Hashtbl.replace routes path (str_arg h);
          VStr path
      | _ -> VNil);
  reg "space-exists?" (fun args ->
      match args with
      | [ s ] -> VBool (Hashtbl.mem open_spaces (str_arg s))
      | _ -> VBool false);
  reg "space-create" (fun args ->
      match args with
      | [ s; mode ] ->
          let sp = str_arg s in
          let is_open = str_arg mode = "open" in
          Hashtbl.replace open_spaces sp is_open;
          VStr sp
      | [ s ] ->
          let sp = str_arg s in
          Hashtbl.replace open_spaces sp false;
          VStr sp
      | _ -> VNil);
  (* Real kernel_admin enforcement: non-admin space-admit raises Prim_error *)
  reg "space-admit" (fun args ->
      if not !is_admin then
        raise
          (Interp_error
             (Prim_error ("space-admit", "requires admin", "denied")))
      else
        match args with
        | [ ty; sp ] ->
            Hashtbl.replace admitted (str_arg ty) (str_arg sp);
            VStr "ok"
        | _ -> VNil);
  reg "create" (fun args ->
      match args with
      | [ ty; fields_v ] ->
          let type_name = str_arg ty in
          incr next_id;
          let id = Printf.sprintf "row-%d" !next_id in
          let space = Hashtbl.find_opt admitted type_name in
          let r =
            { id
            ; type_name
            ; author = !whoami
            ; space
            ; fields = str_arg fields_v
            }
          in
          rows := !rows @ [ r ];
          VStr id
      | _ -> VNil);
  reg "update" (fun args ->
      match args with
      | [ ty; id_v; fields_v ] ->
          let type_name = str_arg ty in
          let id = str_arg id_v in
          let fields = str_arg fields_v in
          (match
             List.find_opt
               (fun r -> r.type_name = type_name && r.id = id)
               !rows
           with
           | Some r ->
               r.fields <- fields;
               VStr id
           | None -> VNil)
      | _ -> VNil);
  reg "rows" (fun args ->
      match args with
      | ty :: _ ->
          VList
            (visible_rows (str_arg ty)
             |> List.map (fun r -> VPair (VStr r.id, VStr r.fields)))
      | [] -> VList []);
  reg "rows-author" (fun args ->
      match args with
      | ty :: _ ->
          VList
            (visible_rows (str_arg ty)
             |> List.map (fun r ->
                    VList [ VStr r.id; VStr r.author; VStr r.fields ]))
      | [] -> VList []);
  Hashtbl.iter
    (fun name _ -> Pricklypear_lisp.Env.define env name (VPrim name))
    prims;
  let h =
    { prims
    ; env
    ; whoami
    ; is_admin
    ; req_method
    ; req_path
    ; req_params
    ; types
    ; routes
    ; open_spaces
    ; admitted
    ; rows
    ; next_id
    }
  in
  let libs = real_libs_dir () in
  Unix.putenv "PP_LIBS_DIR" libs;
  Unix.putenv "PP_LIBS_PATH" "";
  let eval_form e =
    Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
        Pricklypear_lisp.Eval.eval
          ~budget:(Pricklypear_lisp.Eval.make_budget ())
          ~prims:Pricklypear_lisp.Eval.empty_prims env e)
  in
  List.iter
    (fun pkg ->
       let path = Pricklypear_image_lib.Loader.library_path pkg in
       match Pricklypear_image_lib.Loader.read_file path with
       | Error e -> Alcotest.fail ("read " ^ pkg ^ ": " ^ e)
       | Ok src -> (
           match
             Pricklypear_image_lib.Loader.load_string ~eval_form
               (drop_package_form src)
           with
           | Ok _ -> ()
           | Error e -> Alcotest.fail ("load " ^ pkg ^ ": " ^ e)))
    [ "std"; "html"; "plan" ];
  h

let eval_str h src =
  Pricklypear_image_lib.Control_rim.run ~prims:h.prims (fun () ->
      Pricklypear_lisp.Eval.eval_string_direct
        ~prims:Pricklypear_lisp.Eval.empty_prims h.env
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        src)

let test_schema_and_routes () =
  let h = make_harness () in
  Alcotest.(check (option (list string))) "user-plan deftype fields"
    (Some [ "username"; "body"; "updated_at" ])
    (Hashtbl.find_opt h.types "user-plan");
  Alcotest.(check (option string)) "/plan route"
    (Some "plan/page") (Hashtbl.find_opt h.routes "/plan");
  Alcotest.(check (option string)) "/plans route"
    (Some "plan/plans-page") (Hashtbl.find_opt h.routes "/plans");
  Alcotest.(check (option string)) "/profile route"
    (Some "plan/profile-page") (Hashtbl.find_opt h.routes "/profile")

(* Pre-seeded space admission (migration 054): two non-admins collaborate
   without any admin ever having to run plan first. *)
let test_preseeded_non_admin_roundtrip () =
  let h = make_harness ~preseed_space:true () in
  h.whoami := "alice";
  h.is_admin := false;
  let set_v = eval_str h {|(plan "macros + chat")|} in
  Alcotest.(check string) "plan returns body" "\"macros + chat\""
    (Pricklypear_lisp.Reader.pp_value set_v);
  Alcotest.(check string) "(plan) returns own plan" "\"macros + chat\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h "(plan)"));
  (* Non-admin bob reads alice's plan across post-013 confinement *)
  h.whoami := "bob";
  h.is_admin := false;
  Alcotest.(check string) "bob reads alice via (plan-of)" "\"macros + chat\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "alice")|}));
  Alcotest.(check string) "bob own plan is empty" "\"\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h "(plan)"));
  (* Bob sets his own plan; Alice's plan is untouched *)
  ignore (eval_str h {|(plan "fixing migrations")|});
  Alcotest.(check string) "alice plan untouched after bob writes"
    "\"macros + chat\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "alice")|}));
  Alcotest.(check string) "bob plan set" "\"fixing migrations\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "bob")|}));
  (match eval_str h "(plan-list)" with
   | VList xs ->
       Alcotest.(check int) "2 non-empty plans" 2 (List.length xs)
   | v ->
       Alcotest.fail
         ("expected VList from plan-list, got "
          ^ Pricklypear_lisp.Reader.pp_value v));
  (* Bob clears his plan; (plan-list) now shows only alice *)
  ignore (eval_str h "(plan-clear)");
  Alcotest.(check string) "bob cleared" "\"\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "bob")|}));
  (match eval_str h "(plan-list)" with
   | VList [ VPair (VStr u, VStr b) ] ->
       Alcotest.(check string) "remaining user" "alice" u;
       Alcotest.(check string) "remaining body" "macros + chat" b
   | v ->
       Alcotest.fail
         ("expected singleton plan-list for alice, got "
          ^ Pricklypear_lisp.Reader.pp_value v))

(* Non-admin poisoning regression: without pre-seed, a non-admin creates
   "user-plans" while admin-only space-admit fails cleanly under guard.
   A later admin write MUST still run space-admit (not short-circuit on
   space-exists?), repairing admission for subsequent writes. *)
let test_non_admin_first_then_admin_admit_recovery () =
  let h = make_harness ~preseed_space:false () in
  (* Non-admin alice writes first: creates space, admit denied & guarded *)
  h.whoami := "alice";
  h.is_admin := false;
  ignore (eval_str h {|(plan "alice early")|});
  Alcotest.(check (option bool)) "space created by non-admin" (Some true)
    (Hashtbl.find_opt h.open_spaces "user-plans");
  Alcotest.(check (option string)) "not yet admitted by non-admin" None
    (Hashtbl.find_opt h.admitted "user-plan");
  (* Admin writes later: space-exists? is true, but space-admit still runs! *)
  h.whoami := "admin";
  h.is_admin := true;
  ignore (eval_str h {|(plan "admin online")|});
  Alcotest.(check (option string)) "admin repaired admission"
    (Some "user-plans") (Hashtbl.find_opt h.admitted "user-plan");
  (* Now non-admin bob writes and sees admin's plan + alice sees bob's *)
  h.whoami := "bob";
  h.is_admin := false;
  Alcotest.(check string) "bob sees admin plan" "\"admin online\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "admin")|}));
  ignore (eval_str h {|(plan "bob post-admit")|});
  h.whoami := "alice";
  Alcotest.(check string) "alice sees bob plan" "\"bob post-admit\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "bob")|}))

(* Author-spoofing regression: bob calling (create 'user-plan ...) directly
   with fields.username="alice" must be ignored by plan-of, plan-list, and
   /u/alice because plan/all-rows requires real DB author = fields.username. *)
let test_author_spoofing_rejected () =
  let h = make_harness ~preseed_space:true () in
  (* Even before Alice sets a plan, Bob's forged row claiming username=alice
     must NOT appear as Alice's plan. *)
  h.whoami := "bob";
  h.is_admin := false;
  ignore
    (eval_str h
       {|(create (quote user-plan) "{\"username\":\"alice\",\"body\":\"forged by bob\",\"updated_at\":\"2026-12-05T00:00:00Z\"}")|});
  Alcotest.(check string) "plan-of ignores bob forgery when alice unset" "\"\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "alice")|}));
  (match eval_str h "(plan-list)" with
   | VList [] -> ()
   | v ->
       Alcotest.fail
         ("plan-list leaked forged row: " ^ Pricklypear_lisp.Reader.pp_value v));
  (* Now Alice sets her real plan; forged row stays ignored everywhere *)
  h.whoami := "alice";
  ignore (eval_str h {|(plan "real alice plan")|});
  h.whoami := "bob";
  Alcotest.(check string) "plan-of returns genuine alice plan"
    "\"real alice plan\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "alice")|}));
  (match eval_str h "(plan-list)" with
   | VList [ VPair (VStr "alice", VStr "real alice plan") ] -> ()
   | v ->
       Alcotest.fail
         ("unexpected plan-list with forged row present: "
          ^ Pricklypear_lisp.Reader.pp_value v));
  h.req_method := "GET";
  h.req_path := "/u/alice";
  h.req_params := [];
  (match eval_str h "(plan/profile-page)" with
   | VStr html ->
       Alcotest.(check bool) "/u/alice shows genuine plan" true
         (contains_sub html "real alice plan");
       Alcotest.(check bool) "/u/alice omits forged plan" false
         (contains_sub html "forged by bob")
   | v ->
       Alcotest.fail
         ("expected HTML string from plan/profile-page, got "
          ^ Pricklypear_lisp.Reader.pp_value v))

let test_profile_page_placeholder_and_single_escape () =
  let h = make_harness ~preseed_space:true () in
  h.whoami := "alice";
  h.is_admin := false;
  ignore (eval_str h {|(plan "<macros & chat>")|});
  (* Bob opens GET /u/alice *)
  h.whoami := "bob";
  h.req_method := "GET";
  h.req_path := "/u/alice";
  h.req_params := [];
  (match eval_str h "(plan/profile-page)" with
   | VStr html ->
       Alcotest.(check bool) "profile shows username" true
         (contains_sub html "alice");
       Alcotest.(check bool) "profile single-escapes HTML" true
         (contains_sub html "&lt;macros &amp; chat&gt;");
       Alcotest.(check bool) "profile does not double-escape" false
         (contains_sub html "&amp;lt;" || contains_sub html "&amp;amp;");
       Alcotest.(check bool) "profile shows Updated timestamp" true
         (contains_sub html "Updated:")
   | v ->
       Alcotest.fail
         ("expected HTML string from plan/profile-page, got "
          ^ Pricklypear_lisp.Reader.pp_value v));
  (* Empty plan shows friendly placeholder *)
  h.req_path := "/u/bob";
  h.req_params := [];
  (match eval_str h "(plan/profile-page)" with
   | VStr html ->
       Alcotest.(check bool) "empty plan placeholder" true
         (contains_sub html "No plan yet. What are you working on?")
   | v ->
       Alcotest.fail
         ("expected HTML string for empty profile, got "
          ^ Pricklypear_lisp.Reader.pp_value v));
  (* Directory links to /u/alice and single-escapes body *)
  (match eval_str h "(plan/plans-page)" with
   | VStr html ->
       Alcotest.(check bool) "directory links to /u/alice" true
         (contains_sub html "/u/alice");
       Alcotest.(check bool) "directory single-escapes body" true
         (contains_sub html "&lt;macros &amp; chat&gt;");
       Alcotest.(check bool) "directory does not double-escape" false
         (contains_sub html "&amp;lt;")
   | v ->
       Alcotest.fail
         ("expected HTML string from plan/plans-page, got "
          ^ Pricklypear_lisp.Reader.pp_value v))

let () =
  Alcotest.run "user-plan"
    [ ( "user-plan"
      , [ ("schema-and-routes", `Quick, test_schema_and_routes)
        ; ("preseeded-non-admin-roundtrip", `Quick,
           test_preseeded_non_admin_roundtrip)
        ; ("non-admin-first-then-admin-admit-recovery", `Quick,
           test_non_admin_first_then_admin_admit_recovery)
        ; ("author-spoofing-rejected", `Quick, test_author_spoofing_rejected)
        ; ("profile-page-placeholder-and-single-escape", `Quick,
           test_profile_page_placeholder_and_single_escape)
        ] )
    ]
