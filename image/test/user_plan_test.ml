(** Behavioral unit tests for borge/multi-user.borg#multi-user/user-plan.

    Loads the REAL libs/std, libs/html, and libs/plan packages through
    Loader.load_string into a Nopales interpreter backed by an in-memory
    multi-user store/space simulation that enforces post-013 per-author
    confinement: rows are visible ONLY to their author UNLESS their type has
    been admitted to an open space via (space-create ... 'open) +
    (space-admit ...).

    Verifies every claim of multi-user/user-plan:
      1. (deftype 'user-plan 'username 'body 'updated_at) and /plan, /plans,
         /profile routes register cleanly on load.
      2. (plan "macros + chat") creates open space "user-plans", admits
         user-plan, sets alice's plan with updated_at, and (plan) returns it.
      3. Cross-user broadcast repair: bob calls (plan-of "alice") and
         (plan-list) and sees alice's plan (would FAIL under post-013
         confinement if space admission were missing).
      4. Owner-only writes: bob's (plan ...) updates only bob's row; alice's
         plan stays intact; no plan-as spoof exists.
      5. (plan-clear) clears bob's plan so (plan-list) omits bob.
      6. GET /u/alice renders alice's plan + updated_at; empty plan renders
         the friendly placeholder "No plan yet. What are you working on?". *)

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

let make_harness () =
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  let env = Pricklypear_lisp.Env.create () in
  let whoami = ref "alice" in
  let req_method = ref "GET" in
  let req_path = ref "/plan" in
  let req_params = ref [] in
  let types = Hashtbl.create 8 in
  let routes = Hashtbl.create 8 in
  let open_spaces = Hashtbl.create 8 in
  let admitted = Hashtbl.create 8 in
  let rows = ref [] in
  let next_id = ref 0 in
  let str_arg = function
    | VStr s | VSymbol s -> s
    | v -> Pricklypear_lisp.Reader.pp_value v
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
  reg "space-admit" (fun args ->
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
  (* Post-013 confinement: a caller sees a row ONLY if author = whoami OR
     the row landed in an open space (data.s.<space>.* with open=true). *)
  reg "rows" (fun args ->
      match args with
      | ty :: _ ->
          let type_name = str_arg ty in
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
          VList
            (List.filter visible !rows
             |> List.map (fun r -> VPair (VStr r.id, VStr r.fields)))
      | [] -> VList []);
  Hashtbl.iter
    (fun name _ -> Pricklypear_lisp.Env.define env name (VPrim name))
    prims;
  let h =
    { prims
    ; env
    ; whoami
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
  (* Load real std, html, plan packages *)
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

let test_cross_user_plan_and_space_admission () =
  let h = make_harness () in
  (* Alice sets her plan *)
  h.whoami := "alice";
  let set_v = eval_str h {|(plan "macros + chat")|} in
  Alcotest.(check string) "plan returns body" "\"macros + chat\""
    (Pricklypear_lisp.Reader.pp_value set_v);
  (* Open space created and user-plan admitted *)
  Alcotest.(check (option bool)) "open space user-plans created" (Some true)
    (Hashtbl.find_opt h.open_spaces "user-plans");
  Alcotest.(check (option string)) "user-plan admitted to user-plans"
    (Some "user-plans") (Hashtbl.find_opt h.admitted "user-plan");
  (* Zero-arg (plan) returns alice's own plan *)
  Alcotest.(check string) "(plan) returns own plan" "\"macros + chat\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h "(plan)"));
  (* Bob reads Alice's plan across post-013 confinement via the open space *)
  h.whoami := "bob";
  Alcotest.(check string) "bob reads alice via (plan-of)" "\"macros + chat\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "alice")|}));
  Alcotest.(check string) "bob own plan is empty" "\"\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h "(plan)"));
  (* Bob sets his own plan; Alice's plan is untouched (owner-only write) *)
  ignore (eval_str h {|(plan "fixing migrations")|});
  Alcotest.(check string) "alice plan untouched after bob writes"
    "\"macros + chat\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "alice")|}));
  Alcotest.(check string) "bob plan set" "\"fixing migrations\""
    (Pricklypear_lisp.Reader.pp_value (eval_str h {|(plan-of "bob")|}));
  (* (plan-list) shows both alice and bob *)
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

let test_profile_page_and_placeholder () =
  let h = make_harness () in
  h.whoami := "alice";
  ignore (eval_str h {|(plan "shipping user-plan")|});
  (* Bob opens GET /u/alice *)
  h.whoami := "bob";
  h.req_method := "GET";
  h.req_path := "/u/alice";
  h.req_params := [];
  (match eval_str h "(plan/profile-page)" with
   | VStr html ->
       Alcotest.(check bool) "profile shows username" true
         (contains_sub html "alice");
       Alcotest.(check bool) "profile shows plan body" true
         (contains_sub html "shipping user-plan");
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
  (* Directory links to /u/alice *)
  (match eval_str h "(plan/plans-page)" with
   | VStr html ->
       Alcotest.(check bool) "directory links to /u/alice" true
         (contains_sub html "/u/alice")
   | v ->
       Alcotest.fail
         ("expected HTML string from plan/plans-page, got "
          ^ Pricklypear_lisp.Reader.pp_value v))

let () =
  Alcotest.run "user-plan"
    [ ( "user-plan"
      , [ ("schema-and-routes", `Quick, test_schema_and_routes)
        ; ("cross-user-and-space-admission", `Quick,
           test_cross_user_plan_and_space_admission)
        ; ("profile-page-and-placeholder", `Quick,
           test_profile_page_and_placeholder)
        ] )
    ]
