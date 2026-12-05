(* Row-type public visibility (card 806d582c,
   borge/row-type-public-visibility.borg) — no-DB unit and runtime gate tests.

   What a no-DB test holds:
   - the prim pair is REGISTERED, classified WriteDb (Effect.write_db_prims),
     documented in Primitives.prim_summary, and costed Constant in Db_cost;
   - the registered prim closures reject anonymous, delegated-admin
     (delegated = true even when manifest.username is an admin), restricted
     tenant, and unverified non-admin sessions BEFORE any DB write;
   - direct Crud.declare_public_type / undeclare_public_type raise
     User_error ("denied") via space_prim_error on a no-DB store;
   - migration 055 and tests/sql/rls_equivalence.sql pin the SQL declaration
     table, CHECK constraint, STABLE tree_is_seed_type OR-extension,
     tree_datum_path routing to data.shared, and anonymous RLS parity. *)

module S = Pricklypear_image_lib.Store
module Sess = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module C = Pricklypear_image_lib.Crud
module P = Pricklypear_image_lib.Primitives
module Dc = Pricklypear_image_lib.Db_cost
module E = Pricklypear_lisp.Effect
module Ast = Pricklypear_lisp.Ast

let main_id = "00000000-0000-0000-0000-000000000001"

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

let with_eio f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx : Pricklypear_image_lib.Io_eio.Ctx.t =
    Pricklypear_image_lib.Io_eio.Ctx.of_stdenv ~sw env
  in
  Pricklypear_image_lib.Io_eio.with_ctx ctx f

let no_db_store () =
  S.make ~cfg:(S.config_from_env ()) ~branch_id:main_id ()

let make_session ?(is_admin = false) ?(delegated = false) ~username () =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name:"main" ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let t = Sess.make ~manifest ~store:(no_db_store ()) () in
  t.is_admin <- is_admin;
  t.delegated <- delegated;
  t

let call t name (args : Ast.value list) =
  let prims = t.Sess.eval_state.prims in
  let env = t.Sess.eval_state.env in
  Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
      Pricklypear_lisp.Eval.eval
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        ~prims:Pricklypear_lisp.Eval.empty_prims env
        (Ast.App (Ast.Var name, List.map (fun v -> Ast.Lit v) args)))

let test_prims_classified_and_documented () =
  List.iter
    (fun name ->
       let fx = E.strict_prim_effects name in
       Alcotest.(check bool) (name ^ " is WriteDb") true
         (E.EffSet.mem E.WriteDb fx);
       Alcotest.(check bool) (name ^ " has prim_summary") true
         (not (String.equal (P.prim_summary name) "built-in primitive"));
       Alcotest.(check bool) (name ^ " is Constant db_cost") true
         (Dc.static_cost name = Dc.Constant))
    [ "declare-public-type"; "undeclare-public-type" ];
  (match E.strict_prim_effects "definitely-not-a-prim-xyz" with
   | fx -> Alcotest.failf "expected Unresolved_name, got effects %s" (E.EffSet.pp fx)
   | exception E.Unresolved_name _ -> ())

let test_no_db_contract () =
  let store = no_db_store () in
  (* Direct Crud calls raise User_error (msg, "denied") via space_prim_error
     when the store has no connection — never a silent empty default. *)
  let check_no_db label f =
    match f () with
    | _ -> Alcotest.fail (label ^ ": expected no-DB User_error")
    | exception Ast.Interp_error (Ast.User_error (msg, kind)) ->
        Alcotest.(check string) (label ^ " kind") "denied" kind;
        Alcotest.(check bool) (label ^ " mentions no DB") true
          (contains ~needle:"no DB" msg)
    | exception exn ->
        Alcotest.fail (label ^ ": unexpected exn " ^ Printexc.to_string exn)
  in
  check_no_db "declare-public-type" (fun () ->
      C.declare_public_type store ~declared_by:"admin" ~type_name:"mmm-landmark");
  check_no_db "undeclare-public-type" (fun () ->
      C.undeclare_public_type store ~type_name:"mmm-landmark")

let test_runtime_gates () =
  with_eio (fun () ->
      List.iter
        (fun prim ->
           (* 1. Anonymous denied *)
           let anon = make_session ~username:"anonymous" () in
           (match call anon prim [ Ast.VStr "mmm-landmark" ] with
            | _ -> Alcotest.fail (prim ^ ": anonymous must be denied")
            | exception Ast.Interp_error (Ast.User_error (msg, _)) ->
                Alcotest.(check bool) (prim ^ " anon message") true
                  (contains ~needle:"anonymous" msg)
            | exception exn ->
                Alcotest.fail (prim ^ " anon unexpected: " ^ Printexc.to_string exn));

           (* 2. Delegated session acting for an admin owner MUST be denied *)
           let del_admin =
             make_session ~is_admin:true ~delegated:true ~username:"admin" ()
           in
           (match call del_admin prim [ Ast.VStr "mmm-landmark" ] with
            | _ -> Alcotest.fail (prim ^ ": delegated-admin must be denied")
            | exception Ast.Interp_error (Ast.Prim_error (p, msg, kind)) ->
                Alcotest.(check string) (prim ^ " del prim") prim p;
                Alcotest.(check string) (prim ^ " del kind") "denied" kind;
                Alcotest.(check bool) (prim ^ " del msg") true
                  (contains ~needle:"delegated" msg)
            | exception exn ->
                Alcotest.fail (prim ^ " del unexpected: " ^ Printexc.to_string exn));

           (* 3. Restricted tenant session (PP_PROFILE set, non-admin) MUST be denied *)
           let prev_profile = Sys.getenv_opt "PP_PROFILE" in
           Unix.putenv "PP_PROFILE" "town";
           Fun.protect
             ~finally:(fun () ->
                 match prev_profile with
                 | Some v -> Unix.putenv "PP_PROFILE" v
                 | None -> Unix.putenv "PP_PROFILE" "")
             (fun () ->
                let tenant_sess =
                  make_session ~is_admin:false ~username:"tenant-user" ()
                in
                (match call tenant_sess prim [ Ast.VStr "mmm-landmark" ] with
                 | _ -> Alcotest.fail (prim ^ ": tenant must be denied")
                 | exception Ast.Interp_error (Ast.Prim_error (p, msg, kind)) ->
                     Alcotest.(check string) (prim ^ " tenant prim") prim p;
                     Alcotest.(check string) (prim ^ " tenant kind") "denied" kind;
                     Alcotest.(check bool) (prim ^ " tenant msg") true
                       (contains ~needle:"restricted" msg)
                 | exception exn ->
                     Alcotest.fail (prim ^ " tenant unexpected: " ^ Printexc.to_string exn)));

           (* 4. Non-admin (and unverified admin with no DB) fails closed *)
           let bob = make_session ~is_admin:false ~username:"bob" () in
           (match call bob prim [ Ast.VStr "mmm-landmark" ] with
            | _ -> Alcotest.fail (prim ^ ": non-admin must be denied")
            | exception Ast.Interp_error (Ast.Prim_error (p, _, kind)) ->
                Alcotest.(check string) (prim ^ " bob prim") prim p;
                Alcotest.(check string) (prim ^ " bob kind") "denied" kind
            | exception exn ->
                Alcotest.fail (prim ^ " bob unexpected: " ^ Printexc.to_string exn));

           let stale_admin = make_session ~is_admin:true ~username:"admin" () in
           (match call stale_admin prim [ Ast.VStr "mmm-landmark" ] with
            | _ -> Alcotest.fail (prim ^ ": unverified admin must fail closed without DB")
            | exception Ast.Interp_error (Ast.Prim_error (p, _, kind)) ->
                Alcotest.(check string) (prim ^ " stale-admin prim") prim p;
                Alcotest.(check string) (prim ^ " stale-admin kind") "denied" kind
            | exception exn ->
                Alcotest.fail (prim ^ " stale-admin unexpected: " ^ Printexc.to_string exn)))
        [ "declare-public-type"; "undeclare-public-type" ])

let find_repo_file rel =
  let candidates =
    [ Filename.concat "../.." rel
    ; Filename.concat ".." rel
    ; rel
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith ("file not found: " ^ rel)

let test_migration_and_rls_pins () =
  let m = read (find_repo_file "migrations/055_data_public_types.sql") in
  Alcotest.(check bool) "055 creates data_public_types" true
    (contains ~needle:"CREATE TABLE IF NOT EXISTS data_public_types" m);
  Alcotest.(check bool) "055 non-empty type_name CHECK" true
    (contains ~needle:"CHECK (btrim(type_name) <> '')" m);
  Alcotest.(check bool) "055 extends the ONE predicate" true
    (contains ~needle:"SELECT t = ANY(tree_seed_types())" m);
  Alcotest.(check bool) "055 predicate consults the declaration table" true
    (contains ~needle:"EXISTS (SELECT 1 FROM data_public_types" m);
  Alcotest.(check bool) "055 routes declared types to data.shared" true
    (contains ~needle:"IF tree_is_seed_type(type_name) THEN" m);
  Alcotest.(check bool) "055 additive-only ledger row" true
    (contains
       ~needle:"WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 55)"
       m);
  let rls = read (find_repo_file "tests/sql/rls_equivalence.sql") in
  Alcotest.(check bool) "rls_equivalence covers data_public_types" true
    (contains ~needle:"INSERT INTO data_public_types" rls);
  Alcotest.(check bool) "rls_equivalence exercises anonymous" true
    (contains ~needle:"'anonymous'" rls)

let () =
  let open Alcotest in
  run "row_type_public_visibility"
    [
      ( "row-type-public-visibility"
      , [ test_case "prim pair classified WriteDb + summary + db_cost" `Quick
            test_prims_classified_and_documented
        ; test_case "write prims keep the no-DB contract" `Quick
            test_no_db_contract
        ; test_case "runtime gates deny anon, delegated-admin, tenant, non-admin" `Quick
            test_runtime_gates
        ; test_case "migration 055 and rls_equivalence pin the floor" `Quick
            test_migration_and_rls_pins
        ] )
    ]
