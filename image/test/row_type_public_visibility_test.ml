(* Row-type public visibility (card 806d582c,
   borge/row-type-public-visibility.borg) — no-DB unit/gate tests.

   What a no-DB test can hold:
   - the prim pair is REGISTERED and classified (Effect.write_db_prims,
     so public routes and AI gates deny it by default);
   - the write prims keep the no-DB contract (Interp_error "failed: no
     DB", crud_no_db_test's convention — the no-DB arm runs before any
     I/O);
   - the migration file pins the SQL the mechanism stands on:
     data_public_types, the OR-extension of tree_is_seed_type, the
     data.shared routing branch in tree_datum_path, and the additive-only
     ledger registration. *)

module S = Pricklypear_image_lib.Store
module C = Pricklypear_image_lib.Crud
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

let no_db_store () =
  S.make ~cfg:(S.config_from_env ()) ~branch_id:main_id ()

(** True when [f ()] raises exactly an Interp_error. *)
let raises_interp (f : unit -> Ast.value) : bool =
  match f () with
  | _ -> false
  | exception Ast.Interp_error _ -> true
  | exception _ -> false

let test_prims_classified_write_db () =
  let fx = E.strict_prim_effects "declare-public-type" in
  Alcotest.(check bool) "declare-public-type is WriteDb" true
    (E.EffSet.mem E.WriteDb fx);
  let fx2 = E.strict_prim_effects "undeclare-public-type" in
  Alcotest.(check bool) "undeclare-public-type is WriteDb" true
    (E.EffSet.mem E.WriteDb fx2);
  (* The strict gate fails closed for unclassified names — the same
     property that keeps a dropped classification from sailing through. *)
  (match E.strict_prim_effects "definitely-not-a-prim-xyz" with
   | fx -> Alcotest.failf "expected Unresolved_name, got effects %s" (E.EffSet.pp fx)
   | exception E.Unresolved_name _ -> ())

let test_no_db_contract () =
  let store = no_db_store () in
  (* crud_no_db_test's convention: WRITE prims raise
     Interp_error (Prim_error (<prim>, "failed: no DB", "failed")) when
     the store has no connection — never a silent empty default. *)
  Alcotest.(check bool) "declare-public-type raises no-DB" true
    (raises_interp (fun () ->
         C.declare_public_type store ~declared_by:"admin" ~type_name:"mmm-landmark"));
  Alcotest.(check bool) "undeclare-public-type raises no-DB" true
    (raises_interp (fun () ->
         C.undeclare_public_type store ~type_name:"mmm-landmark"))

let find_migration name =
  let candidates =
    [ Filename.concat "../../migrations" name
    ; Filename.concat "../migrations" name
    ; Filename.concat "migrations" name
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith ("migration file not found: " ^ name)

let test_migration_pins () =
  let m = read (find_migration "055_data_public_types.sql") in
  Alcotest.(check bool) "055 creates data_public_types" true
    (contains ~needle:"CREATE TABLE IF NOT EXISTS data_public_types" m);
  Alcotest.(check bool) "055 declared-public columns" true
    (contains ~needle:"type_name   text PRIMARY KEY" m);
  Alcotest.(check bool) "055 extends the ONE predicate" true
    (contains ~needle:"SELECT t = ANY(tree_seed_types())" m);
  Alcotest.(check bool) "055 predicate consults the declaration table" true
    (contains ~needle:"EXISTS (SELECT 1 FROM data_public_types" m);
  Alcotest.(check bool) "055 routes declared types to data.shared" true
    (contains ~needle:"IF tree_is_seed_type(type_name) THEN" m);
  Alcotest.(check bool) "055 additive-only ledger row" true
    (contains
       ~needle:"WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 55)"
       m)

let () =
  let open Alcotest in
  run "row_type_public_visibility"
    [
      ( "row-type-public-visibility"
      , [ test_case "prim pair classified WriteDb" `Quick
            test_prims_classified_write_db
        ; test_case "write prims keep the no-DB contract" `Quick
            test_no_db_contract
        ; test_case "migration 055 pins the declaration floor" `Quick
            test_migration_pins
        ] )
    ]
