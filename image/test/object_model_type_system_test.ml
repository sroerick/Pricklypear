(** Unit tests for object-model/type-system (borge/object-model.borg).

    No DB required: tests the field-type lattice, strict runtime validation,
    deftype schema parsing (typed, legacy untyped, mixed, invalid, no
    inheritance), cyclic type graphs, field_specs JSON round-trip, tagged
    (ref <type> <id>) construction + JSON/dict codecs, and eager (deref ...)
    + (get 'type ref) call-time type verification through the real Nopales
    evaluator and Session prim table. *)

open Alcotest
module T = Pricklypear_image_lib.Tree_store
module C = Pricklypear_image_lib.Crud
module S = Pricklypear_image_lib.Store
module Session = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module Ast = Pricklypear_lisp.Ast
module Effect = Pricklypear_lisp.Effect

let main_id = "00000000-0000-0000-0000-000000000001"

let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let assert_ok label = function
  | Ok () -> ()
  | Error msg -> failf "%s: expected Ok, got Error %S" label msg

let assert_err_contains label ~needle = function
  | Ok () -> failf "%s: expected Error containing %S, got Ok" label needle
  | Error msg ->
      check bool (Printf.sprintf "%s (got %S)" label msg) true
        (contains ~needle msg)

let make_session () =
  let manifest =
    M.make ~user_id:"u-alice" ~username:"alice" ~branch_id:main_id
      ~branch_name:"alice/personal"
      ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store = S.make ~cfg:(S.config_from_env ()) ~branch_id:main_id () in
  Session.make ~manifest ~store ()

let eval_session (sess : Session.t) (code : string) : Ast.value =
  Session.eval_string_rim sess code

(* ---- 1. Every field type in the lattice ---- *)

let test_primitive_field_types () =
  let specs =
    [ { T.field_name = "title"; field_type = T.TString }
    ; { T.field_name = "count"; field_type = T.TInt }
    ; { T.field_name = "active"; field_type = T.TBool }
    ; { T.field_name = "start"; field_type = T.TTimestamptz }
    ; { T.field_name = "owner"; field_type = T.TRef "user" }
    ; { T.field_name = "tags"; field_type = T.TArray T.TString }
    ; { T.field_name = "meta"; field_type = T.TJson }
    ]
  in
  let good =
    {|{
      "title": "Kickoff",
      "count": 42,
      "active": true,
      "start": "2026-10-18T14:30:00Z",
      "owner": {"__ref__": ["user", "u-1"]},
      "tags": ["ops", "weekly"],
      "meta": {"anything": [1, true, null]}
    }|}
  in
  assert_ok "all 7 types valid" (T.validate_fields_typed ~declared:specs good);
  (* Extra keys still tolerated (additive tolerance) *)
  let with_extra =
    {|{
      "title": "Kickoff",
      "count": -9223372036854775808,
      "active": false,
      "start": "2026-10-18 14:30:00.123456-07:00",
      "owner": {"__ref__": ["user", "u-2"]},
      "tags": [],
      "meta": null,
      "extra": "allowed"
    }|}
  in
  assert_ok "int64 min + pg tz + empty array + null json + extra key"
    (T.validate_fields_typed ~declared:specs with_extra);
  (* Reject each wrong type strictly (no implicit coercion / subtyping) *)
  assert_err_contains ":string rejects int" ~needle:":string"
    (T.validate_field_value T.TString (`Int 1));
  assert_err_contains ":string rejects null" ~needle:":string"
    (T.validate_field_value T.TString `Null);
  assert_err_contains ":int rejects string" ~needle:":int"
    (T.validate_field_value T.TInt (`String "42"));
  assert_err_contains ":int rejects float" ~needle:":int"
    (T.validate_field_value T.TInt (`Float 3.14));
  assert_err_contains ":int rejects bool" ~needle:":int"
    (T.validate_field_value T.TInt (`Bool true));
  assert_err_contains ":bool rejects int" ~needle:":bool"
    (T.validate_field_value T.TBool (`Int 1));
  assert_err_contains ":bool rejects string" ~needle:":bool"
    (T.validate_field_value T.TBool (`String "true"));
  (* :json accepts every JSON value *)
  List.iter
    (fun j -> assert_ok ":json accepts any" (T.validate_field_value T.TJson j))
    [ `Null; `Bool false; `Int 0; `Float 1.5; `String "x"; `List []; `Assoc [] ]

let test_timestamptz_validation () =
  let good =
    [ "2026-10-18T14:30:00Z"
    ; "2026-10-18T14:30:00z"
    ; "2026-10-18T14:30:00.5Z"
    ; "2026-10-18T14:30:00.123456+02:00"
    ; "2026-10-18T00:00:00-07:00"
    ; "2026-10-18 14:30:00+00"
    ; "2024-02-29T23:59:59Z" (* leap year *)
    ]
  in
  List.iter
    (fun s ->
       assert_ok ("valid tz: " ^ s)
         (T.validate_field_value T.TTimestamptz (`String s)))
    good;
  let bad =
    [ ""
    ; "not-a-date"
    ; "2026-10-18"                  (* missing time and tz *)
    ; "2026-10-18T14:30:00"         (* missing tz *)
    ; "2025-02-29T12:00:00Z"        (* non-leap year Feb 29 *)
    ; "2026-13-01T00:00:00Z"        (* month 13 *)
    ; "2026-10-18T25:00:00Z"        (* hour 25 *)
    ; "2026-10-18T14:60:00Z"        (* minute 60 *)
    ; "2026-10-18T14:30:00.Z"       (* dot without digits *)
    ; "2026-10-18T14:30:00+25:00"   (* tz hour 25 *)
    ]
  in
  List.iter
    (fun s ->
       assert_err_contains ("invalid tz: " ^ s) ~needle:":timestamptz"
         (T.validate_field_value T.TTimestamptz (`String s)))
    bad;
  assert_err_contains ":timestamptz rejects int" ~needle:":timestamptz"
    (T.validate_field_value T.TTimestamptz (`Int 1700000000))

(* ---- 2. Homogeneous :array and :ref validation ---- *)

let test_homogeneous_arrays () =
  assert_ok "int array"
    (T.validate_field_value (T.TArray T.TInt) (`List [ `Int 1; `Int 2; `Int 3 ]));
  assert_err_contains "heterogeneous int array rejected with element index"
    ~needle:"element 1"
    (T.validate_field_value (T.TArray T.TInt) (`List [ `Int 1; `String "2" ]));
  assert_err_contains "non-array rejected for :array" ~needle:":array"
    (T.validate_field_value (T.TArray T.TString) (`String "not-array"));
  (* :array (ref user) *)
  let ref_u1 = `Assoc [ ("__ref__", `List [ `String "user"; `String "u-1" ]) ] in
  let ref_u2 = `Assoc [ ("__ref__", `List [ `String "user"; `String "u-2" ]) ] in
  let ref_cal = `Assoc [ ("__ref__", `List [ `String "calendar"; `String "c-1" ]) ] in
  assert_ok "array of matching refs"
    (T.validate_field_value (T.TArray (T.TRef "user")) (`List [ ref_u1; ref_u2 ]));
  assert_err_contains "array of mismatched ref rejected" ~needle:"element 1"
    (T.validate_field_value (T.TArray (T.TRef "user")) (`List [ ref_u1; ref_cal ]));
  (* Nested :array (:array :int) *)
  assert_ok "nested int matrix"
    (T.validate_field_value (T.TArray (T.TArray T.TInt))
       (`List [ `List [ `Int 1; `Int 2 ]; `List [ `Int 3 ] ]));
  assert_err_contains "nested matrix rejects inner string" ~needle:"element 0"
    (T.validate_field_value (T.TArray (T.TArray T.TInt))
       (`List [ `List [ `Int 1; `String "bad" ] ]))

let test_ref_field_validation () =
  let ref_user = `Assoc [ ("__ref__", `List [ `String "user"; `String "u-1" ]) ] in
  let ref_other = `Assoc [ ("__ref__", `List [ `String "admin"; `String "u-1" ]) ] in
  let ref_empty = `Assoc [ ("__ref__", `List [ `String "user"; `String "" ]) ] in
  let plain_user_ref_obj = `Assoc [ ("ref", `List [ `String "user"; `String "u-1" ]) ] in
  assert_ok "matching ref"
    (T.validate_field_value (T.TRef "user") ref_user);
  assert_err_contains "mismatched ref tag rejected (no subtyping)"
    ~needle:"no subtyping"
    (T.validate_field_value (T.TRef "user") ref_other);
  assert_err_contains "empty ref id rejected" ~needle:"non-empty id"
    (T.validate_field_value (T.TRef "user") ref_empty);
  assert_err_contains "plain user {\"ref\":...} object is not a __ref__ sentinel"
    ~needle:"__ref__"
    (T.validate_field_value (T.TRef "user") plain_user_ref_obj);
  assert_err_contains "bare string rejected for :ref" ~needle:":ref user"
    (T.validate_field_value (T.TRef "user") (`String "u-1"))

(* ---- 3. deftype parsing, no inheritance, cycles, backward compat ---- *)

let test_deftype_parsing () =
  (* Spec (fields ...) block syntax *)
  let event_args =
    [ Ast.VStr "event"
    ; Ast.VList
        [ Ast.VSymbol "fields"
        ; Ast.VList [ Ast.VSymbol "title"; Ast.VSymbol ":string" ]
        ; Ast.VList [ Ast.VSymbol "start"; Ast.VSymbol ":timestamptz" ]
        ; Ast.VList [ Ast.VSymbol "end"; Ast.VSymbol ":timestamptz" ]
        ; Ast.VList [ Ast.VSymbol "owner"; Ast.VSymbol ":ref"; Ast.VSymbol "user" ]
        ; Ast.VList
            [ Ast.VSymbol "attendees"
            ; Ast.VSymbol ":array"
            ; Ast.VList [ Ast.VSymbol "ref"; Ast.VSymbol "user" ] ]
        ]
    ]
  in
  (match C.parse_deftype_args event_args with
   | Ok (name, specs) ->
       check string "type name" "event" name;
       check int "5 fields" 5 (List.length specs);
       check string "attendees type" "(:array (:ref user))"
         (T.field_type_to_string (List.nth specs 4).field_type);
       (* Round-trip through JSON persistence *)
       let rt = T.field_specs_of_json (T.field_specs_to_json specs) in
       check int "roundtrip length" 5 (List.length rt);
       check string "roundtrip owner type" "(:ref user)"
         (T.field_type_to_string (List.nth rt 3).field_type);
       check string "roundtrip attendees type" "(:array (:ref user))"
         (T.field_type_to_string (List.nth rt 4).field_type)
   | Error e -> failf "spec event deftype failed: %s" e);

  (* Direct typed pairs syntax *)
  let direct_args =
    [ Ast.VStr "item"
    ; Ast.VList [ Ast.VSymbol "name"; Ast.VSymbol ":string" ]
    ; Ast.VList [ Ast.VSymbol "qty"; Ast.VSymbol ":int" ]
    ; Ast.VList [ Ast.VSymbol "done"; Ast.VSymbol ":bool" ]
    ; Ast.VList [ Ast.VSymbol "extra"; Ast.VSymbol ":json" ]
    ]
  in
  (match C.parse_deftype_args direct_args with
   | Ok ("item", specs) -> check int "4 direct fields" 4 (List.length specs)
   | Ok (n, _) -> failf "wrong name %s" n
   | Error e -> failf "direct typed deftype failed: %s" e);

  (* Legacy untyped deftype: backward compat + byte-identical JSON *)
  (match C.parse_deftype_args [ Ast.VStr "todo"; Ast.VStr "title"; Ast.VStr "state" ] with
   | Ok ("todo", specs) ->
       let json_s = Yojson.Safe.to_string (T.field_specs_to_json specs) in
       check string "legacy JSON format preserved" {|["title","state"]|} json_s;
       assert_ok "untyped fields accept any values"
         (T.validate_fields_typed ~declared:specs {|{"title":123,"state":null}|})
   | _ -> fail "legacy untyped deftype failed");

  (* Zero-field schemaless deftype *)
  (match C.parse_deftype_args [ Ast.VStr "bag" ] with
   | Ok ("bag", []) ->
       assert_ok "schemaless accepts empty object"
         (T.validate_fields_typed ~declared:[] "{}")
   | _ -> fail "zero-field deftype failed");

  (* Ordinary field names `subtype`, `parent`, `fields` allowed inside (fields ...) *)
  let reserved_names_args =
    [ Ast.VStr "card"
    ; Ast.VList
        [ Ast.VSymbol "fields"
        ; Ast.VList [ Ast.VSymbol "subtype"; Ast.VSymbol ":string" ]
        ; Ast.VList [ Ast.VSymbol "parent"; Ast.VSymbol ":ref"; Ast.VSymbol "card" ]
        ; Ast.VList [ Ast.VSymbol "fields"; Ast.VSymbol ":json" ] ]
    ]
  in
  (match C.parse_deftype_args reserved_names_args with
   | Ok ("card", specs) ->
       check int "3 fields named subtype/parent/fields" 3 (List.length specs)
   | Ok (n, _) -> failf "unexpected name %s" n
   | Error e -> failf "fields named subtype/parent/fields should succeed: %s" e);

  (* Invalid types rejected *)
  let bad_cases =
    [ ("unknown type :float",
       [ Ast.VStr "t"; Ast.VList [ Ast.VSymbol "x"; Ast.VSymbol ":float" ] ],
       "unknown field type")
    ; ("bare :ref missing target",
       [ Ast.VStr "t"; Ast.VList [ Ast.VSymbol "x"; Ast.VSymbol ":ref" ] ],
       ":ref requires")
    ; ("bare :array missing elem",
       [ Ast.VStr "t"; Ast.VList [ Ast.VSymbol "x"; Ast.VSymbol ":array" ] ],
       ":array requires")
    ; ("duplicate field name",
       [ Ast.VStr "t"; Ast.VStr "a"; Ast.VList [ Ast.VSymbol "a"; Ast.VSymbol ":int" ] ],
       "duplicate field")
    ; ("no inheritance (:extends form)",
       [ Ast.VStr "admin"
       ; Ast.VList [ Ast.VSymbol ":extends"; Ast.VSymbol "user" ]
       ; Ast.VList [ Ast.VSymbol "level"; Ast.VSymbol ":int" ] ],
       "no inheritance")
    ; ("no inheritance (inherits form)",
       [ Ast.VStr "admin"
       ; Ast.VList [ Ast.VSymbol "inherits"; Ast.VSymbol "user" ] ],
       "no inheritance")
    ; ("no inheritance (bare :subtype keyword)",
       [ Ast.VStr "admin"; Ast.VStr ":subtype"; Ast.VStr "user" ],
       "no inheritance")
    ]
  in
  List.iter
    (fun (label, args, needle) ->
       match C.parse_deftype_args args with
       | Ok _ -> failf "%s: expected rejection" label
       | Error msg ->
           check bool (Printf.sprintf "%s (got %S)" label msg) true
             (contains ~needle msg))
    bad_cases

let test_cyclic_type_graphs () =
  (* Self-cycle: node -> :ref node *)
  let node_args =
    [ Ast.VStr "node"
    ; Ast.VList
        [ Ast.VSymbol "fields"
        ; Ast.VList [ Ast.VSymbol "label"; Ast.VSymbol ":string" ]
        ; Ast.VList [ Ast.VSymbol "parent"; Ast.VSymbol ":ref"; Ast.VSymbol "node" ] ]
    ]
  in
  let node_specs =
    match C.parse_deftype_args node_args with
    | Ok ("node", specs) -> specs
    | _ -> fail "self-cyclic node deftype should succeed"
  in
  assert_ok "self-cyclic node valid"
    (T.validate_fields_typed ~declared:node_specs
       {|{"label":"child","parent":{"__ref__":["node","n-root"]}}|});
  assert_err_contains "self-cyclic node rejects wrong ref tag"
    ~needle:"expected :ref node"
    (T.validate_fields_typed ~declared:node_specs
       {|{"label":"child","parent":{"__ref__":["user","u-1"]}}|});

  (* Mutual cycle: user -> :ref calendar, calendar -> :ref user *)
  let user_specs =
    match
      C.parse_deftype_args
        [ Ast.VStr "user"
        ; Ast.VList
            [ Ast.VSymbol "fields"
            ; Ast.VList [ Ast.VSymbol "name"; Ast.VSymbol ":string" ]
            ; Ast.VList [ Ast.VSymbol "primary_cal"; Ast.VSymbol ":ref"; Ast.VSymbol "calendar" ] ] ]
    with
    | Ok ("user", s) -> s
    | _ -> fail "cyclic user deftype failed"
  in
  let cal_specs =
    match
      C.parse_deftype_args
        [ Ast.VStr "calendar"
        ; Ast.VList
            [ Ast.VSymbol "fields"
            ; Ast.VList [ Ast.VSymbol "title"; Ast.VSymbol ":string" ]
            ; Ast.VList [ Ast.VSymbol "owner"; Ast.VSymbol ":ref"; Ast.VSymbol "user" ]
            ; Ast.VList
                [ Ast.VSymbol "editors"
                ; Ast.VSymbol ":array"
                ; Ast.VList [ Ast.VSymbol "ref"; Ast.VSymbol "user" ] ] ] ]
    with
    | Ok ("calendar", s) -> s
    | _ -> fail "cyclic calendar deftype failed"
  in
  assert_ok "mutual cycle user valid"
    (T.validate_fields_typed ~declared:user_specs
       {|{"name":"alice","primary_cal":{"__ref__":["calendar","c-1"]}}|});
  assert_ok "mutual cycle calendar valid"
    (T.validate_fields_typed ~declared:cal_specs
       {|{"title":"Work","owner":{"__ref__":["user","u-1"]},"editors":[{"__ref__":["user","u-2"]}]}|})

let test_single_field_validation () =
  let specs =
    [ { T.field_name = "title"; field_type = T.TString }
    ; { T.field_name = "start"; field_type = T.TTimestamptz }
    ; { T.field_name = "age"; field_type = T.TInt }
    ; { T.field_name = "owner"; field_type = T.TRef "user" }
    ; { T.field_name = "tags"; field_type = T.TArray T.TString }
    ]
  in
  assert_ok "single int field valid"
    (T.validate_single_field_typed ~declared:specs ~field:"age" (`Int 30));
  assert_err_contains "single int field rejects string" ~needle:":int"
    (T.validate_single_field_typed ~declared:specs ~field:"age" (`String "thirty"));
  assert_err_contains "unknown single field rejected" ~needle:"unknown field"
    (T.validate_single_field_typed ~declared:specs ~field:"bogus" (`String "x"));
  (* Crud.validate_update_field_value: :string keeps "42"/"true"/"null" as JSON strings *)
  List.iter
    (fun s ->
       match C.validate_update_field_value ~declared:specs ~field:"title" (Ast.VStr s) with
       | Ok (`String got) -> check string ("update-field :string keeps " ^ s) s got
       | Ok other ->
           failf "update-field :string %S coerced unexpectedly to %s" s
             (Yojson.Safe.to_string other)
       | Error e -> failf "update-field :string %S rejected: %s" s e)
    [ "42"; "true"; "null"; "[1,2]"; "hello" ];
  (* :string still rejects an actual VInt *)
  (match C.validate_update_field_value ~declared:specs ~field:"title" (Ast.VInt 42L) with
   | Error msg -> check bool "VInt rejected for :string" true (contains ~needle:":string" msg)
   | Ok _ -> fail "VInt should be rejected for :string");
  (* :ref accepts VRef of matching type and rejects mismatched VRef *)
  (match
     C.validate_update_field_value ~declared:specs ~field:"owner"
       (Ast.VRef ("user", "u-1"))
   with
   | Ok j ->
       check string "VRef serialized with __ref__"
         {|{"__ref__":["user","u-1"]}|} (Yojson.Safe.to_string j)
   | Error e -> failf "VRef rejected for :ref user: %s" e);
  (match
     C.validate_update_field_value ~declared:specs ~field:"owner"
       (Ast.VRef ("calendar", "c-1"))
   with
   | Error msg ->
       check bool "mismatched VRef rejected" true (contains ~needle:"no subtyping" msg)
   | Ok _ -> fail "mismatched VRef should be rejected");
  (* :int accepts VInt and legacy numeric VStr, rejects non-numeric VStr *)
  (match C.validate_update_field_value ~declared:specs ~field:"age" (Ast.VInt 7L) with
   | Ok (`Intlit "7") -> ()
   | _ -> fail "VInt 7 should pass :int");
  (match C.validate_update_field_value ~declared:specs ~field:"age" (Ast.VStr "7") with
   | Ok (`Int 7) -> ()
   | _ -> fail "legacy numeric VStr \"7\" should pass :int");
  (* :array :string accepts VList of VStr *)
  (match
     C.validate_update_field_value ~declared:specs ~field:"tags"
       (Ast.VList [ Ast.VStr "a"; Ast.VStr "b" ])
   with
   | Ok (`List [ `String "a"; `String "b" ]) -> ()
   | _ -> fail "VList of VStr should pass :array :string")

(* ---- 4. Tagged (ref ...) values, JSON/dict codecs, and eager (deref ...) ---- *)

let test_ref_values_and_eager_deref () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  (* Pure construction + reflection *)
  check bool "ref? true on VRef" true
    (eval_session sess "(ref? (ref 'user \"u-1\"))" = Ast.VBool true);
  check bool "ref? false on string" true
    (eval_session sess "(ref? \"u-1\")" = Ast.VBool false);
  check bool "ref-type" true
    (eval_session sess "(ref-type (ref 'user \"u-1\"))" = Ast.VStr "user");
  check bool "ref-id" true
    (eval_session sess "(ref-id (ref 'user \"u-1\"))" = Ast.VStr "u-1");
  check bool "type-of ref" true
    (eval_session sess "(type-of (ref 'user \"u-1\"))" = Ast.VStr "ref:user");
  check bool "equal? same refs" true
    (eval_session sess "(equal? (ref 'user \"u-1\") (ref 'user \"u-1\"))"
     = Ast.VBool true);
  check bool "equal? different types" true
    (eval_session sess "(equal? (ref 'user \"u-1\") (ref 'calendar \"u-1\"))"
     = Ast.VBool false);
  (* JSON & dict-set / dict-get round-trip using reserved __ref__ marker *)
  check bool "dict-set + dict-get VRef roundtrip" true
    (eval_session sess
       "(equal? (dict-get (dict-set \"{}\" \"owner\" (ref 'user \"u-9\")) \"owner\") (ref 'user \"u-9\"))"
     = Ast.VBool true);
  check bool "json-emit uses reserved __ref__ marker" true
    (eval_session sess "(json-emit (ref 'user \"u-9\"))"
     = Ast.VStr {|{"__ref__":["user","u-9"]}|});
  check bool "json-emit + json-parse VRef roundtrip" true
    (eval_session sess
       "(equal? (json-parse (json-emit (ref 'user \"u-9\"))) (ref 'user \"u-9\"))"
     = Ast.VBool true);
  (* Arbitrary user JSON {"ref":["heads","main"]} must NOT be hijacked into VRef *)
  check bool "user JSON {\"ref\":[\"heads\",\"main\"]} is NOT a VRef" true
    (eval_session sess
       "(ref? (json-parse \"{\\\"ref\\\":[\\\"heads\\\",\\\"main\\\"]}\"))"
     = Ast.VBool false);
  check bool "user JSON {\"ref\":[\"heads\",\"main\"]} stays a normal dict" true
    (eval_session sess
       "(equal? (dict-get (json-parse \"{\\\"ref\\\":[\\\"heads\\\",\\\"main\\\"]}\") \"ref\") (list \"heads\" \"main\"))"
     = Ast.VBool true);
  check bool "legacy dict-get does not hijack {\"ref\":[\"heads\",\"main\"]}" true
    (eval_session sess
       "(ref? (dict-get \"{\\\"x\\\":{\\\"ref\\\":[\\\"heads\\\",\\\"main\\\"]}}\" \"x\"))"
     = Ast.VBool false);
  (* Empty tags in __ref__ must NOT construct a VRef *)
  check bool "{\"__ref__\":[\"\",\"\"]} does NOT decode as VRef" true
    (eval_session sess
       "(ref? (json-parse \"{\\\"__ref__\\\":[\\\"\\\",\\\"\\\"]}\"))"
     = Ast.VBool false);
  check bool "{\"__ref__\":[\"user\",\"   \"]} does NOT decode as VRef" true
    (eval_session sess
       "(ref? (json-parse \"{\\\"__ref__\\\":[\\\"user\\\",\\\"   \\\"]}\"))"
     = Ast.VBool false);
  (* Invalid ref construction rejected *)
  let raises_interp code =
    try ignore (eval_session sess code); false
    with Ast.Interp_error _ -> true
  in
  check bool "ref rejects empty id" true (raises_interp "(ref 'user \"\")");
  check bool "ref rejects empty type" true (raises_interp "(ref \"\" \"u-1\")");
  check bool "ref-type rejects non-ref" true (raises_interp "(ref-type \"u-1\")");

  (* Eager (deref ...) and (get 'type ref) call-time verification *)
  check bool "deref matching ref returns VNil on no-DB store" true
    (eval_session sess "(deref (ref 'user \"00000000-0000-0000-0000-000000000001\"))"
     = Ast.VNil);
  check bool "deref with matching expected type returns VNil on no-DB store" true
    (eval_session sess
       "(deref (ref 'user \"00000000-0000-0000-0000-000000000001\") 'user)"
     = Ast.VNil);
  check bool "get with matching ref returns VNil on no-DB store" true
    (eval_session sess
       "(get 'user (ref 'user \"00000000-0000-0000-0000-000000000001\"))"
     = Ast.VNil);
  (* Call-time mismatch MUST raise BEFORE touching DB and report the calling prim *)
  let check_type_mismatch label ~expected_prim code =
    try
      ignore (eval_session sess code);
      failf "%s: expected type-mismatch error" label
    with
    | Ast.Interp_error (Ast.Prim_error (prim_name, msg, kind)) ->
        check string (label ^ " prim") expected_prim prim_name;
        check string (label ^ " kind") "type-mismatch" kind;
        check bool (label ^ " mentions mismatch") true
          (contains ~needle:"ref type mismatch" msg)
    | exn -> failf "%s: unexpected exn %s" label (Printexc.to_string exn)
  in
  check_type_mismatch "deref mismatched expected type" ~expected_prim:"deref"
    "(deref (ref 'calendar \"00000000-0000-0000-0000-000000000001\") 'user)";
  check_type_mismatch "get mismatched ref tag" ~expected_prim:"get"
    "(get 'user (ref 'calendar \"00000000-0000-0000-0000-000000000001\"))";
  check bool "deref rejects plain string" true
    (raises_interp "(deref \"00000000-0000-0000-0000-000000000001\")");
  (* update-field prim accepts VRef (reaches no-DB failed error, not bad-args) *)
  (match
     eval_session sess
       "(update-field 'event \"00000000-0000-0000-0000-000000000001\" \"owner\" (ref 'user \"u-1\"))"
   with
   | _ -> fail "expected no-DB error on update-field with VRef"
   | exception Ast.Interp_error (Ast.Prim_error ("update-field", _, "failed")) -> ()
   | exception exn ->
       failf "update-field with VRef raised unexpected exn: %s"
         (Printexc.to_string exn));

  (* Real Nopales eval of spec (deftype ...) + rejection of inheritance *)
  check bool "eval spec deftype succeeds on no-DB store" true
    (eval_session sess
       "(deftype 'event '(fields (title :string) (start :timestamptz) (end :timestamptz) (owner :ref user) (attendees :array (ref user))))"
     = Ast.VStr "defined type event");
  check bool "eval deftype rejects :extends inheritance" true
    (raises_interp "(deftype 'admin '(:extends user) '(level :int))");

  (* Effect classification *)
  List.iter
    (fun p ->
       check bool (p ^ " is pure") true
         (Effect.EffSet.is_pure (Effect.strict_prim_effects p)))
    [ "ref"; "ref?"; "ref-type"; "ref-id" ];
  check bool "deref is ReadDb" true
    (Effect.EffSet.mem Effect.ReadDb (Effect.strict_prim_effects "deref"))

let () =
  run "object_model_type_system"
    [ ( "field-type-lattice"
      , [ test_case "all 7 field types + strict rejection" `Quick
            test_primitive_field_types
        ; test_case "timestamptz ISO-8601/RFC-3339 validation" `Quick
            test_timestamptz_validation
        ; test_case "homogeneous :array validation" `Quick
            test_homogeneous_arrays
        ; test_case ":ref <type> tagged validation" `Quick
            test_ref_field_validation
        ; test_case "single-field validation (update-field)" `Quick
            test_single_field_validation ] )
    ; ( "deftype-and-graphs"
      , [ test_case "deftype parsing, legacy compat, invalid & no-inheritance"
            `Quick test_deftype_parsing
        ; test_case "cyclic type graphs (self + mutual)" `Quick
            test_cyclic_type_graphs ] )
    ; ( "refs-and-deref"
      , [ test_case "tagged (ref ...) + JSON/dict + eager (deref ...) + eval"
            `Quick test_ref_values_and_eager_deref ] ) ]
