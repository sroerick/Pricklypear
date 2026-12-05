(* Pass B: AST JSON & codec round-trip properties
   (borge/formal-verification.borg#formal-verification,
    archive/plans/formal-verification-plan.md).

   Pure QCheck property suite over [Pricklypear_lisp.Ast],
   [Pricklypear_lisp.Reader], and [Prims_pure]:
     - [Ast.expr_to_json] -> [Ast.expr_of_json] exact structural &
       pretty-printer identity across all 11 [Ast.expr] constructors.
     - [Ast.expr_to_body_json] -> [Ast.expr_of_body_json] raw JSONB
       string round-trip and canonical re-serialization idempotence.
     - [Ast.value_to_json] -> [Ast.value_of_json] identity over all
       serializable [Ast.value] constructors (including Int64 extremes,
       escaped/UTF-8 strings, binary-exact floats, nested pairs/lists,
       symbols, prims, refs).
     - [Prims_pure.value_to_json] -> [Prims_pure.json_to_value] wire
       codec round-trip over JSON-safe Nopales values.
     - [Ast.expr_of_body_json] totality on arbitrary malformed strings
       (never raises an unhandled exception).
     - [Reader.pp_expr] -> [Reader.read_one] surface round-trip on the
       reader-native expression subset (Var, Lit, App).

   Needs no services (no Postgres, no HTTP). *)

open Pricklypear_lisp

(* ---- generators ---- *)

let ident_pool =
  [ "x"; "y"; "z"; "foo"; "bar-1"; "list/map"; "notes/get"; "+"; "empty?" ]

let gen_ident : string QCheck.Gen.t = QCheck.Gen.oneof_list ident_pool

let str_pool =
  [ ""; "hello"; "with spaces"; "quote\"here"; "back\\slash";
    "line1\nline2\ttab"; "71\xC2\xB0F"; "a/b:c?d=1&e=2"; "{\"json\":true}";
    "[1,2,3]" ]

let gen_str : string QCheck.Gen.t =
  QCheck.Gen.oneof
    [
      QCheck.Gen.oneof_list str_pool;
      QCheck.Gen.string_size ~gen:QCheck.Gen.printable
        (QCheck.Gen.int_range 0 24);
    ]

(* Plain text strings that do not trigger Prims_pure's JSON-shaped {/[ lift *)
let gen_plain_str : string QCheck.Gen.t =
  QCheck.Gen.oneof_list
    [ ""; "alpha"; "hello world"; "quote\"esc"; "back\\slash";
      "multi\nline\ttext"; "71\xC2\xB0F"; "plain-123" ]

let gen_int64 : int64 QCheck.Gen.t =
  QCheck.Gen.oneof
    [
      QCheck.Gen.map Int64.of_int (QCheck.Gen.int_range (-10_000) 10_000);
      QCheck.Gen.oneof_list
        [ 0L; 1L; -1L; Int64.max_int; Int64.min_int; 9_007_199_254_740_993L ];
    ]

(* Exact binary fractions (k / 4.0) so IEEE-754 decimal printing round-trips
   bit-for-bit through Yojson. *)
let gen_exact_float : float QCheck.Gen.t =
  QCheck.Gen.map
    (fun k -> float_of_int k /. 4.0)
    (QCheck.Gen.int_range (-1000) 1000)

let rec gen_serializable_value (depth : int) : Ast.value QCheck.Gen.t =
  let leaf =
    QCheck.Gen.oneof
      [
        QCheck.Gen.map (fun n -> Ast.VInt n) gen_int64;
        QCheck.Gen.map (fun f -> Ast.VFloat f) gen_exact_float;
        QCheck.Gen.map (fun s -> Ast.VStr s) gen_str;
        QCheck.Gen.map (fun s -> Ast.VSymbol s) gen_ident;
        QCheck.Gen.map (fun b -> Ast.VBool b) QCheck.Gen.bool;
        QCheck.Gen.return Ast.VNil;
        QCheck.Gen.map (fun p -> Ast.VPrim p) gen_ident;
        QCheck.Gen.map
          (fun (t, id) -> Ast.VRef (t, id))
          (QCheck.Gen.pair
             (QCheck.Gen.oneof_list [ "note"; "todo"; "user" ])
             (QCheck.Gen.oneof_list [ "id-1"; "00000000-0000-0000-0000-000000000001" ]));
      ]
  in
  if depth <= 0 then leaf
  else
    let sub () = gen_serializable_value (depth - 1) in
    QCheck.Gen.oneof_weighted
      [
        (4, leaf);
        (2, QCheck.Gen.map (fun (a, b) -> Ast.VPair (a, b))
              (QCheck.Gen.pair (sub ()) (sub ())));
        (2, QCheck.Gen.map (fun xs -> Ast.VList xs)
              (QCheck.Gen.list_size (QCheck.Gen.int_range 0 4) (sub ())));
      ]

(* Generates arbitrary Ast.expr values spanning all 11 constructors. *)
let rec gen_expr (depth : int) : Ast.expr QCheck.Gen.t =
  let leaf =
    QCheck.Gen.oneof
      [
        QCheck.Gen.map (fun s -> Ast.Var s) gen_ident;
        QCheck.Gen.map (fun v -> Ast.Lit v) (gen_serializable_value 1);
      ]
  in
  if depth <= 0 then leaf
  else
    let sub () = gen_expr (depth - 1) in
    QCheck.Gen.oneof_weighted
      [
        (3, leaf);
        (2, QCheck.Gen.map (fun (f, args) -> Ast.App (f, args))
              (QCheck.Gen.pair (sub ())
                 (QCheck.Gen.list_size (QCheck.Gen.int_range 0 3) (sub ()))));
        (2, QCheck.Gen.map (fun (n, v, b) -> Ast.Let (n, v, b))
              (QCheck.Gen.triple gen_ident (sub ()) (sub ())));
        (2, QCheck.Gen.map (fun (bs, b) -> Ast.Letrec (bs, b))
              (QCheck.Gen.pair
                 (QCheck.Gen.list_size (QCheck.Gen.int_range 0 3)
                    (QCheck.Gen.pair gen_ident (sub ())))
                 (sub ())));
        (2, QCheck.Gen.map (fun (t, th, el) -> Ast.If (t, th, el))
              (QCheck.Gen.triple (sub ()) (sub ()) (sub ())));
        (2, QCheck.Gen.map (fun (ps, b) -> Ast.Lambda (ps, b))
              (QCheck.Gen.pair
                 (QCheck.Gen.list_size (QCheck.Gen.int_range 0 3) gen_ident)
                 (sub ())));
        (2, QCheck.Gen.map (fun (n, args) -> Ast.Prim (n, args))
              (QCheck.Gen.pair gen_ident
                 (QCheck.Gen.list_size (QCheck.Gen.int_range 0 3) (sub ()))));
        (2, QCheck.Gen.map (fun (a, b) -> Ast.Seq (a, b))
              (QCheck.Gen.pair (sub ()) (sub ())));
        (2, QCheck.Gen.map (fun e -> Ast.Quote e) (sub ()));
        (2, QCheck.Gen.map (fun (n, e) -> Ast.Define (n, e))
              (QCheck.Gen.pair gen_ident (sub ())));
      ]

(* Generates Prims_pure wire-roundtrippable values (ints, floats, non-JSON
   strings, bools, nil, nested lists). *)
let rec gen_wire_value (depth : int) : Ast.value QCheck.Gen.t =
  let leaf =
    QCheck.Gen.oneof
      [
        QCheck.Gen.map (fun n -> Ast.VInt (Int64.of_int n))
          (QCheck.Gen.int_range (-100_000) 100_000);
        QCheck.Gen.map (fun f -> Ast.VFloat f) gen_exact_float;
        QCheck.Gen.map (fun s -> Ast.VStr s) gen_plain_str;
        QCheck.Gen.map (fun b -> Ast.VBool b) QCheck.Gen.bool;
        QCheck.Gen.return Ast.VNil;
      ]
  in
  if depth <= 0 then leaf
  else
    let sub () = gen_wire_value (depth - 1) in
    QCheck.Gen.oneof_weighted
      [
        (3, leaf);
        (2, QCheck.Gen.map (fun xs -> Ast.VList xs)
              (QCheck.Gen.list_size (QCheck.Gen.int_range 0 4) (sub ())));
      ]

(* Reader-native surface ASTs: Var, Lit (VInt | VStr | VBool | VNil), App.
   Reader.read_one produces these exact constructors, so pp_expr -> read_one
   must be the identity. *)
let rec gen_surface_expr (depth : int) : Ast.expr QCheck.Gen.t =
  let leaf =
    QCheck.Gen.oneof
      [
        QCheck.Gen.map (fun s -> Ast.Var s) gen_ident;
        QCheck.Gen.map (fun n -> Ast.Lit (Ast.VInt n)) gen_int64;
        QCheck.Gen.map (fun s -> Ast.Lit (Ast.VStr s)) gen_str;
        QCheck.Gen.map (fun b -> Ast.Lit (Ast.VBool b)) QCheck.Gen.bool;
        QCheck.Gen.return (Ast.Lit Ast.VNil);
      ]
  in
  if depth <= 0 then leaf
  else
    let sub () = gen_surface_expr (depth - 1) in
    QCheck.Gen.oneof_weighted
      [
        (2, leaf);
        (3, QCheck.Gen.map (fun (f, args) -> Ast.App (f, args))
              (QCheck.Gen.pair (sub ())
                 (QCheck.Gen.list_size (QCheck.Gen.int_range 0 3) (sub ()))));
      ]

let arb_expr =
  QCheck.make ~print:Reader.pp_expr_flat (gen_expr 3)

let arb_expr_deep =
  QCheck.make ~print:Reader.pp_expr_flat (gen_expr 5)

let arb_value =
  QCheck.make ~print:Reader.pp_value (gen_serializable_value 3)

let arb_wire_value =
  QCheck.make ~print:Reader.pp_value (gen_wire_value 3)

let arb_surface_expr =
  QCheck.make ~print:Reader.pp_expr_flat (gen_surface_expr 3)

(* ---- Pass B properties ---- *)

(* 1. Core AST JSON round-trip: expr_of_json (expr_to_json e) = Ok e *)
let prop_ast_json_roundtrip =
  QCheck.Test.make
    ~name:"reader.ast-json-roundtrip"
    ~count:600
    arb_expr
    (fun e ->
      let j = Ast.expr_to_json e in
      match Ast.expr_of_json j with
      | Ok back -> back = e && Reader.pp_expr back = Reader.pp_expr e
      | Error _ -> false)

(* 2. Deep AST JSON round-trip (deeper trees up to depth 5) *)
let prop_ast_json_roundtrip_deep =
  QCheck.Test.make
    ~name:"reader.ast-json-roundtrip-deep"
    ~count:200
    arb_expr_deep
    (fun e ->
      match Ast.expr_of_json (Ast.expr_to_json e) with
      | Ok back -> back = e
      | Error _ -> false)

(* 3. Store-body JSON string codec round-trip and canonical re-serialization *)
let prop_ast_body_json_roundtrip =
  QCheck.Test.make
    ~name:"reader.ast-body-json-string-roundtrip"
    ~count:500
    arb_expr
    (fun e ->
      let body = Ast.expr_to_body_json e in
      match Ast.expr_of_body_json body with
      | Some back ->
          back = e
          && Reader.pp_expr back = Reader.pp_expr e
          && Ast.expr_to_body_json back = body
      | None -> false)

(* 4. Value JSON round-trip over all serializable Ast.value constructors *)
let prop_value_json_roundtrip =
  QCheck.Test.make
    ~name:"reader.value-json-roundtrip"
    ~count:500
    arb_value
    (fun v ->
      match Ast.value_of_json (Ast.value_to_json v) with
      | Ok back -> back = v && Reader.pp_value back = Reader.pp_value v
      | Error _ -> false)

(* 5. Prims_pure wire value codec round-trip (json_to_value . value_to_json) *)
let prop_pure_wire_value_roundtrip =
  QCheck.Test.make
    ~name:"reader.codec-pure-value-roundtrip"
    ~count:400
    arb_wire_value
    (fun v ->
      let j = Prims_pure.value_to_json v in
      let back = Prims_pure.json_to_value j in
      back = v && Reader.pp_value back = Reader.pp_value v)

(* 6. Malformed body strings never raise from expr_of_body_json *)
let prop_body_codec_total_on_malformed =
  let arb_junk =
    QCheck.make
      ~print:(fun s -> Printf.sprintf "%S" s)
      (QCheck.Gen.oneof
         [
           QCheck.Gen.oneof_list
             [ ""; "{"; "{\"var\":"; "[]"; "null"; "42"; "\"str\"";
               "{\"unknown\":1}"; "{\"lit\":{\"int\":\"not-an-int\"}}";
               "{\"app\":[]}"; "{\"let\":[\"x\"]}"; "{\"lambda\":[1,2]}" ];
           QCheck.Gen.string_size ~gen:QCheck.Gen.printable
             (QCheck.Gen.int_range 0 40);
         ])
  in
  QCheck.Test.make
    ~name:"reader.ast-body-malformed-total"
    ~count:400
    arb_junk
    (fun s ->
      match Ast.expr_of_body_json s with
      | None -> true
      | Some e ->
          (* If a random string happened to be valid AST JSON, it must
             round-trip cleanly too. *)
          Ast.expr_of_body_json (Ast.expr_to_body_json e) = Some e)

(* 7. Surface round-trip: read_one (pp_expr e) = e on reader-native forms *)
let prop_surface_roundtrip =
  QCheck.Test.make
    ~name:"reader.surface-roundtrip"
    ~count:500
    arb_surface_expr
    (fun e ->
      let printed = Reader.pp_expr e in
      let back = Reader.read_one printed in
      back = e && Reader.pp_expr back = printed)

let () =
  QCheck_base_runner.run_tests_main
    [
      prop_ast_json_roundtrip;
      prop_ast_json_roundtrip_deep;
      prop_ast_body_json_roundtrip;
      prop_value_json_roundtrip;
      prop_pure_wire_value_roundtrip;
      prop_body_codec_total_on_malformed;
      prop_surface_roundtrip;
    ]
