(** Real Nopales Alcotest suite for borge/upsets.borg v1:
    - Package_manifest.parse_source for libs/upsets/lib.pp and libs/upsets-ui/lib.pp
    - data-model: idempotent deftype + find-rows/get roundtrip + pure projections
    - premise: 24-72h velocity, buy-side concentration, and correlated ladder-sweep
      detectors + ignoring resolved / late at-declaration / near-1.0 markets
    - parity-contract: identical signals between live evaluation and backtest/holdout
      replay, L-2 no-lookahead poison check, L-4 holdout-once, and >=30 settled
      holdout + positive expectancy > L-1 base-rate tax readiness gate
    - ui: private read-only routes + XSS escaping on market titles, wallets, and notes *)

open Pricklypear_lisp.Ast
module Eval = Pricklypear_lisp.Eval
module Env = Pricklypear_lisp.Env
module Reader = Pricklypear_lisp.Reader
module Manifest = Pricklypear_lisp.Package_manifest

let contains_sub ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let find_up rel =
  let rec up n dir =
    if n > 10 then Alcotest.failf "upsets_v1_test: not found: %s" rel
    else if Sys.file_exists (Filename.concat dir rel) then dir
    else
      let pp_dir = Filename.concat dir "pp" in
      if Sys.file_exists (Filename.concat pp_dir rel) then pp_dir
      else up (n + 1) (Filename.dirname dir)
  in
  up 0 (Sys.getcwd ())

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let str_of_val = function
  | VStr s | VSymbol s -> s
  | v -> Reader.pp_value v

let json_field_matches fields_json key expected =
  try
    match Yojson.Safe.from_string fields_json with
    | `Assoc kvs -> (
        match List.assoc_opt key kvs with
        | Some (`String s) -> s = expected
        | Some (`Int n) -> string_of_int n = expected
        | Some (`Float f) ->
            string_of_float f = expected || Printf.sprintf "%.12g" f = expected
        | Some (`Bool b) -> string_of_bool b = expected
        | _ -> false)
    | _ -> false
  with _ -> false

type store_row = {
  id : string;
  type_name : string;
  author : string;
  mutable fields : string;
}

type harness = {
  prims : Pricklypear_image_lib.Primitives.t;
  env : env;
  deftypes : (string, string list) Hashtbl.t;
  deftype_calls : int ref;
  rows : store_row list ref;
  routes : (string * string * string) list ref;
  public_routes : string list ref;
  req_params : (string * string) list ref;
  now_ts : int ref;
  eval_str : string -> value;
  load_source : string -> string -> unit;
  root : string;
}

let make_harness () : harness =
  let root = find_up "libs/upsets/lib.pp" in
  let prims = Pricklypear_image_lib.Primitives.make_with_defaults () in
  let env = Env.create () in
  let deftypes : (string, string list) Hashtbl.t = Hashtbl.create 16 in
  let deftype_calls = ref 0 in
  let rows : store_row list ref = ref [] in
  let next_id = ref 0 in
  let routes = ref [] in
  let public_routes = ref [] in
  let req_params = ref [] in
  let now_ts = ref 1_700_000_000 in
  let reg name fn = Pricklypear_image_lib.Primitives.register_sync prims name fn in
  reg "whoami" (fun _ -> VStr "roerick");
  reg "current-author" (fun _ -> VStr "roerick");
  reg "now" (fun _ -> VInt (Int64.of_int !now_ts));
  reg "request-param" (fun args ->
      match args with
      | [ k ] -> (
          match List.assoc_opt (str_of_val k) !req_params with
          | Some v -> VStr v
          | None -> VStr "")
      | _ -> VStr "");
  reg "render-html" (fun args ->
      match args with [ v ] -> VStr (str_of_val v) | _ -> VStr "");
  reg "deftype" (fun args ->
      match args with
      | ty :: fields ->
          incr deftype_calls;
          let tname = str_of_val ty in
          let fnames = List.map str_of_val fields in
          (match Hashtbl.find_opt deftypes tname with
           | Some prev ->
               let removed =
                 List.filter (fun f -> not (List.mem f fnames)) prev
               in
               if removed <> [] then
                 raise
                   (Interp_error
                      (Prim_error
                         ( "deftype",
                           "non-additive removal: " ^ String.concat "," removed,
                           "bad-args" )));
               let added =
                 List.filter (fun f -> not (List.mem f prev)) fnames
               in
               Hashtbl.replace deftypes tname (prev @ added)
           | None -> Hashtbl.replace deftypes tname fnames);
          VStr ("defined type " ^ tname)
      | [] ->
          raise
            (Interp_error
               (Prim_error ("deftype", "need type name", "bad-args"))));
  reg "type-fields" (fun args ->
      match args with
      | [ ty ] -> (
          match Hashtbl.find_opt deftypes (str_of_val ty) with
          | Some fs -> VList (List.map (fun s -> VStr s) fs)
          | None -> VNil)
      | _ -> VNil);
  reg "create" (fun args ->
      match args with
      | [ ty; fields ] ->
          incr next_id;
          let id = Printf.sprintf "row-%d" !next_id in
          let r =
            {
              id;
              type_name = str_of_val ty;
              author = "roerick";
              fields = str_of_val fields;
            }
          in
          rows := !rows @ [ r ];
          VStr id
      | _ -> VNil);
  reg "update" (fun args ->
      match args with
      | [ ty; id_v; fields ] -> (
          let tname = str_of_val ty and id = str_of_val id_v in
          match
            List.find_opt (fun r -> r.type_name = tname && r.id = id) !rows
          with
          | Some r ->
              r.fields <- str_of_val fields;
              VStr id
          | None -> VNil)
      | _ -> VNil);
  reg "get" (fun args ->
      match args with
      | [ ty; id_v ] -> (
          let tname = str_of_val ty and id = str_of_val id_v in
          match
            List.find_opt (fun r -> r.type_name = tname && r.id = id) !rows
          with
          | Some r -> VStr r.fields
          | None -> VNil)
      | _ -> VNil);
  reg "rows" (fun args ->
      match args with
      | ty :: _ ->
          let tname = str_of_val ty in
          VList
            (List.filter_map
               (fun r ->
                 if r.type_name = tname then Some (VPair (VStr r.id, VStr r.fields))
                 else None)
               !rows)
      | [] -> VList []);
  (* Faithful Crud.find_row: returns fields JSON only (never injects "id"!). *)
  reg "find-row" (fun args ->
      match args with
      | [ ty; f; v ] -> (
          let tname = str_of_val ty
          and key = str_of_val f
          and expected = str_of_val v in
          match
            List.find_opt
              (fun r ->
                r.type_name = tname && json_field_matches r.fields key expected)
              !rows
          with
          | Some r -> VStr r.fields
          | None -> VNil)
      | _ -> VNil);
  let parse_filter_args rest =
    let rec go acc = function
      | [] -> (List.rev acc, 500)
      | [ VInt n ] -> (List.rev acc, Int64.to_int n)
      | [ VStr _ ] -> (List.rev acc, 500)
      | [ VInt n; VStr _ ] -> (List.rev acc, Int64.to_int n)
      | k :: v :: tl -> go ((str_of_val k, str_of_val v) :: acc) tl
      | [ _ ] -> (List.rev acc, 500)
    in
    go [] rest
  in
  let filter_rows tname filters limit =
    let matched =
      List.filter
        (fun r ->
          r.type_name = tname
          && List.for_all
               (fun (k, v) -> json_field_matches r.fields k v)
               filters)
        !rows
    in
    let rec take n = function
      | [] -> []
      | x :: xs -> if n <= 0 then [] else x :: take (n - 1) xs
    in
    take limit matched
  in
  reg "find-rows" (fun args ->
      match args with
      | ty :: rest ->
          let tname = str_of_val ty in
          let filters, limit = parse_filter_args rest in
          VList
            (List.map
               (fun r -> VPair (VStr r.id, VStr r.fields))
               (filter_rows tname filters limit))
      | [] -> VList []);
  reg "find-rows-author" (fun args ->
      match args with
      | ty :: rest ->
          let tname = str_of_val ty in
          let filters, limit = parse_filter_args rest in
          VList
            (List.map
               (fun r -> VList [ VStr r.id; VStr r.author; VStr r.fields ])
               (filter_rows tname filters limit))
      | [] -> VList []);
  reg "route" (fun args ->
      match args with
      | [ p; h ] ->
          routes := !routes @ [ (str_of_val p, str_of_val h, "private") ];
          VStr (str_of_val p)
      | [ p; h; vis ] ->
          routes := !routes @ [ (str_of_val p, str_of_val h, str_of_val vis) ];
          VStr (str_of_val p)
      | _ ->
          raise
            (Interp_error (Prim_error ("route", "bad args", "bad-args"))));
  reg "public-route" (fun args ->
      match args with
      | p :: _ ->
          public_routes := str_of_val p :: !public_routes;
          VStr (str_of_val p)
      | [] -> VNil);
  reg "schedule" (fun _ -> VStr "ok");
  reg "schedules" (fun _ -> VList []);
  reg "http-get" (fun _ ->
      VStr {|{"ok":true,"status":200,"body":"[]","err":""}|});
  Hashtbl.iter (fun name _ -> Env.define env name (VPrim name)) prims;
  List.iter
    (fun n -> Env.define env n (VPrim n))
    [ "apply"; "list/map"; "list/filter"; "list/foldl"; "list/foldr" ];
  let eval_expr expr =
    try
      Pricklypear_image_lib.Control_rim.run ~prims (fun () ->
          Eval.eval
            ~budget:(Eval.make_budget ~limit:10_000_000 ())
            ~prims:Eval.empty_prims env expr)
    with Interp_error err ->
      let msg =
        match err with
        | User_error (m, c) -> Printf.sprintf "User_error(%s): %s" c m
        | Prim_error (p, m, c) -> Printf.sprintf "Prim_error(%s,%s): %s" p c m
        | Unbound_var s -> "Unbound_var: " ^ s
        | Parse_error (m, l, c) -> Printf.sprintf "Parse_error(%d:%d): %s" l c m
        | Budget_exceeded -> "Budget_exceeded"
        | e -> Printf.sprintf "Interp_error(%s)" (Printexc.to_string (Interp_error e))
      in
      Alcotest.failf "eval error: %s" msg
  in
  let rec eval_form_or_pkg label expr =
    match expr with
    | App (Var "package", args) -> (
        let form = App (Var "package", args) in
        match Manifest.parse_form form with
        | Error e -> Alcotest.failf "%s package manifest error: %s" label e
        | Ok _ ->
            let body = match args with _ :: rest -> rest | [] -> [] in
            List.iter
              (fun f ->
                if not (Manifest.is_clause f) then eval_form_or_pkg label f)
              body)
    | _ -> ignore (eval_expr expr)
  in
  let load_source label src =
    let clean = Pricklypear_image_lib.Loader.strip_line_comments src in
    let forms =
      try Reader.read_all clean
      with Reader.Reader_error (m, l, c) ->
        Alcotest.failf "%s reader error at %d:%d: %s" label l c m
    in
    List.iter (eval_form_or_pkg label) forms
  in
  let eval_str src =
    let forms = Reader.read_all src in
    List.fold_left (fun _ e -> eval_expr e) VNil forms
  in
  let load_rel rel =
    load_source rel (read_file (Filename.concat root rel))
  in
  load_rel "libs/std/lib.pp";
  load_rel "libs/html/lib.pp";
  load_rel "libs/upsets/lib.pp";
  load_rel "libs/upsets-ui/lib.pp";
  {
    prims;
    env;
    deftypes;
    deftype_calls;
    rows;
    routes;
    public_routes;
    req_params;
    now_ts;
    eval_str;
    load_source;
    root;
  }

(* ---- 1. Package manifest + private routes + no signing prims ------------ *)

let test_manifest_and_routes () =
  let h = make_harness () in
  let core_src =
    read_file (Filename.concat h.root "libs/upsets/lib.pp")
  in
  let ui_src =
    read_file (Filename.concat h.root "libs/upsets-ui/lib.pp")
  in
  (match Manifest.parse_source core_src with
   | Ok (Some m) ->
       Alcotest.(check string) "core package name" "upsets" m.name;
       Alcotest.(check bool) "core requires std" true (List.mem "std" m.requires);
       Alcotest.(check bool) "core exports sort-by" true (List.mem "upsets/sort-by" m.exports);
       Alcotest.(check bool) "core exports non-empty" true (List.length m.exports > 20)
   | Ok None -> Alcotest.fail "libs/upsets/lib.pp missing (package upsets ...)"
   | Error e -> Alcotest.fail ("libs/upsets/lib.pp manifest error: " ^ e));
  (match Manifest.parse_source ui_src with
   | Ok (Some m) ->
       Alcotest.(check string) "ui package name" "upsets-ui" m.name;
       Alcotest.(check bool) "ui requires std" true (List.mem "std" m.requires);
       Alcotest.(check bool) "ui requires html" true (List.mem "html" m.requires);
       Alcotest.(check bool) "ui requires upsets" true (List.mem "upsets" m.requires);
       Alcotest.(check bool) "ui exports non-empty" true (List.length m.exports >= 6)
   | Ok None -> Alcotest.fail "libs/upsets-ui/lib.pp missing (package upsets-ui ...)"
   | Error e -> Alcotest.fail ("libs/upsets-ui/lib.pp manifest error: " ^ e));
  Alcotest.(check int) "no public-route calls" 0 (List.length !(h.public_routes));
  Alcotest.(check bool) "routes registered" true (List.length !(h.routes) >= 6);
  List.iter
    (fun (path, _handler, vis) ->
      Alcotest.(check string) ("route " ^ path ^ " is private") "private" vis)
    !(h.routes);
  Alcotest.(check bool)
    "no rsa-sign in core" false (contains_sub ~needle:"rsa-sign" core_src);
  Alcotest.(check bool)
    "no eip712-sign in core" false (contains_sub ~needle:"eip712-sign" core_src);
  Alcotest.(check bool)
    "no rsa-sign in ui" false (contains_sub ~needle:"rsa-sign" ui_src);
  Alcotest.(check bool)
    "no eip712-sign in ui" false (contains_sub ~needle:"eip712-sign" ui_src)

(* ---- 2. data-model: idempotent deftype + row roundtrip + projections ---- *)

let test_data_model () =
  let h = make_harness () in
  let calls_before = !(h.deftype_calls) in
  Alcotest.(check bool) "deftypes declared on load" true (calls_before >= 10);
  let res = h.eval_str "(upsets/ensure-schema)" in
  Alcotest.(check string) "idempotent ensure-schema" "ok" (str_of_val res);
  Alcotest.(check int)
    "second ensure-schema succeeds" (calls_before + 10) !(h.deftype_calls);
  Alcotest.(check bool)
    "pm-market declared" true (Hashtbl.mem h.deftypes "pm-market");
  Alcotest.(check bool)
    "upsets-wallet declared" true (Hashtbl.mem h.deftypes "upsets-wallet");
  Alcotest.(check bool)
    "signal declared" true (Hashtbl.mem h.deftypes "signal");
  Alcotest.(check bool)
    "paper-order declared" true (Hashtbl.mem h.deftypes "paper-order");
  Alcotest.(check bool)
    "sim-manifest declared" true (Hashtbl.mem h.deftypes "sim-manifest");
  (* Upsert same market twice -> single row updated via find-rows, never find-row id *)
  ignore
    (h.eval_str
       {|(upsets/upsert-market-record
           (json-parse "{\"condition-id\":\"cid-1\",\"question\":\"Q1\",\"slug\":\"q1\",\"last-odds\":0.18,\"watched\":true,\"status\":\"open\",\"cluster\":\"clacton\"}"))|});
  ignore
    (h.eval_str
       {|(upsets/upsert-market-record
           (json-parse "{\"condition-id\":\"cid-1\",\"question\":\"Q1 updated\",\"slug\":\"q1\",\"last-odds\":0.24,\"watched\":true,\"status\":\"open\",\"cluster\":\"clacton\"}"))|});
  let m_rows = List.filter (fun r -> r.type_name = "pm-market") !(h.rows) in
  Alcotest.(check int) "market upsert idempotent" 1 (List.length m_rows);
  Alcotest.(check bool)
    "market updated" true
    (json_field_matches (List.hd m_rows).fields "question" "Q1 updated");
  (* Flow upsert accumulates same bucket *)
  ignore (h.eval_str {|(upsets/flow-upsert "cid-1" "w-alpha" "YES" 1200 2 1700000000 1700000100)|});
  ignore (h.eval_str {|(upsets/flow-upsert "cid-1" "w-alpha" "YES" 800 1 1700000000 1700000200)|});
  let f_rows = List.filter (fun r -> r.type_name = "wallet-flow") !(h.rows) in
  Alcotest.(check int) "wallet-flow bucket deduped" 1 (List.length f_rows);
  Alcotest.(check bool)
    "wallet-flow usd summed" true
    (json_field_matches (List.hd f_rows).fields "usd" "2000");
  (* Wallet upsert + signal + paper-order + manifest roundtrip *)
  ignore
    (h.eval_str
       {|(upsets/upsert-wallet (json-parse "{\"wallet\":\"w-alpha\",\"cluster\":\"clacton\",\"realized-pnl\":450.5,\"total-usd\":2000,\"markets-count\":1,\"wins\":1,\"losses\":0,\"updated-at\":1700000200}"))|});
  let sig_id =
    str_of_val
      (h.eval_str
         {|(upsets/create-signal (json-parse "{\"market_id\":\"cid-1\",\"side\":\"YES\",\"kind\":\"VELOCITY\",\"score\":3.4,\"odds\":0.24,\"evidence\":\"{}\",\"ts\":1700000200}") "rule-1" "open")|})
  in
  let roundtrip_sig = h.eval_str (Printf.sprintf {|(upsets/find-by-id (quote signal) %S)|} sig_id) in
  (match roundtrip_sig with
   | VPair (VStr rid, VStr fields) ->
       Alcotest.(check string) "signal id roundtrip" sig_id rid;
       Alcotest.(check bool)
         "signal market-id" true (json_field_matches fields "market-id" "cid-1")
   | v -> Alcotest.fail ("unexpected find-by-id result: " ^ Reader.pp_value v));
  let author_rows =
    h.eval_str {|(find-rows-author (quote signal) "market-id" "cid-1" 10)|}
  in
  (match author_rows with
   | VList [ VList [ VStr rid; VStr author; VStr fields ] ] ->
       Alcotest.(check string) "find-rows-author id" sig_id rid;
       Alcotest.(check string) "find-rows-author author" "roerick" author;
       Alcotest.(check bool)
         "find-rows-author market-id" true
         (json_field_matches fields "market-id" "cid-1")
   | v -> Alcotest.fail ("unexpected find-rows-author result: " ^ Reader.pp_value v));
  ignore
    (h.eval_str
       (Printf.sprintf
          {|(upsets/create-paper-order %S "cid-1" "YES" "VELOCITY" 0.25 100 1700000300 "rule-1" "man-1" "holdout")|}
          sig_id));
  let ledger_json = str_of_val (h.eval_str {|(upsets/project-ledger-summary (rows (quote paper-order) 100))|}) in
  Alcotest.(check bool)
    "ledger total_orders=1" true (json_field_matches ledger_json "total_orders" "1");
  Alcotest.(check bool)
    "ledger open_count=1" true (json_field_matches ledger_json "open_count" "1");
  (* Pure odds projection enforces ts <= as-of-ts *)
  ignore (h.eval_str {|(create (quote pm-odds) (upsets/odds-row-json "cid-1" 1700000100 0.20))|});
  ignore (h.eval_str {|(create (quote pm-odds) (upsets/odds-row-json "cid-1" 1700000500 0.99))|});
  let pts =
    h.eval_str {|(upsets/project-market-odds (rows (quote pm-odds) 100) "cid-1" 1700000200)|}
  in
  (match pts with
   | VList [ _ ] -> ()
   | v -> Alcotest.fail ("expected 1 as-of odds point, got " ^ Reader.pp_value v))

(* ---- 3. premise: 24-72h anomaly detectors & late/near-1.0 guards --------- *)

let test_premise_detectors () =
  let h = make_harness () in
  let t = 1_700_000_000 in
  let end_48h = t + (48 * 3600) in
  let end_1h = t + 3600 in
  let script =
    Printf.sprintf
      {|
      (let* ((t %d)
             (end48 %d)
             (end1 %d)
             (markets
               (list
                 (json-parse (string-append "{\"id\":\"m-vel\",\"condition-id\":\"m-vel\",\"status\":\"open\",\"resolved-ts\":" (as-str end48) ",\"cluster\":\"\"}"))
                 (json-parse (string-append "{\"id\":\"m-conc\",\"condition-id\":\"m-conc\",\"status\":\"open\",\"resolved_ts\":" (as-str end48) ",\"cluster\":\"\"}"))
                 (json-parse (string-append "{\"id\":\"m-lad-1\",\"condition-id\":\"m-lad-1\",\"status\":\"open\",\"resolved-ts\":" (as-str end48) ",\"cluster\":\"clacton\"}"))
                 (json-parse (string-append "{\"id\":\"m-lad-2\",\"condition-id\":\"m-lad-2\",\"status\":\"open\",\"resolved-ts\":" (as-str end48) ",\"cluster\":\"clacton\"}"))
                 (json-parse (string-append "{\"id\":\"m-lad-3\",\"condition-id\":\"m-lad-3\",\"status\":\"open\",\"resolved-ts\":" (as-str end48) ",\"cluster\":\"clacton\"}"))
                 (json-parse (string-append "{\"id\":\"m-late\",\"condition-id\":\"m-late\",\"status\":\"open\",\"resolved_ts\":" (as-str end1) ",\"cluster\":\"\"}"))
                 (json-parse (string-append "{\"id\":\"m-near1\",\"condition-id\":\"m-near1\",\"status\":\"open\",\"resolved-ts\":" (as-str end48) ",\"cluster\":\"\"}"))
                 (json-parse (string-append "{\"id\":\"m-closed\",\"condition-id\":\"m-closed\",\"status\":\"closed\",\"resolved-ts\":" (as-str end48) ",\"cluster\":\"\"}"))))
             (odds
               (list
                 ;; m-vel: 5 baseline points around 0.12 then jump to 0.28 at t
                 (list (cons "market_id" "m-vel") (cons "ts" (- t 18000)) (cons "p" 0.11))
                 (list (cons "market_id" "m-vel") (cons "ts" (- t 14400)) (cons "p" 0.12))
                 (list (cons "market_id" "m-vel") (cons "ts" (- t 10800)) (cons "p" 0.12))
                 (list (cons "market_id" "m-vel") (cons "ts" (- t 7200))  (cons "p" 0.13))
                 (list (cons "market_id" "m-vel") (cons "ts" (- t 3600))  (cons "p" 0.12))
                 (list (cons "market_id" "m-vel") (cons "ts" t)           (cons "p" 0.28))
                 ;; m-conc: cheap odds 0.22
                 (list (cons "market_id" "m-conc") (cons "ts" t) (cons "p" 0.22))
                 ;; m-lad-1..3: cheap ladder odds
                 (list (cons "market_id" "m-lad-1") (cons "ts" t) (cons "p" 0.18))
                 (list (cons "market_id" "m-lad-2") (cons "ts" t) (cons "p" 0.25))
                 (list (cons "market_id" "m-lad-3") (cons "ts" t) (cons "p" 0.31))
                 ;; m-late: identical velocity spike, but only 1h before resolution (must be ignored!)
                 (list (cons "market_id" "m-late") (cons "ts" (- t 18000)) (cons "p" 0.11))
                 (list (cons "market_id" "m-late") (cons "ts" (- t 14400)) (cons "p" 0.12))
                 (list (cons "market_id" "m-late") (cons "ts" (- t 10800)) (cons "p" 0.12))
                 (list (cons "market_id" "m-late") (cons "ts" (- t 7200))  (cons "p" 0.13))
                 (list (cons "market_id" "m-late") (cons "ts" (- t 3600))  (cons "p" 0.12))
                 (list (cons "market_id" "m-late") (cons "ts" t)           (cons "p" 0.28))
                 ;; m-near1: odds already ~= 1.0 (0.97) (must be ignored!)
                 (list (cons "market_id" "m-near1") (cons "ts" (- t 18000)) (cons "p" 0.70))
                 (list (cons "market_id" "m-near1") (cons "ts" (- t 14400)) (cons "p" 0.71))
                 (list (cons "market_id" "m-near1") (cons "ts" (- t 10800)) (cons "p" 0.72))
                 (list (cons "market_id" "m-near1") (cons "ts" (- t 7200))  (cons "p" 0.71))
                 (list (cons "market_id" "m-near1") (cons "ts" (- t 3600))  (cons "p" 0.72))
                 (list (cons "market_id" "m-near1") (cons "ts" t)           (cons "p" 0.97))
                 ;; m-closed: closed market (must be ignored!)
                 (list (cons "market_id" "m-closed") (cons "ts" t) (cons "p" 0.20))))
             (flows
               (list
                 ;; concentration on m-conc (top-1 = 4500 / 5000 = 0.90)
                 (list (cons "market_id" "m-conc") (cons "wallet" "w-conc-1") (cons "side" "YES") (cons "usd" 4500.0) (cons "first_ts" (- t 1800)) (cons "last_ts" (- t 600)))
                 (list (cons "market_id" "m-conc") (cons "wallet" "w-conc-2") (cons "side" "YES") (cons "usd" 500.0)  (cons "first_ts" (- t 1800)) (cons "last_ts" (- t 600)))
                 ;; ladder sweep by w-flip across 3 clacton buckets
                 (list (cons "market_id" "m-lad-1") (cons "wallet" "w-flip") (cons "side" "YES") (cons "usd" 2500.0) (cons "first_ts" (- t 3600)) (cons "last_ts" (- t 300)))
                 (list (cons "market_id" "m-lad-2") (cons "wallet" "w-flip") (cons "side" "YES") (cons "usd" 2000.0) (cons "first_ts" (- t 3600)) (cons "last_ts" (- t 200)))
                 (list (cons "market_id" "m-lad-3") (cons "wallet" "w-flip") (cons "side" "YES") (cons "usd" 1500.0) (cons "first_ts" (- t 3600)) (cons "last_ts" (- t 100)))
                 ;; heavy flow on m-late, m-near1, m-closed (all must be ignored!)
                 (list (cons "market_id" "m-late")   (cons "wallet" "w-bad1") (cons "side" "YES") (cons "usd" 5000.0) (cons "first_ts" (- t 1200)) (cons "last_ts" (- t 100)))
                 (list (cons "market_id" "m-near1")  (cons "wallet" "w-bad2") (cons "side" "YES") (cons "usd" 5000.0) (cons "first_ts" (- t 1200)) (cons "last_ts" (- t 100)))
                 (list (cons "market_id" "m-closed") (cons "wallet" "w-bad3") (cons "side" "YES") (cons "usd" 5000.0) (cons "first_ts" (- t 1200)) (cons "last_ts" (- t 100)))))
             (rule
               (json-parse
                 "{\"velocity\":{\"window\":21600,\"z\":2.0,\"min_odds\":0.05,\"max_odds\":0.65,\"min_move\":0.05},\"concentration\":{\"window\":86400,\"topk\":3,\"min_share\":0.50,\"min_usd\":2000,\"min_odds\":0.05,\"max_odds\":0.65},\"ladder\":{\"window\":86400,\"min_markets\":3,\"min_usd\":5000,\"min_odds\":0.05,\"max_odds\":0.65},\"sharp\":null,\"sizing\":{\"frac\":0.02,\"bankroll\":10000,\"cap\":500,\"slip_coef\":0.25,\"max_slip\":0.15,\"fees_bps\":20,\"cooldown\":86400}}")))
        (json-emit (list/map upsets/signal-canonical-json (upsets/evaluate-live markets odds flows (list) rule t))))
      |}
      t end_48h end_1h
  in
  let out_json = str_of_val (h.eval_str script) in
  let parsed =
    match Yojson.Safe.from_string out_json with
    | `List xs ->
        List.map
          (function
            | `String s -> Yojson.Safe.from_string s
            | j -> j)
          xs
    | _ -> Alcotest.fail ("expected JSON list of signals, got: " ^ out_json)
  in
  let has_sig mid kind =
    List.exists
      (fun j ->
        let open Yojson.Safe.Util in
        member "market_id" j = `String mid && member "kind" j = `String kind)
      parsed
  in
  let has_any mid =
    List.exists
      (fun j -> Yojson.Safe.Util.member "market_id" j = `String mid)
      parsed
  in
  Alcotest.(check bool) "detects VELOCITY on m-vel" true (has_sig "m-vel" "VELOCITY");
  Alcotest.(check bool) "detects CONCENTRATION on m-conc" true (has_sig "m-conc" "CONCENTRATION");
  Alcotest.(check bool) "detects LADDER-SWEEP on m-lad-1" true (has_sig "m-lad-1" "LADDER-SWEEP");
  Alcotest.(check bool) "detects LADDER-SWEEP on m-lad-2" true (has_sig "m-lad-2" "LADDER-SWEEP");
  Alcotest.(check bool) "detects LADDER-SWEEP on m-lad-3" true (has_sig "m-lad-3" "LADDER-SWEEP");
  Alcotest.(check bool) "ignores late 1h market m-late" false (has_any "m-late");
  Alcotest.(check bool) "ignores near-1.0 market m-near1" false (has_any "m-near1");
  Alcotest.(check bool) "ignores closed market m-closed" false (has_any "m-closed")

(* ---- 4. parity-contract: live == replay, L-2 poison, L-4 gate ------------ *)

let test_parity_contract_and_gates () =
  let h = make_harness () in
  let t0 = 1_700_000_000 in
  let t_sig = t0 + (6 * 3600) in
  let t_fill = t_sig + 3600 in
  let t_res = t_sig + (48 * 3600) in
  let script =
    Printf.sprintf
      {|
      (let* ((t0 %d)
             (tsig %d)
             (tfill %d)
             (tres %d)
             (markets
               (list
                 (list (cons "id" "m-par") (cons "condition-id" "m-par") (cons "status" "open") (cons "resolved-ts" tres) (cons "outcome-won" "YES") (cons "cluster" ""))))
             (odds-clean
               (list
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 3600))  (cons "p" 0.14))
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 7200))  (cons "p" 0.15))
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 10800)) (cons "p" 0.14))
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 14400)) (cons "p" 0.15))
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 18000)) (cons "p" 0.14))
                 (list (cons "market_id" "m-par") (cons "ts" tsig)         (cons "p" 0.30))
                 (list (cons "market_id" "m-par") (cons "ts" tfill)        (cons "p" 0.32))))
             ;; Poisoned future points strictly after tsig
             (odds-poisoned
               (list
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 3600))  (cons "p" 0.14))
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 7200))  (cons "p" 0.15))
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 10800)) (cons "p" 0.14))
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 14400)) (cons "p" 0.15))
                 (list (cons "market_id" "m-par") (cons "ts" (+ t0 18000)) (cons "p" 0.14))
                 (list (cons "market_id" "m-par") (cons "ts" tsig)         (cons "p" 0.30))
                 (list (cons "market_id" "m-par") (cons "ts" (+ tsig 100)) (cons "p" 0.99))))
             (flows
               (list
                 (list (cons "market_id" "m-par") (cons "wallet" "w1") (cons "side" "YES") (cons "usd" 2500.0) (cons "first_ts" (- tsig 1800)) (cons "last_ts" tsig))))
             (rule
               (json-parse
                 "{\"velocity\":{\"window\":21600,\"z\":2.0,\"min_odds\":0.05,\"max_odds\":0.65,\"min_move\":0.05},\"concentration\":{\"window\":86400,\"topk\":3,\"min_share\":0.50,\"min_usd\":1000,\"min_odds\":0.05,\"max_odds\":0.65},\"ladder\":null,\"sharp\":null,\"sizing\":{\"frac\":0.02,\"bankroll\":10000,\"cap\":500,\"slip_coef\":0.25,\"max_slip\":0.15,\"fees_bps\":20,\"cooldown\":86400}}"))
             (snap
               (list
                 (cons "name" "par-snap")
                 (cons "window_kind" "holdout")
                 (cons "from" t0)
                 (cons "to" tres)
                 (cons "markets" markets)
                 (cons "odds" odds-clean)
                 (cons "flows" flows)))
             (live-sigs (list/map upsets/signal-canonical-json (upsets/evaluate-live markets odds-clean flows (list) rule tsig)))
             (poison-sigs (list/map upsets/signal-canonical-json (upsets/evaluate-live markets odds-poisoned flows (list) rule tsig)))
             (rep (upsets/replay-snapshot snap rule (list)))
             (rep-sigs (list/map upsets/signal-canonical-json (dict-get rep "signals")))
             ;; Second holdout contact on same (dataset_hash, rule_hash) must be refused
             (prior (list (list (cons "dataset_hash" (dict-get rep "dataset_hash")) (cons "rule_hash" (dict-get rep "rule_hash")) (cons "window_kind" "holdout"))))
             (rep2 (upsets/replay-snapshot snap rule prior))
             ;; L-4 execution readiness gates
             (gate-29 (upsets/execution-ready? 29 5.0 0.5 #t))
             (gate-neg (upsets/execution-ready? 30 -0.5 0.0 #t))
             (gate-tax (upsets/execution-ready? 30 0.4 0.5 #t))
             (gate-30 (upsets/execution-ready? 30 5.0 0.5 #t)))
        (json-emit
          (list
            (cons "live" (string-join live-sigs "\n"))
            (cons "poison" (string-join poison-sigs "\n"))
            (cons "replay" (string-join rep-sigs "\n"))
            (cons "live_count" (length live-sigs))
            (cons "rep_ok" (dict-get rep "ok"))
            (cons "rep2_ok" (dict-get rep2 "ok"))
            (cons "rep_settled" (dict-get (dict-get rep "metrics") "n_settled"))
            (cons "rep_ready" (dict-get (dict-get rep "readiness") "ready"))
            (cons "rep_ready_count" (dict-get (dict-get rep "readiness") "settled_count"))
            (cons "rep_tax_nonempty" (> (length (dict-get rep "tax_all")) 0))
            (cons "gate29" (dict-get gate-29 "ready"))
            (cons "gateneg" (dict-get gate-neg "ready"))
            (cons "gatetax" (dict-get gate-tax "ready"))
            (cons "gate30" (dict-get gate-30 "ready")))))
      |}
      t0 t_sig t_fill t_res
  in
  let out_json = str_of_val (h.eval_str script) in
  let j = Yojson.Safe.from_string out_json in
  let open Yojson.Safe.Util in
  let live = member "live" j |> to_string in
  let poison = member "poison" j |> to_string in
  let replay = member "replay" j |> to_string in
  let live_count = member "live_count" j |> to_int in
  Alcotest.(check bool) "live emitted >= 2 signals" true (live_count >= 2);
  Alcotest.(check string)
    "live == replay byte-identical signals" live replay;
  Alcotest.(check string)
    "L-2 poison-the-future byte-identical at t" live poison;
  Alcotest.(check bool) "first holdout replay ok" true (member "rep_ok" j |> to_bool);
  Alcotest.(check bool) "second holdout replay refused" false (member "rep2_ok" j |> to_bool);
  Alcotest.(check int) "replay settled orders" 2 (member "rep_settled" j |> to_int);
  Alcotest.(check bool) "replay readiness false (<30)" false (member "rep_ready" j |> to_bool);
  Alcotest.(check int) "replay readiness settled_count=2" 2 (member "rep_ready_count" j |> to_int);
  Alcotest.(check bool) "replay computes L-1 tax bands" true (member "rep_tax_nonempty" j |> to_bool);
  Alcotest.(check bool) "<30 settled holdout keeps gate closed" false (member "gate29" j |> to_bool);
  Alcotest.(check bool) "negative expectancy keeps gate closed" false (member "gateneg" j |> to_bool);
  Alcotest.(check bool) "below L-1 base-rate tax keeps gate closed" false (member "gatetax" j |> to_bool);
  Alcotest.(check bool) ">=30 positive expectancy > tax reports ready" true (member "gate30" j |> to_bool)

(* ---- 5. UI: XSS escaping on market titles, wallets, and notes ----------- *)

let test_ui_xss_escaping () =
  let h = make_harness () in
  ignore
    (h.eval_str
       {|(create (quote pm-market)
           "{\"condition-id\":\"cid-xss\",\"question\":\"<script>alert('mkt')</script>\",\"slug\":\"xss\",\"token-yes\":\"ty\",\"token-no\":\"tn\",\"vol\":1000,\"end\":\"2026-12-31\",\"status\":\"open\",\"last-odds\":0.2,\"observed-at\":1700000000,\"category\":\"politics\",\"watched\":true,\"last-odds-ts\":0,\"last-flow-ts\":0,\"cluster\":\"<svg onload=alert('cl')>\",\"resolved-ts\":0,\"outcome-won\":\"\",\"note\":\"\\\"><img src=x onerror=alert('note')>\"}")|});
  ignore
    (h.eval_str
       {|(create (quote signal)
           "{\"market-id\":\"cid-xss\",\"side\":\"YES\",\"kind\":\"VELOCITY\",\"score\":4.2,\"odds\":0.2,\"evidence-json\":\"<b><script>alert('ev')</script></b>\",\"fired-at\":1700000100,\"rule-id\":\"r1\",\"status\":\"open\",\"note\":\"<script>alert('signote')</script>\"}")|});
  ignore
    (h.eval_str
       {|(create (quote wallet-flow)
           "{\"market-id\":\"cid-xss\",\"wallet\":\"<script>alert('wallet')</script>\",\"side\":\"YES\",\"usd\":2500,\"n\":3,\"first-ts\":1700000000,\"last-ts\":1700000100,\"bucket\":1700000000}")|});
  ignore
    (h.eval_str
       {|(create (quote upsets-wallet)
           "{\"wallet\":\"<script>alert('wallet2')</script>\",\"cluster\":\"<svg onload=alert('cl2')>\",\"realized-pnl\":100,\"total-usd\":2500,\"markets-count\":1,\"wins\":1,\"losses\":0,\"updated-at\":1700000100}")|});
  ignore
    (h.eval_str
       {|(create (quote pm-odds) "{\"market-id\":\"cid-xss\",\"ts\":1700000000,\"p\":0.20}")|});
  ignore
    (h.eval_str
       {|(create (quote pm-odds) "{\"market-id\":\"cid-xss\",\"ts\":1700000100,\"p\":0.30}")|});
  let assert_safe label html =
    Alcotest.(check bool)
      (label ^ ": no raw <script>") false (contains_sub ~needle:"<script>" html);
    Alcotest.(check bool)
      (label ^ ": no raw <img src=x") false (contains_sub ~needle:"<img src=x" html);
    Alcotest.(check bool)
      (label ^ ": no raw <svg onload=") false (contains_sub ~needle:"<svg onload=" html)
  in
  let board_html = str_of_val (h.eval_str "(upsets/ui/board-page)") in
  assert_safe "board-page" board_html;
  Alcotest.(check bool)
    "board escapes market title" true
    (contains_sub ~needle:"&lt;script&gt;alert(&#x27;mkt&#x27;)&lt;/script&gt;" board_html
     || contains_sub ~needle:"&lt;script&gt;alert('mkt')&lt;/script&gt;" board_html
     || contains_sub ~needle:"&lt;script&gt;" board_html);
  h.req_params := [ ("mid", "cid-xss") ];
  let market_html = str_of_val (h.eval_str "(upsets/ui/market-page)") in
  assert_safe "market-page" market_html;
  Alcotest.(check bool)
    "market escapes note & wallet" true
    (contains_sub ~needle:"&lt;img src=x" market_html
     && contains_sub ~needle:"&lt;script&gt;" market_html);
  h.req_params := [ ("mid", "<script>alert('mid')</script>") ];
  let bad_mid_html = str_of_val (h.eval_str "(upsets/ui/market-page)") in
  assert_safe "market-page-bad-mid" bad_mid_html;
  let wallets_html = str_of_val (h.eval_str "(upsets/ui/wallets-page)") in
  assert_safe "wallets-page" wallets_html;
  Alcotest.(check bool)
    "wallets escapes wallet & cluster" true
    (contains_sub ~needle:"&lt;script&gt;" wallets_html
     && contains_sub ~needle:"&lt;svg onload=" wallets_html);
  let rules_html = str_of_val (h.eval_str "(upsets/ui/rules-page)") in
  assert_safe "rules-page" rules_html;
  let pos_html = str_of_val (h.eval_str "(upsets/ui/positions-page)") in
  assert_safe "positions-page" pos_html

let () =
  Alcotest.run "upsets_v1"
    [
      ( "manifest-and-routes",
        [
          Alcotest.test_case
            "package manifests parse, routes private, zero signing prims"
            `Quick test_manifest_and_routes;
        ] );
      ( "data-model",
        [
          Alcotest.test_case
            "idempotent deftype, find-rows upsert, roundtrip, pure projections"
            `Quick test_data_model;
        ] );
      ( "premise",
        [
          Alcotest.test_case
            "24-72h velocity/concentration/ladder-sweep + ignore late/near-1.0/closed"
            `Quick test_premise_detectors;
        ] );
      ( "parity-contract",
        [
          Alcotest.test_case
            "live == replay byte-identical, L-2 poison, L-4 <30 vs >=30 gate"
            `Quick test_parity_contract_and_gates;
        ] );
      ( "ui",
        [
          Alcotest.test_case
            "XSS escaping across market titles, wallets, clusters, and notes"
            `Quick test_ui_xss_escaping;
        ] );
    ]
