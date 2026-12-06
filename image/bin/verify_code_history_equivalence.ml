(** verify_code_history_equivalence — CLI gate comparing 012 `code_history`
    against `tree_versions` code paths (function_defs, type_defs, view_bindings).
    Exits 0 iff 0 mismatches are found. *)

open Pricklypear_image_lib

let main_id = "00000000-0000-0000-0000-000000000001"

let () =
  let shadowed_only = ref false in
  let sample_limit = ref None in
  let json_out = ref false in
  let args = Array.to_list Sys.argv |> List.tl in
  let rec parse = function
    | [] -> ()
    | "--shadowed-only" :: tl ->
        shadowed_only := true;
        parse tl
    | "--json" :: tl ->
        json_out := true;
        parse tl
    | "--sample" :: n_s :: tl -> (
        match int_of_string_opt n_s with
        | Some n when n >= 0 ->
            sample_limit := Some n;
            parse tl
        | _ ->
            prerr_endline ("invalid --sample argument: " ^ n_s);
            exit 2)
    | other :: _ ->
        prerr_endline ("unknown argument: " ^ other);
        exit 2
  in
  parse args;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx = Io_eio.Ctx.of_stdenv ~sw env in
  Io_eio.with_ctx ctx (fun () ->
      let cfg = Store.config_from_env () in
      let store = Store.make ~cfg ~branch_id:main_id () in
      Store.connect store;
      match Store.conn_of store with
      | None ->
          prerr_endline "FAIL: could not connect to Postgres";
          exit 2
      | Some conn -> (
          match
            Tree_time.verify_code_history_equivalence
              ~shadowed_only:!shadowed_only ?sample_limit:!sample_limit conn
          with
          | Error msg ->
              prerr_endline ("FAIL: equivalence query error: " ^ msg);
              exit 2
          | Ok report ->
              if !json_out then
                print_endline
                  (Yojson.Safe.pretty_to_string
                     (Tree_time.report_to_yojson report))
              else print_endline (Tree_time.format_report report);
              if report.mismatches = [] then exit 0 else exit 1))
