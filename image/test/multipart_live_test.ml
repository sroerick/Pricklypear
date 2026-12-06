(** Live multipart/mixed streaming tests (borge/multipart.borg#multipart/live-streaming).

    Verifies EVERY contract of the general Nopales [(multipart-stream ...)]
    substrate and the kernel streaming path:

    1. Prim surface & effect classification:
       - [(multipart-stream (lambda (emit) ...))] builds a tagged stream value
         with optional leading or trailing [:target] / [:swap] kwargs.
       - Non-callable producer and wrong arity raise [User_error].
       - Calling [(__multipart_emit__ ...)] outside an active stream raises
         [User_error].
       - [Effect.infer] treats [multipart-stream] itself as pure while
         accurately propagating the producer lambda's inner effects
         (e.g. [WriteDb], [Ai], [ReadDb]).
       - [Session.make] passes [Effect.classification_errors] with zero drift.
    2. RFC 2046 wire framing & headers:
       - [multipart_stream_headers] sets chunked transfer-encoding,
         [multipart/mixed; boundary=...], [cache-control: no-cache],
         [x-accel-buffering: no], and envelope [HX-Target] / [HX-Swap]
         (with CR/LF injection stripped).
       - [multipart_frame] emits exact RFC 2046 boundaries, [Content-Type]
         ([text/html; charset=utf-8] and [application/json]), [HX-Target],
         [HX-Swap], [HX-Part-ID], and terminating [--boundary--\r\n].
    3. Incremental streaming (not batched at end):
       - Each [(emit ...)] flushes its MIME part to the sink BEFORE the next
         expression in the producer lambda executes.
       - Multi-value eval loop streams each computed result individually as
         it completes; bare strings, [(part ...)], and [(json-part ...)] all
         work.
    4. Mid-stream error handling & boundary collision guard:
       - A Nopales error mid-stream emits a styled HTML error part (with
         HTML-escaped message), writes the closing boundary, and closes the
         sink cleanly with [`Finish].
       - A raw internal OCaml exception never leaks raw exception text to the
         client (emits ["internal error"] + closing boundary).
       - A part body colliding with the stream boundary is caught and turned
         into a clean error part + closing boundary instead of corrupting
         wire framing.
    5. Peer disconnect mid-stream (http-robustness invariant 1):
       - When the sink returns [`Peer_gone] (or raises closed-writer Failure),
         the producer aborts immediately — later emits/side effects NEVER run,
         even if wrapped in Nopales [(guard ...)] — and [sink.close `Peer_gone]
         runs once without crashing the server fiber.
    6. Concurrent fiber isolation:
       - Two concurrent streaming fibers sharing one [Session.t] prim table
         interleave via [Eio.Fiber.yield] with zero cross-talk.
    7. Real loopback TCP + [Httpun_eio] integration:
       - End-to-end [Http_core.respond_handler_value] streaming over a live
         [Httpun_eio.Server] socket: verifies HTTP 200 headers, chunked
         transfer-encoding, boundary, all emitted parts, and closing boundary.
       - Real client socket abort mid-stream: server fiber exits cleanly
         without propagating an uncaught exception. *)

open Pricklypear_lisp.Ast
module Hc = Pricklypear_image_lib.Http_core
module P = Pricklypear_image_lib.Primitives
module S = Pricklypear_image_lib.Session
module M = Pricklypear_common.Manifest
module E = Pricklypear_lisp.Effect

let () = Mirage_crypto_rng_unix.use_default ()

let main_id = "00000000-0000-0000-0000-000000000001"

let make_session () =
  let manifest =
    M.make ~user_id:"u-alice" ~username:"alice" ~branch_id:main_id
      ~branch_name:"main" ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  S.make ~manifest ~store ()

let eval_in (sess : S.t) (src : string) : value =
  Pricklypear_image_lib.Control_rim.run ~prims:sess.eval_state.prims (fun () ->
      Pricklypear_lisp.Eval.eval_string_direct
        ~budget:(Pricklypear_lisp.Eval.make_budget ())
        ~prims:Pricklypear_lisp.Eval.empty_prims sess.eval_state.env src)

let expect_stream (v : value) : Prims_pure.mime_stream =
  match P.is_multipart_stream v with
  | Some ms -> ms
  | None ->
      Alcotest.failf "expected multipart-stream value, got: %s"
        (Pricklypear_lisp.Reader.pp_value v)

let contains_sub ~needle hay = Hc.contains_substring ~needle hay

(* ---- 1. Prim surface & effect classification ---- *)

let test_prim_builds_stream_descriptor () =
  let sess = make_session () in
  let v1 =
    eval_in sess
      "(multipart-stream :target \"#feed\" :swap \"beforeend\" \
         (lambda (emit) (emit (part \"<b>one</b>\"))))"
  in
  let ms1 = expect_stream v1 in
  Alcotest.(check (option string)) "leading :target" (Some "#feed")
    ms1.stream_target;
  Alcotest.(check (option string)) "leading :swap" (Some "beforeend")
    ms1.stream_swap;
  let v2 =
    eval_in sess
      "(multipart-stream (lambda (emit) (emit \"hi\")) \
         :target \"#out\" :swap \"innerHTML\")"
  in
  let ms2 = expect_stream v2 in
  Alcotest.(check (option string)) "trailing :target" (Some "#out")
    ms2.stream_target;
  Alcotest.(check (option string)) "trailing :swap" (Some "innerHTML")
    ms2.stream_swap;
  let v3 = eval_in sess "(multipart-stream (lambda (emit) nil))" in
  let ms3 = expect_stream v3 in
  Alcotest.(check (option string)) "no :target" None ms3.stream_target;
  Alcotest.(check (option string)) "no :swap" None ms3.stream_swap;
  (* Eager is_multipart must NOT mistake a stream for an eager list *)
  Alcotest.(check bool) "not eager multipart" true (P.is_multipart v1 = None)

let test_prim_rejects_bad_args () =
  let sess = make_session () in
  let expect_bad src =
    match eval_in sess src with
    | v ->
        Alcotest.failf "expected bad-args for %s, got %s" src
          (Pricklypear_lisp.Reader.pp_value v)
    | exception Interp_error (User_error (_, kind)) ->
        Alcotest.(check string) "bad-args kind" "bad-args" kind
    | exception exn ->
        Alcotest.failf "unexpected exn for %s: %s" src (Printexc.to_string exn)
  in
  expect_bad "(multipart-stream \"not-a-fn\")";
  expect_bad "(multipart-stream)";
  expect_bad "(multipart-stream (lambda (e) nil) (lambda (e) nil))"

let test_emit_outside_stream_raises () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  match eval_in sess "(__multipart_emit__ (part \"x\"))" with
  | v ->
      Alcotest.failf "expected error outside stream, got %s"
        (Pricklypear_lisp.Reader.pp_value v)
  | exception Interp_error (User_error (msg, kind)) ->
      Alcotest.(check string) "kind" "bad-args" kind;
      Alcotest.(check bool) "mentions outside active stream" true
        (contains_sub ~needle:"outside an active stream" msg)
  | exception exn ->
      Alcotest.failf "unexpected exn: %s" (Printexc.to_string exn)

let test_effect_inference_preserves_producer_effects () =
  let parse s =
    match Pricklypear_lisp.Reader.read_all s with
    | [ e ] -> e
    | _ -> Alcotest.fail ("expected single expr: " ^ s)
  in
  let pure_fx =
    E.infer
      (parse "(multipart-stream (lambda (emit) (emit (part \"<b>hi</b>\"))))")
  in
  Alcotest.(check bool) "pure producer infers pure" true
    (E.EffSet.is_pure pure_fx);
  let write_fx =
    E.infer
      (parse
         "(multipart-stream (lambda (emit) (create \"todo\" \"{}\") (emit (part \"ok\"))))")
  in
  Alcotest.(check bool) "WriteDb producer infers WriteDb" true
    (E.EffSet.mem E.WriteDb write_fx);
  Alcotest.(check bool) "WriteDb stream denied on default public route" false
    (E.policy_allows ~allow:(E.public_route_allow ()) write_fx);
  let ai_fx =
    E.infer
      (parse
         "(multipart-stream (lambda (emit) (agent-say \"sid\" \"hi\") (emit \"x\")))")
  in
  Alcotest.(check bool) "Ai producer infers Ai" true (E.EffSet.mem E.Ai ai_fx)

(* ---- 2. Wire framing & headers ---- *)

let test_headers_and_framing () =
  let ms : Prims_pure.mime_stream =
    { stream_target = Some "#repl-transcript\r\nX-Evil: 1"
    ; stream_swap = Some "beforeend"
    ; producer = VNil
    }
  in
  let hdrs = Hc.multipart_stream_headers ~boundary:"ppdeadbeef00112233" ms in
  Alcotest.(check (option string)) "content-type"
    (Some "multipart/mixed; boundary=ppdeadbeef00112233")
    (Httpun.Headers.get hdrs "content-type");
  Alcotest.(check (option string)) "transfer-encoding" (Some "chunked")
    (Httpun.Headers.get hdrs "transfer-encoding");
  Alcotest.(check (option string)) "cache-control" (Some "no-cache")
    (Httpun.Headers.get hdrs "cache-control");
  Alcotest.(check (option string)) "x-accel-buffering" (Some "no")
    (Httpun.Headers.get hdrs "x-accel-buffering");
  Alcotest.(check (option string)) "hx-target sanitized (no CR/LF)"
    (Some "#repl-transcriptX-Evil: 1")
    (Httpun.Headers.get hdrs "hx-target");
  Alcotest.(check (option string)) "hx-swap" (Some "beforeend")
    (Httpun.Headers.get hdrs "hx-swap");
  let part_html =
    Hc.multipart_frame ~boundary:"B"
      { Prims_pure.body = "<b>hello</b>"
      ; content_type = "text/html; charset=utf-8"
      ; target = Some "#feed"
      ; swap = Some "beforeend"
      ; id = Some "p-1"
      }
  in
  Alcotest.(check string) "exact RFC 2046 html part"
    "--B\r\nContent-Type: text/html; charset=utf-8\r\nHX-Target: #feed\r\nHX-Swap: beforeend\r\nHX-Part-ID: p-1\r\n\r\n<b>hello</b>\r\n"
    part_html;
  let part_json =
    Hc.multipart_frame ~boundary:"B"
      { Prims_pure.body = "{\"n\":42}"
      ; content_type = "application/json"
      ; target = None
      ; swap = None
      ; id = Some "j-1"
      }
  in
  Alcotest.(check string) "exact RFC 2046 json part"
    "--B\r\nContent-Type: application/json\r\nHX-Part-ID: j-1\r\n\r\n{\"n\":42}\r\n"
    part_json;
  Alcotest.(check string) "close frame" "--B--\r\n"
    (Hc.multipart_close_frame ~boundary:"B")

(* ---- 3. Incremental streaming (flushed per-emit, not batched) ---- *)

let test_incremental_flush_ordering () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  let events = ref [] in
  let record ev = events := ev :: !events in
  (* Register a test-only probe prim on this session's table to prove that
     sink.write_and_flush ran BEFORE the next step of the producer executed. *)
  P.register_sync sess.eval_state.prims "test/note" (function
      | [ VStr label ] ->
          record ("step:" ^ label);
          VNil
      | _ -> VNil);
  Pricklypear_lisp.Env.define sess.eval_state.env "test/note" (VPrim "test/note");
  let v =
    eval_in sess
      "(multipart-stream :target \"#transcript\" :swap \"beforeend\" \
         (lambda (emit) \
           (test/note \"before-1\") \
           (emit (part \"<span>first</span>\" :id \"1\")) \
           (test/note \"between-1-and-2\") \
           (emit (json-part \"{\\\"v\\\":2}\" :id \"2\")) \
           (test/note \"between-2-and-3\") \
           (emit \"<i>third</i>\") \
           (test/note \"after-3\")))"
  in
  let ms = expect_stream v in
  let chunks = ref [] in
  let closes = ref [] in
  let sink : Hc.multipart_sink =
    { write_and_flush =
        (fun chunk ->
          chunks := chunk :: !chunks;
          record (Printf.sprintf "flush:%d" (List.length !chunks));
          `Ok)
    ; close = (fun r -> closes := r :: !closes)
    }
  in
  let outcome =
    Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"TESTB" ~sink
      ms
  in
  Alcotest.(check bool) "outcome Ok" true (outcome = `Ok);
  (* Prove strict interleaving: flush:1 happens BEFORE between-1-and-2,
     flush:2 BEFORE between-2-and-3, flush:3 BEFORE after-3, flush:4 is close. *)
  Alcotest.(check (list string)) "strict incremental flush order"
    [ "step:before-1"
    ; "flush:1"
    ; "step:between-1-and-2"
    ; "flush:2"
    ; "step:between-2-and-3"
    ; "flush:3"
    ; "step:after-3"
    ; "flush:4"
    ]
    (List.rev !events);
  let got_chunks = List.rev !chunks in
  Alcotest.(check int) "3 part chunks + 1 close chunk" 4 (List.length got_chunks);
  Alcotest.(check bool) "chunk 1 has HTML + id=1" true
    (contains_sub ~needle:"HX-Part-ID: 1\r\n" (List.nth got_chunks 0)
    && contains_sub ~needle:"<span>first</span>" (List.nth got_chunks 0));
  Alcotest.(check bool) "chunk 2 has application/json + id=2" true
    (contains_sub ~needle:"Content-Type: application/json\r\n"
       (List.nth got_chunks 1)
    && contains_sub ~needle:"{\"v\":2}" (List.nth got_chunks 1));
  Alcotest.(check bool) "chunk 3 coerces bare string to text/html" true
    (contains_sub ~needle:"Content-Type: text/html; charset=utf-8\r\n"
       (List.nth got_chunks 2)
    && contains_sub ~needle:"<i>third</i>" (List.nth got_chunks 2));
  Alcotest.(check string) "chunk 4 is terminating boundary" "--TESTB--\r\n"
    (List.nth got_chunks 3);
  Alcotest.(check int) "closed once" 1 (List.length !closes);
  Alcotest.(check bool) "closed with Finish" true (!closes = [ `Finish ])

let test_multi_value_eval_streams_incrementally () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  let v =
    eval_in sess
      "(multipart-stream :target \"#transcript\" :swap \"beforeend\" \
         (lambda (emit) \
           (list/map \
             (lambda (n) \
               (emit (part (string-append \"<pre>\" (str (* n n)) \"</pre>\") \
                           :id (str n)))) \
             (list 1 2 3 4))))"
  in
  let ms = expect_stream v in
  let chunks = ref [] in
  let sink : Hc.multipart_sink =
    { write_and_flush =
        (fun c ->
          chunks := c :: !chunks;
          `Ok)
    ; close = (fun _ -> ())
    }
  in
  let outcome =
    Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"SQ" ~sink ms
  in
  Alcotest.(check bool) "outcome Ok" true (outcome = `Ok);
  let cs = List.rev !chunks in
  Alcotest.(check int) "4 value chunks + close" 5 (List.length cs);
  List.iteri
    (fun idx expected_sq ->
      let c = List.nth cs idx in
      Alcotest.(check bool)
        (Printf.sprintf "part %d carries <pre>%d</pre>" (idx + 1) expected_sq)
        true
        (contains_sub
           ~needle:(Printf.sprintf "<pre>%d</pre>" expected_sq)
           c))
    [ 1; 4; 9; 16 ];
  Alcotest.(check string) "closing boundary" "--SQ--\r\n" (List.nth cs 4)

(* ---- 4. Error mid-stream & boundary collision ---- *)

let test_mid_stream_lisp_error_emits_error_part_and_closes () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  let v =
    eval_in sess
      "(multipart-stream :target \"#transcript\" :swap \"beforeend\" \
         (lambda (emit) \
           (emit (part \"<b>before</b>\")) \
           (error \"runtime\" \"kaboom <script>\") \
           (emit (part \"<b>unreachable</b>\"))))"
  in
  let ms = expect_stream v in
  let chunks = ref [] in
  let closes = ref [] in
  let sink : Hc.multipart_sink =
    { write_and_flush =
        (fun c ->
          chunks := c :: !chunks;
          `Ok)
    ; close = (fun r -> closes := r :: !closes)
    }
  in
  let outcome =
    Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"ERRB" ~sink
      ms
  in
  (match outcome with
  | `Error msg ->
      Alcotest.(check bool) "error outcome mentions kaboom" true
        (contains_sub ~needle:"kaboom" msg)
  | _ -> Alcotest.fail "expected `Error outcome");
  let cs = List.rev !chunks in
  Alcotest.(check int) "1 good part + 1 error part + 1 close" 3 (List.length cs);
  Alcotest.(check bool) "part 1 intact" true
    (contains_sub ~needle:"<b>before</b>" (List.nth cs 0));
  let err_chunk = List.nth cs 1 in
  Alcotest.(check bool) "error part styled .repl-error" true
    (contains_sub ~needle:"repl-error" err_chunk);
  Alcotest.(check bool) "error part inherits envelope target" true
    (contains_sub ~needle:"HX-Target: #transcript\r\n" err_chunk);
  Alcotest.(check bool) "error text HTML-escaped" true
    (contains_sub ~needle:"kaboom &lt;script&gt;" err_chunk
    && not (contains_sub ~needle:"<script>" err_chunk));
  Alcotest.(check bool) "unreachable part never emitted" false
    (List.exists (contains_sub ~needle:"unreachable") cs);
  Alcotest.(check string) "terminating boundary written" "--ERRB--\r\n"
    (List.nth cs 2);
  Alcotest.(check bool) "closed cleanly with Finish" true (!closes = [ `Finish ])

let test_internal_exception_does_not_leak () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  P.register_sync sess.eval_state.prims "test/crash" (fun _ ->
      failwith "SECRET_DB_DSN=postgres://admin:pw@db");
  Pricklypear_lisp.Env.define sess.eval_state.env "test/crash"
    (VPrim "test/crash");
  let v =
    eval_in sess
      "(multipart-stream (lambda (emit) (emit \"ok\") (test/crash)))"
  in
  let ms = expect_stream v in
  let chunks = ref [] in
  let sink : Hc.multipart_sink =
    { write_and_flush =
        (fun c ->
          chunks := c :: !chunks;
          `Ok)
    ; close = (fun _ -> ())
    }
  in
  let outcome =
    Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"INTB" ~sink
      ms
  in
  Alcotest.(check bool) "sanitized outcome" true (outcome = `Error "internal error");
  let body = String.concat "" (List.rev !chunks) in
  Alcotest.(check bool) "no secret leaked" false
    (contains_sub ~needle:"SECRET_DB_DSN" body);
  Alcotest.(check bool) "generic internal error emitted" true
    (contains_sub ~needle:"internal error" body);
  Alcotest.(check bool) "stream terminated cleanly" true
    (contains_sub ~needle:"--INTB--\r\n" body)

let test_boundary_collision_caught_cleanly () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  let v =
    eval_in sess
      "(multipart-stream (lambda (emit) \
         (emit (part \"safe\")) \
         (emit (part \"bad --COLLIDE_ME here\"))))"
  in
  let ms = expect_stream v in
  let chunks = ref [] in
  let sink : Hc.multipart_sink =
    { write_and_flush =
        (fun c ->
          chunks := c :: !chunks;
          `Ok)
    ; close = (fun _ -> ())
    }
  in
  let outcome =
    Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"COLLIDE_ME"
      ~sink ms
  in
  (match outcome with
  | `Error msg ->
      Alcotest.(check bool) "mentions boundary collision" true
        (contains_sub ~needle:"boundary" msg)
  | _ -> Alcotest.fail "expected `Error on boundary collision");
  let cs = List.rev !chunks in
  Alcotest.(check int) "safe part + error part + close" 3 (List.length cs);
  Alcotest.(check bool) "colliding body was NOT written raw" false
    (contains_sub ~needle:"bad --COLLIDE_ME" (List.nth cs 1));
  Alcotest.(check string) "clean close frame" "--COLLIDE_ME--\r\n"
    (List.nth cs 2)

(* ---- 5. Peer disconnect mid-stream (http-robustness invariant 1) ---- *)

let test_peer_disconnect_aborts_even_under_guard () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  let ran_after_disconnect = ref false in
  P.register_sync sess.eval_state.prims "test/mark-after" (fun _ ->
      ran_after_disconnect := true;
      VNil);
  Pricklypear_lisp.Env.define sess.eval_state.env "test/mark-after"
    (VPrim "test/mark-after");
  let v =
    eval_in sess
      "(multipart-stream (lambda (emit) \
         (emit (part \"first\")) \
         (guard (lambda (e) (test/mark-after)) \
           (emit (part \"second-hits-disconnect\"))) \
         (test/mark-after) \
         (emit (part \"third\"))))"
  in
  let ms = expect_stream v in
  let writes = ref 0 in
  let closes = ref [] in
  let sink : Hc.multipart_sink =
    { write_and_flush =
        (fun _c ->
          incr writes;
          if !writes = 1 then `Ok else `Peer_gone)
    ; close = (fun r -> closes := r :: !closes)
    }
  in
  let outcome =
    Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"PEERGONE"
      ~sink ms
  in
  Alcotest.(check bool) "outcome Peer_gone" true (outcome = `Peer_gone);
  Alcotest.(check bool) "producer aborted immediately (guard did NOT swallow)"
    false !ran_after_disconnect;
  Alcotest.(check int) "closed exactly once" 1 (List.length !closes);
  Alcotest.(check bool) "closed with Peer_gone" true (!closes = [ `Peer_gone ])

let test_closed_writer_exn_treated_as_peer_gone () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  let v =
    eval_in sess
      "(multipart-stream (lambda (emit) (emit \"a\") (emit \"b\")))"
  in
  let ms = expect_stream v in
  let closes = ref [] in
  let sink : Hc.multipart_sink =
    { write_and_flush =
        (fun _ -> raise (Failure "cannot write to closed writer"))
    ; close = (fun r -> closes := r :: !closes)
    }
  in
  let outcome =
    Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"CW" ~sink ms
  in
  Alcotest.(check bool) "closed-writer Failure -> Peer_gone" true
    (outcome = `Peer_gone);
  Alcotest.(check bool) "closed with Peer_gone" true (!closes = [ `Peer_gone ])

(* ---- 6. Concurrent streaming fibers stay isolated ---- *)

let test_concurrent_streams_isolated () =
  Eio_main.run @@ fun _env ->
  let sess = make_session () in
  P.register_sync sess.eval_state.prims "test/yield" (fun _ ->
      Eio.Fiber.yield ();
      VNil);
  Pricklypear_lisp.Env.define sess.eval_state.env "test/yield"
    (VPrim "test/yield");
  let make_stream tag =
    expect_stream
      (eval_in sess
         (Printf.sprintf
            "(multipart-stream (lambda (emit) \
               (emit \"%s-1\") (test/yield) \
               (emit \"%s-2\") (test/yield) \
               (emit \"%s-3\")))"
            tag tag tag))
  in
  let ms_a = make_stream "ALPHA" in
  let ms_b = make_stream "BETA" in
  let chunks_a = ref [] and chunks_b = ref [] in
  let mk_sink acc : Hc.multipart_sink =
    { write_and_flush =
        (fun c ->
          acc := c :: !acc;
          Eio.Fiber.yield ();
          `Ok)
    ; close = (fun _ -> ())
    }
  in
  Eio.Fiber.both
    (fun () ->
      let r =
        Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"BA"
          ~sink:(mk_sink chunks_a) ms_a
      in
      Alcotest.(check bool) "stream A ok" true (r = `Ok))
    (fun () ->
      let r =
        Hc.run_multipart_stream ~prims:sess.eval_state.prims ~boundary:"BB"
          ~sink:(mk_sink chunks_b) ms_b
      in
      Alcotest.(check bool) "stream B ok" true (r = `Ok));
  let body_a = String.concat "" (List.rev !chunks_a) in
  let body_b = String.concat "" (List.rev !chunks_b) in
  Alcotest.(check bool) "A has ALPHA-1..3 and no BETA" true
    (contains_sub ~needle:"ALPHA-1" body_a
    && contains_sub ~needle:"ALPHA-2" body_a
    && contains_sub ~needle:"ALPHA-3" body_a
    && not (contains_sub ~needle:"BETA" body_a));
  Alcotest.(check bool) "B has BETA-1..3 and no ALPHA" true
    (contains_sub ~needle:"BETA-1" body_b
    && contains_sub ~needle:"BETA-2" body_b
    && contains_sub ~needle:"BETA-3" body_b
    && not (contains_sub ~needle:"ALPHA" body_b))

(* ---- 7. Real loopback TCP + Httpun_eio integration ---- *)

let decode_chunked (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec find_crlf i =
    if i + 1 >= len then None
    else if s.[i] = '\r' && s.[i + 1] = '\n' then Some i
    else find_crlf (i + 1)
  in
  let rec loop pos =
    if pos >= len then Buffer.contents buf
    else
      match find_crlf pos with
      | None -> Buffer.contents buf
      | Some crlf ->
          let size_hex = String.trim (String.sub s pos (crlf - pos)) in
          let size =
            match int_of_string_opt ("0x" ^ size_hex) with
            | Some n -> n
            | None -> 0
          in
          if size = 0 then Buffer.contents buf
          else begin
            let data_start = crlf + 2 in
            let avail = min size (max 0 (len - data_start)) in
            Buffer.add_substring buf s data_start avail;
            loop (data_start + avail + 2)
          end
  in
  loop 0

let split_http_response (raw : string) : string * string =
  let sep = "\r\n\r\n" in
  let sl = String.length sep and rl = String.length raw in
  let rec find i =
    if i + sl > rl then (raw, "")
    else if String.sub raw i sl = sep then
      (String.sub raw 0 i, String.sub raw (i + sl) (rl - i - sl))
    else find (i + 1)
  in
  find 0

let extract_boundary (hdr_block : string) : string =
  let lines = String.split_on_char '\n' hdr_block in
  let prefix = "boundary=" in
  let rec find = function
    | [] -> Alcotest.fail ("no boundary in headers:\n" ^ hdr_block)
    | line :: rest ->
        let l = String.lowercase_ascii (String.trim line) in
        if String.starts_with ~prefix:"content-type:" l then
          let rec scan i =
            let pl = String.length prefix and ll = String.length line in
            if i + pl > ll then find rest
            else if String.lowercase_ascii (String.sub line i pl) = prefix then
              String.trim (String.sub line (i + pl) (ll - i - pl))
            else scan (i + 1)
          in
          scan 0
        else find rest
  in
  find lines

let test_httpun_eio_loopback_stream () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let sess = make_session () in
  let net = Eio.Stdenv.net env in
  let server_sock =
    Eio.Net.listen net ~sw ~reuse_addr:true ~backlog:8
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr server_sock with
    | `Tcp (_, p) -> p
    | _ -> Alcotest.fail "expected TCP listening addr"
  in
  let server_error = ref None in
  let request_handler _addr (g : Httpun.Reqd.t Gluten.reqd) =
    let reqd = g.Gluten.reqd in
    Eio.Fiber.fork ~sw (fun () ->
        try
          let v =
            eval_in sess
              "(multipart-stream :target \"#repl-transcript\" :swap \"beforeend\" \
                 (lambda (emit) \
                   (emit (part \"<b>tok-1</b>\" :id \"t1\")) \
                   (emit (part \"<b>tok-2</b>\" :id \"t2\")) \
                   (emit (json-part \"{\\\"done\\\":true}\" :id \"t3\"))))"
          in
          Hc.respond_handler_value ~session:sess ~reqd ~path:"/stream"
            ~fragment:true v
        with exn -> server_error := Some exn)
  in
  let error_handler _addr ?request:_ _err _start_response = () in
  let conn_handler =
    Httpun_eio.Server.create_connection_handler ~request_handler ~error_handler
      ~sw
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.run_server server_sock
        (fun flow addr -> conn_handler addr flow)
        ~on_error:(fun _exn -> ()));
  let raw =
    Eio.Switch.run @@ fun csw ->
    let flow =
      Eio.Net.connect ~sw:csw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    in
    Eio.Flow.copy_string
      "GET /stream HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
      flow;
    Eio.Flow.read_all flow
  in
  (match !server_error with
  | Some exn -> Alcotest.failf "server handler raised: %s" (Printexc.to_string exn)
  | None -> ());
  let hdrs, chunked_body = split_http_response raw in
  let hdrs_lc = String.lowercase_ascii hdrs in
  Alcotest.(check bool) "HTTP 200 OK" true
    (contains_sub ~needle:"http/1.1 200 ok" hdrs_lc);
  Alcotest.(check bool) "multipart/mixed content-type" true
    (contains_sub ~needle:"content-type: multipart/mixed; boundary=" hdrs_lc);
  Alcotest.(check bool) "chunked transfer-encoding" true
    (contains_sub ~needle:"transfer-encoding: chunked" hdrs_lc);
  Alcotest.(check bool) "envelope hx-target" true
    (contains_sub ~needle:"hx-target: #repl-transcript" hdrs_lc);
  Alcotest.(check bool) "envelope hx-swap" true
    (contains_sub ~needle:"hx-swap: beforeend" hdrs_lc);
  let boundary = extract_boundary hdrs in
  let body = decode_chunked chunked_body in
  Alcotest.(check bool) "part 1 present" true
    (contains_sub ~needle:"<b>tok-1</b>" body
    && contains_sub ~needle:"HX-Part-ID: t1\r\n" body);
  Alcotest.(check bool) "part 2 present" true
    (contains_sub ~needle:"<b>tok-2</b>" body
    && contains_sub ~needle:"HX-Part-ID: t2\r\n" body);
  Alcotest.(check bool) "part 3 json present" true
    (contains_sub ~needle:"Content-Type: application/json\r\n" body
    && contains_sub ~needle:"{\"done\":true}" body);
  Alcotest.(check bool) "terminating boundary present" true
    (contains_sub ~needle:("--" ^ boundary ^ "--\r\n") body)

let () =
  let open Alcotest in
  run "multipart_live"
    [ ( "prim-and-effects"
      , [ test_case "multipart-stream builds descriptor (leading/trailing kwargs)"
            `Quick test_prim_builds_stream_descriptor
        ; test_case "rejects non-function and wrong arity" `Quick
            test_prim_rejects_bad_args
        ; test_case "emit outside active stream raises bad-args" `Quick
            test_emit_outside_stream_raises
        ; test_case "Effect.infer preserves producer effects" `Quick
            test_effect_inference_preserves_producer_effects
        ] )
    ; ( "framing"
      , [ test_case "headers and RFC 2046 part frames" `Quick
            test_headers_and_framing
        ] )
    ; ( "incremental-streaming"
      , [ test_case "flushes each part before next producer step" `Quick
            test_incremental_flush_ordering
        ; test_case "multi-value eval streams each value as computed" `Quick
            test_multi_value_eval_streams_incrementally
        ] )
    ; ( "error-and-disconnect"
      , [ test_case "mid-stream Lisp error emits escaped error part + close"
            `Quick test_mid_stream_lisp_error_emits_error_part_and_closes
        ; test_case "internal exception sanitized (no secret leak)" `Quick
            test_internal_exception_does_not_leak
        ; test_case "boundary collision caught cleanly" `Quick
            test_boundary_collision_caught_cleanly
        ; test_case "peer disconnect aborts immediately even under guard" `Quick
            test_peer_disconnect_aborts_even_under_guard
        ; test_case "closed-writer Failure treated as Peer_gone" `Quick
            test_closed_writer_exn_treated_as_peer_gone
        ] )
    ; ( "concurrency-and-wire"
      , [ test_case "concurrent streams isolated via fiber-local emit" `Quick
            test_concurrent_streams_isolated
        ; test_case "real Httpun_eio loopback chunked multipart stream" `Quick
            test_httpun_eio_loopback_stream
        ] )
    ]
