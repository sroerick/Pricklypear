(** glochid — local-first Nopales-native agent harness (borge/glochid.borg).

    v0.0 surface: stdin REPL. `glochid` boots, loads ~/.config/glochid/plugins/*.pp
    then ./.glochid/plugins/*.pp (legacy ~/.config/agent + ./.agent still read), and enters a read/eval/print loop. Lines
    starting with `/` dispatch as plugin commands; lines starting with
    `(` are evaluated as Nopales; anything else is a prompt for the
    model.

    Flags:
      --mock-script FILE   canned provider replies (test/demo)
      --model NAME
      --base-url URL
      --pp                 activate the optional Pricklypear adapter
                           (habitat memory, package/binding browsing, app
                           panes; also GLOCHID_PP=1). Default OFF: the base
                           makes no habitat call and registers no PP tools
                           or routes.
      --once               run ONE full glochid turn from piped stdin and exit
      -p EXPR              eval one Nopales expr and exit (pipe mode)

    Piped-turn mode: with either --once or non-tty stdin, the whole of
    stdin is read as the prompt (one string), a single full glochid turn
    (model call -> tool calls -> final reply) runs, the final assistant
    text is printed, and we exit 0. This is the surfaces smoke #2
    trigger: `echo "say hello" | glochid --mock-script m.json`.
*)

open Pricklypear_lisp

(* Env-var compat window (glochid rename): the GLOCHID_ spelling wins
   when set to a non-empty value; legacy AGENT_* names stay readable
   (through Envcfg.getenv, so .env files keep feeding them too). *)
let envget (n : string) (default : string) : string =
  match Sys.getenv_opt ("GLOCHID_" ^ n) with
  | Some v when v <> "" -> v
  | _ -> Envcfg.getenv ("AGENT_" ^ n) ~default

(* Identity + harness-specific fact lines / conduct for the system
   prompt. The shared skeleton (facts block + assembly) lives in
   llm/lib/harness.ml; these segments are this binary's own narrative
   (i-1788671587-9). *)
let pre_facts =
  "You are glochid, the local Nopales-native coding agent of the \
   Pricklypear project. The human operator talks to you through this \
   binary's browser chat surface or line REPL. You run as ONE unix \
   process directly on the operator's machine -- no container, no \
   sandbox; your commands affect the operator's real system."

let fact_lines (pp : bool) =
  "- tools: read, bash"
  ^ (if pp then ", memory (habitat durable store)" else "")
  ^ ", plus any Nopales plugin tools loaded from \
     ~/.config/glochid/plugins/*.pp and ./.glochid/plugins/*.pp \
     (project plugins load only in a trusted project)\n\
     - /code on this binary's web surface is a read-only file browser over cwd\n"
  ^
  (if pp then
     "- /bindings is a read-only browser of the habitat's function grammar via \
      the bind/* bridge prims\n\
      - memory tool: save durable facts/goals/decisions with action=remember \
      (short title + content; optional tags \"a,b\"); search with \
      action=search before saving to avoid duplicate rows\n"
   else "")

let post_facts =
  "Conduct:\n\
   - Prefer the read and bash tools. Be terse.\n\
   - For questions about the project, read AGENTS.md/docs in cwd -- do not \
   probe the OS for facts listed above.\n\
   - Never print secret VALUES (env vars ending in _API_KEY, _TOKEN, \
   _SECRET); reference them by name. Avoid full `env` dumps."

let harness_context ~(pp : bool) ~(model : string) ~(base_url : string) : string =
  Harness.context ~pre_facts ~fact_lines:(fact_lines pp) ~post_facts ~model
    ~base_url

(* Streaming-aware print: accumulate text deltas into the current
   assistant line so token fragments don't each get their own header.
   [tool] traces still get their own dim lines. *)
let pending_assistant = ref false

let print_event = function
  | Loop.Reasoning_text s ->
      if s <> "" then begin
        if !pending_assistant then (Printf.printf "\n%!"; pending_assistant := false);
        Printf.printf "\027[2;3m%s\027[0m%!" s
      end
  | Loop.Assistant_text s ->
      if s <> "" then begin
        if not !pending_assistant then begin
          Printf.printf "\n\027[1massistant>\027[0m %!";
          pending_assistant := true
        end;
        Printf.printf "%s%!" s
      end
  | Loop.Tool_begin (name, input) ->
      if !pending_assistant then (Printf.printf "\n%!"; pending_assistant := false);
      Printf.printf "\027[2m[tool %s %s]\027[0m\n%!" name input
  | Loop.Tool_end (name, out) ->
      let preview =
        if String.length out > 300 then String.sub out 0 300 ^ "…" else out
      in
      Printf.printf "\027[2m[tool %s -> %s]\027[0m\n%!" name preview
  | Loop.Turn_error msg ->
      Printf.printf "\027[31m[turn error] %s\027[0m\n%!" msg

(* One-shot harness identity for the system prompt: the shared facts
   block + assembly (llm/lib/harness.ml) with this binary's own narrative
   segments. *)
let () =
  (* A project .env is repository-controlled. Only provider configuration
     keys may reach the process env; HOME/XDG (plugin discovery + trust
     store), PATH, session dirs, and adapter activation are ignored.
     Activation is additionally snapshotted before .env for defence in
     depth: a cloned repo must not be able to turn the adapter on. *)
  let pp_env_before_dotenv =
    match (Sys.getenv_opt "GLOCHID_PP", Sys.getenv_opt "AGENT_PP") with
    | Some "1", _ -> true
    | Some _, _ -> false          (* explicit GLOCHID_PP wins, incl. "0" *)
    | None, Some "1" -> true      (* legacy compat, only when unset *)
    | None, _ -> false
  in
  Envcfg.load_dotenv ~allow:Envcfg.provider_key ();
  let mock_script = ref None in
  let model = ref None in
  let base_url = ref None in
  let lens_dir = ref None in
  let pipe_expr = ref None in
  let once = ref false in
  let serve = ref false in
  let pp = ref false in
  let no_plugins = ref false in
  let do_trust = ref false in
  let open_browser = ref false in
  let port = ref 18090 in
  let do_stop = ref false in
  let do_reload = ref false in
    let supervisor = ref false in
    let run_brief = ref None in
    let result_json = ref None in
  let anon (_ : string) = () in
  let speclist =
    Arg.align
      [
        ("--mock-script", Arg.String (fun s -> mock_script := Some s), "FILE canned provider replies");
        ("--model", Arg.String (fun s -> model := Some s), "NAME");
        ("--base-url", Arg.String (fun s -> base_url := Some s), "URL");
        ("--lens",
         Arg.String (fun s -> lens_dir := Some s),
         "DIR local-first lens root; its __config.json (sync-provided llm key+base) feeds provider config");
        ("--once", Arg.Set once, "run one full glochid turn from piped stdin and exit");
        ("--serve", Arg.Set serve, "serve the HTML chat surface on 127.0.0.1 until Ctrl-C (default port 18090)");
        ("--pp", Arg.Set pp,
         "activate the optional Pricklypear adapter (memory, bindings, app panes); also GLOCHID_PP=1 (legacy AGENT_PP=1). Default off");
        ("--no-plugins", Arg.Set no_plugins,
         "load no plugins at all (global or project)");
        ("--trust-project", Arg.Set do_trust,
         "record the current project as trusted (its .glochid/plugins may load) and exit");
        ("--port", Arg.Int (fun p -> port := p), "PORT fixed port for --serve (default 18090; 0 = random)");
        ("--open", Arg.Set open_browser, "with --serve: best-effort browser launch");
        ("--stop", Arg.Set do_stop, "send SIGTERM to the running --serve process and exit");
        ("--reload", Arg.Set do_reload, "send SIGHUP to the running --serve process to reload surface + plugins");
        ("--supervisor", Arg.Set supervisor,
         "run the PP run-primitive supervisor tick loop alongside --serve (GLOCHID_SUPERVISOR=1 also enables)");
          ("--run-brief", Arg.String (fun s -> run_brief := Some s),
           "FILE run ONE executor brief through the harness (the PP native runner, borge/run-primitive.borg phase 3) and print the result JSON");
          ("--result-json", Arg.String (fun s -> result_json := Some s),
           "FILE with --run-brief: also write the structured result to this path");
        ("-p", Arg.String (fun s -> pipe_expr := Some s), "EXPR eval and exit");
      ]
  in
  Arg.parse speclist anon "glochid [--mock-script F] [--provider N] [--pp] [--no-plugins] [--trust-project] [--once] [--serve [--port P] [--open]] [-p EXPR]";
  (* Explicit project trust: record and exit. Deliberately a command, not
     an interactive prompt, so it is scriptable and auditable. *)
  if !do_trust then begin
    let root = Plugins.trust_project () in
    Printf.printf "trusted project: %s\n" root;
    exit 0
  end;
  (* Optional Pricklypear adapter: explicit activation only. The flag reads
     the PROCESS environment, not ./.env, so a cloned project cannot turn
     the adapter on by shipping a dotenv file. *)
  let pp_active = !pp || pp_env_before_dotenv in
  (* Pipe mode is entered either explicitly (--once) or implicitly when
     stdin is not a tty (surfaces smoke #2: `echo ... | glochid ...`). *)
  if !do_stop then begin
    match Lifecycle.signal_running Sys.sigterm with
    | Ok () -> print_endline "glochid: stop sent"; exit 0
    | Error e -> Printf.eprintf "glochid: stop failed: %s\n%!" e; exit 1
  end;
  if !do_reload then begin
    match Lifecycle.signal_running Sys.sighup with
    | Ok () -> print_endline "glochid: reload sent"; exit 0
    | Error e -> Printf.eprintf "glochid: reload failed: %s\n%!" e; exit 1
  end;
  let pipe_mode = !once || not (Unix.isatty Unix.stdin) in
  (* TLS (tls-eio) needs a seeded RNG before any HTTPS provider call;
     mock-only runs never hit TLS, so the smokes didn't surface this.
     Mirage_crypto_rng_unix.use_default wires /dev/urandom + reseeding. *)
  Mirage_crypto_rng_unix.use_default ();
  (* Random.bits drives /chat stream ids + multipart boundaries; without
     self_init every process run repeats the same id/boundary sequence. *)
  Random.self_init ();
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let rt = Runtime.make () in
  Tools.install ~env ~resolve_path:Runtime.resolve_path
    ~register:(fun name run -> Runtime.register_builtin_tool rt name ~run);
  (* Optional Pricklypear adapter (borge/glochid.borg memory-bridge):
     mem/* prims + the `memory` tool + the forwarding bridge. Registered
     ONLY under explicit activation; the base startup reads no PP
     credential and exposes no PP tool. When active with no credentials the
     prims still fail soft at call time, as before. *)
  if pp_active then begin
    Habitat.register ~rt ~env;
    Habitat.fwd_register ~rt ~env;
    (match Habitat.creds ~env with
     | Some _ ->
         Runtime.register_builtin_tool rt "memory" ~run:(fun args ->
             Habitat.memory_tool ~env args)
     | None -> ())
  end;
  (* Boot-load the Nopales surface (libs/html + libs/hyper + the chat/code
     route-table handlers) so the HTML surface is Nopales-authored and
     redefinable live (borge/glochid.borg surfaces). [~pp] injects the
     surface's own activation predicate, so PP-only routes/app faces are
     absent from the base instead of failing at request time. *)
  Surface.load ~rt ~pp:pp_active;
  (* habitat-pane forward prefixes (glochid.borg habitat-panes): register
     OCaml-side so the Nopales boot layer has no boot prim dependency --
     kernel paths refuse by construction in fwd_register_prefix. *)
  if pp_active then
    ignore (List.map Habitat.fwd_register_prefix [ "/todos"; "/notes"; "/calendar"; "/rooms" ]);
  if not !no_plugins then Plugins.load_all rt;
  match !pipe_expr with
  | Some src ->
      (try
         let v = Runtime.eval_string ~rt src in
         print_endline (Reader.pp_value v)
       with Ast.Interp_error ie ->
         Printf.eprintf "error: %s\n%!" (Ast.pp_interp_error ie);
         exit 1)
  | None ->
      (* borge/glochid.borg llm-config — layered provider config.
         Per field, first non-empty wins:
           --flag > env (the GLOCHID_* vars; legacy AGENT_* still read) > <lens>/__config.json
             (sync-provided) > ~/.config/glochid/config.json (the
             /settings surface's store).
         The lens file is how the habitat's llm credential arrives
         INVISIBLY through the sync exchange (auth.user-llm-keys 5b) —
         no bespoke export, no tree datum. *)
      let file_cfg = Config.load () in
      let lens_cfg =
        match !lens_dir with
        | Some d -> Config.load_lens d
        | None -> Config.empty
      in
      let merged = Config.merge ~primary:lens_cfg ~fallback:file_cfg in
      let pick ~flag ~env ~fallback ~default =
        match flag with
        | Some v -> v
        | None ->
            if env <> "" then env
            else (match fallback with Some v -> v | None -> default)
      in
      let cfg_model =
        pick ~flag:!model ~env:(envget "MODEL" "")
          ~fallback:merged.model ~default:"hf:zai-org/GLM-4.7-Flash"
      in
      let cfg_base =
        pick ~flag:!base_url ~env:(envget "BASE_URL" "")
          ~fallback:merged.base_url
          ~default:"https://api.synthetic.new/openai/v1"
      in
      let cfg_key =
        pick ~flag:None ~env:(envget "API_KEY" "")
          ~fallback:merged.api_key ~default:""
      in
      let cfg : Provider.cfg =
        {
          base_url = cfg_base;
          api_key = cfg_key;
          model = cfg_model;
          system = envget "SYSTEM" (harness_context ~pp:pp_active ~model:cfg_model ~base_url:cfg_base);
        }
      in
      let script_cell =
        ref (Option.map Mock.parse_mock_script !mock_script |> Option.value ~default:[])
      in
      let complete =
        match !mock_script with
        | Some _ -> Mock.complete ~script_cell
        | None -> Provider.Openai.complete
      in
      let history : Provider.message list ref = ref [] in
      (* sessions-persist: interactive + serve runs get a transcript ON
         THE FIRST PROMPT (lazy [create] in the sink) — plain boots /
         page opens never write the store header-first; pipe/mock runs
         stay store-silent (no accidental test/smoke litter, no
         one-shot noise) via [create:false]. The sink ref is shared
         with the session prims so /new + /resume rotate where the
         next turn streams without re-wiring. *)
      let card_env = String.trim (envget "CARD" "") in
      let has_card = card_env <> "" in
      let persist = (Option.is_none !mock_script && not pipe_mode) || has_card in
      let sess : Sessions.handle option ref = ref None in
      let make_on_append () =
        if pp_active then
          Some
            (fun (h : Sessions.handle) (m : Provider.message) ->
              let c =
                if has_card then card_env else Sessions.card_of h.Sessions.id
              in
              ignore (Habitat.post_progress ~env ~card:c ~session_id:h.Sessions.id m))
        else None
      in
      let on_msg =
        Sessions.on_msg ~create:persist ~card:card_env
          ?on_append:(make_on_append ()) ~model:(fun () -> cfg_model) sess
      in
      (* Run one full glochid turn (model call -> tool calls -> final
         reply) for the given prompt, streaming events via print_event.
         Returns Ok () / Error msg. Exit status is derived by callers. *)
      let run_turn prompt =
        Loop.run ~env ~sw ~host:(Runtime.loop_host rt) ~cfg ~complete ~max_turns:(Config.max_turns ())
          ~on_event:print_event ~on_msg history prompt
      in
      if !serve then begin
        (* HTML primary surface: serve until shutdown resolves. *)
        let reload_surface () =
          Printf.eprintf "[glochid] SIGHUP: reloading surface + plugins\n%!";
          (try Surface.load ~rt ~pp:pp_active with e ->
             Printf.eprintf "[glochid] surface reload failed: %s\n%!" (Printexc.to_string e));
          (try if not !no_plugins then Plugins.load_all rt with e ->
             Printf.eprintf "[glochid] plugin reload failed: %s\n%!" (Printexc.to_string e));
          Printf.eprintf "[glochid] reloaded\n%!"
        in
        Lifecycle.write_pid_file ();
        let shutdown_promise, watcher = Lifecycle.install ~on_reload:reload_surface in
        Eio.Fiber.fork ~sw watcher;
        (* PP run-primitive supervisor (borge/run-primitive.borg phase 2):
           the glochid app contract — Q6 rides this existing service, no
           filmstrip dependency. One scan/tick over data.s.run.*; children
           are one runner per attempt, chosen by SUPERVISOR_RUNNER_KIND:
             pp-flow (default)  pp-flow.sh --run --supervised (the autolith
                                adapter); usage is scraped from its log
             native  (phase 3)  this binary's --run-brief entry; usage is
                                provider-structured (the result file)
           The native kind is OPT-IN: the recorded flip gate is "do NOT flip
           the default until the loop has survived real overnight cards". *)
        (* The PP run-primitive supervisor reads habitat credentials, so it
           is adapter-only too: --pp (or GLOCHID_PP=1) is required. *)
        if pp_active && (!supervisor || envget "SUPERVISOR" "0" = "1") then
          Eio.Fiber.fork ~sw (fun () -> Supervisor.run ~env ~sw);
        let on_run_msg =
          if pp_active then
            Some
              (fun ~card ~session_id m ->
                ignore (Habitat.post_progress ~env ~card ~session_id m))
          else None
        in
        Fun.protect
          ~finally:(fun () -> Lifecycle.remove_pid_file ())
          (fun () ->
             Http_ui.serve ~env ~sw ~rt ~cfg ~complete ~port:!port
               ~open_browser:!open_browser
               ~persist_sessions:(Option.is_none !mock_script)
               ?on_run_msg
               ~shutdown:shutdown_promise print_endline;
             (* Shutdown resolved and serve returned: the process's work
                is DONE. Exit explicitly — Eio's event-loop teardown can
                wedge on a leaked backend operation (both the io-uring
                and posix 1.3 backends: the dying process ends up with
                one thread parked in io_cqring_wait / poll forever,
                SIGTERM-ignoring since our own handler owns TERM). All
                durable state is already on disk (sessions + workspace
                under .agent/ or .glochid/, the pid files removed by the finally
                above), so the exit is safe and the watcher/accept
                fibers have nothing left to finish. *)
             exit 0)
      end
        else if Option.is_some !run_brief then (
          (* NATIVE RUNNER (borge/run-primitive.borg PHASE 3): run ONE executor
             brief in-process and hand back a structured result. stdout is one
             machine-readable JSON object. NOTHING here touches the board - the
             supervisor owns every card write - and a FAIL verdict is still a
             SUCCESSFUL STEP, so the exit code reports whether the step RAN,
             never whether the card passed. *)
          let brief_path = Option.get !run_brief in
          let brief =
            try
              let ic = open_in_bin brief_path in
              let n = in_channel_length ic in
              let s = really_input_string ic n in
              close_in ic;
              s
            with e ->
              Printf.eprintf "native-runner: cannot read brief %s: %s\n%!"
                brief_path (Printexc.to_string e);
              exit 2
          in
          let usage = ref Native_run.zero_usage in
          let tool_counts : (string, int) Hashtbl.t = Hashtbl.create 8 in
          let reply_text = Buffer.create 1024 in
          let on_event = function
            | Loop.Tool_begin (name, _) ->
                Hashtbl.replace tool_counts name
                  (1 + (try Hashtbl.find tool_counts name with Not_found -> 0));
                (* the verdict lives in the LAST assistant message: after a
                   tool call the model speaks again, so the buffer restarts *)
                Buffer.clear reply_text
            | Loop.Assistant_text s -> Buffer.add_string reply_text s
            | Loop.Reasoning_text _ | Loop.Tool_end _ -> ()
            | Loop.Turn_error e ->
                Printf.eprintf "native-runner: turn error: %s\n%!" e
          in
          let t0 = Unix.gettimeofday () in
          let history : Provider.message list ref = ref [] in
          let brief_sess : Sessions.handle option ref = ref None in
          let brief_persist = Option.is_none !mock_script || has_card in
          let brief_on_msg =
            Sessions.on_msg ~create:brief_persist ~card:card_env
              ?on_append:(make_on_append ()) ~model:(fun () -> cfg_model)
              brief_sess
          in
          let outcome =
            Loop.run ~env ~sw ~host:(Runtime.loop_host rt) ~cfg ~complete
              ~max_turns:(Config.max_turns ())
              ~on_usage:(fun u -> usage := Native_run.add_usage !usage u)
              ~on_msg:brief_on_msg ~on_event history brief
          in
          let wall_s = Unix.gettimeofday () -. t0 in
          let captured : Native_run.usage = { !usage with wall_s } in
          let v = Native_run.parse_verdict (Buffer.contents reply_text) in
          let step_state, err_class, err_msg =
            match outcome with
            | Ok () -> ("done", "", "")
            | Error e -> ("failed", Native_run.classify_error e, e)
          in
          (match !brief_sess with
           | Some h ->
               let st =
                 if step_state = "done" then Sessions.Succeeded
                 else Sessions.Failed
               in
               let summary =
                 if step_state = "done" then Buffer.contents reply_text
                 else err_msg
               in
               Sessions.mark_done ~summary h st
           | None -> ());
          let result =
            { Native_run.r_schema = Native_run.schema;
              r_step_name =
                (match Sys.getenv_opt "PP_RUN_STEP" with
                 | Some s when s <> "" -> s
                 | _ -> "executor");
              r_step_state = step_state;
              r_attempts =
                (match Sys.getenv_opt "PP_RUN_ATTEMPT" with
                 | Some s -> (try int_of_string s with _ -> 1)
                 | None -> 1);
              r_outcome = Native_run.outcome_of_state step_state v;
              r_verdict = v;
              r_usage = captured;
              r_tool_total = Hashtbl.fold (fun _ n acc -> acc + n) tool_counts 0;
              r_tools = Hashtbl.fold (fun k n acc -> (k, n) :: acc) tool_counts [];
              r_turns = captured.Native_run.requests;
              r_model = cfg_model;
              r_error_class = err_class;
              r_error_message = err_msg;
              r_transcript_ref =
                (match !result_json with Some p -> p | None -> "") }
          in
          let json = Native_run.to_json result in
          (match !result_json with
           | Some path -> (
               try
                 let oc = open_out path in
                 output_string oc (Yojson.Safe.to_string json);
                 close_out oc
               with e ->
                 Printf.eprintf "native-runner: cannot write %s: %s\n%!" path
                   (Printexc.to_string e))
           | None -> ());
          print_endline (Yojson.Safe.to_string json);
          exit (if step_state = "done" then 0 else 1))
      else if pipe_mode then (
        (* Piped-turn smoke: read ALL of stdin as the prompt, run ONE
           full turn, print the final assistant text, exit 0 on Ok.
           Multi-line input is joined with newlines (trimmed). *)
        let buf = Buffer.create 256 in
        (try
           while true do Buffer.add_string buf (input_line stdin); Buffer.add_char buf '\n' done
         with End_of_file -> ());
        let prompt = String.trim (Buffer.contents buf) in
        match run_turn prompt with
        | Ok () ->
            Option.iter
              (fun h -> Sessions.mark_done h Sessions.Succeeded)
              !sess
        | Error e ->
            Option.iter
              (fun h -> Sessions.mark_done ~summary:e h Sessions.Failed)
              !sess;
            Printf.eprintf "glochid turn error: %s\n%!" e;
            exit 1)
      else (
      (* Live session prims + /new /resume /sessions commands (REPL
         process shares the store; borge/glochid.borg sessions-persist). *)
      Sessions.register ~rt ~history ~sess ~model:(fun () -> cfg_model);
      print_endline "glochid v0.0 — Nopales plugins. (expr) evaluates; /cmd dispatches; other lines prompt the model.";
      let rec loop () =
        print_string "\027[1mglochid>\027[0m ";
        flush stdout;
        match input_line stdin with
        | exception End_of_file -> print_endline "bye"
        | line ->
            let line = String.trim line in
            if line = "" then loop ()
            else if String.length line > 0 && line.[0] = '/' then (
              let sp = try String.index line ' ' with Not_found -> String.length line in
              let name = String.sub line 1 (sp - 1) in
              let rest =
                if sp < String.length line then
                  String.trim (String.sub line sp (String.length line - sp))
                else ""
              in
              (match Hashtbl.find_opt rt.Runtime.commands name with
               | Some entry ->
                   (try
                      let v = Runtime.apply_value rt entry.run [ Ast.VStr rest ] in
                      if v <> Ast.VNil then print_endline (Reader.pp_value v)
                    with Ast.Interp_error ie ->
                      Printf.eprintf "cmd error: %s\n%!" (Ast.pp_interp_error ie))
               | None ->
                   Printf.printf "commands: %s\n%!"
                     (match Runtime.eval_string ~rt "(list-commands)" with
                      | Ast.VStr s -> s
                      | _ -> "?"));
              loop ())
            else if line.[0] = '(' || String.length line > 0 && line.[0] = '\'' then (
              (try
                 let v = Runtime.eval_string ~rt line in
                 print_endline (Reader.pp_value v)
               with
               | Ast.Interp_error ie ->
                   Printf.printf "error: %s\n%!" (Ast.pp_interp_error ie)
               | Reader.Reader_error (msg, ln, col) ->
                   Printf.printf "read error %d:%d %s\n%!" ln col msg);
              loop ())
            else (
              (match
                 Loop.run ~env ~sw ~host:(Runtime.loop_host rt) ~cfg ~complete ~max_turns:(Config.max_turns ())
                 ~on_event:print_event ~on_msg history line
               with
               | Ok () -> ()
               | Error e -> Printf.printf "\027[31m[loop error] %s\027[0m\n%!" e);
              loop ())
      in
      loop () )

