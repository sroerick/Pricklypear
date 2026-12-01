(** spec.pp.borge.image#image/repl-experience regression pin (brg_1927).

    The REPL's user-visible shaping used to live inline in
    repl_endpoint.ml: a bare [branch> ] prompt, one line per turn, and no
    history. The pinned requirement asks for:

      - a PROMPT showing user + current branch ([alice/main> ]) and a
        distinct continuation prompt while a form is open
        ([alice/main (define) | ]);
      - MULTI-LINE reading: keep reading until the reader says the
        s-expression is complete, one turn = one s-expression, with
        comment-only input a blank turn (not a parse error);
      - LINE EDITING: cursor movement (Left/Right/Home/End, Ctrl-A/Ctrl-E),
        backspace, delete and history recall (Up/Down), so the escape
        sequences a raw-mode terminal sends are keys, never parse errors;
      - HISTORY of completed turns, newest first, bounded;
      - ERROR printing that keeps the reader's line/col and does not
        kill the session;
      - the [:quit] escape recognized before the reader sees it.

    These are pure functions over strings (Lineedit takes the prompt
    writer and a byte source as arguments), so the test drives exactly
    the code repl_endpoint.ml runs, with no socket. *)

module L = Pricklypear_image_lib.Lineedit
module Reader = Pricklypear_lisp.Reader

let check_str name expected got = Alcotest.(check string) name expected got
let check_bool name expected got = Alcotest.(check bool) name expected got

(** A turn is a [string option]: [None] ends the connection, [Some ""]
    is a blank turn. *)
let check_turn name expected got =
  Alcotest.(check (option string)) name expected got

(** A byte source over a fixed string. *)
let byte_source (s : string) : unit -> char option =
  let i = ref 0 in
  fun () ->
    if !i >= String.length s then None
    else begin
      let c = s.[!i] in
      incr i;
      Some c
    end

(** Feed the given lines to [read_turn] as a terminal would (each line's
    bytes followed by Enter); return (prompts, turn). *)
let run ~(le : L.t) (lines : string list) : string list * string option =
  let prompts = ref [] in
  let read_char =
    byte_source (String.concat "" (List.map (fun l -> l ^ "\n") lines))
  in
  let turn =
    L.read_turn le ~feed:(fun s -> prompts := s :: !prompts) ~read_char
  in
  (List.rev !prompts, turn)

(** Feed raw bytes to [edit_line]; return (repaints, line). *)
let run_bytes ~(le : L.t) (bytes : string) : string list * string option =
  let out = ref [] in
  let line =
    L.edit_line le ~feed:(fun s -> out := s :: !out) ~read_byte:(byte_source bytes)
  in
  (List.rev !out, line)

(* --- prompt ------------------------------------------------------- *)

let test_prompt_shows_user_and_branch () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  check_str "fresh prompt" "alice/main> " (L.prompt le)

(* The prompt shows the branch as a workspace name, not owner/name. *)
let test_prompt_uses_branch_leaf () =
  let le = L.create ~username:"bob" ~branch:"system/main" in
  check_str "leaf in prompt" "bob/main> " (L.prompt le)

let test_continuation_prompt_names_open_form () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  check_str "define continuation" "alice/main (define) | "
    (L.continuation_prompt le "(define f");
  check_str "let continuation" "alice/main (let) | "
    (L.continuation_prompt le "  (let ((x 5))");
  check_str "bare open paren" "alice/main ... | "
    (L.continuation_prompt le "(  ")

let test_checkout_moves_prompt_branch () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  L.set_branch le "alice/feature";
  (* branch_leaf drops the owner segment. *)
  check_str "prompt follows checkout" "alice/feature> " (L.prompt le)

(* --- multi-line reading ------------------------------------------- *)

let test_single_line_turn () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let prompts, turn = run ~le [ "(+ 1 2)" ] in
  check_turn "turn" (Some "(+ 1 2)") turn;
  Alcotest.(check (list string)) "one prompt" [ "alice/main> " ] prompts

let test_multiline_define_is_one_turn () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let prompts, turn =
    run ~le [ "(define double"; "  (lambda (x) (* 2 x)))" ]
  in
  check_turn "one s-expression across two lines"
    (Some "(define double\n  (lambda (x) (* 2 x)))") turn;
  Alcotest.(check (list string))
    "fresh + continuation prompts"
    [ "alice/main> "; "alice/main (define) | " ]
    prompts

(* A string holding an unbalanced paren must not end the turn. *)
let test_string_with_paren_is_not_complete () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, turn = run ~le [ "(print \"(\""; ")" ] in
  check_turn "string paren ignored" (Some "(print \"(\"\n)") turn

(* An escaped quote does not close the string (Reader escape rule). *)
let test_escaped_quote_continues () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, turn = run ~le [ "(print \"a\\\""; "b\")" ] in
  check_turn "escaped quote" (Some "(print \"a\\\"\nb\")") turn

let test_comment_only_turn_is_blank () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, turn = run ~le [ "; just a note" ] in
  check_turn "blank" (Some "") turn;
  Alcotest.(check (list string)) "nothing recorded" [] (L.history le)

let test_trailing_comment_with_code_is_kept () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, turn = run ~le [ "(+ 1 2) ; two" ] in
  check_turn "code kept" (Some "(+ 1 2) ; two") turn

let test_eof_is_end_of_connection () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, turn = run ~le [] in
  Alcotest.(check (option string)) "eof" None turn

let test_quit_escape () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, turn = run ~le [ ":quit" ] in
  Alcotest.(check (option string)) ":quit" None turn;
  let _, turn = run ~le [ "  :q  " ] in
  Alcotest.(check (option string)) ":q" None turn

let test_eof_mid_form_abandons_turn () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, turn = run ~le [ "(define f" ] in
  Alcotest.(check (option string)) "abandoned" None turn;
  Alcotest.(check (list string)) "not recorded" [] (L.history le)

(* --- line editing ------------------------------------------------- *)

(* The raw bytes an Up arrow produces must recall the previous turn, not
   reach the reader as [ESC [ A]. *)
let test_up_arrow_recalls_history () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  ignore (run ~le [ "(+ 1 2)" ]);
  let _, line = run_bytes ~le "\027[A\n" in
  check_turn "recalled turn" (Some "(+ 1 2)") line

(* Up then Down comes back to the line that was being typed. *)
let test_up_down_restores_draft () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  ignore (run ~le [ "(+ 1 2)" ]);
  let _, line = run_bytes ~le "x\027[A\027[B\n" in
  check_turn "draft restored" (Some "x") line

(* A bare escape sequence is a key, never text: with no history, Up leaves
   the line empty instead of inserting "A". *)
let test_escape_sequence_is_not_text () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, line = run_bytes ~le "\027[A\027[D\n" in
  check_turn "no stray bytes" (Some "") line

(* Left arrow moves the cursor; the next byte inserts there. *)
let test_left_arrow_moves_cursor () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, line = run_bytes ~le "ac\027[Db\n" in
  check_turn "insert at cursor" (Some "abc") line

(* Ctrl-A / Ctrl-E: home then insert, end then append. *)
let test_ctrl_a_and_ctrl_e () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, line = run_bytes ~le "bc\001a\005d\n" in
  check_turn "home + end" (Some "abcd") line

(* Backspace removes behind the cursor; Delete removes under it. *)
let test_backspace_and_delete () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, line = run_bytes ~le "ab\127\n" in
  check_turn "backspace" (Some "a") line;
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, line = run_bytes ~le "ab\001\027[3~\n" in
  check_turn "delete at home" (Some "b") line

(* Ctrl-U clears the line without ending the session. *)
let test_ctrl_u_clears_line () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let _, line = run_bytes ~le "junk\021(+ 1 2)\n" in
  check_turn "cleared then retyped" (Some "(+ 1 2)") line

(* Cursor moves repaint the prompt; plain typing echoes through the
   operator's terminal and repaints nothing. *)
let test_repaint_only_when_cursor_moves () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  ignore (run ~le [ "(+ 1 2)" ]);
  let repaints, _ = run_bytes ~le "ab\027[D\027[A\n" in
  Alcotest.(check bool) "repaint on move/recall" true (repaints <> []);
  Alcotest.(check string) "repaint repaints the prompt" "alice/main> "
    (match repaints with r :: _ -> (
       match String.index_opt r '\r' with
       | Some i -> String.sub r (i + 1) (String.length (L.prompt le))
       | None -> r)
     | [] -> "")

(* --- history ------------------------------------------------------ *)

let test_history_newest_first_and_bounded () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  let () =
    for i = 1 to L.max_history + 5 do
      ignore (run ~le [ Printf.sprintf "%d" i ])
    done
  in
  Alcotest.(check int) "bounded" L.max_history (List.length (L.history le));
  check_str "newest first"
    (string_of_int (L.max_history + 5))
    (List.hd (L.history le));
  check_str "oldest kept"
    "6"
    (List.nth (L.history le) (L.max_history - 1))

let test_multiline_turn_recorded_whole () =
  let le = L.create ~username:"alice" ~branch:"alice/main" in
  ignore (run ~le [ "(define x"; "  1)" ]);
  Alcotest.(check (list string))
    "one history entry" [ "(define x\n  1)" ] (L.history le)

(* --- error printing ----------------------------------------------- *)

let test_pp_error_keeps_location () =
  let open Pricklypear_lisp.Ast in
  check_str "parse error with line/col"
    "parse error: unterminated list (line 3, col 7)"
    (L.pp_error (Parse_error ("unterminated list", 3, 7)));
  check_str "unbound" "unbound variable: y" (L.pp_error (Unbound_var "y"))

let test_pp_reader_error () =
  check_str "reader error" "parse error: bad token (line 1, col 4)"
    (L.pp_reader_error ("bad token", 1, 4))

(* The reader really does report incompleteness the same way, so the
   prompt/accumulate loop above is anchored to it. *)
let test_reader_completeness_anchor () =
  check_bool "open list incomplete" false (Reader.is_complete "(define f");
  check_bool "closed list complete" true
    (Reader.is_complete "(define f (lambda (x) x))");
  check_bool "unclosed string incomplete" false
    (Reader.is_complete "(print \"a)")

let () =
  Alcotest.run "lineedit"
    [ ( "prompt"
      , [ Alcotest.test_case "user/branch" `Quick
            test_prompt_shows_user_and_branch
        ; Alcotest.test_case "branch leaf" `Quick test_prompt_uses_branch_leaf
        ; Alcotest.test_case "continuation form" `Quick
            test_continuation_prompt_names_open_form
        ; Alcotest.test_case "checkout" `Quick
            test_checkout_moves_prompt_branch ] )
    ; ( "reading"
      , [ Alcotest.test_case "one line" `Quick test_single_line_turn
        ; Alcotest.test_case "multi-line define" `Quick
            test_multiline_define_is_one_turn
        ; Alcotest.test_case "paren in string" `Quick
            test_string_with_paren_is_not_complete
        ; Alcotest.test_case "escaped quote" `Quick test_escaped_quote_continues
        ; Alcotest.test_case "comment only" `Quick
            test_comment_only_turn_is_blank
        ; Alcotest.test_case "trailing comment" `Quick
            test_trailing_comment_with_code_is_kept
        ; Alcotest.test_case "eof" `Quick test_eof_is_end_of_connection
        ; Alcotest.test_case "quit" `Quick test_quit_escape
        ; Alcotest.test_case "eof mid form" `Quick
            test_eof_mid_form_abandons_turn ] )
    ; ( "editing"
      , [ Alcotest.test_case "up recalls" `Quick test_up_arrow_recalls_history
        ; Alcotest.test_case "up/down draft" `Quick test_up_down_restores_draft
        ; Alcotest.test_case "escape is a key" `Quick
            test_escape_sequence_is_not_text
        ; Alcotest.test_case "left arrow" `Quick test_left_arrow_moves_cursor
        ; Alcotest.test_case "ctrl-a/ctrl-e" `Quick test_ctrl_a_and_ctrl_e
        ; Alcotest.test_case "backspace/delete" `Quick
            test_backspace_and_delete
        ; Alcotest.test_case "ctrl-u" `Quick test_ctrl_u_clears_line
        ; Alcotest.test_case "repaint" `Quick
            test_repaint_only_when_cursor_moves ] )
    ; ( "history"
      , [ Alcotest.test_case "bounded, newest first" `Quick
            test_history_newest_first_and_bounded
        ; Alcotest.test_case "multi-line as one" `Quick
            test_multiline_turn_recorded_whole ] )
    ; ( "errors"
      , [ Alcotest.test_case "interp_error" `Quick test_pp_error_keeps_location
        ; Alcotest.test_case "reader_error" `Quick test_pp_reader_error
        ; Alcotest.test_case "reader anchor" `Quick
            test_reader_completeness_anchor ] )
    ]
