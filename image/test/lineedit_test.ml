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
      - HISTORY of completed turns, newest first, bounded;
      - ERROR printing that keeps the reader's line/col and does not
        kill the session;
      - the [:quit] escape recognized before the reader sees it.

    These are pure functions over strings (Lineedit takes the prompt
    writer and the line source as arguments), so the test drives exactly
    the code repl_endpoint.ml runs, with no socket. *)

module L = Pricklypear_image_lib.Lineedit
module Reader = Pricklypear_lisp.Reader

let check_str name expected got = Alcotest.(check string) name expected got
let check_bool name expected got = Alcotest.(check bool) name expected got

(** A turn is a [string option]: [None] ends the connection, [Some ""]
    is a blank turn. *)
let check_turn name expected got =
  Alcotest.(check (option string)) name expected got

(** Feed the given lines to [read_turn]; return (prompts, turn). *)
let run ~(le : L.t) (lines : string list) : string list * string option =
  let prompts = ref [] in
  let pending = ref lines in
  let read_line () =
    match !pending with
    | [] -> None
    | x :: tl ->
        pending := tl;
        Some x
  in
  let turn =
    L.read_turn le ~feed:(fun s -> prompts := s :: !prompts) ~read_line
  in
  (List.rev !prompts, turn)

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
  let _, turn = run ~le [ "(print \"(\""; ")\"" ] in
  check_turn "string paren ignored" (Some "(print \"(\"\n)\"") turn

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
    (Reader.is_complete "(print \"a\")")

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
