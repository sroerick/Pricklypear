(** Pricklypear Image — REPL line-editing layer.

    spec.pp.borge.image#image/repl-experience: what the operator sees.
    This module owns the parts of the REPL experience that are line
    shaping, not evaluation:

      - the PROMPT: [user/branch>] for a fresh turn and
        [user/branch (form) |] while a multi-line form is open;
      - MULTI-LINE reading: keep reading lines until the reader says the
        s-expression is complete (parens balanced, strings closed) — one
        REPL turn is one s-expression, which may span many lines.
        Comments (; to end of line) are the reader's, so a comment-only
        turn is blank, not a parse error;
      - HISTORY: the completed turns of the connection, newest first, so
        an operator surface can replay them;
      - ERROR PRINTING: an [interp_error] / [Reader.Reader_error] with
        the reader's line/col, printed without killing the session.

    Meta-commands are NOT a separate command lexer: [define], [edit],
    [fork], [checkout], [merge], [describe], [list-bindings], [load],
    [help], ... are Nopales forms the reader and eval loop already
    recognize. The only escape handled here is the connection exit
    ([:quit] / [:q]), which is not an s-expression at all.

    Nothing here touches Eio or a socket: [read_turn] takes the prompt
    writer ([feed]) and the line source ([read_line]) as arguments, so
    the TCP endpoint (repl_endpoint.ml) and the tests drive exactly the
    same logic. Cursor movement / Ctrl-A/E / delete belong to the
    operator's terminal; over the plain line protocol the server can
    only shape lines, which is what this module does. *)

(** Bounded turn history per connection. *)
let max_history = 200

type t = {
  username : string;
  mutable branch : string;  (** follows (checkout ...) inside a session *)
  mutable history : string list;  (** newest first *)
}

let create ~(username : string) ~(branch : string) : t =
  { username; branch; history = [] }

(** [(checkout ...)] inside a turn moves the session's branch; the next
    prompt shows where the session now points. *)
let set_branch (t : t) (branch : string) : unit = t.branch <- branch

(** [branch_leaf "alice/main"] is ["main"]. The prompt shows the branch
    as a workspace ("main"), not the full owner/name ref. *)
let branch_leaf (b : string) : string =
  match String.rindex_opt b '/' with
  | Some i when i + 1 < String.length b ->
      String.sub b (i + 1) (String.length b - i - 1)
  | _ -> b

(** [label t] is ["alice/main"]: user + current branch. *)
let label (t : t) : string = t.username ^ "/" ^ branch_leaf t.branch

(** Fresh-turn prompt: [alice/main> ]. *)
let prompt (t : t) : string = label t ^ "> "

let is_blank (c : char) : bool =
  c = ' ' || c = '\t' || c = '\n' || c = '\r'

(** The head of the form currently open in [src] ("define", "let", ...),
    or [""] when the input so far does not start with a list. Used for
    the continuation prompt's [(form)] hint. *)
let open_head (src : string) : string =
  let n = String.length src in
  let rec first i =
    if i >= n then None else if is_blank src.[i] then first (i + 1) else Some i
  in
  match first 0 with
  | Some i when src.[i] = '(' ->
      let j = i + 1 in
      let rec tok k =
        if k >= n then k
        else if is_blank src.[k] || src.[k] = '(' || src.[k] = ')' then k
        else tok (k + 1)
      in
      let k = tok j in
      if k = j then "" else String.sub src j (k - j)
  | _ -> ""

(** Continuation prompt while a form is open:
    [alice/main (define) | ]. *)
let continuation_prompt (t : t) (src : string) : string =
  match open_head src with
  | "" -> Printf.sprintf "%s ... | " (label t)
  | form -> Printf.sprintf "%s (%s) | " (label t) form

(** [is_quit line] recognizes the connection exit. This is an operator
    escape, not a Nopales form: it never reaches the reader. *)
let is_quit (line : string) : bool =
  let s = String.trim line in
  s = ":quit" || s = ":q" || s = "(quit)"

(** [has_code src] is true when [src] contains anything the reader would
    read — i.e. more than whitespace and comments. A comment-only turn is
    complete (the reader closes a line comment at end-of-input) but has
    nothing to evaluate, so it must be a blank turn rather than a
    "unexpected end of input" error. *)
let has_code (src : string) : bool =
  let n = String.length src in
  let rec go i in_comment in_string =
    if i >= n then false
    else
      let c = src.[i] in
      if in_comment then
        if c = '\n' then go (i + 1) false false else go (i + 1) true false
      else if in_string then
        if c = '\\' then go (min n (i + 2)) false true
        else if c = '"' then go (i + 1) false false
        else go (i + 1) false true
      else if c = ';' then go (i + 1) true false
      else if c = '"' then go (i + 1) false true
      else if is_blank c then go (i + 1) false false
      else true
  in
  go 0 false false

let history (t : t) : string list = t.history

let record (t : t) (src : string) : unit =
  if String.trim src <> "" then begin
    t.history <- src :: t.history;
    let rec take n = function
      | [] -> []
      | _ when n <= 0 -> []
      | x :: tl -> x :: take (n - 1) tl
    in
    if List.length t.history > max_history then
      t.history <- take max_history t.history
  end

(** [read_turn t ~feed ~read_line] reads ONE REPL turn: it writes the
    prompt through [feed], then keeps asking [read_line] for more lines
    until [Reader.is_complete] says the accumulated text is one whole
    s-expression. Returns:

      - [None] at end of input (EOF) or on the [:quit] escape — the
        connection is over;
      - [Some ""] for a blank / comment-only turn (nothing to evaluate);
      - [Some src] with the complete s-expression (possibly multi-line).

    Completed turns are appended to the connection history. *)
let read_turn (t : t) ~(feed : string -> unit)
    ~(read_line : unit -> string option) : string option =
  let buf = Buffer.create 256 in
  let rec loop first =
    feed (if first then prompt t else continuation_prompt t (Buffer.contents buf));
    match read_line () with
    | None -> None
    | Some line ->
        if first && is_quit line then None
        else begin
          if Buffer.length buf > 0 then Buffer.add_char buf '\n';
          Buffer.add_string buf line;
          let src = Buffer.contents buf in
          if Pricklypear_lisp.Reader.is_complete src then begin
            if has_code src then begin
              record t src;
              Some src
            end
            else Some ""
          end
          else loop false
        end
  in
  loop true

(** [pp_error e] renders an interpreter error for the operator, keeping
    the reader's line/col when the error came from parsing. The session
    survives: the caller prints this and prompts again. *)
let pp_error (e : Pricklypear_lisp.Ast.interp_error) : string =
  let open Pricklypear_lisp.Ast in
  match e with
  | Unbound_var s -> Printf.sprintf "unbound variable: %s" s
  | Not_a_function v ->
      Printf.sprintf "not a function: %s" (Pricklypear_lisp.Reader.pp_value v)
  | Arity_mismatch (n, e_doc, g) ->
      Printf.sprintf "arity mismatch in %s: expected %d, got %d" n e_doc g
  | Wrong_arg_count (n, e_doc, g) ->
      Printf.sprintf "wrong arg count in %s: expected %d, got %d" n e_doc g
  | Type_mismatch (s, _) -> Printf.sprintf "type mismatch: %s" s
  | Budget_exceeded -> "budget exceeded"
  | Prim_error (n, m, _) -> Printf.sprintf "primitive %s: %s" n m
  | Parse_error (msg, l, c) ->
      Printf.sprintf "parse error: %s (line %d, col %d)" msg l c
  | User_error (m, _) -> Printf.sprintf "user error: %s" m

(** Reader-level parse error, same shape as the [Parse_error] arm. *)
let pp_reader_error ((msg, line, col) : Pricklypear_lisp.Reader.reader_error)
    : string =
  Printf.sprintf "parse error: %s (line %d, col %d)" msg line col
