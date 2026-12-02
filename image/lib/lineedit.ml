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
      - LINE EDITING: cursor movement (Left/Right/Home/End, Ctrl-A/Ctrl-E),
        backspace, delete and history recall (Up/Down) interpreted from the
        bytes a raw-mode terminal sends, so an escape sequence is a key
        rather than a parse error;
      - HISTORY: the completed turns of the connection, newest first, and
        the Up/Down recall an operator gets from it;
      - ERROR PRINTING: an [interp_error] / [Reader.Reader_error] with
        the reader's line/col, printed without killing the session.

    Meta-commands are NOT a separate command lexer: [define], [edit],
    [fork], [checkout], [merge], [describe], [list-bindings], [load],
    [help], ... are Nopales forms the reader and eval loop already
    recognize. The only escape handled here is the connection exit
    ([:quit] / [:q]), which is not an s-expression at all.

    Nothing here touches Eio or a socket: [read_turn] takes the prompt
    writer ([feed]) and the line source ([read_line]) as arguments, and
    [edit_line] takes the prompt writer and a byte source, so the TCP
    endpoint (repl_endpoint.ml) and the tests drive exactly the same
    logic. The socket transports whole lines, but the editing keys a
    raw-mode terminal sends arrive inside the physical line (ESC [ A for
    Up, ^A for Home, DEL for backspace), which is what [interpret] and
    [edit_line] turn into cursor moves and history recall. *)

(** Bounded turn history per connection. *)
let max_history = 200

type t = {
  username : string;
  mutable branch : string;  (** follows (checkout ...) inside a session *)
  mutable history : string list;  (** newest first *)
  mutable last_prompt : string;
      (** the prompt most recently written, so a redraw can repaint it *)
}

let create ~(username : string) ~(branch : string) : t =
  { username; branch; history = []; last_prompt = "" }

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

(** [label t] is the user joined to the current branch's leaf. *)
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

(* --- line editing ------------------------------------------------- *)

(** The keys the editor recognizes. Printable bytes are [Text]; everything
    else is a control key an operator's terminal sends as a C0 byte or an
    ANSI escape sequence. *)
type key =
  | Text of char
  | Enter
  | Backspace
  | Delete
  | Move_left  (** Left, ^B *)
  | Move_right  (** Right, ^F *)
  | Move_home  (** Home, ^A *)
  | Move_end  (** End, ^E *)
  | History_prev  (** Up: older turn *)
  | History_next  (** Down: newer turn, ending on the draft line *)
  | Clear_line  (** ^U *)
  | Interrupt  (** ^C: abandon the line, keep the session *)
  | Unknown  (** unrecognized key or an escape sequence we ignore *)

(** One line being edited: [text] with [cursor] an index into it, plus the
    history position ([recall] = 0 is the live line) and the draft saved
    when recall started, so Down comes back to what was being typed. *)
type editor = {
  mutable text : string;
  mutable cursor : int;
  mutable recall : int;
  mutable draft : string;
}

let editor () : editor = { text = ""; cursor = 0; recall = 0; draft = "" }
let editor_text (e : editor) : string = e.text
let editor_cursor (e : editor) : int = e.cursor

let set_line (e : editor) (s : string) : unit =
  e.text <- s;
  e.cursor <- String.length s

let insert_char (e : editor) (c : char) : unit =
  let n = String.length e.text in
  e.text <-
    String.sub e.text 0 e.cursor
    ^ String.make 1 c
    ^ String.sub e.text e.cursor (n - e.cursor);
  e.cursor <- e.cursor + 1

let move_left (e : editor) : unit =
  if e.cursor > 0 then e.cursor <- e.cursor - 1

let move_right (e : editor) : unit =
  if e.cursor < String.length e.text then e.cursor <- e.cursor + 1

let move_home (e : editor) : unit = e.cursor <- 0
let move_end (e : editor) : unit = e.cursor <- String.length e.text

(** Remove the character before the cursor; false when there is none. *)
let backspace (e : editor) : bool =
  if e.cursor = 0 then false
  else begin
    let n = String.length e.text in
    e.text <-
      String.sub e.text 0 (e.cursor - 1)
      ^ String.sub e.text e.cursor (n - e.cursor);
    e.cursor <- e.cursor - 1;
    true
  end

(** Remove the character under the cursor; false when at end of line. *)
let delete (e : editor) : bool =
  let n = String.length e.text in
  if e.cursor >= n then false
  else begin
    e.text <-
      String.sub e.text 0 e.cursor
      ^ String.sub e.text (e.cursor + 1) (n - e.cursor - 1);
    true
  end

let clear (e : editor) : unit = set_line e ""

(** [recall t e delta] walks the connection history — offset 0 is the live
    line, so [delta] = [+1] is Up (older) and [-1] is Down (newer). The live line is
    stashed as [draft] on the first Up and restored at offset 0, so Down
    past the newest entry comes back to what was being typed. Returns true
    when the line changed. *)
let recall (t : t) (e : editor) (delta : int) : bool =
  let hist = Array.of_list t.history in
  let target = e.recall + delta in
  if target < 0 || target > Array.length hist then false
  else begin
    if e.recall = 0 then e.draft <- e.text;
    e.recall <- target;
    set_line e (if target = 0 then e.draft else hist.(target - 1));
    true
  end

(** Repaint the prompt and the line, then put the cursor back where it
    belongs: carriage return, prompt, text, ANSI erase-to-end-of-line (so a
    shorter line leaves no tail), and one cursor-left per character after
    the cursor. Printable bytes are echoed by the operator's own terminal —
    the only echo in the loop — so the server repaints only when it moves
    the cursor itself. *)
let repaint (t : t) (e : editor) : string =
  let tail = String.length e.text - e.cursor in
  let back = Buffer.create (tail * 3) in
  for _ = 1 to tail do
    Buffer.add_string back "\027[D"
  done;
  "\r" ^ t.last_prompt ^ e.text ^ "\027[K" ^ Buffer.contents back

(** [interpret pending byte] classifies the next key from a raw byte feed.
    [pending] carries an escape sequence that has started but is not
    complete yet ([ESC], [ESC [] , [ESC [ 3]); the returned string is what
    is still pending after this byte ([""] once the sequence is decided).
    This is what keeps an arrow key from reaching the reader. *)
let interpret (pending : string) (c : char) : key * string =
  let s = pending ^ String.make 1 c in
  if String.length s = 1 then
    match c with
    | '\n' | '\r' -> (Enter, "")
    | '\008' | '\127' -> (Backspace, "")
    | '\001' -> (Move_home, "")  (* ^A *)
    | '\005' -> (Move_end, "")  (* ^E *)
    | '\002' -> (Move_left, "")  (* ^B *)
    | '\006' -> (Move_right, "")  (* ^F *)
    | '\003' -> (Interrupt, "")  (* ^C *)
    | '\021' -> (Clear_line, "")  (* ^U *)
    | '\027' -> (Unknown, s)  (* ESC: maybe a sequence, keep waiting *)
    | c when Char.code c >= 32 -> (Text c, "")
    | _ -> (Unknown, "")
  else
    (* s starts with ESC *)
    match s with
    | "\027[" | "\027O" | "\027[1" | "\027[3" | "\027[4" | "\027[5"
    | "\027[6" | "\027[7" | "\027[8" ->
        (Unknown, s)
    | "\027[A" | "\027OA" -> (History_prev, "")
    | "\027[B" | "\027OB" -> (History_next, "")
    | "\027[C" | "\027OC" -> (Move_right, "")
    | "\027[D" | "\027OD" -> (Move_left, "")
    | "\027[H" | "\027OH" | "\027[1~" | "\027[7~" -> (Move_home, "")
    | "\027[F" | "\027OF" | "\027[4~" | "\027[8~" | "\027[6~" -> (Move_end, "")
    | "\027[3~" -> (Delete, "")
    | s ->
        (* a decided-but-unknown sequence ends on a final letter or '~';
           anything else is still in flight. *)
        let last = s.[String.length s - 1] in
        let decided =
          (last >= 'A' && last <= 'Z')
          || (last >= 'a' && last <= 'z')
          || last = '~'
        in
        (Unknown, if decided then "" else s)

(** [edit_line t ~feed ~read_byte] reads ONE physical line from a raw byte
    source with line editing: printable bytes insert at the cursor,
    Left/Right/Home/End (and ^A/^E/^B/^F) move it, Backspace/Delete remove
    characters, Up/Down recall the connection history, ^U clears the line,
    ^C abandons it, Enter ends it. Returns [None] at end of input.

    [feed] receives the prompt repaints; the finished line is the return
    value, so the caller decides what a turn means. *)
let edit_line (t : t) ~(feed : string -> unit)
    ~(read_byte : unit -> char option) : string option =
  let e = editor () in
  let pending = ref "" in
  let rec loop () =
    match read_byte () with
    | None -> None
    | Some c -> (
        let key, rest = interpret !pending c in
        pending := rest;
        match key with
        | Enter -> Some e.text
        | Interrupt -> Some ""
        | Text c ->
            insert_char e c;
            loop ()
        | Backspace ->
            ignore (backspace e);
            feed (repaint t e);
            loop ()
        | Delete ->
            ignore (delete e);
            feed (repaint t e);
            loop ()
        | Move_left ->
            move_left e;
            feed (repaint t e);
            loop ()
        | Move_right ->
            move_right e;
            feed (repaint t e);
            loop ()
        | Move_home ->
            move_home e;
            feed (repaint t e);
            loop ()
        | Move_end ->
            move_end e;
            feed (repaint t e);
            loop ()
        | Clear_line ->
            clear e;
            feed (repaint t e);
            loop ()
        | History_prev ->
            ignore (recall t e 1);
            feed (repaint t e);
            loop ()
        | History_next ->
            ignore (recall t e (-1));
            feed (repaint t e);
            loop ()
        | Unknown -> loop ())
  in
  loop ()

(** [read_turn t ~feed ~read_char] reads ONE REPL turn: it writes the
    prompt through [feed], reads one physical line with [edit_line] (so the
    operator's editing keys are interpreted, not passed to the reader), and
    keeps going until [Reader.is_complete] says the accumulated text is one
    whole s-expression. Returns:

      - [None] at end of input (EOF) or on the [:quit] escape — the
        connection is over;
      - [Some ""] for a blank / comment-only turn (nothing to evaluate);
      - [Some src] with the complete s-expression (possibly multi-line).

    Completed turns are appended to the connection history. *)
let read_turn (t : t) ~(feed : string -> unit)
    ~(read_char : unit -> char option) : string option =
  let buf = Buffer.create 256 in
  let rec loop first =
    let p =
      if first then prompt t else continuation_prompt t (Buffer.contents buf)
    in
    (* kept so [edit_line] can repaint the prompt when it moves the cursor
       or recalls a history entry. *)
    t.last_prompt <- p;
    feed p;
    match edit_line t ~feed ~read_byte:read_char with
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
