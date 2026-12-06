(** Shared secret-hygiene and runner-identity validation helpers
    (borge/run-primitive.borg#identity).

    Pure OCaml (no Unix/Eio/DB deps) so both [pricklypear-image] and
    [glochid_pp] enforce the exact same normalization, redaction,
    leak-detection, and mode-600 stat checks. *)

let operator_identity = "roerick"

let normalize_runner (s : string) : string =
  String.lowercase_ascii (String.trim s)

let validate_runner_identity (runner : string) : (string, string) result =
  let norm = normalize_runner runner in
  if norm = "" then Error "runner identity is required (never roerick's)"
  else if norm = operator_identity then
    Error "runner identity must be its OWN identity, never the operator's"
  else Ok norm

let forbidden_segments : string list =
  [ "token"
  ; "tokens"
  ; "key"
  ; "keys"
  ; "apikey"
  ; "secret"
  ; "secrets"
  ; "password"
  ; "passwd"
  ; "credential"
  ; "credentials"
  ; "authorization"
  ; "bearer"
  ; "transcript"
  ; "transcripts"
  ]

let segments (s : string) : string list =
  let n = String.length s in
  let out = ref [] and buf = Buffer.create 16 in
  for i = 0 to n - 1 do
    match s.[i] with
    | '_' | '-' | '.' | '/' ->
        out := Buffer.contents buf :: !out;
        Buffer.clear buf
    | c -> Buffer.add_char buf (Char.lowercase_ascii c)
  done;
  out := Buffer.contents buf :: !out;
  List.filter (fun x -> x <> "") !out

let forbidden_field (name : string) : bool =
  List.exists (fun seg -> List.mem seg forbidden_segments) (segments name)

let is_hspace = function ' ' | '\t' -> true | _ -> false

let is_alnum_or_underscore = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let is_val_end = function
  | ' ' | '\t' | '\n' | '\r' | ',' | ';' | '"' | '\'' | '}' | ')' -> true
  | _ -> false

let match_ci_at (s : string) (i : int) (lit : string) : bool =
  let n = String.length s and m = String.length lit in
  if i < 0 || i + m > n then false
  else
    let rec loop k =
      k = m || (Char.lowercase_ascii s.[i + k] = lit.[k] && loop (k + 1))
    in
    loop 0

let skip_hspace (s : string) (i : int) : int =
  let n = String.length s in
  let rec go j = if j < n && is_hspace s.[j] then go (j + 1) else j in
  go i

let skip_value_end (s : string) (i : int) : int =
  let n = String.length s in
  if i < n && (s.[i] = '"' || s.[i] = '\'') then
    let q = s.[i] in
    let rec go j escaped =
      if j >= n then n
      else if escaped then go (j + 1) false
      else if s.[j] = '\\' then go (j + 1) true
      else if s.[j] = q then j + 1
      else go (j + 1) false
    in
    go (i + 1) false
  else
    let rec go j =
      if j < n && not (is_val_end s.[j]) then go (j + 1) else j
    in
    go i

let skip_json_string_body (s : string) (i : int) : int =
  let n = String.length s in
  let rec go j escaped =
    if j >= n then n
    else if escaped then go (j + 1) false
    else if s.[j] = '\\' then go (j + 1) true
    else if s.[j] = '"' then j + 1
    else go (j + 1) false
  in
  go i false

let is_redacted_marker (s : string) (i : int) : bool =
  let marker = "[redacted]" in
  let m = String.length marker and n = String.length s in
  i + m <= n
  && String.sub s i m = marker
  && (i + m = n || is_val_end s.[i + m])

let find_ci_from (s : string) (start : int) (lit : string) : int option =
  let n = String.length s and m = String.length lit in
  let rec go i =
    if i + m > n then None
    else if match_ci_at s i lit then Some i
    else go (i + 1)
  in
  if start < 0 || m = 0 then None else go start

let find_pem_end (s : string) (after_begin : int) : int option =
  match find_ci_from s after_begin "-----end " with
  | None -> None
  | Some end_idx -> (
      let rec find_dashes j =
        if j + 5 > String.length s then None
        else if String.sub s j 5 = "-----" then Some (j + 5)
        else find_dashes (j + 1)
      in
      find_dashes (end_idx + 9))

let secret_kv_keys = [ "api_key"; "apikey"; "token"; "secret"; "password" ]

let match_secret_kv (s : string) (i : int) : (string * int) option =
  if i > 0 && is_alnum_or_underscore s.[i - 1] then None
  else
    let n = String.length s in
    let rec try_keys = function
      | [] -> None
      | k :: rest ->
          let kl = String.length k in
          if match_ci_at s i k then
            let after_k = i + kl in
            let eq = skip_hspace s after_k in
            if eq < n && s.[eq] = '=' then
              Some (k, skip_hspace s (eq + 1))
            else try_keys rest
          else try_keys rest
    in
    try_keys secret_kv_keys

let match_secret_json (s : string) (i : int) : (string * int) option =
  let n = String.length s in
  if i >= n || s.[i] <> '"' then None
  else
    let rec try_keys = function
      | [] -> None
      | k :: rest ->
          let kl = String.length k in
          if i + 1 + kl < n && match_ci_at s (i + 1) k && s.[i + 1 + kl] = '"'
          then
            let colon = skip_hspace s (i + 2 + kl) in
            if colon < n && s.[colon] = ':' then
              let q = skip_hspace s (colon + 1) in
              if q < n && s.[q] = '"' then Some (k, q + 1) else try_keys rest
            else try_keys rest
          else try_keys rest
    in
    try_keys secret_kv_keys

let match_bearer (s : string) (i : int) : int option =
  if i > 0 && is_alnum_or_underscore s.[i - 1] then None
  else
    let n = String.length s in
    if match_ci_at s i "bearer" && i + 6 < n && is_hspace s.[i + 6] then
      Some (skip_hspace s (i + 6))
    else None

(** Scrub Bearer tokens, key=value / JSON "token":"..." secrets, and
    -----BEGIN ... PEM blocks out of a line before it reaches a log, row,
    or comment. Idempotent. *)
let redact (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create n in
  let rec go i =
    if i >= n then ()
    else if match_ci_at s i "-----begin [redacted]-----" then (
      Buffer.add_string buf "-----BEGIN [redacted]-----";
      go (i + 26))
    else if match_ci_at s i "-----begin " then (
      Buffer.add_string buf "-----BEGIN [redacted]-----";
      match find_pem_end s (i + 11) with
      | Some next_i -> go next_i
      | None -> ())
    else
      match match_bearer s i with
      | Some val_start ->
          Buffer.add_string buf "Bearer [redacted]";
          go (skip_value_end s val_start)
      | None -> (
          match match_secret_json s i with
          | Some (k, val_start) ->
              Buffer.add_char buf '"';
              Buffer.add_string buf (String.sub s (i + 1) (String.length k));
              Buffer.add_string buf "\":\"[redacted]\"";
              go (skip_json_string_body s val_start)
          | None -> (
              match match_secret_kv s i with
              | Some (k, val_start) ->
                  Buffer.add_string buf k;
                  Buffer.add_string buf "=[redacted]";
                  go (skip_value_end s val_start)
              | None ->
                  Buffer.add_char buf s.[i];
                  go (i + 1)))
  in
  go 0;
  Buffer.contents buf

(** True when [v] carries an unredacted credential on its face: a Bearer
    token, a PEM private key, a JSON secret field, or an inline key/password
    assignment. *)
let value_leaks_secret (v : string) : bool =
  let n = String.length v in
  let rec scan i =
    if i >= n then false
    else if match_ci_at v i "-----begin [redacted]-----" then scan (i + 26)
    else if match_ci_at v i "-----begin " then true
    else if match_ci_at v i "private key" then true
    else
      match match_bearer v i with
      | Some val_start ->
          if is_redacted_marker v val_start then scan (val_start + 10)
          else true
      | None -> (
          match match_secret_json v i with
          | Some (_, val_start) ->
              let marker = "[redacted]\"" in
              let ml = String.length marker in
              if val_start + ml <= n && String.sub v val_start ml = marker then
                scan (val_start + ml)
              else true
          | None -> (
              match match_secret_kv v i with
              | Some (_, val_start) ->
                  if is_redacted_marker v val_start then scan (val_start + 10)
                  else true
              | None -> scan (i + 1)))
  in
  scan 0

let max_field_chars = 4096

let check_row (fields : (string * string) list) : (unit, string) result =
  let rec go = function
    | [] -> Ok ()
    | (k, v) :: rest ->
        if forbidden_field k then
          Error
            (Printf.sprintf
               "run row field %S is a secret/transcript surface (keys and \
                transcripts never live in rows)"
               k)
        else if String.length v > max_field_chars then
          Error
            (Printf.sprintf
               "run row field %S is %d chars (cap %d): a transcript never \
                lives in a row, store an evidence_ref instead"
               k (String.length v) max_field_chars)
        else if value_leaks_secret v then
          Error
            (Printf.sprintf "run row field %S carries a credential" k)
        else go rest
  in
  go fields

let check_chat (text : string) : (unit, string) result =
  if String.length text > max_field_chars then
    Error "chat message is a transcript, not a message"
  else if value_leaks_secret text then
    Error "chat message carries a credential"
  else Ok ()

let validate_env_file_stat ~(lstat_is_symlink : bool) ~(lstat_is_reg : bool)
    ~(stat_is_reg : bool) ~(stat_perm : int) (path : string) :
    (unit, string) result =
  if lstat_is_symlink then
    Error (Printf.sprintf "%s: env file must not be a symlink" path)
  else if (not lstat_is_reg) || not stat_is_reg then
    Error (Printf.sprintf "%s: env file must be a regular file" path)
  else if stat_perm land 0o077 <> 0 then
    Error
      (Printf.sprintf
         "%s: env file permissions %04o grant group/world access (require mode \
          0600)"
         path (stat_perm land 0o777))
  else Ok ()
