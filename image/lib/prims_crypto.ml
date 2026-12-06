(** Crypto primitives backed by Digestif (C stubs).

    Split out of [Prims_pure] so the pure-prims library stays free of
    C-stub deps and can be shared with the js_of_ocaml client target.
    The browser client does not need sha1/sha256 for structural editing.
    sha256 exists for the tuna FED surface (libs/tuna/lib.pp): the
    rehash-verify-and-reject client laws need a verifiable digest prim. *)
open Pricklypear_lisp.Ast

(* Display-string coercion shared by the digest prims: symbols read as
   their name, the __str__ tag unwraps, numbers/bools render, and
   anything else hashes its display form rather than erroring (same
   policy sha1 shipped with). *)
let str_of_value = function
  | VStr s -> s
  | VSymbol s -> s
  | VList [VStr "__str__"; VStr s] -> s
  | VList [VSymbol "__str__"; VStr s] -> s
  | VInt n -> Int64.to_string n
  | VFloat f -> Printf.sprintf "%.12g" f
  | VBool true -> "true"
  | VBool false -> "false"
  | VNil -> ""
  | _ -> "<nonstr>"

let prim_sha1 args =
  match args with
  | [ v ] -> VStr (Digestif.SHA1.to_hex (Digestif.SHA1.digest_string (str_of_value v)))
  | _ -> raise (Interp_error (User_error ("sha1 needs 1 string", "bad-args")))

let prim_sha256 args =
  match args with
  | [ v ] -> VStr (Digestif.SHA256.to_hex (Digestif.SHA256.digest_string (str_of_value v)))
  | _ -> raise (Interp_error (User_error ("sha256 needs 1 string", "bad-args")))

(* Decode standard Base64 into raw bytes (tuna FED1 bytes rehash-verify).
   Invalid Base64 is a hard error, never silently absorbed. *)
let prim_base64_decode args =
  match args with
  | [ v ] -> (
      match Base64.decode (str_of_value v) with
      | Ok bytes -> VStr bytes
      | Error (`Msg msg) ->
          raise
            (Interp_error
               (User_error ("base64-decode: " ^ msg, "bad-args"))))
  | _ ->
      raise
        (Interp_error (User_error ("base64-decode needs 1 string", "bad-args")))

(* Pack canonical Polish ternary trits ('0'=leaf, '1'=stem, '2'=fork) into
   tuna's Base-243 Tpack bytes (5 trits/byte, 0x00..0xF2, zero-padded in the
   final byte) with strict Polish tree slot-counting. Mirrors
   tuna/common/lib/tpack.ml [of_trits_exn] so (sha256 (tpack-encode trits))
   matches tuna's content address byte-for-byte. *)
let prim_tpack_encode args =
  match args with
  | [ v ] ->
      let s = str_of_value v in
      let len = String.length s in
      if len = 0 then
        raise
          (Interp_error
             (User_error ("tpack-encode: unexpected end of input", "bad-args")));
      let buf = Buffer.create ((len + 4) / 5) in
      let slots = ref 1 in
      let acc = ref 0 in
      let count = ref 0 in
      for i = 0 to len - 1 do
        if !slots = 0 then
          raise
            (Interp_error
               (User_error
                  (Printf.sprintf
                     "tpack-encode: trailing characters after tree at offset %d" i,
                   "bad-args")));
        let trit =
          match s.[i] with
          | '0' ->
              decr slots;
              0
          | '1' -> 1
          | '2' ->
              incr slots;
              2
          | c ->
              raise
                (Interp_error
                   (User_error
                      (Printf.sprintf
                         "tpack-encode: unexpected character %C at offset %d" c i,
                       "bad-args")))
        in
        acc := (!acc * 3) + trit;
        incr count;
        if !count = 5 then begin
          Buffer.add_char buf (Char.chr !acc);
          acc := 0;
          count := 0
        end
      done;
      if !slots <> 0 then
        raise
          (Interp_error
             (User_error
                (Printf.sprintf
                   "tpack-encode: unexpected end of input at offset %d" len,
                 "bad-args")));
      if !count > 0 then begin
        while !count < 5 do
          acc := !acc * 3;
          incr count
        done;
        Buffer.add_char buf (Char.chr !acc)
      end;
      VStr (Buffer.contents buf)
  | _ ->
      raise
        (Interp_error (User_error ("tpack-encode needs 1 string", "bad-args")))
