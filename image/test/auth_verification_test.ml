(** Spec pin for pp/borge/auth.borg#auth/verification: the four pure
    functions the subsection names — verify(cred) / lookup / mint /
    verify_token — backed by image/lib/auth_store.ml,
    image/lib/auth_password.ml and common/lib/auth_types.ml.

    Static half: the module surface is pinned at COMPILE time. The alias
    below mentions each function, so a rename or removal is a build error
    here rather than a silent spec drift.

    Runtime half: the pure encodings round-trip (token join/split,
    credential-kind vocabulary, ssh-key verify result JSON) and the token
    hash the session tables are keyed by is deterministic. No DB, no Eio,
    no RNG. *)

module A = Pricklypear_image_lib.Auth_store
module P = Pricklypear_image_lib.Auth_password
module T = Pricklypear_common.Auth_types

(* The four functions named by the subsection (verify / lookup / mint /
   verify_token) plus the password-scheme pair and the token/credential
   vocabulary. Referencing them pins the surface. *)
let _surface_pin =
  ( A.verify_password,
    A.verify_ssh_key,
    A.lookup_session,
    A.lookup_session_user,
    A.mint_session,
    A.verify_token,
    P.hash_password,
    P.verify_password,
    T.token_to_string,
    T.token_of_string )

let token_roundtrip () =
  let t = { T.opaque_id = "b3BhcXVl"; signature = "c2ln" } in
  let s = T.token_to_string t in
  Alcotest.(check string) "opaque_id . signature" "b3BhcXVl.c2ln" s;
  match T.token_of_string s with
  | Ok back ->
      Alcotest.(check string) "opaque_id survives" t.T.opaque_id back.T.opaque_id;
      Alcotest.(check string) "signature survives" t.T.signature back.T.signature
  | Error e -> Alcotest.failf "token round-trip: %s" e

let token_malformed () =
  let check_bad label s =
    match T.token_of_string s with
    | Error _ -> ()
    | Ok _ -> Alcotest.failf "%s accepted" label
  in
  check_bad "no separator" "abc";
  check_bad "empty opaque id" ".sig";
  check_bad "empty signature" "abc."

let credential_kinds () =
  let pairs =
    [ (T.K_ssh_key, "ssh_key");
      (T.K_password, "password");
      (T.K_web_token, "web_token");
      (T.K_api_key, "api_key") ]
  in
  List.iter
    (fun (k, s) ->
      Alcotest.(check string) ("to_string " ^ s) s
        (T.credential_kind_to_string k);
      match T.credential_kind_of_string s with
      | Some k' ->
          Alcotest.(check string) ("of_string " ^ s) s
            (T.credential_kind_to_string k')
      | None -> Alcotest.failf "credential kind %s not parsed" s)
    pairs;
  match T.credential_kind_of_string "nope" with
  | None -> ()
  | Some _ -> Alcotest.fail "unknown credential kind accepted"

let ssh_verify_resp_json () =
  (match
     T.verify_ssh_key_resp_of_json
       (T.verify_ssh_key_resp_to_json (T.Ok "00000000-0000-0000-0000-000000000001"))
   with
   | Ok (T.Ok uid) ->
       Alcotest.(check string) "resolved user id"
         "00000000-0000-0000-0000-000000000001" uid
   | Ok T.Denied -> Alcotest.fail "resolved identity read back as denied"
   | Error e -> Alcotest.failf "verify ok decode: %s" e);
  match
    T.verify_ssh_key_resp_of_json (T.verify_ssh_key_resp_to_json T.Denied)
  with
  | Ok T.Denied -> ()
  | Ok (T.Ok _) -> Alcotest.fail "denied read back as resolved"
  | Error e -> Alcotest.failf "verify denied decode: %s" e

(* The session tables key on sha256(token) hex; the raw token is never
   stored, so a non-deterministic hash would strand every minted session. *)
let token_hash_stable () =
  let a = A.token_hash "opaque-token-1" in
  let b = A.token_hash "opaque-token-1" in
  Alcotest.(check string) "deterministic" a b;
  Alcotest.(check int) "sha256 hex is 64 chars" 64 (String.length a);
  Alcotest.(check bool) "distinct tokens hash apart" true
    (a <> A.token_hash "opaque-token-2")

let () =
  let open Alcotest in
  run "auth_verification"
    [ ( "pure functions"
      , [ test_case "token join/split round-trip" `Quick token_roundtrip
        ; test_case "malformed token rejected" `Quick token_malformed
        ; test_case "credential kind vocabulary" `Quick credential_kinds
        ; test_case "ssh key verify result JSON" `Quick ssh_verify_resp_json
        ; test_case "token hash deterministic" `Quick token_hash_stable ] ) ]
