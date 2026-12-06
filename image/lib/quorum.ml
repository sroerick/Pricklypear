(** Pricklypear Image — defensive quorum arithmetic
    (security.borg §laws/mid-level/quorum-and-groupthink).

    A defensive quorum counts VERIFIED-DISTINCT identities, never node count
    or vote count: fifty instances of one agent on one model with one prompt
    are ONE opinion with fifty copies of the same blind spot, and a single
    successful injection that owns one owns all of them simultaneously.

    This module states the policy once and purely:

      - the INDEPENDENCE KEY — what makes two votes one vote;
      - the CORROBORATION COUNT — agreeing distinct keys, never ballots;
      - the BYZANTINE THRESHOLD — sized from k assumed-compromised
        identities, never from the observed population [n].

    Redundancy buys AVAILABILITY; only independence buys CORROBORATION. The
    two are separate functions here on purpose so no caller can conflate
    them: [available] counts copies, [corroborating] counts opinions.

    Pure over vote metadata — no DB, no content, no LLM (LAW 1: a security
    property may not depend on a model noticing). *)

type vote = {
  actor : string;   (* the identity that cast it *)
  key : string;     (* the verified key it acts with: the independence unit *)
  model : string;   (* model/prompt/role family — distinctness, not identity *)
  verdict : string; (* the opinion itself *)
}

let normalize (s : string) : string = String.lowercase_ascii (String.trim s)

(** The independence unit. Two votes are ONE opinion when they share a
    verified key — instances of one agent under one key collapse here even
    when they differ in node id, actor spelling, or session. An unverified
    (empty) key is not an identity and therefore never votes. *)
let independence_key (v : vote) : string = normalize v.key

let keys_of (votes : vote list) ~(agreeing_with : string option) : string list =
  List.sort_uniq String.compare
    (List.filter_map
       (fun (v : vote) ->
         let k = independence_key v in
         if k = "" then None
         else
           match agreeing_with with
           | None -> Some k
           | Some want -> if normalize v.verdict = want then Some k else None)
       votes)

(** VERIFIED-DISTINCT identities among [votes] — the only count a defensive
    quorum may use. *)
let distinct_identities (votes : vote list) : int =
  List.length (keys_of votes ~agreeing_with:None)

(** Redundancy: how many copies exist. AVAILABILITY ONLY — never a quorum. *)
let available (votes : vote list) : int = List.length votes

(** Independence: how many distinct opinions exist. This is the number a
    defensive decision is allowed to count. *)
let corroborating (votes : vote list) : int = distinct_identities votes

(** Byzantine framing: assume [compromised] of the population are
    compromised and size the threshold FROM THAT. Agreement needs 2k+1
    distinct keys — a majority of honest identities even if every
    compromised key votes against us — so the population must reach 3k+1
    for that threshold to be attainable at all. *)
let corroboration_threshold ~(compromised : int) : int =
  if compromised < 0 then
    invalid_arg "Quorum.corroboration_threshold: negative compromised count";
  (2 * compromised) + 1

let minimum_population ~(compromised : int) : int =
  if compromised < 0 then
    invalid_arg "Quorum.minimum_population: negative compromised count";
  (3 * compromised) + 1

type outcome = {
  agreeing : string list; (* distinct keys agreeing with the verdict *)
  distinct : int;         (* verified-distinct identities seen at all *)
  copies : int;           (* ballots cast; AVAILABILITY, never a quorum *)
  threshold : int;        (* 2k+1, from the assumed-compromised count *)
  corroborated : bool;    (* sufficient INDEPENDENT agreement *)
}

(** [tally ~compromised ~verdict votes] — the defensive decision, as
    structure. [corroborated] is true only when at least 2k+1 distinct
    verified keys agree with [verdict]; extra copies of one key change
    nothing, and disagreement subtracts nothing but corroboration. *)
let tally ~(compromised : int) ~(verdict : string) (votes : vote list) : outcome =
  let want = normalize verdict in
  let agreeing = keys_of votes ~agreeing_with:(Some want) in
  let threshold = corroboration_threshold ~compromised in
  { agreeing;
    distinct = distinct_identities votes;
    copies = available votes;
    threshold;
    corroborated = List.length agreeing >= threshold }

(** Human/monitor-facing one-liner: "3 of 2 (threshold 3, 47 copies)" —
    copies are labelled as copies so a report can never read as a quorum. *)
let describe (o : outcome) : string =
  Printf.sprintf "%d independent of %d distinct (threshold %d, %d copies)%s"
    (List.length o.agreeing) o.distinct o.threshold o.copies
    (if o.corroborated then ", corroborated" else ", not corroborated")

(* ---- Ed25519-authenticated sentinel votes (security.borg §cactus) ---- *)

type signed_vote = {
  vote : vote;
  pub_b64 : string;
  sig_b64 : string;
  incident_id : string;
  observed_at : float;
}

let b64_encode (s : string) : string = Base64.encode_string ~pad:false s

let b64_decode (s : string) : string option =
  match Base64.decode ~pad:false s with
  | Ok raw -> Some raw
  | Error _ -> (
      match Base64.decode ~pad:true s with
      | Ok raw -> Some raw
      | Error _ -> None)

let vote_signing_msg ~(incident_id : string) ~(actor : string) ~(model : string)
    ~(verdict : string) ~(observed_at : float) ~(pub_b64 : string) : string =
  let frame s = Printf.sprintf "%d:%s;" (String.length s) s in
  "pp-quorum-vote-v1:"
  ^ frame incident_id
  ^ frame actor
  ^ frame model
  ^ frame (normalize verdict)
  ^ frame (Printf.sprintf "%.6f" observed_at)
  ^ frame pub_b64

(** Sign a sentinel vote with an Ed25519 private key. The vote's independence
    [key] is bound directly to the base64-encoded Ed25519 public key. *)
let sign_vote ~(priv : Mirage_crypto_ec.Ed25519.priv) ~(actor : string)
    ~(model : string) ~(verdict : string) ~(incident_id : string)
    ~(observed_at : float) () : signed_vote =
  let pub = Mirage_crypto_ec.Ed25519.pub_of_priv priv in
  let pub_b64 = b64_encode (Mirage_crypto_ec.Ed25519.pub_to_octets pub) in
  let msg =
    vote_signing_msg ~incident_id ~actor ~model ~verdict ~observed_at ~pub_b64
  in
  let sig_b64 = b64_encode (Mirage_crypto_ec.Ed25519.sign ~key:priv msg) in
  { vote = { actor; key = pub_b64; model; verdict };
    pub_b64;
    sig_b64;
    incident_id;
    observed_at }

(** Verify a signed sentinel vote offline using ONLY the embedded public key.
    Drops forged signatures, malformed public keys, or key-field mismatches. *)
let verify_signed_vote (sv : signed_vote) : vote option =
  if String.trim sv.pub_b64 = "" || String.trim sv.sig_b64 = "" then None
  else if normalize sv.vote.key <> normalize sv.pub_b64 then None
  else
    match b64_decode sv.pub_b64, b64_decode sv.sig_b64 with
    | Some pub_octets, Some sig_octets -> (
        match Mirage_crypto_ec.Ed25519.pub_of_octets pub_octets with
        | Error _ -> None
        | Ok pub ->
            let canonical_pub_b64 =
              b64_encode (Mirage_crypto_ec.Ed25519.pub_to_octets pub)
            in
            let msg =
              vote_signing_msg ~incident_id:sv.incident_id ~actor:sv.vote.actor
                ~model:sv.vote.model ~verdict:sv.vote.verdict
                ~observed_at:sv.observed_at ~pub_b64:canonical_pub_b64
            in
            if Mirage_crypto_ec.Ed25519.verify ~key:pub sig_octets ~msg then
              Some { sv.vote with key = canonical_pub_b64 }
            else None)
    | _ -> None

(** Verify all signed sentinel votes, drop forged or cross-incident votes,
    and run [tally] on the verified votes. Returns [(outcome, dropped_count)]. *)
let tally_signed ~(compromised : int) ~(verdict : string)
    ~(incident_id : string) (svs : signed_vote list) : outcome * int =
  let verified, dropped =
    List.fold_left
      (fun (acc, drop) (sv : signed_vote) ->
        if sv.incident_id <> incident_id then (acc, drop + 1)
        else
          match verify_signed_vote sv with
          | Some v -> (v :: acc, drop)
          | None -> (acc, drop + 1))
      ([], 0) svs
  in
  (tally ~compromised ~verdict (List.rev verified), dropped)
