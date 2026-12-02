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
