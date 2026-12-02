(** security.borg §laws/mid-level/quorum-and-groupthink — quorum arithmetic
    (no DB).

    Pins the LAW-shaped claims of [Pricklypear_image_lib.Quorum]:
      1. a defensive quorum counts VERIFIED-DISTINCT identities, so fifty
         instances of one agent under one key are ONE opinion;
      2. redundancy ([available]) and corroboration ([corroborating]) are
         different numbers and only the second may decide;
      3. the Byzantine threshold is sized from the assumed-compromised count
         (2k+1 agreeing keys, 3k+1 minimum population), never from [n]. *)

module Q = Pricklypear_image_lib.Quorum

let vote ?(key = "k") ?(model = "m") ?(verdict = "contain") actor : Q.vote =
  { Q.actor; key; model; verdict }

let same_key = [
  ( "fifty copies of one key are one opinion", `Quick, fun () ->
    let votes = List.init 50 (fun i -> vote ("agent-" ^ string_of_int i)) in
    Alcotest.(check int) "available counts copies" 50 (Q.available votes);
    Alcotest.(check int) "not 50 opinions" 1 (Q.corroborating votes);
    Alcotest.(check int) "available still 50" 50 (Q.available votes) );
  ( "distinct keys are distinct opinions", `Quick, fun () ->
    let votes =
      [ vote ~key:"k1" "a"; vote ~key:"k2" "b";
        vote ~key:"k2" "b2"; vote ~key:"k3" "c" ]
    in
    Alcotest.(check int) "3 independent" 3 (Q.corroborating votes);
    Alcotest.(check int) "4 copies" 4 (Q.available votes) );
  ( "an unverified (empty) key never votes", `Quick, fun () ->
    let votes = [ vote ~key:"" "unknown"; vote ~key:"k1" "a" ] in
    Alcotest.(check int) "one identity" 1 (Q.distinct_identities votes) );
]

let thresholds = [
  ( "2k+1 agreeing keys", `Quick, fun () ->
    Alcotest.(check int) "k=0" 1 (Q.corroboration_threshold ~compromised:0);
    Alcotest.(check int) "k=1" 3 (Q.corroboration_threshold ~compromised:1);
    Alcotest.(check int) "k=2" 5 (Q.corroboration_threshold ~compromised:2) );
  ( "3k+1 minimum population", `Quick, fun () ->
    Alcotest.(check int) "k=0" 1 (Q.minimum_population ~compromised:0);
    Alcotest.(check int) "k=1" 4 (Q.minimum_population ~compromised:1) );
  ( "negative k is a programming error", `Quick, fun () ->
    Alcotest.check_raises "negative"
      (Invalid_argument
         "Quorum.corroboration_threshold: negative compromised count")
      (fun () -> ignore (Q.corroboration_threshold ~compromised:(-1))) );
]

let tallies = [
  ( "corroboration needs 2k+1 INDEPENDENT agreeing keys", `Quick, fun () ->
    (* n = 50 copies of one key agreeing: copies never carry the threshold. *)
    let swarm = List.init 50 (fun i -> vote ("node-" ^ string_of_int i)) in
    let o = Q.tally ~compromised:0 ~verdict:"contain" swarm in
    Alcotest.(check int) "agreeing" 1 (List.length o.agreeing);
    Alcotest.(check bool) "not corroborated" false o.corroborated;
    let independent =
      [ vote ~key:"k1" "a"; vote ~key:"k2" "b"; vote ~key:"k3" "c" ]
    in
    let o2 = Q.tally ~compromised:1 ~verdict:"contain" independent in
    Alcotest.(check bool) "corroborated at k=1" true o2.corroborated );
  ( "disagreeing keys do not subtract agreement", `Quick, fun () ->
    let votes =
      [ vote ~key:"k1" "a"; vote ~key:"k2" "b";
        vote ~key:"k3" ~verdict:"dismiss" "c" ]
    in
    let o = Q.tally ~compromised:0 ~verdict:"contain" votes in
    Alcotest.(check int) "two agreeing" 2 (List.length o.agreeing);
    Alcotest.(check int) "three distinct" 3 o.distinct;
    Alcotest.(check bool) "corroborated" true o.corroborated );
  ( "same key, different verdict spelling is one identity, normalized",
    `Quick, fun () ->
    let votes =
      [ vote ~key:" K1 " ~verdict:"CONTAIN" "a";
        vote ~key:"k1" "b" ]
    in
    let o = Q.tally ~compromised:0 ~verdict:"contain" votes in
    Alcotest.(check int) "one agreeing key" 1 (List.length o.agreeing) );
]

let describe_never_reads_as_quorum = [
  ( "the one-liner labels copies as copies", `Quick, fun () ->
    let o =
      Q.tally ~compromised:1 ~verdict:"contain"
        [ vote ~key:"k1" "a"; vote ~key:"k1" "b" ]
    in
    Alcotest.(check string) "describe"
      "1 independent of 1 distinct (threshold 3, 2 copies), not corroborated"
      (Q.describe o) );
]

let () =
  Alcotest.run "quorum"
    [ ("same key", same_key); ("thresholds", thresholds);
      ("tallies", tallies);
      ("describe", describe_never_reads_as_quorum) ]
