(* Pass A: Effect lattice algebraic & policy properties
   (borge/formal-verification.borg#formal-verification,
    archive/plans/formal-verification-plan.md).

   Pure QCheck property suite over [Pricklypear_lisp.Effect]:
     - Semilattice laws on [EffSet.union]: associativity, commutativity,
       idempotence, bottom identity ([EffSet.empty]), [Pure] absorption,
       top absorption ([EffSet.top]).
     - Canonical representation invariants of [EffSet.normalize].
     - Partial order and least-upper-bound / monotonicity laws on
       [EffSet.subset] and [EffSet.unions].
     - Monotonicity, bottom-allowance, and top-denial of [Effect.policy_allows].
     - String codec bijection [eff_of_string (eff_to_string e) = Some e].
     - Pure AST composition monotonicity of [Effect.infer].

   Needs no services (no Postgres, no HTTP). *)

open Pricklypear_lisp
module E = Effect
module S = Effect.EffSet

(* ---- generators & printers ---- *)

let all_effs : E.eff list =
  [ E.Pure; E.ReadDb; E.WriteDb; E.Branch; E.Publish; E.Ai; E.Html; E.Txn; E.Net ]

let non_pure_effs : E.eff list =
  [ E.ReadDb; E.WriteDb; E.Branch; E.Publish; E.Ai; E.Html; E.Txn; E.Net ]

let gen_eff : E.eff QCheck.Gen.t = QCheck.Gen.oneof_list all_effs

let gen_eff_list : E.eff list QCheck.Gen.t =
  QCheck.Gen.list_size (QCheck.Gen.int_range 0 8) gen_eff

let gen_set : S.t QCheck.Gen.t = QCheck.Gen.map S.normalize gen_eff_list

let print_eff (e : E.eff) : string = E.eff_to_string e

let print_eff_list (xs : E.eff list) : string =
  "[" ^ String.concat "; " (List.map print_eff xs) ^ "]"

let print_set (s : S.t) : string = S.pp s

let arb_eff = QCheck.make ~print:print_eff gen_eff
let arb_eff_list = QCheck.make ~print:print_eff_list gen_eff_list
let arb_set = QCheck.make ~print:print_set gen_set

let arb_set_pair =
  QCheck.make
    ~print:(fun (a, b) -> Printf.sprintf "(%s, %s)" (print_set a) (print_set b))
    QCheck.Gen.(pair gen_set gen_set)

let arb_set_triple =
  QCheck.make
    ~print:(fun (a, b, c) ->
      Printf.sprintf "(%s, %s, %s)" (print_set a) (print_set b) (print_set c))
    QCheck.Gen.(triple gen_set gen_set gen_set)

let arb_set_list =
  QCheck.make
    ~print:(fun xs -> "[" ^ String.concat "; " (List.map print_set xs) ^ "]")
    (QCheck.Gen.list_size (QCheck.Gen.int_range 0 6) gen_set)

(* Equality oracle locked by formal-verification-plan.md:
   EffSet.t -> EffSet.to_list structural equality. *)
let set_eq (a : S.t) (b : S.t) : bool = S.to_list a = S.to_list b

(* ---- Pass A properties ---- *)

(* 1. Associativity: (a ∪ b) ∪ c = a ∪ (b ∪ c) *)
let prop_union_associative =
  QCheck.Test.make
    ~name:"effect.union-associative"
    ~count:500
    arb_set_triple
    (fun (a, b, c) ->
      set_eq (S.union (S.union a b) c) (S.union a (S.union b c)))

(* 2. Commutativity: a ∪ b = b ∪ a *)
let prop_union_commutative =
  QCheck.Test.make
    ~name:"effect.union-commutative"
    ~count:500
    arb_set_pair
    (fun (a, b) -> set_eq (S.union a b) (S.union b a))

(* 3. Idempotence: a ∪ a = a *)
let prop_union_idempotent =
  QCheck.Test.make
    ~name:"effect.union-idempotent"
    ~count:400
    arb_set
    (fun a -> set_eq (S.union a a) a)

(* 4. Bottom identity: ∅ ∪ a = a = a ∪ ∅ *)
let prop_empty_identity =
  QCheck.Test.make
    ~name:"effect.empty-identity"
    ~count:400
    arb_set
    (fun a ->
      set_eq (S.union S.empty a) a
      && set_eq (S.union a S.empty) a
      && S.subset S.empty a)

(* 5. Pure is the bottom element: singleton Pure = ∅, never appears in normalized sets *)
let prop_pure_absorbed =
  QCheck.Test.make
    ~name:"effect.pure-absorbed"
    ~count:400
    arb_eff_list
    (fun xs ->
      let s = S.normalize xs in
      let s_with_pure = S.normalize (E.Pure :: xs @ [ E.Pure ]) in
      S.is_pure (S.singleton E.Pure)
      && set_eq (S.singleton E.Pure) S.empty
      && (not (S.mem E.Pure s))
      && set_eq s s_with_pure)

(* 6. Top absorbs every set and dominates every set in the partial order *)
let prop_top_absorbs =
  QCheck.Test.make
    ~name:"effect.top-absorbs"
    ~count:400
    arb_set
    (fun a ->
      set_eq (S.union S.top a) S.top
      && set_eq (S.union a S.top) S.top
      && S.subset a S.top)

(* 7. Normalize produces canonical, strictly rank-ordered, duplicate-free, Pure-free lists
      and is idempotent *)
let prop_normalize_canonical =
  QCheck.Test.make
    ~name:"effect.normalize-canonical"
    ~count:500
    arb_eff_list
    (fun xs ->
      let s = S.normalize xs in
      let lst = S.to_list s in
      let rec strictly_increasing = function
        | [] | [ _ ] -> true
        | x :: (y :: _ as tl) -> E.eff_rank x < E.eff_rank y && strictly_increasing tl
      in
      let exact_membership =
        List.for_all
          (fun e -> S.mem e s = (e <> E.Pure && List.mem e xs))
          all_effs
      in
      strictly_increasing lst
      && exact_membership
      && set_eq (S.normalize lst) s
      && S.is_empty s = (lst = [])
      && S.is_pure s = S.is_empty s)

(* 8. Subset is a partial order (reflexive, antisymmetric, transitive) and
      union is its exact least upper bound (join) + monotone *)
let prop_subset_lattice =
  QCheck.Test.make
    ~name:"effect.subset-lattice-and-monotonicity"
    ~count:600
    arb_set_triple
    (fun (a, b, c) ->
      let reflexive = S.subset a a in
      let antisymmetric =
        (not (S.subset a b && S.subset b a)) || set_eq a b
      in
      (* Build a guaranteed chain a ⊆ ab ⊆ abc to exercise transitivity non-vacuously *)
      let ab = S.union a b in
      let abc = S.union ab c in
      let transitive_chain =
        S.subset a ab && S.subset ab abc && S.subset a abc
      in
      let transitive_general =
        (not (S.subset a b && S.subset b c)) || S.subset a c
      in
      (* Exact LUB law: a ∪ b ⊆ c  <=>  (a ⊆ c ∧ b ⊆ c) *)
      let lub = S.subset ab c = (S.subset a c && S.subset b c) in
      (* Monotonicity of union: since a ⊆ ab, a ∪ c ⊆ ab ∪ c *)
      let union_monotone = S.subset (S.union a c) (S.union ab c) in
      reflexive && antisymmetric && transitive_chain && transitive_general
      && lub && union_monotone)

(* 9. unions agrees with fold_left union empty and upper-bounds every element *)
let prop_unions_fold =
  QCheck.Test.make
    ~name:"effect.unions-fold"
    ~count:400
    arb_set_list
    (fun sets ->
      let u = S.unions sets in
      let folded = List.fold_left S.union S.empty sets in
      set_eq u folded && List.for_all (fun s -> S.subset s u) sets)

(* 10. policy_allows: bottom always allowed, monotone in allowlist, antitone in got,
       and top is denied by every strict subset allowlist *)
let prop_policy_monotonicity =
  QCheck.Test.make
    ~name:"effect.policy-allows-monotonicity"
    ~count:600
    arb_set_triple
    (fun (allow, a, b) ->
      let pure_always_allowed = E.policy_allows ~allow S.empty in
      let agrees_with_subset = E.policy_allows ~allow a = S.subset a allow in
      (* Antitone in required set: allowing a ∪ b implies allowing both a and b *)
      let antitone_got =
        if E.policy_allows ~allow (S.union a b) then
          E.policy_allows ~allow a && E.policy_allows ~allow b
        else true
      in
      (* Monotone in allowlist: widening allow preserves permission *)
      let monotone_allow =
        if E.policy_allows ~allow a then
          E.policy_allows ~allow:(S.union allow b) a
        else true
      in
      (* Fail-closed top: denied unless allow = top *)
      let top_fail_closed =
        E.policy_allows ~allow S.top = set_eq allow S.top
      in
      pure_always_allowed && agrees_with_subset && antitone_got
      && monotone_allow && top_fail_closed)

(* 11. eff_to_string / eff_of_string round-trip over every eff tag *)
let prop_eff_string_roundtrip =
  QCheck.Test.make
    ~name:"effect.string-roundtrip"
    ~count:200
    arb_eff
    (fun e -> E.eff_of_string (E.eff_to_string e) = Some e)

(* 12. Effect.infer composition preserves subset monotonicity across Seq and If *)
let prop_infer_composition_monotone =
  let prim_names =
    [ "+"; "get"; "create"; "fork"; "route"; "render-html"; "http-get"; "agent";
      "with-transaction" ]
  in
  let gen_simple_call =
    QCheck.Gen.map
      (fun p -> Ast.App (Ast.Var p, [ Ast.Lit (Ast.VInt 1L) ]))
      (QCheck.Gen.oneof_list prim_names)
  in
  QCheck.Test.make
    ~name:"effect.infer-composition-monotone"
    ~count:400
    (QCheck.make
       ~print:(fun (e1, e2) ->
         Printf.sprintf "(%s, %s)" (Reader.pp_expr_flat e1)
           (Reader.pp_expr_flat e2))
       QCheck.Gen.(pair gen_simple_call gen_simple_call))
    (fun (e1, e2) ->
      let fx1 = E.infer e1 in
      let fx2 = E.infer e2 in
      let fx_seq = E.infer (Ast.Seq (e1, e2)) in
      let fx_if = E.infer (Ast.If (Ast.Lit (Ast.VBool true), e1, e2)) in
      let expected = S.union fx1 fx2 in
      set_eq fx_seq expected
      && set_eq fx_if expected
      && S.subset fx1 fx_seq
      && S.subset fx2 fx_seq)

(* Sanity check that top contains every non-pure effect *)
let prop_top_complete =
  QCheck.Test.make
    ~name:"effect.top-contains-all-non-pure"
    ~count:1
    (QCheck.make (QCheck.Gen.return ()))
    (fun () ->
      List.for_all (fun e -> S.mem e S.top) non_pure_effs
      && not (S.mem E.Pure S.top))

let () =
  QCheck_base_runner.run_tests_main
    [
      prop_union_associative;
      prop_union_commutative;
      prop_union_idempotent;
      prop_empty_identity;
      prop_pure_absorbed;
      prop_top_absorbs;
      prop_normalize_canonical;
      prop_subset_lattice;
      prop_unions_fold;
      prop_policy_monotonicity;
      prop_eff_string_roundtrip;
      prop_infer_composition_monotone;
      prop_top_complete;
    ]
