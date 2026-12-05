(* Pass D: Budget termination, exhaustion, monotonicity, and accounting
   (borge/formal-verification.borg#formal-verification,
    archive/plans/formal-verification-plan.md).

   Pure QCheck property suite over [Pricklypear_lisp.Budget] and
   [Pricklypear_lisp.Eval]:
     - Deterministic step exhaustion on [Budget.tick]: exactly [limit]
       steps succeed, [budget_remaining_steps] tracks [limit - steps]
       down to 0, and step [limit + 1] (and every subsequent tick)
       deterministically raises [Interp_error Budget_exceeded].
     - Per-function step accounting: [fn_step_counts] sums match ticks
       attributed to named functions and never exceed [b.steps].
     - Scope isolation: [Budget.with_scope] isolates nested budgets even
       when an inner scope exhausts and raises [Budget_exceeded].
     - Finite outcome on arbitrary generated pure programs: evaluation
       under any finite budget ALWAYS terminates in bounded steps
       ([b.steps <= b.limit + 1]) and bounded wall-clock time with
       outcome [Value | Budget | Error].
     - Monotonicity of budget success: if a pure deterministic program
       succeeds with [Value v] under [limit1], it succeeds with the exact
       same value and step count under any [limit2 >= limit1]; if it
       exhausts under [limit2], it also exhausts under [limit1].
     - Divergence always trips [Budget_exceeded] (self-recursion, mutual
       recursion, Omega combinator, nested-arg loop) at [steps = limit + 1].
     - Exact boundary threshold on counted recursion: [limit = s] succeeds
       while [limit = s - 1] deterministically raises [Budget_exceeded].

   Needs no services (no Postgres, no HTTP). *)

open Pricklypear_lisp

(* ---- pure deterministic eval harness ---- *)

type outcome =
  | Value of Ast.value
  | Budget
  | Error of Ast.interp_error

(* Deterministic, bounded pure prims (no RNG, no expt blowup, no I/O). *)
let safe_pure_prim_names =
  [ "+"; "-"; "*"; "="; "<"; ">"; "<="; ">="; "not";
    "list"; "car"; "cdr"; "cons"; "null?"; "pair?"; "length" ]

let make_pure_env_and_prims () : Env.env * Eval.prim_table =
  let prims = Eval.make_prim_table () in
  let env = Env.create () in
  List.iter
    (fun (name, fn) ->
      if List.mem name safe_pure_prim_names then begin
        Eval.register_prim prims name fn;
        Env.define env name (Ast.VPrim name)
      end)
    Prims_pure.catalog;
  (env, prims)

let eval_under_budget ~(limit : int) (e : Ast.expr) :
    outcome * Budget.budget * float =
  let env, prims = make_pure_env_and_prims () in
  let b = Budget.make_budget ~limit () in
  let t0 = Sys.time () in
  let out =
    try
      let v =
        Control.run_sync ~prims (fun () ->
            Budget.with_scope (Some b) (fun () ->
                Eval.eval ~budget:b ~prims env e))
      in
      Value v
    with
    | Ast.Interp_error Ast.Budget_exceeded -> Budget
    | Ast.Interp_error err -> Error err
  in
  let dt = Sys.time () -. t0 in
  (out, b, dt)

(* ---- generator for pure programs (including conditionals, lets, lambdas,
        applications, and occasional bounded or unbounded recursion) ---- *)

let var_pool = [ "x"; "y"; "f"; "g" ]

let gen_small_int_expr : Ast.expr QCheck.Gen.t =
  QCheck.Gen.map
    (fun n -> Ast.Lit (Ast.VInt (Int64.of_int n)))
    (QCheck.Gen.int_range (-5) 5)

let rec gen_pure_expr (depth : int) : Ast.expr QCheck.Gen.t =
  let leaf =
    QCheck.Gen.oneof
      [
        gen_small_int_expr;
        QCheck.Gen.map (fun b -> Ast.Lit (Ast.VBool b)) QCheck.Gen.bool;
        QCheck.Gen.return (Ast.Lit Ast.VNil);
        QCheck.Gen.map (fun v -> Ast.Var v) (QCheck.Gen.oneof_list var_pool);
      ]
  in
  if depth <= 0 then leaf
  else
    let sub () = gen_pure_expr (depth - 1) in
    QCheck.Gen.oneof_weighted
      [
        (3, leaf);
        (3, QCheck.Gen.map
              (fun (op, a, b) -> Ast.App (Ast.Var op, [ a; b ]))
              (QCheck.Gen.triple
                 (QCheck.Gen.oneof_list [ "+"; "-"; "*"; "="; "<"; "cons" ])
                 (sub ()) (sub ())));
        (2, QCheck.Gen.map (fun (c, t, e) -> Ast.If (c, t, e))
              (QCheck.Gen.triple (sub ()) (sub ()) (sub ())));
        (2, QCheck.Gen.map (fun (n, v, b) -> Ast.Let (n, v, b))
              (QCheck.Gen.triple
                 (QCheck.Gen.oneof_list var_pool) (sub ()) (sub ())));
        (2, QCheck.Gen.map (fun (a, b) -> Ast.Seq (a, b))
              (QCheck.Gen.pair (sub ()) (sub ())));
        (2, QCheck.Gen.map
              (fun (p, body, arg) ->
                Ast.App (Ast.Lambda ([ p ], body), [ arg ]))
              (QCheck.Gen.triple
                 (QCheck.Gen.oneof_list var_pool) (sub ()) (sub ())));
        (1, QCheck.Gen.map
              (fun (k, body) ->
                (* Self-recursive countdown or potentially divergent loop *)
                Ast.Letrec
                  ( [
                      ( "f",
                        Ast.Lambda
                          ( [ "x" ],
                            Ast.If
                              ( Ast.App
                                  (Ast.Var "<=", [ Ast.Var "x"; Ast.Lit (Ast.VInt 0L) ]),
                                body,
                                Ast.App
                                  ( Ast.Var "f",
                                    [ Ast.App
                                        ( Ast.Var "-",
                                          [ Ast.Var "x"; Ast.Lit (Ast.VInt 1L) ] ) ] ) ) ) );
                    ],
                    Ast.App (Ast.Var "f", [ Ast.Lit (Ast.VInt (Int64.of_int k)) ]) ))
              (QCheck.Gen.pair (QCheck.Gen.int_range 0 12) (sub ())));
      ]

(* ---- Pass D properties ---- *)

(* 1. Deterministic exhaustion of Budget.tick at exact step boundary limit + 1 *)
let prop_tick_deterministic_exhaustion =
  QCheck.Test.make
    ~name:"budget.tick-deterministic-exhaustion"
    ~count:400
    (QCheck.make ~print:string_of_int (QCheck.Gen.int_range 0 500))
    (fun limit ->
      let b = Budget.make_budget ~limit () in
      Budget.with_scope (Some b) (fun () ->
          let rec run_ok k =
            if k >= limit then true
            else
              match Budget.tick b with
              | () ->
                  b.steps = k + 1
                  && Budget.current_steps () = k + 1
                  && Budget.budget_remaining_steps () = limit - (k + 1)
                  && run_ok (k + 1)
              | exception _ -> false
          in
          let ok_prefix =
            b.steps = 0
            && Budget.budget_remaining_steps () = limit
            && run_ok 0
          in
          let trips_at_boundary =
            match Budget.tick b with
            | () -> false
            | exception Ast.Interp_error Ast.Budget_exceeded ->
                b.steps = limit + 1 && Budget.budget_remaining_steps () = 0
            | exception _ -> false
          in
          (* Exhaustion is absorbing: another tick also raises Budget_exceeded *)
          let stays_exhausted =
            match Budget.tick b with
            | () -> false
            | exception Ast.Interp_error Ast.Budget_exceeded ->
                Budget.budget_remaining_steps () = 0
            | exception _ -> false
          in
          ok_prefix && trips_at_boundary && stays_exhausted))

(* 2. Per-function step accounting matches attributed ticks exactly *)
let prop_fn_step_accounting =
  let fn_names = [ None; Some "alpha"; Some "beta"; Some "gamma" ] in
  let gen_trace =
    QCheck.Gen.list_size
      (QCheck.Gen.int_range 0 120)
      (QCheck.Gen.oneof_list fn_names)
  in
  QCheck.Test.make
    ~name:"budget.fn-step-accounting"
    ~count:300
    (QCheck.make gen_trace)
    (fun trace ->
      let n = List.length trace in
      let b = Budget.make_budget ~limit:n () in
      let expected_named = ref 0 in
      List.iter
        (fun fn_opt ->
          b.current_fn <- fn_opt;
          if fn_opt <> None then incr expected_named;
          Budget.tick b)
        trace;
      let sum_tbl =
        Hashtbl.fold (fun _ v acc -> acc + v) b.fn_step_counts 0
      in
      b.steps = n && sum_tbl = !expected_named && sum_tbl <= b.steps)

(* 3. Scope isolation: inner exhaustion never corrupts outer budget *)
let prop_scope_isolation =
  QCheck.Test.make
    ~name:"budget.scope-isolation"
    ~count:300
    (QCheck.make
       ~print:(fun (a, b) -> Printf.sprintf "(outer=%d, inner=%d)" a b)
       QCheck.Gen.(pair (int_range 5 200) (int_range 0 100)))
    (fun (outer_limit, inner_limit) ->
      let outer = Budget.make_budget ~limit:outer_limit () in
      let inner = Budget.make_budget ~limit:inner_limit () in
      Budget.with_scope (Some outer) (fun () ->
          Budget.tick outer;
          let outer_before = outer.steps in
          let inner_tripped =
            try
              Budget.with_scope (Some inner) (fun () ->
                  for _ = 1 to inner_limit + 1 do
                    Budget.tick inner
                  done;
                  false)
            with Ast.Interp_error Ast.Budget_exceeded -> true
          in
          let restored =
            match Budget.current () with
            | Some cur -> cur == outer
            | None -> false
          in
          inner_tripped && restored
          && outer.steps = outer_before
          && Budget.budget_remaining_steps () = outer_limit - outer_before))

(* 4. Finite outcome: arbitrary pure programs under any finite budget always
      terminate with steps <= limit + 1 and within wall-clock bound *)
let prop_finite_outcome =
  QCheck.Test.make
    ~name:"budget.finite-outcome"
    ~count:400
    (QCheck.make
       ~print:(fun (lim, e) ->
         Printf.sprintf "(limit=%d, %s)" lim (Reader.pp_expr_flat e))
       QCheck.Gen.(pair (int_range 1 300) (gen_pure_expr 3)))
    (fun (limit, e) ->
      let out, b, dt = eval_under_budget ~limit e in
      let steps_bounded = b.steps <= limit + 1 in
      let time_bounded = dt < 1.0 in
      let outcome_consistent =
        match out with
        | Value _ | Error _ -> b.steps <= limit
        | Budget -> b.steps = limit + 1
      in
      steps_bounded && time_bounded && outcome_consistent)

(* 5. Monotonicity of success & exhaustion across increasing limits *)
let prop_monotonic_success =
  QCheck.Test.make
    ~name:"budget.monotonic-success"
    ~count:400
    (QCheck.make
       ~print:(fun (l1, d, e) ->
         Printf.sprintf "(l1=%d, l2=%d, %s)" l1 (l1 + d) (Reader.pp_expr_flat e))
       QCheck.Gen.(triple (int_range 1 150) (int_range 0 200) (gen_pure_expr 3)))
    (fun (l1, delta, e) ->
      let l2 = l1 + delta in
      let out1, b1, _ = eval_under_budget ~limit:l1 e in
      let out2, b2, _ = eval_under_budget ~limit:l2 e in
      match (out1, out2) with
      | Value v1, Value v2 ->
          Reader.pp_value v1 = Reader.pp_value v2
          && b1.steps = b2.steps
          && b1.steps <= l1
      | Value _, (Budget | Error _) -> false
      | Error e1, Error e2 ->
          Ast.interp_error_kind e1 = Ast.interp_error_kind e2
          && b1.steps = b2.steps
      | Error _, (Budget | Value _) -> false
      | Budget, Budget -> b1.steps = l1 + 1 && b2.steps = l2 + 1
      | Budget, (Value _ | Error _) -> b2.steps > l1 && b2.steps <= l2)

(* 6. Divergent programs ALWAYS trip Budget_exceeded at steps = limit + 1 *)
let divergent_programs : (string * Ast.expr) list =
  [
    ( "self-loop",
      Reader.read_one "(letrec ((loop (lambda (n) (loop (+ n 1))))) (loop 0))" );
    ( "mutual-loop",
      Reader.read_one
        "(letrec ((a (lambda (x) (b x))) (b (lambda (x) (a x)))) (a 0))" );
    ( "omega",
      Reader.read_one "((lambda (x) (x x)) (lambda (x) (x x)))" );
    ( "nested-arg-loop",
      Reader.read_one
        "(letrec ((spin (lambda (n) (+ 1 (spin n))))) (spin 0))" );
  ]

let prop_divergence_trips =
  QCheck.Test.make
    ~name:"budget.divergence-trips"
    ~count:300
    (QCheck.make
       ~print:(fun ((name, _), lim) -> Printf.sprintf "(%s, limit=%d)" name lim)
       QCheck.Gen.(
         pair (oneof_list divergent_programs) (int_range 0 1500)))
    (fun ((_, prog), limit) ->
      let out, b, dt = eval_under_budget ~limit prog in
      out = Budget && b.steps = limit + 1 && dt < 1.0)

(* 7. Exact threshold: a terminating countdown taking [s] steps succeeds at
      [limit = s] and deterministically raises [Budget_exceeded] at [limit = s - 1] *)
let prop_exact_threshold =
  QCheck.Test.make
    ~name:"budget.exact-threshold"
    ~count:100
    (QCheck.make ~print:string_of_int (QCheck.Gen.int_range 0 30))
    (fun k ->
      let prog =
        Reader.read_one
          (Printf.sprintf
             "(letrec ((f (lambda (n) (if (= n 0) 0 (f (- n 1)))))) (f %d))" k)
      in
      let out_big, b_big, _ = eval_under_budget ~limit:10_000 prog in
      match out_big with
      | Value (Ast.VInt 0L) ->
          let s = b_big.steps in
          let out_exact, b_exact, _ = eval_under_budget ~limit:s prog in
          let exact_ok = out_exact = Value (Ast.VInt 0L) && b_exact.steps = s in
          let below_trips =
            if s <= 0 then true
            else
              let out_below, b_below, _ = eval_under_budget ~limit:(s - 1) prog in
              out_below = Budget && b_below.steps = s
          in
          exact_ok && below_trips
      | _ -> false)

let () =
  QCheck_base_runner.run_tests_main
    [
      prop_tick_deterministic_exhaustion;
      prop_fn_step_accounting;
      prop_scope_isolation;
      prop_finite_outcome;
      prop_monotonic_success;
      prop_divergence_trips;
      prop_exact_threshold;
    ]
