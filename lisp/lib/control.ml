(** Host control effects for direct-style eval (H1).

    Orthogonal to guest capability effects in [effect.ml].
    Nopales users never see [perform], Lwt, or these constructors.

    See archive/plans/runtime-effects-transition.md Appendix D.

    H1.7: this module is Lwt-free. The image rim provides
    [Control_rim.run] to service [Prim_call] with Lwt prim tables. *)

open Ast
module Cap_effect = Effect
module Effect = Stdlib.Effect

(** Coarse prim dispatch. Handlers (sync tests or image Lwt rim) interpret. *)
type _ Effect.t +=
  | Prim_call : string * value list -> value Effect.t

(** Optional direct prim table for nested eval under an active rim.
    When set, [perform_prim] calls the table instead of [Effect.perform],
    avoiding Unhandled nested Prim_call (handler context) and
    Continuation_already_resumed from nested match_with. *)
let direct_prims : (string, value list -> value) Hashtbl.t option ref =
  ref None

(** Enforce wall-clock deadline and taint boundary (security.borg
    #laws/mid-level/taint + #budgets-are-security) at every prim call. *)
let check_prim_boundary (name : string) : unit =
  (match Budget.current () with
   | Some b -> Budget.check_wall_deadline b
   | None -> ());
  if Budget.taint_enforced () && Budget.is_tainted () then begin
    let blocked = Cap_effect.taint_blocked_effects name in
    if not (Cap_effect.EffSet.is_empty blocked) then
      let sources = String.concat ", " (Budget.taint_sources ()) in
      raise
        (Interp_error
           (Prim_error
              ( name,
                Printf.sprintf
                  "refused: eval is tainted (%s); effect %s is blocked"
                  sources (Cap_effect.EffSet.pp blocked),
                "tainted" )))
  end

(** Dispatch a prim call: honors [direct_prims] when set, else escalates to
    [Effect.perform] so the active rim handler (or test handler) services it.
    Raises [Interp_error] if a direct table is set but lacks [name]. *)
let perform_prim (name : string) (args : value list) : value =
  check_prim_boundary name;
  let result =
    match !direct_prims with
    | Some tbl ->
        (match Hashtbl.find_opt tbl name with
         | Some fn -> fn args
         | None ->
             raise
               (Interp_error (Prim_error (name, "unregistered primitive", "prim_error"))))
    | None -> Effect.perform (Prim_call (name, args))
  in
  (match Budget.current () with
   | Some b -> Budget.check_wall_deadline b
   | None -> ());
  result

(** Sync prim table for pure lisp tests (no services). *)
type sync_prim_fn = value list -> value
type sync_prim_table = (string, sync_prim_fn) Hashtbl.t

(** Run [thunk] under a sync effect handler that services [Prim_call] via
    [prims]; unregistered names abort the continuation with [Interp_error]. *)
let run_sync ~(prims : sync_prim_table) (thunk : unit -> 'a) : 'a =
  let open Effect.Deep in
  match_with thunk ()
    { retc = (fun v -> v)
    ; exnc = (fun e -> raise e)
    ; effc =
        (fun (type a) (eff : a Effect.t) ->
          match eff with
          | Prim_call (name, args) ->
              Some
                (fun (k : (a, _) continuation) ->
                  match Hashtbl.find_opt prims name with
                  | None ->
                      discontinue k
                        (Interp_error
                           (Prim_error (name, "unregistered primitive", "prim_error")))
                  | Some fn ->
                      (* Eval prim body then resume [k] once; a prim-body or
                         continuation exception propagates to [exnc]. Wrapping
                         [continue k (fn args)] in a try would [discontinue]
                         an already-resumed [k]. *)
                      continue k (fn args))
          | _ -> None)
    }

(** Host rim: service [Prim_call] with a sync prim table, setting
    [direct_prims] for nested eval (borge/glochid.borg nopales-embed).

    Moved down from image/lib/control_rim.ml so both hosts (image and
    the agent binary) share one rim. Behavior identical: handler
    dispatches to the table; while a prim body runs, [direct_prims] is
    set so nested eval (eval-string, plugin callbacks, loaders)
    dispatches prims by direct lookup instead of re-entering the
    handler (effect handlers do not catch performs from within the
    handler body). *)
let run_with_rim ~(prims : sync_prim_table) (thunk : unit -> 'a) : 'a =
  let open Effect.Deep in
  let prev = !direct_prims in
  direct_prims := Some prims;
  Fun.protect
    ~finally:(fun () -> direct_prims := prev)
    (fun () ->
      match_with thunk ()
        { retc = (fun v -> v)
        ; exnc = (fun e -> raise e)
        ; effc =
            (fun (type a) (eff : a Effect.t) ->
              match eff with
              | Prim_call (name, args) ->
                  Some
                    (fun (k : (a, _) continuation) ->
                      match Hashtbl.find_opt prims name with
                      | None ->
                          discontinue k
                            (Interp_error
                               (Prim_error
                                  (name, "unregistered primitive", "prim_error")))
                      | Some fn ->
                          (* Same prim-body/continuation split as
                             [run_sync]: [direct_prims] usually means
                             [Prim_call] never reaches here, but be
                             correct if it does. *)
                          continue k (fn args))
              | _ -> None)
        })
