(** Per-request context for lock-free page work (fixes BORGE-1784434193 cotenant race).

    After the identity gate (request_mutex), a fresh Request_context.t is
    built from the attached Session state and passed to all subsequent
    page work (route handlers, /api/eval, prims, render). This prevents
    anonymous attach + checkout_to + rehydrate from flipping manifest/env/routes
    under an in-flight personal-branch page.

    Phase 1: only manifest is isolated (the cotenant username/branch fields).
    Later phases will move env, routes, and store into the context.
*)

open Pricklypear_lisp
module Manifest = Pricklypear_common.Manifest

type t = {
  manifest : Manifest.t;
  env : Pricklypear_lisp.Ast.env;
  routes : (string, string * string) Hashtbl.t;
  is_admin : bool;
  (* d1399ea3 boundary-origin: the client source_ip for this request =
     (behind relayd, the X-Forwarded-For hop that [source_ip_of_sockaddr]
     resolved at dispatch). None only for boot-time contexts (no request). *)
  source_ip : string option;
  (* auth.branch-faces (?at=<cp-name>): true when this context is a gen-pinned
     read lens. Pinned contexts MUST NOT heal unbound bindings from the live
     HEAD session or store chain (would leak post-checkpoint code). *)
  pinned : bool;
  (* store : Store.t;                       -- Phase 3 *)
}

let make ~source_ip ~is_admin ~manifest ~env ~routes : t =
  { manifest; env; routes; is_admin; source_ip; pinned = false }

let make_pinned ~source_ip ~is_admin ~manifest ~env ~routes : t =
  { manifest; env; routes; is_admin; source_ip; pinned = true }

let is_pinned (t : t) : bool = t.pinned

let source_ip (t : t) : string option = t.source_ip

let manifest (t : t) = t.manifest

let env (t : t) = t.env

let routes (t : t) = t.routes

let is_admin (t : t) = t.is_admin

(** Snapshot the live session routes table by COPYING it, so a concurrent
    rehydrate (Hashtbl.clear t.routes) during this request's page work cannot
    mutate the snapshot. The env and manifest fields are swapped by reference
    on rehydrate/attach (new records, old stable), so holding the reference
    IS a snapshot; routes is in-place-cleared so it must be copied. *)
let copy_routes (src : (string, string * string) Hashtbl.t)
  : (string, string * string) Hashtbl.t =
  Hashtbl.copy src

(** Sync route lookup against the snapshot. Returns None if not registered
    on the snapshot's branch. Used by HTTP dispatch after the gate, where a
    concurrent attach must not flip the table under us. *)
let lookup_route (ctx : t) (route : string) : string option =
  match Hashtbl.find_opt ctx.routes route with
  | Some (handler, _) -> Some handler
  | None -> None

let lookup_route_meta (ctx : t) (route : string) : (string * string) option =
  Hashtbl.find_opt ctx.routes route

(** Fiber-local binding for the current request context (Eio floor).
    Set by the HTTP handler after the identity gate; read by prims
    that need stable manifest (whoami, current-branch, author checks, etc.).
    This avoids the cotenant race without changing the prim_fn ABI. *)
let current_key : t Eio.Fiber.key = Eio.Fiber.create_key ()

let get () : t option = Eio.Fiber.get current_key

let with_current (ctx : t) (f : unit -> 'a) : 'a =
  (* Also bind Store_db.pp_user so SET LOCAL pp.user sees this request's
     identity inside with_transaction (user-scoped data / RLS floor). *)
  Eio.Fiber.with_binding current_key ctx (fun () ->
      Store_db.with_pp_user ctx.manifest.username f)

(** Fiber-local REQUEST binding (2026-11-02, the "no active request" race).
    The request used to live in [Session.t.current_request] - a mutable field
    on the per-identity session that every concurrent request of that
    identity shares. Two overlapping requests overwrote each other there,
    and whichever handler exited first restored its own previous value
    (usually [None]), leaving the slower one requestless: /todos (7-13s under
    load) died at its next [request-param] read whenever a second request on
    the same identity landed and finished inside its window (roerick
    2026-11-02; reproduced with two overlapping GET /todos). A fiber key
    gives each request its own slot, exactly like [current_key] above, and
    nested dispatch restores the outer binding for free. *)
let request_key : Session_types.request Eio.Fiber.key = Eio.Fiber.create_key ()

let get_request () : Session_types.request option = Eio.Fiber.get request_key

let with_request (r : Session_types.request) (f : unit -> 'a) : 'a =
  Eio.Fiber.with_binding request_key r f
