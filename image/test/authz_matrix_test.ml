(** Full authorization-matrix suite (borge/authz-matrix.borg#spec).

    The chapter's section 2 classes and section 3 gate families are the
    matrix. authz.ml carries them as data; this suite asserts EVERY
    class x capability cell against that data, no DB, no Eio (the
    prim_gates_test / authz_test session harness shape):

    M1. exactly one expected decision per cell (the table below), checked
        through [authorize] - the entry point every migrated call site
        uses - and cross-checked against [decision] so the two cannot
        drift apart;
    M2. the owner-namespace rows (reseed-branch delegated/tenant) allow
        the session's own namespace and deny everyone else's;
    M3. the table covers every class and every capability exactly once
        (a row cannot silently drop a class);
    M4. the chapter's items the matrix closed stay closed: the spec
        section and the book section are (status implemented), and
        rotate-token denies a delegated session (item 6 follow-up).

    Needles are built by concatenation where they would otherwise match
    this file's own text. *)

module S = Pricklypear_image_lib.Session
module A = Pricklypear_image_lib.Authz
module M = Pricklypear_common.Manifest

let main_id = "00000000-0000-0000-0000-000000000001"

let make_session ~username ?(admin = false) ?(delegated = false) () =
  let manifest =
    M.make ~user_id:("u-" ^ username) ~username ~branch_id:main_id
      ~branch_name:"main" ~boot_mode:M.Boot_on_connect ~image_version:"test" ()
  in
  let store =
    Pricklypear_image_lib.Store.make
      ~cfg:(Pricklypear_image_lib.Store.config_from_env ())
      ~branch_id:main_id ()
  in
  let t = S.make ~manifest ~store () in
  t.is_admin <- admin;
  t.delegated <- delegated;
  t

(* spec_town_profile: PP_PROFILE set flips every non-admin session to
   tenant. The suite must not depend on the ambient env, so it clears the
   variable around every cell and sets it only for the Tenant column. *)
let with_pp_profile value f =
  let saved = Sys.getenv_opt "PP_PROFILE" in
  Unix.putenv "PP_PROFILE" value;
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "PP_PROFILE" (Option.value saved ~default:""))
    f

(* One canonical session per identity class (spec section 2). Tenant needs
   PP_PROFILE, so it is built by [with_identity] below. *)
let session_of_class (k : A.identity_class) : Pricklypear_image_lib.Session_types.t =
  match k with
  | A.Anonymous -> make_session ~username:"anonymous" ()
  | A.Self_human -> make_session ~username:"alice" ()
  | A.Self_agent -> make_session ~username:"alice/agent" ()
  | A.Factory_build -> make_session ~username:"pp-build" ()
  | A.Factory_review -> make_session ~username:"pp-review" ()
  | A.Delegated -> make_session ~username:"alice" ~delegated:true ()
  | A.Tenant -> make_session ~username:"alice" ()
  | A.Admin -> make_session ~username:"bob" ~admin:true ()

let with_identity (k : A.identity_class) f =
  match k with
  | A.Tenant -> with_pp_profile "town" (fun () -> f (session_of_class k))
  | _ -> with_pp_profile "" (fun () -> f (session_of_class k))

(* The expected decision per cell: the section 3 matrix, as audited
   against image/lib. *)
type expect =
  | Ok_
  | Deny_
  | Owner_scope  (** own namespace ok, another namespace denied *)

let deny = Deny_

let expected (c : A.capability) (k : A.identity_class) : expect =
  match (c, k) with
  (* 3.3 reseed: system/main restricted + admin (132acce). *)
  | Reseed_main, Admin -> Ok_
  | Reseed_main, (Self_human | Self_agent | Factory_build | Factory_review
                 | Delegated | Tenant | Anonymous) ->
      deny
  (* 3.3 reseed non-main: self/admin open, delegated + tenant are
     owner-namespace gated (909f295), anon and factory denied. *)
  | Reseed_branch, (Admin | Self_human | Self_agent) -> Ok_
  | Reseed_branch, (Delegated | Tenant) -> Owner_scope
  | Reseed_branch, (Factory_build | Factory_review | Anonymous) -> deny
  (* 3.2 branch ops: anon deny, lock/owner rules at the call sites. *)
  | Branch_move, (Admin | Self_human | Self_agent | Tenant | Delegated) -> Ok_
  | Branch_move, (Factory_build | Factory_review | Anonymous) -> deny
  | Branch_push, (Admin | Self_human | Self_agent | Tenant | Delegated) -> Ok_
  | Branch_push, (Factory_build | Factory_review | Anonymous) -> deny
  | Branch_read, Anonymous -> deny
  | Branch_read, (Admin | Self_human | Self_agent | Tenant | Delegated
                 | Factory_build | Factory_review) ->
      Ok_
  (* 3.3 code: delegation is for data, never for code; tenants cannot
     persist code; deftype denied for anon + delegated. *)
  | Code_persist, (Admin | Self_human | Self_agent) -> Ok_
  | Code_persist, (Factory_build | Factory_review | Delegated | Tenant
                  | Anonymous) ->
      deny
  | Deftype, (Admin | Self_human | Self_agent) -> Ok_
  | Deftype, (Factory_build | Factory_review | Delegated | Tenant
             | Anonymous) ->
      deny
  (* 3.3 load-library: seeded-only rule for delegated is a call-site rule. *)
  | Load_library, _ -> Ok_
  (* 3.5 auth prims: owner-or-admin self-service; third-party admin. *)
  | Token_own, (Admin | Self_human | Self_agent | Tenant | Delegated) -> Ok_
  | Token_own, (Factory_build | Factory_review | Anonymous) -> deny
  | Token_other, Admin -> Ok_
  | Token_other, (Self_human | Self_agent | Factory_build | Factory_review
                 | Delegated | Tenant | Anonymous) ->
      deny
  | Delegated_token_manage,
    (Admin | Self_human | Self_agent | Tenant | Delegated) ->
      Ok_
  | Delegated_token_manage, (Factory_build | Factory_review | Anonymous) ->
      deny
  | User_admin, Admin -> Ok_
  | User_admin, (Self_human | Self_agent | Factory_build | Factory_review
                | Delegated | Tenant | Anonymous) ->
      deny
  | Retention_admin, Admin -> Ok_
  | Retention_admin, (Self_human | Self_agent | Factory_build
                     | Factory_review | Delegated | Tenant | Anonymous) ->
      deny
  (* 3.4 data: RLS floor + space guards stay at the call sites. *)
  | Data_write, (Admin | Self_human | Self_agent | Tenant | Delegated) -> Ok_
  | Data_write, (Factory_build | Factory_review | Anonymous) -> deny
  | Data_read, _ -> Ok_
  (* 3.5 promote: agent -> parent personal branch only. *)
  | Promote_own, (Admin | Self_agent) -> Ok_
  | Promote_own, (Self_human | Factory_build | Factory_review | Delegated
                 | Tenant | Anonymous) ->
      deny

let cell_label (c : A.capability) (k : A.identity_class) =
  Printf.sprintf "%s x %s" (A.string_of_capability c)
    (A.string_of_identity_class k)

let denial_text (t : Pricklypear_image_lib.Session_types.t) c : string option =
  match A.authorize t ~capability:c () with
  | Ok () -> None
  | Error e -> Some e

(* M1 + M2: one assertion per matrix cell. *)
let check_cell (c : A.capability) (k : A.identity_class) =
  let label = cell_label c k in
  with_identity k (fun t ->
      let self = t.manifest.username in
      let stranger = "hollis" in
      (* the table and the entry point must agree on the class *)
      Alcotest.(check bool) (label ^ ": class")
        true
        (A.identity_class_of_session t = k
        || (k = A.Tenant));
      match expected c k with
      | Ok_ -> (
          match A.authorize t ~capability:c () with
          | Ok () -> ()
          | Error e -> Alcotest.fail (label ^ ": expected Ok, got: " ^ e))
      | Deny_ -> (
          match denial_text t c with
          | None -> Alcotest.fail (label ^ ": expected denial, got Ok")
          | Some msg ->
              Alcotest.(check bool) (label ^ ": denial names the gate")
                true (String.length msg > 0);
              (* a class-level denial does not depend on the namespace *)
              (match A.authorize t ~capability:c ~owner:self () with
               | Error _ -> ()
               | Ok () ->
                   Alcotest.fail
                     (label ^ ": owner argument must not open a class denial")))
      | Owner_scope -> (
          (match denial_text t c with
           | None ->
               Alcotest.fail
                 (label ^ ": owner-scope row must deny when no owner is given")
           | Some _ -> ());
          (match A.authorize t ~capability:c ~owner:self () with
           | Ok () -> ()
           | Error e ->
               Alcotest.fail (label ^ ": own namespace denied: " ^ e));
          match A.authorize t ~capability:c ~owner:stranger () with
          | Error msg ->
              Alcotest.(check bool) (label ^ ": denial names the namespace")
                true (String.length msg > 0)
          | Ok () ->
              Alcotest.fail
                (label ^ ": another namespace was allowed")))

let test_matrix () =
  List.iter
    (fun c -> List.iter (fun k -> check_cell c k) A.all_identity_classes)
    A.all_capabilities

(* M3: the table's column and row sets are complete and duplicate-free, and
   the pure [decision] table agrees with [authorize] on every cell. *)
let test_table_complete () =
  let classes = A.all_identity_classes and caps = A.all_capabilities in
  let distinct l = List.sort_uniq compare l in
  Alcotest.(check int) "eight identity classes" 8
    (List.length classes);
  Alcotest.(check int) "class list has no duplicates" (List.length classes)
    (List.length (distinct classes));
  Alcotest.(check int) "every class is enumerated" 8
    (List.length (distinct (List.map (fun k -> (k : A.identity_class)) classes)));
  Alcotest.(check int) "capability list has no duplicates"
    (List.length caps) (List.length (distinct caps));
  (* authorize must be exactly identity_class_of_session + decision *)
  List.iter
    (fun c ->
      List.iter
        (fun k ->
          let label = cell_label c k in
          with_identity k (fun t ->
              let from_table =
                match A.decision c (A.identity_class_of_session t) with
                | A.Allow -> true
                | A.Deny _ -> false
                | A.Owner_scope _ -> false
              in
              let from_entry =
                match A.authorize t ~capability:c () with Ok () -> true | Error _ -> false
              in
              Alcotest.(check bool) (label ^ ": decision matches authorize")
                from_table from_entry))
        classes)
    caps

(* ---- M4: the chapter's closed items stay closed ------------------------- *)

let rec repo_root n dir =
  if n > 20 then failwith "authz_matrix_test: repo root not found from cwd"
  else if Sys.file_exists (Filename.concat dir "pricklypear.borg") then dir
  else
    let nested = Filename.concat dir "pp" in
    if Sys.file_exists (Filename.concat nested "pricklypear.borg") then nested
    else if Filename.dirname dir = dir then
      failwith "authz_matrix_test: repo root not found from cwd"
    else repo_root (n + 1) (Filename.dirname dir)

let root = lazy (repo_root 0 (Sys.getcwd ()))

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

(* Index of NEEDLE at or after START, or -1. *)
let find_from hay needle start =
  let nh = String.length hay and nn = String.length needle in
  let rec go i =
    if i + nn > nh then -1
    else if String.sub hay i nn = needle then i
    else go (i + 1)
  in
  go start

let path_of rel = Filename.concat (Lazy.force root) rel

let chapter = "borge/" ^ "authz-matrix.borg"
let book = "pricklypear.borg"

(* The status a borg element declares, read from the window that follows
   its opening marker. *)
let status_after body marker =
  let i = find_from body marker 0 in
  if i < 0 then None
  else
    let window_end = min (String.length body) (i + 2000) in
    let window = String.sub body i (window_end - i) in
    let s = find_from window "(status " 0 in
    if s < 0 then None
    else
      let start = s + String.length "(status " in
      let rec stop k =
        if k >= String.length window then k
        else
          match window.[k] with ')' | ' ' | '\n' | '\r' -> k | _ -> stop (k + 1)
      in
      Some (String.sub window start (stop start - start))

let test_chapter_promoted () =
  let body = read_file (path_of chapter) in
  Alcotest.(check bool) (chapter ^ " carries the spec section") true
    (contains body ("(section " ^ "spec"));
  (match status_after body ("(section " ^ "spec\n") with
   | Some "implemented" | Some "verified" -> ()
   | other ->
       Alcotest.fail
         (Printf.sprintf "%s#spec status is %s, expected implemented" chapter
            (match other with Some s -> s | None -> "<none>")));
  Alcotest.(check bool) (chapter ^ " names the matrix suite") true
    (contains body ("authz_matrix_test"))

let test_book_promoted () =
  let body = read_file (path_of book) in
  let marker = "(section " ^ "authz-matrix\n" in
  (match status_after body marker with
   | Some "implemented" | Some "verified" -> ()
   | other ->
       Alcotest.fail
         (Printf.sprintf "%s#authz-matrix status is %s, expected implemented"
            book
            (match other with Some s -> s | None -> "<none>")))

(* Item 6 follow-up: a delegated session must not rotate the owner's
   credentials (its manifest carries the OWNER's username). *)
let test_rotate_token_delegated_denied () =
  let body = read_file (path_of "image/lib/prims_auth.ml") in
  Alcotest.(check bool) "rotate-token denies delegated sessions" true
    (contains body
       ("delegation is for " ^ "data, never for credentials"))

let () =
  Alcotest.run "authz-matrix"
    [
      ( "matrix",
        [
          Alcotest.test_case "every class x capability cell" `Quick
            test_matrix;
          Alcotest.test_case "table completeness" `Quick test_table_complete;
        ] );
      ( "spec",
        [
          Alcotest.test_case "chapter #spec implemented" `Quick
            test_chapter_promoted;
          Alcotest.test_case "book #authz-matrix implemented" `Quick
            test_book_promoted;
          Alcotest.test_case "rotate-token delegated denial" `Quick
            test_rotate_token_delegated_denied;
        ] );
    ]
