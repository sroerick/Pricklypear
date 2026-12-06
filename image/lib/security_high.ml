(** High-level security controls (pp/borge/security.borg#laws/high-level):
    - signing: Ed25519 branch-root & sync-manifest signing/verification over
      migration 027's canonical hash domain.
    - partition: network-independent single-image posture and signed
      peer-merge trust boundary.
    - convergent-replication: typed per-kind merge semantics, logical clocks,
      and monotonic generation replay protection.
    - exit: signed single-file offline export/ingest bundle (LAW 5).
    - residences: generation-fenced custody leases (def_gen), revocable
      per-residence scoped Ed25519 tokens, memory-as-rows, snapshot-pinned
      effects.
    - abundance: bounded-LRU cached Ed25519 short-TTL token verification and
      resource-unit rate limiting.
    - issuer-gate: self-certifying Ed25519 root keys, per-context keys,
      deduped bounded cache of expiring attestations, ingress-only gating.
    - van: self-certifying mesh addresses derived from SHA256(Ed25519.pub),
      adjacency handshake, authenticated store-and-forward envelopes.
    - cactus: Ed25519-signed sentinel reports -> Quorum.tally_signed ->
      reversible countermeasures vs human-queued irreversible acts (LAW 2). *)

module Ed25519 = Mirage_crypto_ec.Ed25519

(* ---- Shared bounded-LRU & framing primitives --------------------------- *)

let frame (s : string) : string =
  Printf.sprintf "%d:%s;" (String.length s) s

let b64_encode (s : string) : string = Base64.encode_string ~pad:false s

let b64_decode (s : string) : string option =
  match Base64.decode ~pad:false s with
  | Ok raw -> Some raw
  | Error _ -> (
      match Base64.decode ~pad:true s with
      | Ok raw -> Some raw
      | Error _ -> None)

let sha256_hex (s : string) : string =
  Digestif.SHA256.(digest_string s |> to_hex)

let evict_oldest_lru (tbl : (string, 'a) Hashtbl.t) ~(access_of : 'a -> int64)
    ~(max_entries : int) : unit =
  while Hashtbl.length tbl >= max_entries && Hashtbl.length tbl > 0 do
    let oldest =
      Hashtbl.fold
        (fun k v acc ->
          let seq = access_of v in
          match acc with
          | None -> Some (k, seq)
          | Some (_, best) -> if seq < best then Some (k, seq) else acc)
        tbl None
    in
    match oldest with
    | Some (k, _) -> Hashtbl.remove tbl k
    | None -> ()
  done

(* ---- 1. Signing (Ed25519 + migration 027 canonical hash domain) ------ *)

module Signing = struct
  type keypair = {
    priv : Ed25519.priv;
    pub : Ed25519.pub;
  }

  let generate_keypair () : keypair =
    let priv, pub = Ed25519.generate () in
    { priv; pub }

  let pub_to_b64 (pub : Ed25519.pub) : string =
    b64_encode (Ed25519.pub_to_octets pub)

  let pub_of_b64 (s : string) : (Ed25519.pub, string) result =
    match b64_decode (String.trim s) with
    | None -> Error "signing: invalid base64 public key"
    | Some octets -> (
        match Ed25519.pub_of_octets octets with
        | Ok pub -> Ok pub
        | Error _ -> Error "signing: invalid Ed25519 public key")

  let priv_to_b64 (priv : Ed25519.priv) : string =
    b64_encode (Ed25519.priv_to_octets priv)

  let priv_of_b64 (s : string) : (Ed25519.priv, string) result =
    match b64_decode (String.trim s) with
    | None -> Error "signing: invalid base64 private key"
    | Some octets -> (
        match Ed25519.priv_of_octets octets with
        | Ok priv -> Ok priv
        | Error _ -> Error "signing: invalid Ed25519 private key")

  let pub_equal (a : Ed25519.pub) (b : Ed25519.pub) : bool =
    String.equal (Ed25519.pub_to_octets a) (Ed25519.pub_to_octets b)

  let pub_fingerprint (pub : Ed25519.pub) : string =
    sha256_hex (Ed25519.pub_to_octets pub)

  let sha256_hex = sha256_hex

  let canonical_signing_input ~(domain : string) (fields : string list) : string =
    "pp-ed25519-v1:" ^ frame domain ^ String.concat "" (List.map frame fields)

  let sign_fields ~(priv : Ed25519.priv) ~(domain : string)
      (fields : string list) : string =
    let msg = canonical_signing_input ~domain fields in
    b64_encode (Ed25519.sign ~key:priv msg)

  let verify_fields ~(pub : Ed25519.pub) ~(domain : string) ~(sig_b64 : string)
      (fields : string list) : bool =
    match b64_decode (String.trim sig_b64) with
    | None -> false
    | Some sig_octets ->
        let msg = canonical_signing_input ~domain fields in
        Ed25519.verify ~key:pub sig_octets ~msg

  let normalize_manifest (m : (string * string) list) : (string * string) list =
    let tbl = Hashtbl.create (max 8 (List.length m)) in
    List.iter (fun (p, h) -> Hashtbl.replace tbl p h) m;
    Hashtbl.fold (fun p h acc -> (p, h) :: acc) tbl []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)

  (** Migration 027 canonical aggregate:
      SHA256(string_agg(hash, '' ORDER BY path)) or "" when empty. *)
  let compute_head_hash (m : (string * string) list) : string =
    let sorted = normalize_manifest m in
    match sorted with
    | [] -> ""
    | _ ->
        let buf = Buffer.create 256 in
        List.iter (fun (_p, h) -> Buffer.add_string buf h) sorted;
        sha256_hex (Buffer.contents buf)

  let canonical_manifest_digest (m : (string * string) list) : string =
    let sorted = normalize_manifest m in
    let buf = Buffer.create 256 in
    List.iter
      (fun (p, h) ->
        Buffer.add_string buf (frame p);
        Buffer.add_string buf (frame h))
      sorted;
    sha256_hex (Buffer.contents buf)

  type signed_branch_root = {
    branch_id : string;
    branch_name : string;
    head_hash : string;
    def_gen : int64;
    signer_pub_b64 : string;
    sig_b64 : string;
  }

  let branch_root_fields (r : signed_branch_root) : string list =
    [ r.branch_id;
      r.branch_name;
      r.head_hash;
      Int64.to_string r.def_gen;
      r.signer_pub_b64 ]

  let sign_branch_root ~(priv : Ed25519.priv) ~(branch_id : string)
      ~(branch_name : string) ~(head_hash : string) ~(def_gen : int64) () :
      signed_branch_root =
    let pub = Ed25519.pub_of_priv priv in
    let signer_pub_b64 = pub_to_b64 pub in
    let draft =
      { branch_id; branch_name; head_hash; def_gen; signer_pub_b64; sig_b64 = "" }
    in
    let sig_b64 =
      sign_fields ~priv ~domain:"pp-branch-root-v1" (branch_root_fields draft)
    in
    { draft with sig_b64 }

  let verify_branch_root ?(expected_pub : Ed25519.pub option)
      (r : signed_branch_root) : (Ed25519.pub, string) result =
    if r.def_gen < 0L then Error "branch root: negative def_gen"
    else if String.trim r.branch_id = "" || String.trim r.branch_name = "" then
      Error "branch root: missing branch_id or branch_name"
    else
      match pub_of_b64 r.signer_pub_b64 with
      | Error e -> Error e
      | Ok pub -> (
          let key_ok =
            match expected_pub with None -> true | Some ep -> pub_equal pub ep
          in
          if not key_ok then
            Error "branch root: signer public key does not match expected key"
          else
            let canonical_pub = pub_to_b64 pub in
            let fields =
              branch_root_fields { r with signer_pub_b64 = canonical_pub }
            in
            if
              verify_fields ~pub ~domain:"pp-branch-root-v1"
                ~sig_b64:r.sig_b64 fields
            then Ok pub
            else Error "branch root: invalid Ed25519 signature")

  type signed_manifest = {
    branch : string;
    generation : int64;
    manifest : (string * string) list;
    root_hash : string;
    signer_pub_b64 : string;
    sig_b64 : string;
  }

  let manifest_fields ~(manifest_digest : string) (sm : signed_manifest) :
      string list =
    [ sm.branch;
      Int64.to_string sm.generation;
      sm.root_hash;
      manifest_digest;
      sm.signer_pub_b64 ]

  let sign_manifest ~(priv : Ed25519.priv) ~(branch : string)
      ~(generation : int64) (manifest : (string * string) list) :
      signed_manifest =
    let norm = normalize_manifest manifest in
    let root_hash = compute_head_hash norm in
    let manifest_digest = canonical_manifest_digest norm in
    let pub = Ed25519.pub_of_priv priv in
    let signer_pub_b64 = pub_to_b64 pub in
    let draft =
      { branch;
        generation;
        manifest = norm;
        root_hash;
        signer_pub_b64;
        sig_b64 = "" }
    in
    let sig_b64 =
      sign_fields ~priv ~domain:"pp-sync-manifest-v1"
        (manifest_fields ~manifest_digest draft)
    in
    { draft with sig_b64 }

  let verify_signed_manifest ?(expected_pub : Ed25519.pub option)
      (sm : signed_manifest) : (Ed25519.pub, string) result =
    if sm.generation < 0L then Error "signed manifest: negative generation"
    else if String.trim sm.branch = "" then
      Error "signed manifest: empty branch"
    else
      let computed_root = compute_head_hash sm.manifest in
      if not (String.equal computed_root sm.root_hash) then
        Error "signed manifest: root_hash mismatch (manifest tampered)"
      else
        match pub_of_b64 sm.signer_pub_b64 with
        | Error e -> Error e
        | Ok pub -> (
            let key_ok =
              match expected_pub with
              | None -> true
              | Some ep -> pub_equal pub ep
            in
            if not key_ok then
              Error
                "signed manifest: signer public key does not match expected key"
            else
              let canonical_pub = pub_to_b64 pub in
              let manifest_digest = canonical_manifest_digest sm.manifest in
              let fields =
                manifest_fields ~manifest_digest
                  { sm with signer_pub_b64 = canonical_pub }
              in
              if
                verify_fields ~pub ~domain:"pp-sync-manifest-v1"
                  ~sig_b64:sm.sig_b64 fields
              then Ok pub
              else Error "signed manifest: invalid Ed25519 signature")

  let signed_manifest_to_yojson (sm : signed_manifest) : Yojson.Safe.t =
    `Assoc
      [ ("branch", `String sm.branch);
        ("generation", `String (Int64.to_string sm.generation));
        ( "manifest",
          `List
            (List.map
               (fun (p, h) -> `List [ `String p; `String h ])
               (normalize_manifest sm.manifest)) );
        ("root_hash", `String sm.root_hash);
        ("signer_pub", `String sm.signer_pub_b64);
        ("sig", `String sm.sig_b64) ]

  let signed_manifest_of_yojson (j : Yojson.Safe.t) :
      (signed_manifest, string) result =
    match j with
    | `Assoc kvs -> (
        let str k =
          match List.assoc_opt k kvs with
          | Some (`String s) -> Some s
          | _ -> None
        in
        let gen_opt =
          match List.assoc_opt "generation" kvs with
          | Some (`String s) -> Int64.of_string_opt s
          | Some (`Int n) -> Some (Int64.of_int n)
          | Some (`Intlit s) -> Int64.of_string_opt s
          | _ -> None
        in
        let manifest_opt =
          match List.assoc_opt "manifest" kvs with
          | Some (`List rows) ->
              let parsed =
                List.filter_map
                  (function
                    | `List [ `String p; `String h ] -> Some (p, h)
                    | _ -> None)
                  rows
              in
              if List.length parsed = List.length rows then Some parsed
              else None
          | _ -> None
        in
        match
          ( str "branch",
            gen_opt,
            manifest_opt,
            str "root_hash",
            str "signer_pub",
            str "sig" )
        with
        | ( Some branch,
            Some generation,
            Some manifest,
            Some root_hash,
            Some signer_pub_b64,
            Some sig_b64 ) ->
            Ok
              { branch;
                generation;
                manifest;
                root_hash;
                signer_pub_b64;
                sig_b64 }
        | _ -> Error "signed manifest: malformed JSON fields")
    | _ -> Error "signed manifest: expected JSON object"
end

(* ---- 2. Partition (offline independence + signed merge boundary) ------ *)

module Partition = struct
  type peer_merge_verdict = {
    peer_pub : Ed25519.pub;
    verified_manifest : (string * string) list;
    generation : int64;
    root_hash : string;
  }

  let verify_peer_merge_boundary ?(trusted_pubs : Ed25519.pub list option)
      ?(last_seen_gen : int64 option)
      ?(expected_hashes : (string * string) list option)
      (sm : Signing.signed_manifest) : (peer_merge_verdict, string) result =
    match Signing.verify_signed_manifest sm with
    | Error e -> Error e
    | Ok peer_pub -> (
        let trusted_ok =
          match trusted_pubs with
          | None -> true
          | Some pubs -> List.exists (Signing.pub_equal peer_pub) pubs
        in
        if not trusted_ok then
          Error "partition merge boundary: peer public key is not trusted"
        else
          let gen_ok =
            match last_seen_gen with
            | None -> true
            | Some g -> sm.generation > g
          in
          if not gen_ok then
            Error
              (Printf.sprintf
                 "partition merge boundary: stale generation %Ld <= last seen %Ld"
                 sm.generation
                 (Option.value last_seen_gen ~default:0L))
          else
            let norm = Signing.normalize_manifest sm.manifest in
            let hash_mismatch =
              match expected_hashes with
              | None -> None
              | Some pairs ->
                  List.find_opt
                    (fun (p, expected_h) ->
                      match List.assoc_opt p norm with
                      | Some actual_h -> not (String.equal actual_h expected_h)
                      | None -> true)
                    pairs
            in
            match hash_mismatch with
            | Some (p, _) ->
                Error
                  (Printf.sprintf
                     "partition merge boundary: node hash mismatch at %s" p)
            | None ->
                Ok
                  { peer_pub;
                    verified_manifest = norm;
                    generation = sm.generation;
                    root_hash = sm.root_hash })

  type offline_posture = {
    boot_needs_net : bool;
    auth_needs_net : bool;
    reads_need_net : bool;
    writes_need_net : bool;
    merge_requires_signed_manifest : bool;
  }

  let single_image_posture : offline_posture =
    { boot_needs_net = false;
      auth_needs_net = false;
      reads_need_net = false;
      writes_need_net = false;
      merge_requires_signed_manifest = true }

  let verify_single_image_invariant (p : offline_posture) : (unit, string) result =
    if p.boot_needs_net || p.auth_needs_net || p.reads_need_net
       || p.writes_need_net
    then Error "partition invariant violated: local path depends on network"
    else if not p.merge_requires_signed_manifest then
      Error "partition invariant violated: unsigned merge accepted"
    else Ok ()
end

(* ---- 3. Convergent replication (typed kinds + replay-safe gens) ------ *)

module Convergent = struct
  type kind_semantics =
    | Union_and_order
    | Lww_logical_clock
    | Conflict_and_surface

  let semantics_of_kind (kind : string) : kind_semantics =
    match String.lowercase_ascii (String.trim kind) with
    | "note" | "outline" | "folder" | "heading" -> Union_and_order
    | "setting" | "settings" | "profile" | "config" -> Lww_logical_clock
    | "chain" | "ledger" | "journal" | "ordered" | "tree_version" | "audit" ->
        Conflict_and_surface
    | _ -> Lww_logical_clock

  type logical_clock = {
    gen : int64;
    replica_id : string;
  }

  let compare_clock (a : logical_clock) (b : logical_clock) : int =
    let c = Int64.compare a.gen b.gen in
    if c <> 0 then c else String.compare a.replica_id b.replica_id

  type gen_entry = {
    mutable last_gen : int64;
    mutable last_access : int64;
  }

  type generation_tracker = {
    max_entries : int;
    tbl : (string, gen_entry) Hashtbl.t;
    mutable seq : int64;
  }

  let create_generation_tracker ?(max_entries = 4096) () : generation_tracker =
    let max_entries = max 1 max_entries in
    { max_entries; tbl = Hashtbl.create (min 64 max_entries); seq = 0L }

  let tracker_size (t : generation_tracker) : int = Hashtbl.length t.tbl

  let verify_fresh_manifest ~(tracker : generation_tracker)
      ?(expected_pub : Ed25519.pub option) (sm : Signing.signed_manifest) :
      (Ed25519.pub, string) result =
    match Signing.verify_signed_manifest ?expected_pub sm with
    | Error e -> Error e
    | Ok pub -> (
        let key = Signing.pub_to_b64 pub ^ "|" ^ sm.branch in
        tracker.seq <- Int64.succ tracker.seq;
        match Hashtbl.find_opt tracker.tbl key with
        | Some entry when sm.generation <= entry.last_gen ->
            Error
              (Printf.sprintf
                 "stale-generation replay: branch %s generation %Ld <= last seen %Ld"
                 sm.branch sm.generation entry.last_gen)
        | Some entry ->
            entry.last_gen <- sm.generation;
            entry.last_access <- tracker.seq;
            Ok pub
        | None ->
            if Hashtbl.length tracker.tbl >= tracker.max_entries then
              evict_oldest_lru tracker.tbl
                ~access_of:(fun e -> e.last_access)
                ~max_entries:tracker.max_entries;
            Hashtbl.replace tracker.tbl key
              { last_gen = sm.generation; last_access = tracker.seq };
            Ok pub)
end

(* ---- 4. Exit (signed single-file offline export/ingest bundle) ------- *)

module Exit = struct
  type exported_node = {
    path : string;
    kind : string;
    type_name : string;
    body : Yojson.Safe.t;
    hash : string;
    author : string;
    updated_at : string;
  }

  type exported_package = {
    pkg_name : string;
    exports : string list;
    source_text : string;
    source_sha256 : string;
  }

  type exit_bundle = {
    format_version : int;
    owner : string;
    branch : string;
    generation : int64;
    exported_at : string;
    packages : exported_package list;
    nodes : exported_node list;
    tree_root_hash : string;
    packages_root_hash : string;
    signer_pub_b64 : string;
    sig_b64 : string;
  }

  let sort_nodes (nodes : exported_node list) : exported_node list =
    let tbl = Hashtbl.create (max 8 (List.length nodes)) in
    List.iter (fun n -> Hashtbl.replace tbl n.path n) nodes;
    Hashtbl.fold (fun _ n acc -> n :: acc) tbl []
    |> List.sort (fun a b -> String.compare a.path b.path)

  let sort_packages (pkgs : exported_package list) : exported_package list =
    let tbl = Hashtbl.create (max 8 (List.length pkgs)) in
    List.iter (fun p -> Hashtbl.replace tbl p.pkg_name p) pkgs;
    Hashtbl.fold (fun _ p acc -> p :: acc) tbl []
    |> List.sort (fun a b -> String.compare a.pkg_name b.pkg_name)

  let compute_packages_root (pkgs : exported_package list) : string =
    let sorted = sort_packages pkgs in
    let buf = Buffer.create 256 in
    List.iter
      (fun p ->
        Buffer.add_string buf (frame p.pkg_name);
        Buffer.add_string buf (frame p.source_sha256);
        Buffer.add_string buf (frame (String.concat "," p.exports)))
      sorted;
    sha256_hex (Buffer.contents buf)

  let compute_nodes_digest (nodes : exported_node list) : string =
    let sorted = sort_nodes nodes in
    let buf = Buffer.create 512 in
    List.iter
      (fun n ->
        Buffer.add_string buf (frame n.path);
        Buffer.add_string buf (frame n.kind);
        Buffer.add_string buf (frame n.type_name);
        Buffer.add_string buf (frame (Yojson.Safe.to_string n.body));
        Buffer.add_string buf (frame n.hash);
        Buffer.add_string buf (frame n.author);
        Buffer.add_string buf (frame n.updated_at))
      sorted;
    sha256_hex (Buffer.contents buf)

  let bundle_signing_fields ~(nodes_digest : string) (b : exit_bundle) :
      string list =
    [ string_of_int b.format_version;
      b.owner;
      b.branch;
      Int64.to_string b.generation;
      b.exported_at;
      b.packages_root_hash;
      b.tree_root_hash;
      nodes_digest;
      b.signer_pub_b64 ]

  let create_bundle ~(priv : Ed25519.priv) ~(owner : string) ~(branch : string)
      ~(generation : int64) ~(exported_at : string)
      ~(packages : exported_package list) ~(nodes : exported_node list) () :
      exit_bundle =
    let packages =
      List.map
        (fun p -> { p with source_sha256 = sha256_hex p.source_text })
        packages
      |> sort_packages
    in
    let nodes = sort_nodes nodes in
    let tree_root_hash =
      Signing.compute_head_hash (List.map (fun n -> (n.path, n.hash)) nodes)
    in
    let packages_root_hash = compute_packages_root packages in
    let nodes_digest = compute_nodes_digest nodes in
    let pub = Ed25519.pub_of_priv priv in
    let signer_pub_b64 = Signing.pub_to_b64 pub in
    let draft =
      { format_version = 1;
        owner;
        branch;
        generation;
        exported_at;
        packages;
        nodes;
        tree_root_hash;
        packages_root_hash;
        signer_pub_b64;
        sig_b64 = "" }
    in
    let sig_b64 =
      Signing.sign_fields ~priv ~domain:"pp-exit-bundle-v1"
        (bundle_signing_fields ~nodes_digest draft)
    in
    { draft with sig_b64 }

  let verify_bundle ?(expected_pub : Ed25519.pub option) (b : exit_bundle) :
      (Ed25519.pub, string) result =
    if b.format_version <> 1 then
      Error (Printf.sprintf "exit bundle: unsupported version %d" b.format_version)
    else if String.trim b.owner = "" || String.trim b.branch = "" then
      Error "exit bundle: missing owner or branch"
    else if b.generation < 0L then
      Error "exit bundle: negative generation"
    else
      let bad_pkg =
        List.find_opt
          (fun p -> not (String.equal (sha256_hex p.source_text) p.source_sha256))
          b.packages
      in
      match bad_pkg with
      | Some p ->
          Error
            (Printf.sprintf "exit bundle: package %s source_sha256 mismatch"
               p.pkg_name)
      | None ->
          let expected_pkg_root = compute_packages_root b.packages in
          if not (String.equal expected_pkg_root b.packages_root_hash) then
            Error "exit bundle: packages_root_hash mismatch"
          else
            let expected_tree_root =
              Signing.compute_head_hash
                (List.map (fun n -> (n.path, n.hash)) b.nodes)
            in
            if not (String.equal expected_tree_root b.tree_root_hash) then
              Error "exit bundle: tree_root_hash mismatch (node hash tampered)"
            else
              match Signing.pub_of_b64 b.signer_pub_b64 with
              | Error e -> Error e
              | Ok pub -> (
                  let key_ok =
                    match expected_pub with
                    | None -> true
                    | Some ep -> Signing.pub_equal pub ep
                  in
                  if not key_ok then
                    Error "exit bundle: signer public key does not match expected key"
                  else
                    let canonical_pub = Signing.pub_to_b64 pub in
                    let nodes_digest = compute_nodes_digest b.nodes in
                    let fields =
                      bundle_signing_fields ~nodes_digest
                        { b with signer_pub_b64 = canonical_pub }
                    in
                    if
                      Signing.verify_fields ~pub ~domain:"pp-exit-bundle-v1"
                        ~sig_b64:b.sig_b64 fields
                    then Ok pub
                    else Error "exit bundle: invalid Ed25519 signature")

  let bundle_to_yojson (b : exit_bundle) : Yojson.Safe.t =
    `Assoc
      [ ("format", `String "pp-exit-bundle-v1");
        ("format_version", `Int b.format_version);
        ("owner", `String b.owner);
        ("branch", `String b.branch);
        ("generation", `String (Int64.to_string b.generation));
        ("exported_at", `String b.exported_at);
        ("tree_root_hash", `String b.tree_root_hash);
        ("packages_root_hash", `String b.packages_root_hash);
        ("signer_pub", `String b.signer_pub_b64);
        ("sig", `String b.sig_b64);
        ( "packages",
          `List
            (List.map
               (fun p ->
                 `Assoc
                   [ ("pkg_name", `String p.pkg_name);
                     ("exports", `List (List.map (fun s -> `String s) p.exports));
                     ("source_text", `String p.source_text);
                     ("source_sha256", `String p.source_sha256) ])
               b.packages) );
        ( "nodes",
          `List
            (List.map
               (fun n ->
                 `Assoc
                   [ ("path", `String n.path);
                     ("kind", `String n.kind);
                     ("type_name", `String n.type_name);
                     ("body", n.body);
                     ("hash", `String n.hash);
                     ("author", `String n.author);
                     ("updated_at", `String n.updated_at) ])
               b.nodes) ) ]

  let bundle_of_yojson (j : Yojson.Safe.t) : (exit_bundle, string) result =
    match j with
    | `Assoc kvs -> (
        let str k =
          match List.assoc_opt k kvs with
          | Some (`String s) -> Some s
          | _ -> None
        in
        let int_opt k =
          match List.assoc_opt k kvs with Some (`Int n) -> Some n | _ -> None
        in
        let gen_opt =
          match List.assoc_opt "generation" kvs with
          | Some (`String s) -> Int64.of_string_opt s
          | Some (`Int n) -> Some (Int64.of_int n)
          | _ -> None
        in
        let parse_pkg = function
          | `Assoc pkvs -> (
              let pstr k =
                match List.assoc_opt k pkvs with
                | Some (`String s) -> Some s
                | _ -> None
              in
              let exps =
                match List.assoc_opt "exports" pkvs with
                | Some (`List xs) ->
                    Some
                      (List.filter_map
                         (function `String s -> Some s | _ -> None)
                         xs)
                | _ -> None
              in
              match
                ( pstr "pkg_name",
                  exps,
                  pstr "source_text",
                  pstr "source_sha256" )
              with
              | Some pkg_name, Some exports, Some source_text, Some source_sha256
                ->
                  Some { pkg_name; exports; source_text; source_sha256 }
              | _ -> None)
          | _ -> None
        in
        let parse_node = function
          | `Assoc nkvs -> (
              let nstr k =
                match List.assoc_opt k nkvs with
                | Some (`String s) -> Some s
                | _ -> None
              in
              let body = List.assoc_opt "body" nkvs in
              match
                ( nstr "path",
                  nstr "kind",
                  nstr "type_name",
                  body,
                  nstr "hash",
                  nstr "author",
                  nstr "updated_at" )
              with
              | ( Some path,
                  Some kind,
                  Some type_name,
                  Some body,
                  Some hash,
                  Some author,
                  Some updated_at ) ->
                  Some { path; kind; type_name; body; hash; author; updated_at }
              | _ -> None)
          | _ -> None
        in
        let pkgs_opt =
          match List.assoc_opt "packages" kvs with
          | Some (`List xs) ->
              let ps = List.filter_map parse_pkg xs in
              if List.length ps = List.length xs then Some ps else None
          | _ -> None
        in
        let nodes_opt =
          match List.assoc_opt "nodes" kvs with
          | Some (`List xs) ->
              let ns = List.filter_map parse_node xs in
              if List.length ns = List.length xs then Some ns else None
          | _ -> None
        in
        match
          ( str "format",
            int_opt "format_version",
            str "owner",
            str "branch",
            gen_opt,
            str "exported_at",
            pkgs_opt,
            nodes_opt,
            str "tree_root_hash",
            str "packages_root_hash",
            str "signer_pub",
            str "sig" )
        with
        | ( Some "pp-exit-bundle-v1",
            Some format_version,
            Some owner,
            Some branch,
            Some generation,
            Some exported_at,
            Some packages,
            Some nodes,
            Some tree_root_hash,
            Some packages_root_hash,
            Some signer_pub_b64,
            Some sig_b64 ) ->
            Ok
              { format_version;
                owner;
                branch;
                generation;
                exported_at;
                packages;
                nodes;
                tree_root_hash;
                packages_root_hash;
                signer_pub_b64;
                sig_b64 }
        | _ -> Error "exit bundle: malformed bundle JSON")
    | _ -> Error "exit bundle: expected JSON object"

  let encode_bundle (b : exit_bundle) : string =
    Yojson.Safe.to_string (bundle_to_yojson b)

  let decode_bundle (raw : string) : (exit_bundle, string) result =
    match Yojson.Safe.from_string raw with
    | j -> bundle_of_yojson j
    | exception Yojson.Json_error e -> Error ("exit bundle: " ^ e)
end

(* ---- 5. Residences (custody leases, revocable tokens, pinned effects) - *)

module Residences = struct
  type capability_scope =
    | Full_body  (** home node: full prims + shell *)
    | Read_only  (** hosted node: read-only *)
    | Data_only  (** phone: data-only, no code writes *)

  let scope_to_string = function
    | Full_body -> "full-body"
    | Read_only -> "read-only"
    | Data_only -> "data-only"

  type custody_lease = {
    branch_id : string;
    residence_id : string;
    owner : string;
    fenced_gen : int64;
    leased_at : float;
    ttl_s : float;
    signer_pub_b64 : string;
    lease_sig_b64 : string;
  }

  type lease_entry = {
    lease : custody_lease;
    mutable last_access : int64;
  }

  type residence_registry = {
    max_entries : int;
    leases : (string, lease_entry) Hashtbl.t;
    max_gen_seen : (string, int64 * int64) Hashtbl.t;
    mutable seq : int64;
  }

  let create_registry ?(max_entries = 4096) () : residence_registry =
    let max_entries = max 1 max_entries in
    { max_entries;
      leases = Hashtbl.create (min 64 max_entries);
      max_gen_seen = Hashtbl.create (min 64 max_entries);
      seq = 0L }

  let lease_fields (l : custody_lease) : string list =
    [ l.branch_id;
      l.residence_id;
      l.owner;
      Int64.to_string l.fenced_gen;
      Printf.sprintf "%.6f" l.leased_at;
      Printf.sprintf "%.6f" l.ttl_s;
      l.signer_pub_b64 ]

  let acquire_lease ~(registry : residence_registry) ~(owner_priv : Ed25519.priv)
      ~(branch_id : string) ~(residence_id : string) ~(owner : string)
      ~(current_def_gen : int64) ~(now : float) ~(ttl_s : float) () :
      (custody_lease, string) result =
    if String.trim branch_id = "" || String.trim residence_id = "" then
      Error "custody: branch_id and residence_id must be non-empty"
    else if current_def_gen < 0L then
      Error "custody: negative def_gen"
    else if ttl_s <= 0.0 then
      Error "custody: ttl_s must be positive"
    else
      let seen_ok =
        match Hashtbl.find_opt registry.max_gen_seen branch_id with
        | Some (g, _) when current_def_gen < g -> false
        | _ -> true
      in
      if not seen_ok then
        Error "custody: cannot acquire lease at stale def_gen"
      else
        let conflict =
          match Hashtbl.find_opt registry.leases branch_id with
          | Some e ->
              let active = now < e.lease.leased_at +. e.lease.ttl_s in
              active
              && e.lease.residence_id <> residence_id
              && current_def_gen <= e.lease.fenced_gen
          | None -> false
        in
        if conflict then
          Error
            (Printf.sprintf
               "custody conflict: branch %s already leased at def_gen %Ld"
               branch_id current_def_gen)
        else begin
          registry.seq <- Int64.succ registry.seq;
          let pub = Ed25519.pub_of_priv owner_priv in
          let signer_pub_b64 = Signing.pub_to_b64 pub in
          let draft =
            { branch_id;
              residence_id;
              owner;
              fenced_gen = current_def_gen;
              leased_at = now;
              ttl_s;
              signer_pub_b64;
              lease_sig_b64 = "" }
          in
          let lease_sig_b64 =
            Signing.sign_fields ~priv:owner_priv ~domain:"pp-custody-lease-v1"
              (lease_fields draft)
          in
          let lease = { draft with lease_sig_b64 } in
          if Hashtbl.length registry.leases >= registry.max_entries then
            evict_oldest_lru registry.leases
              ~access_of:(fun e -> e.last_access)
              ~max_entries:registry.max_entries;
          if Hashtbl.length registry.max_gen_seen >= registry.max_entries then
            evict_oldest_lru registry.max_gen_seen
              ~access_of:(fun (_, s) -> s)
              ~max_entries:registry.max_entries;
          Hashtbl.replace registry.leases branch_id
            { lease; last_access = registry.seq };
          Hashtbl.replace registry.max_gen_seen branch_id
            (current_def_gen, registry.seq);
          Ok lease
        end

  let release_lease ~(registry : residence_registry) ~(branch_id : string)
      ~(residence_id : string) : (unit, string) result =
    match Hashtbl.find_opt registry.leases branch_id with
    | None -> Error "custody: no active lease for branch"
    | Some e when e.lease.residence_id <> residence_id ->
        Error "custody: release denied (lease held by another residence)"
    | Some _ ->
        Hashtbl.remove registry.leases branch_id;
        Ok ()

  let check_fenced_write ~(registry : residence_registry) ~(branch_id : string)
      ~(residence_id : string) ~(write_gen : int64) ~(current_def_gen : int64)
      ~(now : float) () : (unit, string) result =
    match Hashtbl.find_opt registry.leases branch_id with
    | None -> Error ("custody denied: no lease for branch " ^ branch_id)
    | Some e ->
        if e.lease.residence_id <> residence_id then
          Error
            (Printf.sprintf
               "custody denied: branch %s leased by %s, not %s" branch_id
               e.lease.residence_id residence_id)
        else if now > e.lease.leased_at +. e.lease.ttl_s then
          Error ("custody denied: lease expired for branch " ^ branch_id)
        else if write_gen < e.lease.fenced_gen || write_gen < current_def_gen
        then
          Error
            (Printf.sprintf
               "fencing denied: stale write_gen %Ld (lease=%Ld, def_gen=%Ld)"
               write_gen e.lease.fenced_gen current_def_gen)
        else begin
          registry.seq <- Int64.succ registry.seq;
          e.last_access <- registry.seq;
          Ok ()
        end

  type residence_token = {
    token_id : string;
    owner : string;
    residence_id : string;
    scope : capability_scope;
    branch_scope : string;
    issued_gen : int64;
    expires_at : float;
    owner_pub_b64 : string;
    sig_b64 : string;
  }

  type revocation_list = {
    max_entries : int;
    tbl : (string, int64) Hashtbl.t;
    mutable seq : int64;
  }

  let create_revocations ?(max_entries = 8192) () : revocation_list =
    let max_entries = max 1 max_entries in
    { max_entries; tbl = Hashtbl.create (min 64 max_entries); seq = 0L }

  let revoke_token (r : revocation_list) ~(token_id : string) : unit =
    let tid = String.trim token_id in
    if tid <> "" then begin
      r.seq <- Int64.succ r.seq;
      if Hashtbl.length r.tbl >= r.max_entries then
        evict_oldest_lru r.tbl ~access_of:(fun s -> s) ~max_entries:r.max_entries;
      Hashtbl.replace r.tbl tid r.seq
    end

  let is_revoked (r : revocation_list) (token_id : string) : bool =
    Hashtbl.mem r.tbl (String.trim token_id)

  let token_fields (t : residence_token) : string list =
    [ t.token_id;
      t.owner;
      t.residence_id;
      scope_to_string t.scope;
      t.branch_scope;
      Int64.to_string t.issued_gen;
      Printf.sprintf "%.6f" t.expires_at;
      t.owner_pub_b64 ]

  let mint_residence_token ~(owner_priv : Ed25519.priv) ~(token_id : string)
      ~(owner : string) ~(residence_id : string) ~(scope : capability_scope)
      ~(branch_scope : string) ~(issued_gen : int64) ~(expires_at : float) () :
      residence_token =
    let pub = Ed25519.pub_of_priv owner_priv in
    let owner_pub_b64 = Signing.pub_to_b64 pub in
    let draft =
      { token_id;
        owner;
        residence_id;
        scope;
        branch_scope;
        issued_gen;
        expires_at;
        owner_pub_b64;
        sig_b64 = "" }
    in
    let sig_b64 =
      Signing.sign_fields ~priv:owner_priv ~domain:"pp-residence-token-v1"
        (token_fields draft)
    in
    { draft with sig_b64 }

  let verify_residence_token ~(owner_pub : Ed25519.pub)
      ~(revocations : revocation_list) ~(now : float) (tok : residence_token) :
      (residence_token, string) result =
    if String.trim tok.token_id = "" || String.trim tok.residence_id = "" then
      Error "residence token: empty token_id or residence_id"
    else if is_revoked revocations tok.token_id then
      Error ("residence token revoked: " ^ tok.token_id)
    else if now > tok.expires_at then
      Error "residence token expired"
    else
      match Signing.pub_of_b64 tok.owner_pub_b64 with
      | Error e -> Error e
      | Ok tok_pub ->
          if not (Signing.pub_equal tok_pub owner_pub) then
            Error "residence token: owner public key mismatch"
          else
            let canonical_pub = Signing.pub_to_b64 owner_pub in
            let fields =
              token_fields { tok with owner_pub_b64 = canonical_pub }
            in
            if
              Signing.verify_fields ~pub:owner_pub
                ~domain:"pp-residence-token-v1" ~sig_b64:tok.sig_b64 fields
            then Ok tok
            else Error "residence token: invalid Ed25519 signature"

  let admit_write ~(owner_pub : Ed25519.pub) ~(revocations : revocation_list)
      ~(registry : residence_registry) ~(tok : residence_token)
      ~(branch_id : string) ~(write_gen : int64) ~(current_def_gen : int64)
      ~(is_code_write : bool) ~(now : float) () : (unit, string) result =
    match verify_residence_token ~owner_pub ~revocations ~now tok with
    | Error e -> Error e
    | Ok tok -> (
        if tok.branch_scope <> "*" && tok.branch_scope <> branch_id then
          Error
            (Printf.sprintf
               "residence write denied: token scoped to %s, not %s"
               tok.branch_scope branch_id)
        else
          match (tok.scope, is_code_write) with
          | Read_only, _ ->
              Error "residence write denied: read-only residence scope"
          | Data_only, true ->
              Error
                "residence write denied: data-only residence cannot write code"
          | _ ->
              check_fenced_write ~registry ~branch_id
                ~residence_id:tok.residence_id ~write_gen ~current_def_gen
                ~now ())

  type pinned_effect = {
    effect_id : string;
    residence_id : string;
    branch_id : string;
    decided_at_gen : int64;
    action : string;
  }

  let admit_pinned_effect ~(current_def_gen : int64) (eff : pinned_effect) :
      (unit, string) result =
    if eff.decided_at_gen < current_def_gen then
      Error
        (Printf.sprintf
           "snapshot-pinned effect %s rejected: decided at gen %Ld < current def_gen %Ld"
           eff.effect_id eff.decided_at_gen current_def_gen)
    else Ok ()

  let memory_row_path ~(owner : string) ~(session_id : string) ~(seq : int) :
      string =
    Printf.sprintf "data.u.%s.agent_memory.%s.%d" owner session_id seq

  let memory_row_body ~(residence_id : string) ~(role : string)
      ~(content : string) ~(gen : int64) : Yojson.Safe.t =
    `Assoc
      [ ("residence_id", `String residence_id);
        ("role", `String role);
        ("content", `String content);
        ("def_gen", `String (Int64.to_string gen)) ]
end

(* ---- 6. Abundance (bounded-LRU Ed25519 cache + resource rate limiter) - *)

module Abundance = struct
  type verified_identity = {
    subject : string;
    scope : string;
    pub_b64 : string;
    expires_at : float;
  }

  type cache_entry = {
    identity : verified_identity;
    cached_until : float;
    mutable last_access : int64;
  }

  type token_cache = {
    max_entries : int;
    ttl_s : float;
    tbl : (string, cache_entry) Hashtbl.t;
    mutable seq : int64;
  }

  let create_token_cache ?(max_entries = 1024) ?(ttl_s = 60.0) () : token_cache
      =
    let max_entries = max 1 max_entries in
    let ttl_s = max 0.001 ttl_s in
    { max_entries;
      ttl_s;
      tbl = Hashtbl.create (min 64 max_entries);
      seq = 0L }

  let token_cache_size (c : token_cache) : int = Hashtbl.length c.tbl
  let reset_token_cache (c : token_cache) : unit = Hashtbl.reset c.tbl

  let scoped_token_fields ~(subject : string) ~(scope : string)
      ~(expires_at : float) ~(token_payload : string) ~(pub_b64 : string) :
      string list =
    [ subject;
      scope;
      Printf.sprintf "%.6f" expires_at;
      token_payload;
      pub_b64 ]

  let sign_scoped_token ~(priv : Ed25519.priv) ~(subject : string)
      ~(scope : string) ~(expires_at : float) ~(token_payload : string) () :
      string =
    let pub_b64 = Signing.pub_to_b64 (Ed25519.pub_of_priv priv) in
    Signing.sign_fields ~priv ~domain:"pp-abundance-token-v1"
      (scoped_token_fields ~subject ~scope ~expires_at ~token_payload ~pub_b64)

  let sweep_expired (c : token_cache) (now : float) : unit =
    let expired =
      Hashtbl.fold
        (fun k e acc -> if now > e.cached_until then k :: acc else acc)
        c.tbl []
    in
    List.iter (Hashtbl.remove c.tbl) expired

  let verify_or_cache_token ~(cache : token_cache) ~(pub : Ed25519.pub)
      ~(token_payload : string) ~(sig_b64 : string) ~(now : float)
      ~(expires_at : float) ~(subject : string) ~(scope : string) () :
      ([ `Cache_hit | `Verified_fresh ] * verified_identity, string) result =
    if String.trim subject = "" || String.trim scope = "" then
      Error "abundance: subject and scope must be non-empty"
    else if now > expires_at then Error "abundance: scoped token expired"
    else
      let pub_b64 = Signing.pub_to_b64 pub in
      let cache_key =
        sha256_hex
          (frame pub_b64
          ^ frame subject
          ^ frame scope
          ^ frame (Printf.sprintf "%.6f" expires_at)
          ^ frame token_payload
          ^ frame sig_b64)
      in
      cache.seq <- Int64.succ cache.seq;
      match Hashtbl.find_opt cache.tbl cache_key with
      | Some entry when now <= entry.cached_until ->
          entry.last_access <- cache.seq;
          Ok (`Cache_hit, entry.identity)
      | Some _ ->
          Hashtbl.remove cache.tbl cache_key;
          let fields =
            scoped_token_fields ~subject ~scope ~expires_at ~token_payload
              ~pub_b64
          in
          if
            Signing.verify_fields ~pub ~domain:"pp-abundance-token-v1" ~sig_b64
              fields
          then begin
            let id = { subject; scope; pub_b64; expires_at } in
            let cached_until = min expires_at (now +. cache.ttl_s) in
            if Hashtbl.length cache.tbl >= cache.max_entries then
              sweep_expired cache now;
            if Hashtbl.length cache.tbl >= cache.max_entries then
              evict_oldest_lru cache.tbl
                ~access_of:(fun e -> e.last_access)
                ~max_entries:cache.max_entries;
            Hashtbl.replace cache.tbl cache_key
              { identity = id; cached_until; last_access = cache.seq };
            Ok (`Verified_fresh, id)
          end
          else Error "abundance: invalid Ed25519 signature on scoped token"
      | None ->
          let fields =
            scoped_token_fields ~subject ~scope ~expires_at ~token_payload
              ~pub_b64
          in
          if
            Signing.verify_fields ~pub ~domain:"pp-abundance-token-v1" ~sig_b64
              fields
          then begin
            let id = { subject; scope; pub_b64; expires_at } in
            let cached_until = min expires_at (now +. cache.ttl_s) in
            if Hashtbl.length cache.tbl >= cache.max_entries then
              sweep_expired cache now;
            if Hashtbl.length cache.tbl >= cache.max_entries then
              evict_oldest_lru cache.tbl
                ~access_of:(fun e -> e.last_access)
                ~max_entries:cache.max_entries;
            Hashtbl.replace cache.tbl cache_key
              { identity = id; cached_until; last_access = cache.seq };
            Ok (`Verified_fresh, id)
          end
          else Error "abundance: invalid Ed25519 signature on scoped token"

  type resource_bucket = {
    mutable timestamps : float list;
    mutable last_access : int64;
  }

  type resource_limiter = {
    max_resources : int;
    tbl : (string, resource_bucket) Hashtbl.t;
    mutable seq : int64;
  }

  let create_resource_limiter ?(max_resources = 4096) () : resource_limiter =
    let max_resources = max 1 max_resources in
    { max_resources; tbl = Hashtbl.create (min 64 max_resources); seq = 0L }

  let reset_resource_limiter (l : resource_limiter) : unit = Hashtbl.reset l.tbl
  let resource_limiter_size (l : resource_limiter) : int = Hashtbl.length l.tbl

  let admit_resource ~(limiter : resource_limiter) ~(resource : string)
      ~(limit : int) ~(window_s : float) ~(now : float) () :
      (unit, string) result =
    let res_key = String.lowercase_ascii (String.trim resource) in
    if res_key = "" then Error "abundance: resource key must be non-empty"
    else if limit <= 0 then Ok ()
    else begin
      let cutoff = now -. window_s in
      limiter.seq <- Int64.succ limiter.seq;
      let bucket =
        match Hashtbl.find_opt limiter.tbl res_key with
        | Some b -> b
        | None ->
            if Hashtbl.length limiter.tbl >= limiter.max_resources then begin
              let empty =
                Hashtbl.fold
                  (fun k b acc ->
                    let kept = List.filter (fun t -> t > cutoff) b.timestamps in
                    b.timestamps <- kept;
                    if kept = [] then k :: acc else acc)
                  limiter.tbl []
              in
              List.iter (Hashtbl.remove limiter.tbl) empty;
              if Hashtbl.length limiter.tbl >= limiter.max_resources then
                evict_oldest_lru limiter.tbl
                  ~access_of:(fun b -> b.last_access)
                  ~max_entries:limiter.max_resources
            end;
            let b = { timestamps = []; last_access = limiter.seq } in
            Hashtbl.replace limiter.tbl res_key b;
            b
      in
      let kept = List.filter (fun t -> t > cutoff) bucket.timestamps in
      bucket.last_access <- limiter.seq;
      if List.length kept >= limit then begin
        bucket.timestamps <- kept;
        Error
          (Printf.sprintf
             "resource rate limit exceeded for %s (%d ops in %.0fs window)"
             resource limit window_s)
      end
      else begin
        bucket.timestamps <- now :: kept;
        Ok ()
      end
    end
end

(* ---- 7. Issuer-gate (self-certifying root, deduped cache, ingress) --- *)

module Issuer_gate = struct
  type root_identity = {
    root_id : string;
    root_pub : Ed25519.pub;
  }

  let root_id_of_pub (pub : Ed25519.pub) : string =
    "pp-root:" ^ Signing.pub_fingerprint pub

  let make_root (pub : Ed25519.pub) : root_identity =
    { root_id = root_id_of_pub pub; root_pub = pub }

  let verify_root_binding (r : root_identity) : bool =
    String.equal r.root_id (root_id_of_pub r.root_pub)

  type context_identity = {
    root_id : string;
    context : string;
    context_pub : Ed25519.pub;
    sig_by_root_b64 : string;
  }

  let bind_context_key ~(root_priv : Ed25519.priv) ~(context : string)
      ~(context_pub : Ed25519.pub) : context_identity =
    let root_id = root_id_of_pub (Ed25519.pub_of_priv root_priv) in
    let sig_by_root_b64 =
      Signing.sign_fields ~priv:root_priv ~domain:"pp-context-key-v1"
        [ root_id; context; Signing.pub_to_b64 context_pub ]
    in
    { root_id; context; context_pub; sig_by_root_b64 }

  let verify_context_key ~(root : root_identity) ~(expected_context : string)
      (ci : context_identity) : bool =
    verify_root_binding root
    && String.equal ci.root_id root.root_id
    && String.equal ci.context expected_context
    && Signing.verify_fields ~pub:root.root_pub ~domain:"pp-context-key-v1"
         ~sig_b64:ci.sig_by_root_b64
         [ ci.root_id; ci.context; Signing.pub_to_b64 ci.context_pub ]

  type attestation = {
    attest_id : string;
    issuer_id : string;
    issuer_pub_b64 : string;
    subject_root_id : string;
    context : string;
    claims : string;
    issued_at : float;
    expires_at : float;
    sig_b64 : string;
  }

  type cached_attestation = {
    digest : string;
    expires_at : float;
    mutable last_access : int64;
  }

  type attestation_cache = {
    max_entries : int;
    tbl : (string, cached_attestation) Hashtbl.t;
    mutable seq : int64;
  }

  let create_attestation_cache ?(max_entries = 1024) () : attestation_cache =
    let max_entries = max 1 max_entries in
    { max_entries; tbl = Hashtbl.create (min 64 max_entries); seq = 0L }

  let attestation_cache_size (c : attestation_cache) : int = Hashtbl.length c.tbl

  let attestation_fields (a : attestation) : string list =
    [ a.attest_id;
      a.issuer_id;
      a.issuer_pub_b64;
      a.subject_root_id;
      a.context;
      a.claims;
      Printf.sprintf "%.6f" a.issued_at;
      Printf.sprintf "%.6f" a.expires_at ]

  let attestation_digest (a : attestation) : string =
    sha256_hex (String.concat "" (List.map frame (attestation_fields a)))

  let issue_attestation ~(issuer_priv : Ed25519.priv) ~(attest_id : string)
      ~(issuer_id : string) ~(subject_root_id : string) ~(context : string)
      ~(claims : string) ~(issued_at : float) ~(expires_at : float) () :
      attestation =
    let issuer_pub_b64 = Signing.pub_to_b64 (Ed25519.pub_of_priv issuer_priv) in
    let draft =
      { attest_id;
        issuer_id;
        issuer_pub_b64;
        subject_root_id;
        context;
        claims;
        issued_at;
        expires_at;
        sig_b64 = "" }
    in
    let sig_b64 =
      Signing.sign_fields ~priv:issuer_priv ~domain:"pp-issuer-attestation-v1"
        (attestation_fields draft)
    in
    { draft with sig_b64 }

  let verify_attestation ?(cache : attestation_cache option)
      ~(trusted_issuers : (string * Ed25519.pub) list) ~(root : root_identity)
      ~(context : string) ~(now : float) (att : attestation) :
      (unit, string) result =
    if not (verify_root_binding root) then
      Error "issuer-gate: self-certifying root key binding invalid"
    else if String.trim att.attest_id = "" then
      Error "issuer-gate: empty attest_id"
    else if not (String.equal att.subject_root_id root.root_id) then
      Error "issuer-gate: attestation subject_root_id mismatch"
    else if not (String.equal att.context context) then
      Error "issuer-gate: attestation context mismatch"
    else if now < att.issued_at || now > att.expires_at then
      Error "issuer-gate: attestation expired or not yet valid"
    else
      match List.assoc_opt att.issuer_id trusted_issuers with
      | None -> Error ("issuer-gate: untrusted issuer " ^ att.issuer_id)
      | Some trusted_pub -> (
          match Signing.pub_of_b64 att.issuer_pub_b64 with
          | Error e -> Error e
          | Ok att_pub when not (Signing.pub_equal att_pub trusted_pub) ->
              Error "issuer-gate: issuer public key mismatch"
          | Ok att_pub -> (
              let canonical_pub = Signing.pub_to_b64 att_pub in
              let norm_att = { att with issuer_pub_b64 = canonical_pub } in
              let dig = attestation_digest norm_att in
              let cache_hit =
                match cache with
                | None -> false
                | Some c -> (
                    c.seq <- Int64.succ c.seq;
                    match Hashtbl.find_opt c.tbl att.attest_id with
                    | Some entry
                      when String.equal entry.digest dig
                           && now <= entry.expires_at ->
                        entry.last_access <- c.seq;
                        true
                    | _ -> false)
              in
              if cache_hit then Ok ()
              else if
                Signing.verify_fields ~pub:att_pub
                  ~domain:"pp-issuer-attestation-v1" ~sig_b64:att.sig_b64
                  (attestation_fields norm_att)
              then begin
                (match cache with
                | None -> ()
                | Some c ->
                    let expired =
                      Hashtbl.fold
                        (fun k e acc ->
                          if now > e.expires_at then k :: acc else acc)
                        c.tbl []
                    in
                    List.iter (Hashtbl.remove c.tbl) expired;
                    if
                      (not (Hashtbl.mem c.tbl att.attest_id))
                      && Hashtbl.length c.tbl >= c.max_entries
                    then
                      evict_oldest_lru c.tbl
                        ~access_of:(fun e -> e.last_access)
                        ~max_entries:c.max_entries;
                    Hashtbl.replace c.tbl att.attest_id
                      { digest = dig;
                        expires_at = att.expires_at;
                        last_access = c.seq });
                Ok ()
              end
              else Error "issuer-gate: invalid Ed25519 attestation signature"))

  type surface_kind =
    | Boot
    | Local_read
    | Local_loop
    | External_ingress of string

  let gate_ingress ?(cache : attestation_cache option)
      ~(trusted_issuers : (string * Ed25519.pub) list) ~(root : root_identity)
      ~(context : string) ~(now : float) (att_opt : attestation option)
      (surface : surface_kind) : (unit, string) result =
    match surface with
    | Boot | Local_read | Local_loop -> Ok ()
    | External_ingress endpoint -> (
        match att_opt with
        | None ->
            Error
              ("issuer-gate: missing attestation for external ingress "
             ^ endpoint)
        | Some att ->
            verify_attestation ?cache ~trusted_issuers ~root ~context ~now att)
end

(* ---- 8. Van (self-certifying mesh addresses + store-and-forward) ------ *)

module Van = struct
  let address_of_pub (pub : Ed25519.pub) : string =
    "ppvan1:" ^ Signing.pub_fingerprint pub

  let verify_address ~(pub : Ed25519.pub) (addr : string) : bool =
    String.equal addr (address_of_pub pub)

  type adjacency_handshake = {
    peer_addr : string;
    peer_pub_b64 : string;
    scope : string;
    issued_at : float;
    expires_at : float;
    issuer_pub_b64 : string;
    sig_b64 : string;
  }

  let handshake_fields (h : adjacency_handshake) : string list =
    [ h.peer_addr;
      h.peer_pub_b64;
      h.scope;
      Printf.sprintf "%.6f" h.issued_at;
      Printf.sprintf "%.6f" h.expires_at;
      h.issuer_pub_b64 ]

  let mint_adjacency_handshake ~(issuer_priv : Ed25519.priv)
      ~(peer_pub : Ed25519.pub) ~(scope : string) ~(issued_at : float)
      ~(expires_at : float) () : adjacency_handshake =
    let peer_addr = address_of_pub peer_pub in
    let peer_pub_b64 = Signing.pub_to_b64 peer_pub in
    let issuer_pub_b64 = Signing.pub_to_b64 (Ed25519.pub_of_priv issuer_priv) in
    let draft =
      { peer_addr;
        peer_pub_b64;
        scope;
        issued_at;
        expires_at;
        issuer_pub_b64;
        sig_b64 = "" }
    in
    let sig_b64 =
      Signing.sign_fields ~priv:issuer_priv ~domain:"pp-van-handshake-v1"
        (handshake_fields draft)
    in
    { draft with sig_b64 }

  let verify_adjacency_handshake ~(issuer_pub : Ed25519.pub) ~(now : float)
      (hs : adjacency_handshake) : (Ed25519.pub, string) result =
    if now < hs.issued_at || now > hs.expires_at then
      Error "van handshake: expired or not yet valid"
    else
      match (Signing.pub_of_b64 hs.peer_pub_b64, Signing.pub_of_b64 hs.issuer_pub_b64)
      with
      | Error e, _ | _, Error e -> Error e
      | Ok peer_pub, Ok hs_issuer ->
          if not (verify_address ~pub:peer_pub hs.peer_addr) then
            Error "van handshake: peer_addr does not match peer_pub"
          else if not (Signing.pub_equal hs_issuer issuer_pub) then
            Error "van handshake: issuer public key mismatch"
          else
            let norm =
              { hs with
                peer_pub_b64 = Signing.pub_to_b64 peer_pub;
                issuer_pub_b64 = Signing.pub_to_b64 issuer_pub }
            in
            if
              Signing.verify_fields ~pub:issuer_pub
                ~domain:"pp-van-handshake-v1" ~sig_b64:hs.sig_b64
                (handshake_fields norm)
            then Ok peer_pub
            else Error "van handshake: invalid Ed25519 signature"

  type sf_envelope = {
    msg_id : string;
    src_addr : string;
    dst_addr : string;
    hop_count : int;
    max_hops : int;
    created_at : float;
    expires_at : float;
    payload_sha256 : string;
    payload : string;
    src_pub_b64 : string;
    sig_b64 : string;
  }

  let envelope_fields (e : sf_envelope) : string list =
    [ e.msg_id;
      e.src_addr;
      e.dst_addr;
      Printf.sprintf "%.6f" e.created_at;
      Printf.sprintf "%.6f" e.expires_at;
      e.payload_sha256;
      e.src_pub_b64 ]

  let seal_envelope ~(src_priv : Ed25519.priv) ~(msg_id : string)
      ~(dst_addr : string) ?(hop_count = 0) ?(max_hops = 16)
      ~(created_at : float) ~(expires_at : float) ~(payload : string) () :
      sf_envelope =
    let pub = Ed25519.pub_of_priv src_priv in
    let src_addr = address_of_pub pub in
    let src_pub_b64 = Signing.pub_to_b64 pub in
    let payload_sha256 = sha256_hex payload in
    let draft =
      { msg_id;
        src_addr;
        dst_addr;
        hop_count;
        max_hops;
        created_at;
        expires_at;
        payload_sha256;
        payload;
        src_pub_b64;
        sig_b64 = "" }
    in
    let sig_b64 =
      Signing.sign_fields ~priv:src_priv ~domain:"pp-van-sf-v1"
        (envelope_fields draft)
    in
    { draft with sig_b64 }

  let verify_envelope ?(now : float option) (env : sf_envelope) :
      (Ed25519.pub, string) result =
    if String.trim env.msg_id = "" || String.trim env.dst_addr = "" then
      Error "van envelope: empty msg_id or dst_addr"
    else if env.hop_count < 0 || env.hop_count > env.max_hops then
      Error "van envelope: hop limit exceeded"
    else
      let time_ok =
        match now with None -> true | Some t -> t <= env.expires_at
      in
      if not time_ok then Error "van envelope: expired"
      else if not (String.equal (sha256_hex env.payload) env.payload_sha256)
      then Error "van envelope: payload SHA-256 mismatch"
      else
        match Signing.pub_of_b64 env.src_pub_b64 with
        | Error e -> Error e
        | Ok pub ->
            if not (verify_address ~pub env.src_addr) then
              Error
                "van envelope: src_addr is not derived from src_pub (spoofed address)"
            else
              let norm = { env with src_pub_b64 = Signing.pub_to_b64 pub } in
              if
                Signing.verify_fields ~pub ~domain:"pp-van-sf-v1"
                  ~sig_b64:env.sig_b64 (envelope_fields norm)
              then Ok pub
              else Error "van envelope: invalid Ed25519 signature"

  let forward_envelope (env : sf_envelope) : (sf_envelope, string) result =
    if env.hop_count >= env.max_hops then
      Error "van forward: max_hops reached"
    else Ok { env with hop_count = env.hop_count + 1 }

  type spool_entry = {
    env : sf_envelope;
    mutable last_access : int64;
  }

  type sf_spool = {
    max_entries : int;
    tbl : (string, spool_entry) Hashtbl.t;
    mutable seq : int64;
  }

  let create_spool ?(max_entries = 1024) () : sf_spool =
    let max_entries = max 1 max_entries in
    { max_entries; tbl = Hashtbl.create (min 64 max_entries); seq = 0L }

  let spool_size (s : sf_spool) : int = Hashtbl.length s.tbl

  let spool_enqueue ~(spool : sf_spool) ~(now : float) (env : sf_envelope) :
      (unit, string) result =
    match verify_envelope ~now env with
    | Error e -> Error e
    | Ok _ ->
        spool.seq <- Int64.succ spool.seq;
        if not (Hashtbl.mem spool.tbl env.msg_id) then begin
          if Hashtbl.length spool.tbl >= spool.max_entries then
            evict_oldest_lru spool.tbl
              ~access_of:(fun e -> e.last_access)
              ~max_entries:spool.max_entries;
          Hashtbl.replace spool.tbl env.msg_id
            { env; last_access = spool.seq }
        end;
        Ok ()

  let spool_drain_for ~(spool : sf_spool) ~(dst_addr : string) ~(now : float) :
      sf_envelope list =
    let matched = ref [] in
    let drop = ref [] in
    Hashtbl.iter
      (fun id entry ->
        if now > entry.env.expires_at then drop := id :: !drop
        else if String.equal entry.env.dst_addr dst_addr then begin
          matched := entry.env :: !matched;
          drop := id :: !drop
        end)
      spool.tbl;
    List.iter (Hashtbl.remove spool.tbl) !drop;
    List.sort (fun a b -> String.compare a.msg_id b.msg_id) !matched
end

(* ---- 9. Cactus (Ed25519 sentinels -> Quorum.tally -> immune act) ----- *)

module Cactus = struct
  type 'action sentinel_report = {
    report_id : string;
    incident_id : string;
    actor : string;
    model : string;
    target : string;
    verdict : string;
    proposed_action : 'action;
    observed_at : float;
    signed_vote : Quorum.signed_vote;
  }

  let sign_sentinel_report ~(priv : Ed25519.priv) ~(report_id : string)
      ~(incident_id : string) ~(actor : string) ~(model : string)
      ~(target : string) ~(verdict : string) ~(proposed_action : 'action)
      ~(observed_at : float) () : 'action sentinel_report =
    let signed_vote =
      Quorum.sign_vote ~priv ~actor ~model ~verdict ~incident_id ~observed_at ()
    in
    { report_id;
      incident_id;
      actor;
      model;
      target;
      verdict;
      proposed_action;
      observed_at;
      signed_vote }

  type 'action immune_decision =
    | Dormant_no_quorum of {
        outcome : Quorum.outcome;
        dropped_forged : int;
      }
    | Reversible_countermeasure of {
        outcome : Quorum.outcome;
        dropped_forged : int;
        action : 'action;
      }
    | Queued_for_human of {
        outcome : Quorum.outcome;
        dropped_forged : int;
        action : 'action;
        reason : string;
      }

  let evaluate_immune_response ~(compromised : int) ~(verdict : string)
      ~(incident_id : string) ~(proposed_action : 'action)
      ~(classify : 'action -> [ `Reversible | `Irreversible ])
      (reports : 'action sentinel_report list) : 'action immune_decision =
    let outcome, dropped_forged =
      Quorum.tally_signed ~compromised ~verdict ~incident_id
        (List.map (fun r -> r.signed_vote) reports)
    in
    if not outcome.corroborated then
      Dormant_no_quorum { outcome; dropped_forged }
    else
      match classify proposed_action with
      | `Reversible ->
          Reversible_countermeasure
            { outcome; dropped_forged; action = proposed_action }
      | `Irreversible ->
          Queued_for_human
            { outcome;
              dropped_forged;
              action = proposed_action;
              reason =
                "LAW 2: irreversible/retaliation action cannot fire automatically; queued for human"
            }
end
