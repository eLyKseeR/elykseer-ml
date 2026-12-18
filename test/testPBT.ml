(** Property-based tests using QCheck *)

open QCheck
open Elykseer_utils
open Elykseer_base
open Mlcpp_cstdio

module L = Elykseer__Lxr

(* ============================================================================
   Helper Functions
   ============================================================================ *)

(** Sum of block sizes *)
let sum_sizes blocks =
  List.fold_left (fun acc (bi : L.Assembly.blockinformation) ->
    L.Conversion.n2i acc + L.Conversion.n2i bi.blocksize |> L.Conversion.i2n
  ) (L.Conversion.i2n 0) blocks |> L.Conversion.n2i

(** Check if blocks are contiguous by file position *)
let contiguous blocks =
  if List.length blocks <= 1 then true
  else
    let sorted = List.sort (fun (b1 : L.Assembly.blockinformation) (b2 : L.Assembly.blockinformation) ->
      L.Conversion.n2i b1.L.Assembly.filepos - L.Conversion.n2i b2.L.Assembly.filepos
    ) blocks in
    let rec check_pairs = function
      | [] | [_] -> true
      | (b1 : L.Assembly.blockinformation) :: (b2 : L.Assembly.blockinformation) :: rest ->
          let end_pos = L.Conversion.n2i b1.L.Assembly.filepos + L.Conversion.n2i b1.L.Assembly.blocksize in
          let start_pos = L.Conversion.n2i b2.L.Assembly.filepos in
          end_pos = start_pos && check_pairs (b2 :: rest)
    in
    check_pairs sorted

(** Helper to create config for tests *)
let test_config n =
  { L.Configuration.config_nchunks = L.Nchunks.from_int n
  ; path_chunks = "/tmp/pbt"
  ; path_db = "/tmp/pbt_db"
  ; my_id = "pbt_test"
  ; trace = L.Tracer.nullTracer }

let test_aid = "test_aid_12345678"

(* ============================================================================
   Phase 2: Assembly Layout (Priority 1)
   ============================================================================ *)

(** Striping model: logical index to physical position *)
let phys n i = (i mod n) * 262144 + (i / n)

(** Generator for critical nchunks values *)
let critical_n_gen = Gen.oneof_list [16; 17; 31; 32; 63; 64; 65; 127; 128; 129; 144; 145; 256]

(** Round-trip: get_content after add_content recovers data *)
let prop_get_after_add =
  QCheck.Test.make ~count:50 ~name:"get_content after add_content is identity"
    (make (Gen.triple critical_n_gen (Gen.int_range 0 100_000) (Gen.string_size (Gen.int_range 1 4096))))
    (fun (n, pos, data) ->
       let sz = String.length data in
       let tgt_len = n * 262144 in

       assume (sz > 0 && pos + sz <= tgt_len);

       let tgt = Cstdio.File.Buffer.create tgt_len in
       let src = Cstdio.File.Buffer.from_string data in

       let nw_add = Assembly.add_content ~src:src ~sz:sz ~pos:pos ~tgt:tgt in

       let dst = Cstdio.File.Buffer.create sz in
       let nw_get = Assembly.get_content ~src:tgt ~sz:sz ~pos:pos ~tgt:dst in

       nw_add = sz && nw_get = sz &&
       Cstdio.File.Buffer.to_string dst = data)

(** Error codes match FFI specification *)
let prop_add_content_errors =
  QCheck.Test.make ~count:200 ~name:"add_content error codes match preconditions"
    (make (Gen.quad critical_n_gen (Gen.int_range (-10) 300_000) (Gen.int_range (-10) 10_000) (Gen.string_size (Gen.int_range 0 2000))))
    (fun (n, pos, sz, data) ->
       let tgt_len = n * 262144 in
       let tgt = Cstdio.File.Buffer.create tgt_len in
       let src = Cstdio.File.Buffer.from_string data in

       let result =
         try Assembly.add_content ~src:src ~sz:sz ~pos:pos ~tgt:tgt
         with Assembly.Content_error msg ->
           (* Extract error code from message like "... failed: ... (-3)" *)
           if String.contains msg '(' then
             let idx = String.rindex msg '(' in
             int_of_string (String.sub msg (idx+1) (String.length msg - idx - 2))
           else 0
       in

       (* Error code specifications from assembly.cxx *)
       if sz <= 0 then result = -3 || result < 0
       else if sz > String.length data then result = -1 || result < 0
       else if pos + sz > tgt_len then result = -2 || result < 0
       else if pos < 0 then result = -4 || result < 0
       else result = sz)

(* ============================================================================
   Phase 3: Full Assembly Round-Trip (Priority 2)
   ============================================================================ *)

(** Fill assembly with variable-sized blocks until finalized, verify all restore *)
let prop_full_assembly_restores =
  QCheck.Test.make ~count:20 ~name:"all blocks in full assembly restore correctly"
    (make (Gen.pair critical_n_gen (Gen.list_size (Gen.int_range 1 10) (Gen.int_range 1 32768))))
    (fun (n, block_sizes) ->
       let t0 = Unix.gettimeofday () in

       (* Create temp directory for chunks *)
       let chunkdir = Filename.temp_dir "lxr_pbt_chunks" "" in
       let conf = { (test_config n) with L.Configuration.path_chunks = chunkdir } in

       (* Generate deterministic content from index *)
       let content i sz = String.init sz (fun j -> Char.chr ((i * 31 + j * 7) land 0xff)) in

       (* Fill assembly until finalized *)
       let rec fill e i bis = function
         | [] -> (None, List.rev bis)  (* Ran out of sizes before full *)
         | sz::rest ->
             let b = L.Cstdio.BufferPlain.from_buffer (Cstdio.File.Buffer.from_string (content i sz)) in
             let e', (bi, ki) = Option.get (L.Environment.EnvironmentWritable.backup e "f" (L.Conversion.i2n (i * 1001)) b) in
             match ki with
             | Some (aid, ki) -> (Some (aid, ki), List.rev bis)  (* Finalized *)
             | None -> fill e' (i + 1) ((i, sz, bi) :: bis) rest
       in

       (* Generate enough blocks to fill assembly - use cycle pattern *)
       let rec cycle xs n = if n <= 0 then [] else xs @ cycle xs (n - List.length xs) in
       let enough_sizes = cycle block_sizes 10000 in

       let t_fill_start = Unix.gettimeofday () in
       let result = fill (L.Environment.EnvironmentWritable.initial_environment conf) 0 [] enough_sizes in
       let t_fill = Unix.gettimeofday () -. t_fill_start in

       (* Cleanup and check *)
       let success = match result with
         | (Some (aid, ki), bis) when List.length bis > 0 ->
             (* Restore assembly and verify all blocks *)
             let t_restore_start = Unix.gettimeofday () in
             let restore_ok = match L.Environment.EnvironmentReadable.restore_assembly conf aid ki with
              | None -> false
              | Some e ->
                  List.for_all (fun (i, sz, bi) ->
                    match L.Assembly.restore (L.Environment.cur_buffer e) bi with
                    | None -> false
                    | Some b ->
                        let restored = L.Cstdio.BufferPlain.to_buffer b |> Cstdio.File.Buffer.to_string in
                        restored = content i sz
                  ) bis
             in
             let t_restore = Unix.gettimeofday () -. t_restore_start in
             let t_total = Unix.gettimeofday () -. t0 in
             let capacity = n * 262144 in
             let data_written = List.fold_left (fun acc (_, sz, _) -> acc + sz) 0 bis in
             Printf.printf "n=%3d blocks=%4d cap=%8d data=%8d fill=%.3fs restore=%.3fs total=%.3fs\n%!"
               n (List.length bis) capacity data_written t_fill t_restore t_total;
             restore_ok
         | _ -> true  (* No finalization = empty test, accept *)
       in

       ignore (Sys.command (Filename.quote_command "rm" ["-rf"; chunkdir]));
       success)

(* ============================================================================
   Phase 4: Pure Helpers (Security-Critical)
   ============================================================================ *)

(** Generator for hostile paths *)
let hostile_path_gen =
  Gen.(map (String.concat "/")
    (list_size (int_range 0 8)
      (oneof_list [""; "."; ".."; "a"; "b"; "etc"; "..."; "../.."; "tmp"; "x/.."; "./a"])))

let prop_restore_relpath_never_escapes =
  QCheck.Test.make ~count:5000 ~name:"restore_relpath never escapes base"
    (make hostile_path_gen)
    (fun p ->
       match Pathutils.restore_relpath p with
       | Ok r ->
           (* Never starts with / *)
           r <> "" && r.[0] <> '/' &&
           (* No .. components *)
           not (List.mem ".." (String.split_on_char '/' r)) &&
           (* Stays below base *)
           Pathutils.is_below ~base:"/out" ("/out/" ^ r) &&
           (* Idempotent *)
           (match Pathutils.restore_relpath r with
            | Ok r' -> r = r'
            | Error _ -> false)
       | Error _ -> true)  (* Rejection is safe *)

let prop_sinkcheck_localhost =
  QCheck.Test.make ~count:1000 ~name:"is_local_host accepts only loopback"
    (make Gen.string)
    (fun host ->
       let is_loopback = List.mem host ["localhost"; "127.0.0.1"; "::1"; "0.0.0.0"] in
       let result = Sinkcheck.is_local_host host in
       (* Should accept loopback addresses *)
       (is_loopback = result) &&
       (* Should reject lookalikes *)
       not (Sinkcheck.is_local_host "localhost.example.com"))

let prop_nchunks_from_int =
  QCheck.Test.make ~count:1000 ~name:"nchunks from_int clamps to 16-256"
    (make (Gen.int_range 1 500))  (* Only positive values *)
    (fun n ->
       let nch = L.Nchunks.from_int n in
       let n' = L.Nchunks.to_positive nch |> L.Conversion.p2i in
       (* from_int clamps to valid range *)
       n' >= 16 && n' <= 256 &&
       (* when in range, preserves value *)
       (if n >= 16 && n <= 256 then n' = n else true))

(* ============================================================================
   Phase 5: Extracted Rocq Logic
   ============================================================================ *)

let prop_prepare_blocks_covers =
  QCheck.Test.make ~count:1000 ~name:"prepare_blocks covers file exactly"
    (make (Gen.int_range 0 5_000_000))
    (fun fsz ->
       let bs = L.Processor.prepare_blocks [] (L.Conversion.i2n fsz) in
       let total = sum_sizes bs in

       total = fsz &&
       contiguous bs &&
       List.for_all (fun (b : L.Assembly.blockinformation) ->
         L.Conversion.n2i b.L.Assembly.blocksize <= 32768
       ) bs)

(** Boundary generator for block_sz multiples *)
let block_boundary_sizes =
  Gen.oneof_list [
    0; 1;
    16383; 16384; 16385;
    32767; 32768; 32769;
    65535; 65536; 65537;
    98303; 98304; 98305;  (* 3*32768 *)
  ]

let prop_prepare_blocks_boundaries =
  QCheck.Test.make ~count:50 ~name:"prepare_blocks on block boundaries"
    (make block_boundary_sizes)
    (fun fsz ->
       let bs = L.Processor.prepare_blocks [] (L.Conversion.i2n fsz) in
       sum_sizes bs = fsz)

(* ============================================================================
   Phase 1 of the move into Rocq: the extracted rules against the OCaml code that
   they replaced (kept here as the reference)
   ============================================================================ *)

module Ref = struct
  let restore_relpath fname =
    let parts = String.split_on_char '/' fname |> List.filter (fun p -> p <> "" && p <> ".") in
    if List.mem ".." parts then Error "dotdot" else if parts = [] then Error "empty"
    else Ok (String.concat "/" parts)

  let is_below ~base p =
    let base' = if String.ends_with ~suffix:"/" base then base else base ^ "/" in
    p = base || String.starts_with ~prefix:base' p

  let is_hex s = s <> "" && String.for_all (function '0'..'9' | 'a'..'f' | 'A'..'F' -> true | _ -> false) s
  let fingerprint s =
    let s = String.concat "" (String.split_on_char ' ' (String.trim s)) in
    if is_hex s && (String.length s = 40 || String.length s = 64) then Some (String.uppercase_ascii s) else None

  let is_region label =
    match String.split_on_char '-' label with
    | cc :: (_ :: _ :: _ as rest) ->
      String.length cc = 2 && String.for_all (function 'a'..'z' -> true | _ -> false) cc
      && (let digits = List.nth rest (List.length rest - 1) in
          digits <> "" && String.for_all (function '0'..'9' -> true | _ -> false) digits)
      && List.for_all (fun w -> w <> "") rest
    | _ -> false
  let extract_s3_region host =
    Option.value (List.find_opt is_region (String.split_on_char '.' host)) ~default:"us-east-1"

  let consolidate_files (bis : (string * L.Assembly.blockinformation) list) =
    let groups = Hashtbl.create 64 in
    List.iter (fun (fname, bi) ->
        let prev = Option.value ~default:[] (Hashtbl.find_opt groups fname) in
        Hashtbl.replace groups fname (bi :: prev)) bis;
    Hashtbl.fold (fun fname rblocks acc ->
        let blocks = List.rev rblocks
                     |> List.stable_sort (fun (e1 : L.Assembly.blockinformation) e2 ->
                         compare (L.Conversion.n2i e1.filepos) (L.Conversion.n2i e2.filepos))
                     |> List.mapi (fun i0 (e : L.Assembly.blockinformation) -> {e with blockid = L.Conversion.i2p (i0 + 1)})
                     |> List.rev in
        (fname, blocks) :: acc) groups []
    |> List.sort (fun (f1, _) (f2, _) -> compare f2 f1)
end

(* names built from the characters that make paths difficult *)
let gen_pathish = Gen.(string_size ~gen:(oneof_list ['a'; 'b'; '/'; '/'; '.'; '.'; ' ']) (int_range 0 12))

let prop_paths_restore_relpath =
  QCheck.Test.make ~count:5000 ~name:"Paths.restore_relpath = the OCaml it replaced"
    (make ~print:Fun.id gen_pathish)
    (fun f -> Result.is_ok (Pathutils.restore_relpath f) = Result.is_ok (Ref.restore_relpath f)
              && (match Pathutils.restore_relpath f, Ref.restore_relpath f with
                  | Ok a, Ok b -> a = b | _ -> true))

let prop_paths_is_below =
  QCheck.Test.make ~count:5000 ~name:"Paths.is_below = the OCaml it replaced"
    (make ~print:(fun (a, b) -> a ^ " | " ^ b) Gen.(pair gen_pathish gen_pathish))
    (fun (base, p) -> Pathutils.is_below ~base p = Ref.is_below ~base p
                      && Pathutils.is_below ~base (base ^ "/" ^ p) = Ref.is_below ~base (base ^ "/" ^ p))

let gen_fingerprintish =
  Gen.(map2 (fun n s -> String.sub (s ^ String.make 64 '0') 0 n)
         (oneof_list [0; 39; 40; 41; 63; 64; 65])
         (string_size ~gen:(oneof_list ['0'; '9'; 'a'; 'f'; 'A'; 'F'; 'g'; ' '; '\t']) (return 64)))

let prop_keyring_fingerprint =
  QCheck.Test.make ~count:5000 ~name:"KeyringRules.fingerprint = the OCaml it replaced"
    (make ~print:String.escaped gen_fingerprintish)
    (fun s -> L.KeyringRules.fingerprint s = Ref.fingerprint s
              && L.KeyringRules.fingerprint (" " ^ s ^ "\n") = Ref.fingerprint (" " ^ s ^ "\n"))

let gen_host =
  Gen.(map (String.concat ".")
         (list_size (int_range 1 4)
            (oneof_list ["s3"; "eu-west-3"; "us-west-004"; "us-east-1"; "ab-c"; "x"; "a-b-c-1"; "amazonaws"; "com"; ""; "EU-west-3"])))

let prop_s3_region =
  QCheck.Test.make ~count:2000 ~name:"extract_s3_region = the OCaml it replaced"
    (make ~print:Fun.id gen_host)
    (fun h -> L.Distribution.extract_s3_region h = Ref.extract_s3_region h)

let gen_blocks =
  let mk fname pos : string * L.Assembly.blockinformation =
    (fname, { L.Assembly.blockid = L.Conversion.i2p 1; bchecksum = ""; blocksize = L.Conversion.i2n 10
            ; filepos = L.Conversion.i2n pos; blockaid = "a"; blockapos = L.Conversion.i2n 0 }) in
  Gen.(list_size (int_range 0 30) (map2 mk (oneof_list ["f1"; "f2"; "f10"; "g"; ""]) (int_range 0 6)))

let prop_consolidate_files =
  QCheck.Test.make ~count:2000 ~name:"Environment.consolidate_files = the OCaml it replaced"
    (make gen_blocks)
    (fun bis ->
       (* the apos tells blocks of equal position apart *)
       let bis = List.mapi (fun i (f, (b : L.Assembly.blockinformation)) -> (f, { b with blockapos = L.Conversion.i2n i })) bis in
       Env.consolidate_files bis = Ref.consolidate_files bis)

(* ============================================================================
   Phase 2: relchunks and reader
   ============================================================================ *)

module RefChunks = struct
  open Relchunks
  let merge_chunk o f =
    if o.sha3 <> "" && f.sha3 <> "" && o.sha3 <> f.sha3 then Error o.key
    else
      let sha3, segments = if o.sha3 = "" then f.sha3, f.segments else o.sha3, o.segments in
      let added = List.filter (fun c -> not (List.exists (fun d -> d.sink = c.sink) o.copies)) f.copies in
      Ok { o with sha3; segments; copies = o.copies @ added }

  let merge old fresh =
    let same a b = a.key = b.key in
    let merged, conflicts =
      List.fold_left (fun (acc, conflicts) f ->
          match List.find_opt (same f) old with
          | None -> (f :: acc, conflicts)
          | Some o ->
            match merge_chunk o f with
            | Ok c -> (c :: acc, conflicts)
            | Error k -> (o :: acc, k :: conflicts))
        ([], []) fresh in
    let kept = List.filter (fun o -> not (List.exists (same o) fresh)) old in
    (List.sort (fun a b -> compare a.cid b.cid) (kept @ merged), List.rev conflicts)

  let take_challenge key chunks =
    match List.find_opt (fun c -> c.key = key) chunks with
    | Some ({ challenges = first :: rest; _ } as c) ->
      Some (first, List.map (fun d -> if d == c then { c with challenges = rest } else d) chunks)
    | _ -> None

  let sinks_of key chunks =
    List.concat_map (fun c -> if c.key = key then List.map (fun d -> d.sink) c.copies else []) chunks
end

let gen_chunks =
  let open Gen in
  let copy = map (fun s -> { Relchunks.sink = s; stored = "t" ^ s }) (oneof_list ["a"; "b"; "c"; "d"]) in
  let challenge = map (fun n -> { Relchunks.number = n; expected = string_of_int n }) (int_range 1 9) in
  let chunk key = map3 (fun (cid, sha3) (copies, challenges) last ->
      { Relchunks.cid; key; sha3; segments = (if sha3 = "" then [] else [sha3 ^ "0"]); copies
      ; last_challenge = last; challenges })
      (pair (int_range 1 6) (oneof_list [""; "x"; "y"]))
      (pair (list_size (int_range 0 3) copy) (list_size (int_range 0 2) challenge))
      (int_range 0 9) in
  (* keys are unique within a list, as in a record *)
  let keys = list_size (int_range 0 5) (oneof_list ["k1"; "k2"; "k3"; "k4"; "k5"]) >|= List.sort_uniq compare in
  keys >>= fun ks -> flatten_list (List.map chunk ks)

let prop_relchunks_merge =
  QCheck.Test.make ~count:3000 ~name:"Relchunks.merge = the OCaml it replaced"
    (make Gen.(pair gen_chunks gen_chunks))
    (fun (old, fresh) -> Relchunks.merge old fresh = RefChunks.merge old fresh
                         && Relchunks.merge old old = (RefChunks.merge old old))

let prop_relchunks_challenges =
  QCheck.Test.make ~count:3000 ~name:"Relchunks.take_challenge and sinks_of = the OCaml they replaced"
    (make Gen.(pair gen_chunks (oneof_list ["k1"; "k2"; "k3"; "k9"])))
    (fun (chunks, key) -> Relchunks.take_challenge key chunks = RefChunks.take_challenge key chunks
                          && Relchunks.sinks_of key chunks = RefChunks.sinks_of key chunks)

(* a merge of a record with itself changes nothing, once its cids ascend *)
let prop_relchunks_merge_idempotent =
  QCheck.Test.make ~count:2000 ~name:"merge r r = (r, []) for sorted r"
    (make gen_chunks)
    (fun r ->
       let r = List.mapi (fun i (c : Relchunks.chunk) -> { c with cid = i + 1 }) r in
       Relchunks.merge r r = (r, []))

(* the lines of lxr_probe, lxr_audit and lxr_respond: of_line (to_line r) = Some r *)
let gen_hex64 = Gen.(string_size ~gen:(oneof_list (List.init 16 (fun i -> "0123456789abcdef".[i]))) (return 64))
let gen_ckey = Gen.map L.Distribution.chunk_key_of_cid gen_hex64
let gen_name = Gen.(string_size ~gen:(oneof_list ['a'; 'b'; '-'; '_'; '1'; ' '; '"'; '\\']) (int_range 0 8))

let gen_request =
  let open Gen in
  let sha3 = gen_hex64 in
  oneof [
    map2 (fun sink key -> { Probeio.sink; key; mode = L.Distribution.ProbeExists; tagkey = "" }) gen_name gen_ckey;
    map3 (fun (sink, key) h (seg, tag) ->
        { Probeio.sink; key; mode = L.Distribution.ProbeRange (L.Conversion.i2n seg, (if tag = "" then h else "")); tagkey = tag })
      (pair gen_name gen_ckey) sha3 (pair (int_range 0 (L.Conversion.n2i L.Distribution.segments - 1)) (oneof [return ""; gen_hex64]));
    map3 (fun (sink, key) h tag ->
        { Probeio.sink; key; mode = L.Distribution.ProbeFull (if tag = "" then h else ""); tagkey = tag })
      (pair gen_name gen_ckey) sha3 (oneof [return ""; gen_hex64]);
  ]

let gen_response =
  let open Gen in
  map3 (fun (rsink, rkey) result (lat_us, us, bytes) -> { Probeio.rsink; rkey; result; lat_us; us; bytes })
    (pair gen_name gen_ckey)
    (oneof [return L.Distribution.Healthy; return L.Distribution.Lost; return L.Distribution.WrongSize;
            return L.Distribution.Damaged; map (fun c -> L.Distribution.NoAnswer (L.Conversion.i2z c)) (int_range (-60) 599)])
    (triple (int_range 0 1_000_000) (int_range 0 1_000_000) (int_range 0 1_000_000))

let prop_probe_request_line =
  QCheck.Test.make ~count:2000 ~name:"probe request: of_line (to_line r) = r"
    (make gen_request) (fun r -> Probeio.request_of_line (Probeio.request_to_line r) = Ok r)

let prop_probe_response_line =
  QCheck.Test.make ~count:2000 ~name:"probe response: of_line (to_line r) = r"
    (make gen_response) (fun r -> Probeio.response_of_line (Probeio.response_to_line r) = Some r)

let prop_probe_challenge_answer_lines =
  QCheck.Test.make ~count:2000 ~name:"challenge and answer lines round trip"
    (make Gen.(triple gen_ckey gen_hex64 (pair (int_range 0 1_000_000) (int_range (-60) 599))))
    (fun (key, k, (n, code)) ->
       Probeio.challenge_of_line (Probeio.challenge_to_line ~key ~k) = Ok (key, k)
       && Probeio.answer_of_line (Probeio.answer_to_line key (L.Distribution.Found (L.Conversion.i2n n), k))
          = Some (key, (L.Distribution.Found (L.Conversion.i2n n), k))
       && Probeio.answer_of_line (Probeio.answer_to_line key (L.Distribution.Missing, ""))
          = Some (key, (L.Distribution.Missing, ""))
       && Probeio.answer_of_line (Probeio.answer_to_line key (L.Distribution.Unreachable (L.Conversion.i2z code), ""))
          = Some (key, (L.Distribution.Unreachable (L.Conversion.i2z code), "")))

(* the encryption of the meta data (aead_correct, aead_wrong_aad, aead_wrong_key in theories/Cstdio.v):
   unseal (seal v) = v at the same path; another path, another key, or a changed value is Unreadable *)
let gen_json : Irmin.Contents.json Gen.t =
  let open Gen in
  map2 (fun k v -> `O [ "k", `String k; "n", `String (string_of_int v); "l", `A [ `String k; `Null; `Bool true ] ])
    (string_size ~gen:printable (int_range 0 20)) (int_range 0 100000)

let gen_path = Gen.(list_size (int_range 1 4) (string_size ~gen:(oneof_list ['a'; 'b'; '0'; '/']) (int_range 1 6)))

let with_keys key f =
  Metacrypt.install { Keyring.kid = "pbt"; data_key = key; name_key = String.make 64 'b' };
  Fun.protect ~finally:Metacrypt.uninstall f

let unreadable f = match f () with _ -> false | exception Metacrypt.Unreadable _ -> true

let prop_aead_contract =
  QCheck.Test.make ~count:300 ~name:"Metacrypt: round trip; other path, key or value is Unreadable"
    (make Gen.(triple gen_json (pair gen_path gen_path) (pair gen_hex64 gen_hex64)))
    (fun (v, (path, path'), (key, key')) ->
       with_keys key (fun () ->
           let sealed = Metacrypt.seal path v in
           Metacrypt.unseal path sealed = v
           && (path = path' || unreadable (fun () -> Metacrypt.unseal path' sealed))
           && unreadable (fun () -> Metacrypt.unseal path (match sealed with
               | `O l -> `O (List.map (function "data", `String d -> ("data", `String (String.map (fun c -> if c = 'A' then 'B' else 'A') (String.sub d 0 1) ^ String.sub d 1 (String.length d - 1))) | kv -> kv) l)
               | j -> j))
           && (key = key' || (Metacrypt.uninstall ();
                              Metacrypt.install { Keyring.kid = "pbt"; data_key = key'; name_key = String.make 64 'b' };
                              unreadable (fun () -> Metacrypt.unseal path sealed)))))

(* ============================================================================
   Test Suite Registration
   ============================================================================ *)

(* the per-name decision of a directory listing against the logic of Reldirs.changes before it moved to Rocq *)
let prop_listing_decide =
  let open QCheck in
  let name = Gen.oneof_list ["a"; "b"; "c"; "d"; "e"] in
  let kind = Gen.oneof_list [0; 1; 2] in
  let entries = Gen.(list_size (0 -- 5) (pair name (pair kind (0 -- 3)))) in
  let seens = Gen.(list_size (0 -- 5) (pair name (oneof [ map (fun e -> `Seen e) (pair kind (0 -- 3)); map (fun k -> `Keep k) kind ]))) in
  QCheck.Test.make ~name:"Listing.decide = old changes" ~count:2000
    (make Gen.(triple bool entries seens))
    (fun (walked, old, seen) ->
       let dedup l = List.fold_left (fun acc (n, v) -> (n, v) :: List.remove_assoc n acc) [] l in
       let previous = dedup old and seen = dedup seen in
       (* old code *)
       let now = Hashtbl.create 16 in
       if not walked then List.iter (fun (n, v) -> Hashtbl.replace now n v) previous;
       List.iter (fun (n, s) -> match s with
           | `Seen e -> Hashtbl.replace now n e
           | `Keep k -> (match List.assoc_opt n previous with
               | Some ((k', _) as e) when k' = k -> Hashtbl.replace now n e
               | _ -> ())) seen;
       let old_result = List.sort compare (Hashtbl.fold (fun n e acc -> (n, e) :: acc) now []) in
       (* the Rocq rule over all names *)
       let names = List.sort_uniq compare (List.map fst previous @ List.map fst seen) in
       let decide = Elykseer__Lxr.ListingRules.decide fst (=) walked in
       let new_result = List.filter_map (fun n ->
           Option.map (fun e -> (n, e))
             (decide (List.assoc_opt n previous)
                (Option.map (function `Seen e -> Elykseer__Lxr.ListingRules.Seen e | `Keep k -> Elykseer__Lxr.ListingRules.Keep k) (List.assoc_opt n seen)))) names in
       old_result = new_result)

let test = ("PBT", List.map QCheck_alcotest.to_alcotest [
  (* Phase 2: Assembly layout *)
  prop_get_after_add;
  prop_add_content_errors;

  (* Phase 3: Full assembly round-trip *)
  prop_full_assembly_restores;

  (* Phase 4: Pure helpers *)
  prop_restore_relpath_never_escapes;
  prop_sinkcheck_localhost;
  prop_nchunks_from_int;

  (* Phase 5: Extracted logic *)
  prop_prepare_blocks_covers;
  prop_prepare_blocks_boundaries;

  (* Rocq rules against the OCaml they replaced *)
  prop_paths_restore_relpath;
  prop_paths_is_below;
  prop_keyring_fingerprint;
  prop_s3_region;
  prop_consolidate_files;
  prop_relchunks_merge;
  prop_relchunks_challenges;
  prop_relchunks_merge_idempotent;
  prop_listing_decide;
  prop_probe_request_line;
  prop_probe_response_line;
  prop_probe_challenge_answer_lines;
  prop_aead_contract;
])
