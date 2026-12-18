open Elykseer__Lxr
open Elykseer_utils

let config ?(path_db = "/tmp/lxr_test_db") () : Configuration.configuration =
  { config_nchunks = Nchunks.from_int 16
  ; path_chunks = "/tmp/lxr_test_chunks"
  ; path_db
  ; my_id = "4242"
  ; trace = Tracer.nullTracer }

let block ?(aid = "aid1") fpos sz : Assembly.blockinformation =
  { blockid = Conversion.i2p 99; bchecksum = "c" ^ string_of_int fpos
  ; blocksize = Conversion.i2n sz; filepos = Conversion.i2n fpos
  ; blockaid = aid; blockapos = Conversion.i2n fpos }

(* Env.consolidate_files *)

let test_consolidate_files () =
  let bis = [ ("f2", block 0 10); ("f1", block 20 5); ("f1", block 0 10); ("f1", block 10 10) ] in
  let res = Env.consolidate_files bis in
  Alcotest.(check (list string)) "one entry per file, names in reverse order" ["f2"; "f1"] (List.map fst res);
  let f1 = List.assoc "f1" res in
  (* blocks are numbered by file position, the list is in reverse order *)
  Alcotest.(check (list int)) "file positions" [20; 10; 0]
    (List.map (fun (b : Assembly.blockinformation) -> Conversion.n2i b.filepos) f1);
  Alcotest.(check (list int)) "block ids" [3; 2; 1]
    (List.map (fun (b : Assembly.blockinformation) -> Conversion.p2i b.blockid) f1);
  Alcotest.(check int) "empty" 0 (List.length (Env.consolidate_files []))

(* Fsutils *)

let with_file content f =
  let fp = Filename.temp_file "lxr_fsutils" ".bin" in
  Out_channel.with_open_bin fp (fun oc -> output_string oc content);
  Fun.protect ~finally:(fun () -> Sys.remove fp) (fun () -> f fp)

let test_fsutils () =
  with_file "hello, world" (fun fp ->
    Unix.chmod fp 0o640;
    Alcotest.(check int) "fsize" 12 (Elykseer_base.Fsutils.fsize fp);
    Alcotest.(check int) "fperm as octal digits" 640 (Elykseer_base.Fsutils.fperm fp);
    Unix.chmod fp 0o7;
    Alcotest.(check int) "fperm small" 7 (Elykseer_base.Fsutils.fperm fp);
    Unix.chmod fp 0o600;
    Alcotest.(check int) "fowner" (Unix.getuid ()) (Elykseer_base.Fsutils.fowner fp);
    Unix.utimes fp 0.0 86400.0;
    Alcotest.(check string) "fmod in UTC" "1970-01-02 00:00:00" (Elykseer_base.Fsutils.fmod fp);
    Alcotest.(check string) "fchksum" (Elykseer_crypto.Sha3_256.string "hello, world") (Elykseer_base.Fsutils.fchksum fp))

let test_s3_region () =
  let region = Distribution.extract_s3_region in
  List.iter (fun (host, expected) -> Alcotest.(check string) host expected (region host))
    [ "mybucket.s3.eu-west-3.amazonaws.com", "eu-west-3"; "s3.us-west-004.backblazeb2.com", "us-west-004";
      "s3.eu-central-1.wasabisys.com", "eu-central-1"; "s3.amazonaws.com", "us-east-1";
      "s3.example.com", "us-east-1"; "127.0.0.1", "us-east-1"; "localhost", "us-east-1" ]

let test_mk_cid_subdir () =
  Alcotest.(check string) "last four chars" "ab/89" (Elykseer_base.Helper.mk_cid_subdir "0123456789ab");
  Alcotest.check_raises "too short" (Invalid_argument "mk_cid_subdir: id too short")
    (fun () -> ignore (Elykseer_base.Helper.mk_cid_subdir "abc"))

(* Sinkconfig *)

let sinks_json ?(protocol = "https") ?(host = "s3.example.com") () =
  Printf.sprintf {|{ "sinks": [
    { "type": "S3", "name": "s3",
      "credentials": { "access-key": "ak", "secret-key-env": "LXR_TEST_SECRET_UNSET" },
      "access": { "bucket": "b", "prefix": "p", "host": "%s", "port": "443", "protocol": "%s" } },
    { "type": "FS", "name": "fs", "credentials": { "user": "*" }, "access": { "basepath": "/tmp" } },
    { "type": "S3", "name": "s3b",
      "credentials": { "access-key": "ak", "secret-key": "sk" },
      "access": { "bucket": "b", "host": "%s", "port": "443", "protocol": "%s" } },
    { "type": "FTP", "name": "ftp" } ] }|} host protocol host protocol
  |> Yojson.Basic.from_string

let kinds sinks = List.map (function
    | None -> "none"
    | Some s -> Sinkconfig.kind s) sinks

let test_sinkconfig () =
  let c = config () in
  (* first sink: secret from unset env var; last: unknown type *)
  Alcotest.(check (list string)) "https"
    ["none"; "FS"; "S3"; "none"] (Sinkconfig.from_json_sinks ~insecure:false c (sinks_json ()) |> kinds);
  Alcotest.(check (list string)) "http to remote host is refused"
    ["none"; "FS"; "none"; "none"] (Sinkconfig.from_json_sinks ~insecure:false c (sinks_json ~protocol:"http" ()) |> kinds);
  Alcotest.(check (list string)) "http to remote host with insecure"
    ["none"; "FS"; "S3"; "none"] (Sinkconfig.from_json_sinks ~insecure:true c (sinks_json ~protocol:"http" ()) |> kinds);
  Alcotest.(check (list string)) "http to localhost"
    ["none"; "FS"; "S3"; "none"] (Sinkconfig.from_json_sinks ~insecure:false c (sinks_json ~protocol:"http" ~host:"localhost" ()) |> kinds);
  Alcotest.(check (list string)) "no sinks" [] (Sinkconfig.from_json_sinks ~insecure:false c (`Assoc []) |> kinds);
  Alcotest.(check bool) "inline secrets" true (Sinkconfig.has_inline_secrets (sinks_json ()));
  Alcotest.(check bool) "no inline secrets" false
    (Sinkconfig.has_inline_secrets (Yojson.Basic.from_string
       {|{ "sinks": [ { "credentials": { "access-key-env": "A", "secret-key-env": "S" } } ] }|}))

let test_sinks_example () =
  (* the example configuration in the repository parses *)
  let j = Yojson.Basic.from_file "../sinks.json" in
  Alcotest.(check int) "three sinks" 3
    (Sinkconfig.from_json_sinks ~insecure:false (config ()) j |> List.length)

(* Relutils *)

let test_relutils () =
  let bs = [ ("i", `String "42"); ("s", `String "str"); ("o", `O [("k", `String "v")]); ("a", `A [`String "x"]); ("n", `Null) ] in
  Alcotest.(check int) "get_int" 42 (Relutils.get_int "i" bs);
  Alcotest.(check string) "get_str" "str" (Relutils.get_str "s" bs);
  Alcotest.check_raises "get_str wrong type" (Failure "n: unexpected type") (fun () -> ignore (Relutils.get_str "n" bs));
  Alcotest.check_raises "get_int wrong type" (Failure "o: unexpected type") (fun () -> ignore (Relutils.get_int "o" bs));
  Alcotest.check_raises "get_int not a number" (Failure "int_of_string") (fun () -> ignore (Relutils.get_int "s" bs));
  Alcotest.check_raises "get_int missing" Not_found (fun () -> ignore (Relutils.get_int "zz" bs));
  Alcotest.(check int) "get_obj" 1 (List.length (Relutils.get_obj "o" bs));
  Alcotest.(check int) "get_arr" 1 (List.length (Relutils.get_arr "a" bs));
  Alcotest.check_raises "get_arr wrong type" (Failure "s: unexpected type") (fun () -> ignore (Relutils.get_arr "s" bs))

(* Tracing *)

let test_tracing () =
  let (t, count) = Tracing.counting Tracer.nullTracer in
  ignore (Tracer.log t Tracer.Coq_debug "d");
  ignore (Tracer.log t Tracer.Coq_info "i");
  Alcotest.(check int) "debug and info not counted" 0 (count ());
  ignore (Tracer.log t Tracer.Coq_warning "w");
  ignore (Tracer.log t Tracer.Coq_error "e");
  Alcotest.(check int) "warnings and errors counted" 2 (count ())

(* Relfiles: add and find in an irmin store *)

let test_relfiles_roundtrip _ () =
  let path_db = Filename.temp_dir "lxr_test_relfiles" "" in
  let c = config ~path_db () in
  let fi : Filesupport.fileinformation =
    { fname = "dir/file"; fhash = "abcdef0123456789"; fsize = Conversion.i2n 30
    ; fowner = "1000"; fpermissions = Conversion.i2n 640; fmodified = "2026-10-05 12:00:00"
    ; fchecksum = "chk" } in
  let rel0 : Relfiles.relation = { rfi = fi; rfbs = [block 0 10; block ~aid:"aid2" 10 20] } in
  let%lwt db = Relfiles.new_map c in
  let%lwt db = match%lwt Relfiles.add fi.fhash rel0 db with
    | Ok db -> Lwt.return db
    | Error msg -> Alcotest.fail msg in
  let%lwt found = Relfiles.find fi.fhash db in
  let%lwt missing = Relfiles.find "0000000000000000" db in
  let%lwt hs = Relfiles.hashes db in
  Alcotest.(check (list string)) "hashes" [fi.fhash] hs;
  let%lwt () = Relfiles.close_map db in
  ignore (Sys.command (Filename.quote_command "rm" ["-rf"; path_db]));
  Alcotest.(check bool) "unknown hash" true (Option.is_none missing);
  match found with
  | None -> Alcotest.fail "relation not found"
  | Some r ->
    Alcotest.(check string) "fname" fi.fname r.rfi.fname;
    Alcotest.(check int) "fsize" 30 (Conversion.n2i r.rfi.fsize);
    Alcotest.(check string) "fchecksum" fi.fchecksum r.rfi.fchecksum;
    Alcotest.(check (list string)) "block aids" ["aid1"; "aid2"]
      (List.map (fun (b : Assembly.blockinformation) -> b.blockaid) r.rfbs);
    Alcotest.(check (list int)) "block sizes" [10; 20]
      (List.map (fun (b : Assembly.blockinformation) -> Conversion.n2i b.blocksize) r.rfbs);
    Lwt.return ()

(* Cli: range of -n *)

let test_nchunks_spec () =
  Alcotest.(check (pair int int)) "bounds" (16, 256) (Cli.min_nchunks, Cli.max_nchunks);
  let parse n =
    let r = ref 0 in
    match Arg.parse_argv ~current:(ref 0) [| "prog"; "-n"; n |] [("-n", Cli.nchunks_spec r, "")] ignore "" with
    | () -> Some !r
    | exception Arg.Bad _ -> None in
  Alcotest.(check (list (option int))) "accepted and rejected"
    [None; None; Some 16; Some 144; Some 256; None]
    (List.map parse ["-1"; "15"; "16"; "144"; "256"; "257"])

(* Runners *)

(* Processor.read_block: a file that shrank since its blocks were planned
   must not be stored as a full block *)
let test_read_block () =
  let fn = Filename.temp_file "lxr_read_block" ".bin" in
  Out_channel.with_open_bin fn (fun oc -> output_string oc "0123456789");
  let read sz =
    match Cstdio.fopen fn Cstdio.read_mode with
    | None -> Alcotest.fail "fopen"
    | Some fptr ->
      let r = Processor.read_block fptr (block 0 sz) in
      ignore (Cstdio.fclose fptr);
      Option.map (fun b -> Conversion.n2i (Cstdio.BufferPlain.buffer_len b)) r in
  Alcotest.(check (option int)) "complete block" (Some 10) (read 10);
  Alcotest.(check (option int)) "short read" None (read 100);
  Sys.remove fn

(* Distribution: the FS sink and the retry scheduler *)

let rec mkdir_p d = if not (Sys.file_exists d) then (mkdir_p (Filename.dirname d); Sys.mkdir d 0o755)
let write_file fn n =
  mkdir_p (Filename.dirname fn);
  Out_channel.with_open_bin fn (fun oc -> output_string oc (String.make n 'x'))

let fs_sink local base =
  let smap = List.fold_left (fun acc (k, v) -> Distribution.SMap.add k v acc) Distribution.SMap.empty
      [("name", "t"); ("user", "*"); ("basepath", base)] in
  match Distribution.FSSink.init { (config ()) with path_chunks = local } smap with
  | Some s -> s
  | None -> Alcotest.fail "FSSink.init"

let copy_result = Alcotest.testable (fun ppf r -> Format.pp_print_string ppf (match r with
    | Distribution.Copied -> "Copied" | Present -> "Present"
    | Retry c -> "Retry " ^ string_of_int (Conversion.z2i c)
    | Failed c -> "Failed " ^ string_of_int (Conversion.z2i c))) (=)
let failed c = Distribution.Failed (Conversion.i2z c)

let test_fssink () =
  let open Alcotest in
  let local = Filename.temp_dir "lxr_local" "" and local2 = Filename.temp_dir "lxr_local2" ""
  and base = Filename.temp_dir "lxr_sink" "" in
  let k = "ab/cd/chunk1.lxr" and short = "ab/ce/short.lxr" in
  write_file (Filename.concat local k) 262144;
  write_file (Filename.concat local short) 100;
  let s = fs_sink local base in
  let put k = snd (Distribution.FSSink.put k s) in
  check copy_result "put copies" Copied (put k);
  check copy_result "put again: present" Present (put k);
  check copy_result "short chunk is refused" (failed (-1003)) (put short);
  check bool "short chunk not copied" false (Sys.file_exists (Filename.concat base short));
  check copy_result "missing chunk is refused" (failed (-1003)) (put "ab/cd/missing.lxr");
  (* an interrupted copy left a short file on the sink: it is not "present", it is replaced *)
  let k3 = "ab/cf/chunk3.lxr" in
  write_file (Filename.concat local k3) 262144;
  write_file (Filename.concat base k3) 100;
  check copy_result "put replaces a partial copy" Copied (put k3);
  check int "partial copy replaced" 262144 (Unix.stat (Filename.concat base k3)).st_size;
  Sys.remove (Filename.concat base k3);
  write_file (Filename.concat base "ef/01/chunk2.lxr") 262144;
  let ls n = List.sort compare (snd (Distribution.FSSink.list_n (Conversion.i2n n) s)) in
  check (list string) "list_n all" ["ab/cd/chunk1.lxr"; "ef/01/chunk2.lxr"] (ls 5);
  check int "list_n 1" 1 (List.length (ls 1));
  check (list string) "list_n 0" [] (ls 0);
  let s2 = fs_sink local2 base in
  let get k = snd (Distribution.FSSink.get k (Filename.concat local2 k) s2) in
  check copy_result "get copies" Copied (get k);
  check bool "got the chunk" true (Sys.file_exists (Filename.concat local2 k));
  check copy_result "get again: present" Present (get k);
  write_file (Filename.concat base "ab/cd/bad.lxr") 100;
  check copy_result "get of a wrong size" (failed (-1003)) (get "ab/cd/bad.lxr");
  check bool "wrong size copy removed" false (Sys.file_exists (Filename.concat local2 "ab/cd/bad.lxr"));
  check copy_result "get of a missing chunk" (failed (-1005)) (get "ab/cd/nope.lxr");
  write_file (Filename.concat local2 "ef/01/chunk2.lxr") 100;
  check copy_result "get replaces a partial local chunk" Copied (get "ef/01/chunk2.lxr");
  check int "partial local chunk replaced" 262144 (Unix.stat (Filename.concat local2 "ef/01/chunk2.lxr")).st_size;
  let gone = Filename.concat base "gone" in
  check copy_result "missing sink directory" (failed (-1001)) (snd (Distribution.FSSink.put k (fs_sink local gone)));
  check copy_result "get: a local chunk needs no sink" Present (snd (Distribution.FSSink.get k (Filename.concat local k) (fs_sink local gone)));
  (* restore: every chunk from one sink is enough *)
  let fin s k r : _ Distribution.final = { f_sink = s; f_key = k; f_attempts = S O; f_result = r } in
  let fs = [fin 1 "a" (failed (-1001)); fin 2 "a" Copied; fin 1 "b" Present] in
  check bool "restore ok with one dead sink" true (Distribution.restore_ok ["a"; "b"] fs);
  check bool "restore not ok without c" false (Distribution.restore_ok ["a"; "b"; "c"] fs);
  (* the keys are the layout of chunk_identifier_path *)
  let c = { (config ()) with path_chunks = local } in
  let n16 = Nchunks.from_int 16 in
  check (list string) "chunk keys match chunk_identifier_path"
    (List.map (fun i -> Assembly.chunk_identifier_path c "aid123" (Conversion.i2p i)) (List.init 16 (fun i -> i + 1))
     |> List.sort compare)
    (List.map (Filename.concat local) (Distribution.enumerate_chunk_keys c "aid123" n16) |> List.sort compare)

(* a fake world: the clock in ms, every copy takes 1 ms; script key attempt -> result *)
let fake_run pol script plan =
  let calls = Hashtbl.create 8 in
  let copy t _s k =
    let a = 1 + Option.value ~default:0 (Hashtbl.find_opt calls k) in
    Hashtbl.replace calls k a;
    (t + 1, script k a) in
  let now t = (t, Conversion.i2n t) in
  let sleep_until t due = let t' = max t (Conversion.n2i due) in (t', Conversion.i2n t') in
  let ((_, finals), log) = Distribution.run_plan (fun _ -> pol) copy now sleep_until 0 plan in
  (finals, log)

let policy ~attempts ~deadline : Distribution.retrypolicy =
  { max_attempts = Sinkconfig.nat_of_int attempts; base_delay_ms = Conversion.i2n 10;
    max_delay_ms = Conversion.i2n 40; deadline_ms = Conversion.i2n deadline }

let int_of_nat = Sinkconfig.int_of_nat

let test_scheduler () =
  let open Alcotest in
  let retry = Distribution.Retry (Conversion.i2z 503) in
  let script k a = match k with
    | "a" -> if a <= 2 then retry else Distribution.Copied
    | "b" -> retry
    | "c" -> failed 403
    | _ -> Distribution.Present in
  let outcome (finals, _) = List.map (fun (f : _ Distribution.final) -> (f.f_key, int_of_nat f.f_attempts, f.f_result)) finals
                            |> List.sort compare in
  let res = testable (fun ppf _ -> Format.pp_print_string ppf "<results>") (=) in
  let plan = [("s1", ["a"; "b"]); ("s2", ["c"; "d"])] in
  let r = fake_run (policy ~attempts:5 ~deadline:100000) script plan in
  check res "attempts and results"
    [("a", 3, Distribution.Copied); ("b", 5, failed 503); ("c", 1, failed 403); ("d", 1, Distribution.Present)]
    (outcome r);
  check bool "not ok" false (Distribution.distribution_ok (fst r));
  check bool "ok without b and c" true
    (Distribution.distribution_ok (fst (fake_run (policy ~attempts:5 ~deadline:100000) script [("s1", ["a"; "d"])])));
  (* attempt 1 at 0 ms, attempt 2 at 11 ms; the next one would be due at 32 ms, after the deadline of 25 ms *)
  let r = fake_run (policy ~attempts:5 ~deadline:25) script [("s1", ["b"])] in
  check res "deadline stops retries" [("b", 2, failed 503)] (outcome r);
  check bool "no attempt after the deadline" true
    (List.for_all (fun (v : _ Distribution.event) ->
         Conversion.n2i v.v_start <= Conversion.n2i v.v_first + 25) (snd r));
  check int "max_attempts 0 still tries once" 1
    (match outcome (fake_run (policy ~attempts:0 ~deadline:100000) script [("s1", ["b"])]) with
     | [(_, n, _)] -> n | _ -> -1)

(* the record of a distribution *)

let test_sink_names () =
  let sink name = Printf.sprintf {|{ "type": "FS", "name": "%s", "credentials": { "user": "*" }, "access": { "basepath": "/tmp" } }|} name in
  let j = Yojson.Basic.from_string (Printf.sprintf {|{ "sinks": [ %s, %s, %s ] }|} (sink "a") (sink "b") (sink "a")) in
  Alcotest.(check (list string)) "a name used twice is invalid"
    ["FS"; "FS"; "none"] (Sinkconfig.from_json_sinks ~insecure:false (config ()) j |> kinds)

let test_chunk_record () =
  let open Alcotest in
  let dir = Filename.temp_dir "lxr_record" "" in
  let size = Conversion.n2i Distribution.chunk_size in
  (* binary content: the hashes must cover the bytes after a NUL *)
  let data = String.init size (fun i -> if i = size - 1 then 'x' else '\000') in
  write_file (Filename.concat dir "aa/bb/k1.lxr") 0;
  Out_channel.with_open_bin (Filename.concat dir "aa/bb/k1.lxr") (fun oc -> output_string oc data);
  write_file (Filename.concat dir "aa/bb/k2.lxr") 10;
  let keys = ["aa/bb/k1.lxr"; "aa/bb/k2.lxr"] in
  let describe copied = Relchunks.describe ~chunkpath:dir ~stored:"t1" keys ~copied in
  let r = describe ["s1", "aa/bb/k1.lxr"] in
  let c1 = List.hd r and c2 = List.nth r 1 in
  check string "chunk hash" (Elykseer_crypto.Sha3_256.file (Filename.concat dir "aa/bb/k1.lxr")) c1.sha3;
  check int "segments" (size / Relchunks.segment_size) (List.length c1.segments);
  check bool "the last segment differs from the first" true (List.hd c1.segments <> List.nth c1.segments 15);
  check string "no hash of a partial chunk" "" c2.sha3;
  check (list string) "copies" ["s1"] (Relchunks.sinks_of "aa/bb/k1.lxr" r);
  check (list string) "no copy" [] (Relchunks.sinks_of "aa/bb/k2.lxr" r);
  let m, conflicts = Relchunks.merge r (describe ["s1", "aa/bb/k1.lxr"; "s2", "aa/bb/k1.lxr"]) in
  check (list string) "copies add up" ["s1"; "s2"] (Relchunks.sinks_of "aa/bb/k1.lxr" m);
  check (list string) "no conflict" [] conflicts;
  let other = List.map (fun (c : Relchunks.chunk) ->
      if c.cid = 1 then { c with sha3 = "other"; copies = [ { sink = "s3"; stored = "t2" } ] } else c) r in
  let m', conflicts = Relchunks.merge m other in
  check (list string) "a changed chunk is a conflict" ["aa/bb/k1.lxr"] conflicts;
  check bool "and keeps the record" true (m' = m)

(* checking the sinks *)

let test_probe_lines () =
  let open Alcotest in
  let key = Distribution.chunk_key_of_cid (Elykseer_crypto.Sha3_256.string "some chunk") in
  check bool "a chunk key" true (Probeio.valid_key key);
  List.iter (fun k -> check bool k false (Probeio.valid_key k))
    [ ""; "ab/cd/x.lxr"; "../" ^ String.sub key 3 71; "/etc/passwd";
      "../../" ^ String.sub key 6 64 ^ ".lxr"; key ^ "x" ];
  List.iter (fun mode ->
      let r = { Probeio.sink = "s"; key; mode; tagkey = "" } in
      check bool ("request " ^ Probeio.mode_name mode) true
        (Probeio.request_of_line (Probeio.request_to_line r) = Ok r))
    [ Distribution.ProbeExists; ProbeRange (Conversion.i2n 15, "h"); ProbeFull "h" ];
  let r = { Probeio.sink = "s"; key; mode = Distribution.ProbeFull ""; tagkey = String.make 64 'a' } in
  check bool "request against tags" true (Probeio.request_of_line (Probeio.request_to_line r) = Ok r);
  check bool "not a tag key" true
    (Result.is_error (Probeio.request_of_line (Probeio.request_to_line { r with tagkey = "aa" })));
  let line mode segment = Printf.sprintf {|{"sink":"s","key":"%s","mode":"%s","segment":%d,"sha3":"h"}|} key mode segment in
  List.iter (fun l -> check bool l true (Result.is_error (Probeio.request_of_line l)))
    [ line "range" 16; line "range" (-1); line "all" 0; "{}"; "[]"; "not json";
      Printf.sprintf {|{"sink":"s","key":"%s","mode":"full"}|} key ];
  List.iter (fun result ->
      let r = { Probeio.rsink = "s"; rkey = key; result; lat_us = 1; us = 2; bytes = 3 } in
      check bool ("result " ^ Probeio.result_name result) true
        (Probeio.response_of_line (Probeio.response_to_line r) = Some r))
    [ Distribution.Healthy; Lost; WrongSize; Damaged; NoAnswer (Conversion.i2z 503) ];
  check bool "no result" true (Probeio.response_of_line "fopen error" = None)

let test_probe () =
  let open Alcotest in
  let name = Probeio.result_name in
  let reads = ref [] in
  let hash offset len = reads := (Conversion.n2i offset, Conversion.n2i len) :: !reads; Distribution.Found "h" in
  let full = Distribution.Found Distribution.chunk_size in
  let probe size mode = name (Distribution.probe size hash mode) in
  check string "size only" "ok" (probe full Distribution.ProbeExists);
  check string "short" "wrong-size" (probe (Distribution.Found (Conversion.i2n 10)) (Distribution.ProbeFull "h"));
  check string "missing" "missing" (probe Distribution.Missing (Distribution.ProbeFull "h"));
  check (list (pair int int)) "nothing read so far" [] !reads;
  check string "segment" "ok" (probe full (Distribution.ProbeRange (Conversion.i2n 2, "h")));
  check string "differs" "corrupt" (probe full (Distribution.ProbeFull "other"));
  check (list (pair int int)) "ranges read" [(0, 262144); (32768, 16384)] !reads

let test_select () =
  let open Alcotest in
  let cand ?(hashed = true) ?(damaged = false) ?(sampled = 0) ?(full = 0) i =
    { Distribution.c_id = Conversion.i2n i; c_hashed = hashed; c_damaged = damaged;
      c_sampled = Conversion.i2n sampled; c_full = Conversion.i2n full; c_lot = Conversion.i2n (100 - i) } in
  let select full sample cs =
    List.map (fun ((c : Distribution.candidate), d) ->
        (Conversion.n2i c.c_id, match d with Distribution.ByExists -> "exists" | ByRange -> "range" | ByFull -> "full"))
      (Distribution.select (Conversion.i2n full) (Conversion.i2n sample) cs)
    |> List.sort compare in
  let res = list (pair int string) in
  let cs = [ cand 1 ~sampled:5; cand 2 ~sampled:3; cand 3; cand 4 ~hashed:false; cand 5 ~damaged:true ~sampled:9 ] in
  check res "nothing sampled: only the damaged copy is read"
    [1, "exists"; 2, "exists"; 3, "exists"; 4, "exists"; 5, "full"] (select 0 0 cs);
  (* a quarter of the 4 copies with hashes is 1, the longest unread; one more is drawn by lot *)
  check res "longest unread first, one more by lot"
    [1, "exists"; 2, "range"; 3, "range"; 4, "exists"; 5, "full"] (select 0 250000 cs);
  check res "everything in full"
    [1, "full"; 2, "full"; 3, "full"; 4, "exists"; 5, "full"] (select 1000000 100000 cs);
  let many = List.init 100 (fun i -> cand i ~sampled:(i + 1)) in
  let ranged = List.filter (fun (_, d) -> d = "range") (select 0 100000 many) in
  check int "a tenth, and a tenth of that by lot" 11 (List.length ranged);
  check bool "the longest unread are among them" true
    (List.for_all (fun i -> List.mem_assoc i ranged) (List.init 10 Fun.id))

(* sourcing *)

let stats ?(lat = 0) ?(bw = 0) ?(samples = 0) ?(consec = 0) ?(recent = []) () =
  let n = Conversion.i2n in
  { Distribution.st_lat_us = n lat; st_bw = n bw; st_samples = n samples; st_ok = n samples;
    st_failed = n consec; st_consec = n consec; st_recent = List.map n recent }

(* measured well enough that the prior hardly counts *)
let source ?(lat = 1000) ?(bw = 100_000_000) ?(samples = 1000) ?(consec = 0) ?(egress = 0) ?(age = 0) ?recent name =
  { Distribution.src_name = name; src_prior_lat_us = Conversion.i2n lat; src_prior_bw = Conversion.i2n bw;
    src_egress = Conversion.i2n egress; src_get = Conversion.i2n 0;
    src_stats = stats ~lat ~bw ~samples ~consec ?recent (); src_age_s = Conversion.i2n age }

let todo ?(holders = ["a"; "b"]) n = List.init n (fun i -> (Printf.sprintf "k%d" i, holders))

(* how many chunks every source got *)
let shares ?(time_value = 3600) ?(explore = false) ?(lot = 999_999) sources chunks =
  let a = Distribution.assign (Conversion.i2n time_value) explore (fun _ -> Conversion.i2n lot) sources chunks in
  List.map (fun (s : Distribution.source) ->
      List.length (List.filter (fun (_, n) -> n = Some s.src_name) a)) sources

let test_assign () =
  let open Alcotest in
  let check = check (list int) in
  let n16 = todo 16 in
  (* "a" is three times as fast *)
  check "the faster source gets more" [12; 4]
    (shares [ source ~lat:0 ~bw:300_000_000 "a"; source ~lat:0 ~bw:100_000_000 "b" ] n16);
  (* 0.09 per GB is about 0.085 s per chunk at the default time value *)
  let priced = [ source ~egress:90_000 "a"; source "b" ] in
  check "the free source wins" [0; 16] (shares priced n16);
  check "unless cost is ignored" [8; 8] (shares ~time_value:0 priced n16);
  check "only holders" [0; 4] (shares [ source "a"; source "b" ] (todo ~holders:["b"; "x"] 4));
  check "no holder" [0] (shares [ source "a" ] (todo ~holders:["x"] 4));
  let slow = source ~lat:1_000_000 ~samples:1 "b" in
  check "without exploring the slow source is left alone" [16; 0] (shares [ source "a"; slow ] n16);
  check "exploring: until it has 3 samples" [14; 2] (shares ~explore:true [ source "a"; slow ] n16);
  check "exploring: sometimes not the best" [0; 16]
    (shares ~explore:true ~lot:0 [ source "a"; source ~lat:1_000_000 "b" ] n16);
  check "an open breaker is skipped" [0; 16] (shares [ source ~consec:3 "a"; source "b" ] n16);
  check "later it gets one chunk" [1; 15]
    (shares [ source ~consec:3 ~age:301 "a"; source ~lat:1_000_000 "b" ] n16);
  check "the only holder is used anyway" [4] (shares [ source ~consec:9 "a" ] (todo ~holders:["a"] 4))

let measurement ?(sink = "a") ?(lat = 0) us result =
  { Distribution.m_sink = sink; m_result = result; m_us = Conversion.i2n us; m_lat_us = Conversion.i2n lat }

let test_statistics () =
  let open Alcotest in
  let n = Conversion.n2i in
  let s = Distribution.observe Distribution.no_stats (measurement ~lat:1000 2000 Distribution.Copied) in
  check int "the first sample replaces" 1000 (n s.st_lat_us);
  check int "bytes per second after the first byte" 262_144_000 (n s.st_bw);
  let s = Distribution.observe s (measurement ~lat:6000 7000 Distribution.Copied) in
  check int "then alpha is 0.2" 2000 (n s.st_lat_us);
  check bool "present is no measurement" true (Distribution.observe s (measurement 1 Distribution.Present) = s);
  let failed s = Distribution.observe s (measurement 1 (Distribution.Failed (Conversion.i2z 1))) in
  let f = failed (failed (failed s)) in
  let gate age s = Distribution.breaker (Conversion.i2n age) s in
  check bool "closed after two failures" true (gate 0 (failed (failed s)) = Distribution.Closed);
  check bool "open after three" true (gate 0 f = Distribution.Open);
  check bool "half open after the back-off" true (gate 300 f = Distribution.HalfOpen);
  check int "a success closes it" 0 (n (Distribution.observe f (measurement 1 Distribution.Copied)).st_consec);
  check int "old samples count less" 25 (n (Distribution.aged (Conversion.i2n (2 * 604800)) (stats ~samples:100 ())).st_samples)

(* sink "a" fails every chunk, "b" delivers all but "k0" *)
let test_fetch () =
  let open Alcotest in
  let rounds = ref 0 in
  let round _hedges plan =
    incr rounds;
    let results = List.concat_map (fun (sink, keys) ->
        List.map (fun k ->
            let ok = sink = "b" && k <> "k0" in
            { Distribution.f_sink = sink; f_key = k; f_attempts = O;
              f_result = if ok then Distribution.Copied else Distribution.Failed (Conversion.i2z 1) }) keys)
        plan in
    results, List.map (fun (f : _ Distribution.final) -> measurement ~sink:f.f_sink 1000 f.f_result) results in
  let chunks = todo 16 in
  let results, _ =
    Distribution.fetch Fun.id round ["a"; "b"] (Conversion.i2n 0) false (fun _ -> Conversion.i2n 0)
      (S (Distribution.weight chunks)) [ source "a"; source "b" ] chunks [] [] in
  List.iter (fun (k, _) -> check bool k (k <> "k0") (Distribution.restore_ok [k] results)) chunks;
  check (list string) "k0 was tried on both sinks" ["a"; "b"]
    (List.filter_map (fun (f : _ Distribution.final) -> if f.f_key = "k0" then Some f.f_sink else None) results
     |> List.sort compare);
  check bool "it ends" true (!rounds <= 3)

let test_p95 () =
  let open Alcotest in
  let n = Conversion.n2i in
  let p95 l = Option.map n (Distribution.p95 (stats ~recent:l ())) in
  check (option int) "unknown below 5 transfers" None (p95 [1; 2; 3; 4]);
  check (option int) "the largest of few" (Some 9) (p95 [3; 9; 1; 4; 2]);
  check (option int) "the second largest of 20" (Some 19) (p95 (List.init 20 (fun i -> i + 1)));
  let s = List.fold_left (fun s i -> Distribution.observe s (measurement (1000 + i) Distribution.Copied))
      Distribution.no_stats (List.init 30 Fun.id) in
  check int "the last 20 are kept" 20 (List.length s.st_recent);
  check int "newest first" 1029 (n (List.hd s.st_recent));
  let given_up us = measurement us (Distribution.Failed Distribution.hedged_out) in
  let before = stats ~lat:10 ~bw:100_000_000 ~samples:9 () in
  let slow = Distribution.observe before (given_up 1_000_000) in
  check bool "an abandoned transfer lowers the speed" true (n slow.st_bw < n before.st_bw);
  check (pair int int) "and is no failure" (0, 0) (n slow.st_failed, n slow.st_consec);
  let quick = Distribution.observe before (given_up 1) in
  check int "it never raises the speed" (n before.st_bw) (n quick.st_bw)

let test_hedges () =
  let open Alcotest in
  let recent = [ 100; 200; 300; 400; 500 ] in
  let hedges sources chunks =
    let a = Distribution.assign (Conversion.i2n 3600) false (fun _ -> Conversion.i2n 0) sources chunks in
    List.map (fun (h : Distribution.hedge) -> (h.h_sink, Conversion.n2i h.h_after_us, h.h_backup))
      (Distribution.hedges (Conversion.i2n 3600) sources a)
    |> List.sort_uniq compare in
  let triple = list (triple string int string) in
  check triple "after twice the p95 of the assigned one" [ "a", 1000, "b" ]
    (hedges [ source ~recent "a"; source ~lat:1_000_000 "b" ] (todo 4));
  check triple "none without measurements" [] (hedges [ source "a"; source "b" ] (todo 4));
  check triple "none without another holder" [] (hedges [ source ~recent "a" ] (todo ~holders:["a"] 4));
  check triple "none to a source with an open breaker" []
    (hedges [ source ~recent "a"; source ~consec:3 "b" ] (todo 4))

(* a transfer that waits until it is done or cancelled *)
let transfer seconds result () =
  let until = Unix.gettimeofday () +. seconds in
  let rec wait () =
    if Elykseer_base.Curlio.cancelled () then "aborted"
    else if Unix.gettimeofday () >= until then result
    else (Unix.sleepf 0.002; wait ()) in
  wait ()

let test_race () =
  let open Alcotest in
  let race f g =
    Elykseer_base.Parallel.race 20_000 (String.starts_with ~prefix:"ok") (fun _ -> "cancelled") f g in
  let check = check (pair string (option string)) in
  check "a fast transfer runs alone" ("ok f", None) (race (transfer 0. "ok f") (transfer 0. "ok g"));
  check "a fast failure too" ("failed f", None) (race (transfer 0. "failed f") (transfer 0. "ok g"));
  check "the second one wins and cancels the first" ("cancelled", Some "ok g")
    (race (transfer 30. "ok f") (transfer 0.01 "ok g"));
  check "the first one wins and cancels the second" ("ok f", Some "cancelled")
    (race (transfer 0.1 "ok f") (transfer 30. "ok g"));
  check "a failing second one cancels nothing" ("ok f", Some "failed g")
    (race (transfer 0.1 "ok f") (transfer 0. "failed g"));
  check_raises "an exception comes through" Exit (fun () -> ignore (race (fun () -> raise Exit) (transfer 0. "ok g")))

let test_object_results () =
  let open Alcotest in
  let z = Conversion.i2z in
  let kind = function
    | Distribution.Copied -> "ok" | Distribution.Present -> "present"
    | Distribution.Retry _ -> "retry" | Distribution.Failed _ -> "failed" in
  let check name f cases =
    List.iter (fun (code, expected) -> check string (Printf.sprintf "%s %d" name code) expected (kind (f (z code)))) cases in
  check "http" Distribution.s3_result [ 200, "ok"; 207, "ok"; 404, "failed"; 503, "retry"; 429, "retry"; -7, "retry" ];
  check "curl" Distribution.curl_result [ 200, "ok"; -7, "retry"; -28, "retry"; -60, "failed"; -67, "failed"; -78, "failed" ];
  check "rclone" Distribution.rclone_result [ 0, "ok"; 1, "retry"; 3, "failed"; 4, "failed"; 5, "retry"; 127, "failed" ];
  List.iter (fun (name, absent, code) -> Alcotest.(check bool) name true (absent (z code)))
    [ "http 404", Distribution.http_absent, 404; "curl 78", Distribution.curl_absent, -78;
      "no message", Distribution.curl_absent, 404; "rclone 3", Distribution.rclone_absent, 3;
      "rclone 4", Distribution.rclone_absent, 4 ]

let test_new_sink_config () =
  let open Alcotest in
  let parse ?(insecure = false) ty cs ac =
    let j = Yojson.Basic.from_string (Printf.sprintf
      {|{ "sinks": [ { "type": "%s", "name": "s", "credentials": { %s }, "access": { %s } } ] }|} ty cs ac) in
    match Sinkconfig.from_json_sinks ~insecure (config ()) j with [ s ] -> s | _ -> None in
  let kind ?insecure ty cs ac = Option.fold ~none:"none" ~some:Sinkconfig.kind (parse ?insecure ty cs ac) in
  let user = {|"user": "u", "password": "p"|} and host = {|"host": "h.example.com"|} in
  let accepted ty cs ac = check string (ty ^ " " ^ ac) ty (kind ty cs ac) in
  let refused ?(why = "") ty cs ac = check string (why ^ " " ^ ty ^ " " ^ cs ^ " " ^ ac) "none" (kind ty cs ac) in
  accepted "WebDAV" user host;
  accepted "SFTP" {|"user": "u"|} (host ^ {|, "basepath": "/data"|});
  accepted "rclone" "" {|"remote": "drive", "path": "lxr"|};
  accepted "IMAP" user host;
  refused ~why:"clear text" "WebDAV" user (host ^ {|, "protocol": "http"|});
  refused ~why:"clear text" "IMAP" user (host ^ {|, "protocol": "imap"|});
  check string "unless insecure" "IMAP" (kind ~insecure:true "IMAP" user (host ^ {|, "protocol": "imap"|}));
  refused ~why:"no password" "WebDAV" {|"user": "u"|} host;
  refused ~why:"unset variable" "SFTP" {|"user": "u", "password-env": "LXR_TEST_SECRET_UNSET"|} (host ^ {|, "basepath": "/d"|});
  refused ~why:"relative path" "SFTP" {|"user": "u"|} (host ^ {|, "basepath": "data"|});
  refused ~why:"quote in a path" "SFTP" {|"user": "u"|} (host ^ {|, "basepath": "/a\" b"|});
  refused ~why:"command in a path" "SFTP" {|"user": "u"|} (host ^ {|, "basepath": "/a\nrm x"|});
  refused ~why:"option as host" "SFTP" {|"user": "u"|} {|"host": "-oProxyCommand=x", "basepath": "/d"|};
  refused ~why:"host with a path" "WebDAV" user {|"host": "h/..@evil"|};
  refused ~why:"option as remote" "rclone" "" {|"remote": "--config=x"|};
  refused ~why:"bracket in a prefix" "IMAP" user (host ^ {|, "prefix": "a]b"|});
  refused ~why:"quote in a mailbox" "IMAP" user (host ^ {|, "mailbox": "a\"b"|});
  (match parse "SFTP" {|"user": "u"|} (host ^ {|, "basepath": "/d/"|}) with
   | Some (Distribution.SFTP s) ->
     check string "the host key is checked" ".ssh/known_hosts"
       (let p = s.connection.sftpknownhosts in String.sub p (String.length p - 16) 16);
     check string "no trailing slash" "/d" s.connection.sftpbase
   | _ -> fail "not an SFTP sink");
  check bool "an inline password is a secret" true
    (Sinkconfig.has_inline_secrets (Yojson.Basic.from_string {|{ "sinks": [ { "credentials": { "password": "p" } } ] }|}))

(* repair: only with a good local chunk, and a good copy stays *)
let test_repair () =
  let open Alcotest in
  let base = Filename.temp_dir "lxr_repair_sink" "" and local = Filename.temp_dir "lxr_repair_local" "" in
  let s = Distribution.FS (fs_sink local base) in
  let k = "ab/cd/chunk.lxr" in
  ignore (Sys.command (Filename.quote_command "mkdir" ["-p"; Filename.concat local "ab/cd"; Filename.concat base "ab/cd"]));
  write_file (Filename.concat local k) 262144;
  let hash = Elykseer_crypto.Sha3_256.file (Filename.concat local k) in
  let repair ?(expected = hash) () = Distribution.repair_copy (fun _ -> expected) (fun _ -> "") s k in
  let remote () = Filename.concat base k in
  check copy_result "a missing copy is written" Distribution.Copied (repair ());
  check copy_result "a good one stays" Distribution.Present (repair ());
  Out_channel.with_open_gen [Open_wronly; Open_binary] 0o600 (remote ()) (fun oc -> seek_out oc 7; output_string oc "damaged");
  check copy_result "without a recorded hash nothing happens" (Distribution.Failed Distribution.bad_hash) (repair ~expected:"" ());
  check copy_result "nor with a local chunk that differs" (Distribution.Failed Distribution.bad_hash) (repair ~expected:"00" ());
  check bool "the damaged copy is still there" true (Elykseer_crypto.Sha3_256.file (remote ()) <> hash);
  check copy_result "a corrupt copy is replaced" Distribution.Copied (repair ());
  check string "by the recorded chunk" hash (Elykseer_crypto.Sha3_256.file (remote ()));
  check copy_result "remove" Distribution.Copied (Distribution.sink_remove s k);
  check copy_result "remove what is not there" Distribution.Present (Distribution.sink_remove s k)

(* tags: the format, and what they find without a record *)
let test_tags () =
  let open Alcotest in
  let base = Filename.temp_dir "lxr_tag_sink" "" and local = Filename.temp_dir "lxr_tag_local" "" in
  let s = Distribution.FS (fs_sink local base) in
  let k = "ab/cd/chunk.lxr" in
  mkdir_p (Filename.concat local "ab/cd");
  Out_channel.with_open_bin (Filename.concat local k) (fun oc ->
      output_string oc (String.init 262144 (fun i -> Char.chr (i mod 256))));
  (* the expected values are computed with hmac and hashlib of Python *)
  let key = Distribution.chunk_tag_key (String.make 64 'a') k in
  check string "tag key" "5d25cb454e9db2366e3ab99e965caf6713bbc9049d342ab361007a64bb3729fb" key;
  let put ?(sha3 = "") () = Distribution.put_tagged (fun _ -> key) (fun _ -> sha3) s k in
  check copy_result "put" Distribution.Copied (put ());
  let tagfile = Filename.concat base (k ^ ".tag") in
  let tags = In_channel.with_open_bin tagfile In_channel.input_all in
  check int "17 tags" 1088 (String.length tags);
  check string "of the chunk" "f572bea18d4b5d44332374aa79ab15516886626ca66c53dae1b87084147f744e" (String.sub tags 0 64);
  check string "of its last segment" "6667cf66a87c290b9a5f1c50d8086875bd61463bcb2231a6ff9e5b513f96b2fe" (String.sub tags 1024 64);
  check (list string) "tags are no chunks" [k] (snd (Distribution.FSSink.list_n (Conversion.i2n 9) (fs_sink local base)));
  let probe ?(key = key) segment =
    let tmp = Filename.concat local "tags.tmp" in
    let result, compared =
      Distribution.probe_tagged (Distribution.sink_size s k) (fun () -> Distribution.get_tags s k tmp)
        (Distribution.sink_digest s k key) segment in
    (Probeio.result_name result, compared) in
  let verdict = pair string bool in
  let whole = None and last = Some (Conversion.i2n 15) in
  check verdict "healthy in full" ("ok", true) (probe whole);
  check verdict "and by segment" ("ok", true) (probe last);
  check verdict "another key" ("corrupt", true) (probe ~key:(Distribution.chunk_tag_key "other" k) whole);
  let get () =
    let into = Filename.temp_dir "lxr_tag_got" "" in
    let t = Distribution.FS (fs_sink into base) in
    Distribution.get_verified "t" (fun _ -> "") (fun _ -> key) t k in
  check copy_result "get without a record" Distribution.Copied (get ());
  Out_channel.with_open_gen [Open_wronly; Open_binary] 0o600 (Filename.concat base k)
    (fun oc -> seek_out oc (262144 - 7); output_string oc "damaged");
  check verdict "damage is found in full" ("corrupt", true) (probe whole);
  check verdict "and in its segment" ("corrupt", true) (probe last);
  check verdict "not in another one" ("ok", true) (probe (Some (Conversion.i2n 0)));
  check copy_result "a get refuses it" (Distribution.Failed Distribution.bad_hash) (get ());
  write_file tagfile 10;
  check verdict "tags of another size" ("corrupt", true) (probe whole);
  Sys.remove tagfile;
  check verdict "without tags only the size" ("ok", false) (probe whole);
  check copy_result "and a get takes it" Distribution.Copied (get ());
  (* a local chunk that differs from the record must not be vouched for *)
  check copy_result "put" Distribution.Present (put ~sha3:"00" ());
  check bool "no tags" false (Sys.file_exists tagfile)

(* challenges: the format, what the responder answers, and that a number is not reused *)
let test_challenges () =
  let open Alcotest in
  let base = Filename.temp_dir "lxr_chal_sink" "" and local = Filename.temp_dir "lxr_chal_local" "" in
  let k = "ab/cd/chunk.lxr" and aid = String.make 64 'a' in
  List.iter (fun dir ->
      mkdir_p (Filename.concat dir "ab/cd");
      Out_channel.with_open_bin (Filename.concat dir k) (fun oc ->
          output_string oc (String.init 262144 (fun i -> Char.chr (i mod 256))))) [ base; local ];
  let sha3 = Elykseer_crypto.Sha3_256.string (In_channel.with_open_bin (Filename.concat local k) In_channel.input_all) in
  let record sha3 : Relchunks.chunk list =
    [ { cid = 1; key = k; sha3; segments = []; copies = []; last_challenge = 0; challenges = [] } ] in
  let add now = Relchunks.add_challenges ~aid ~chunkpath:local ~now in
  check int "none without a recorded hash" 0 (List.length (List.hd (add 1000 (record ""))).challenges);
  check int "none for a chunk that differs" 0 (List.length (List.hd (add 1000 (record "00"))).challenges);
  let full = add 1000 (record sha3) in
  let c = List.hd full in
  check int "all of them" 16 (List.length c.challenges);
  check int "numbered from the clock" 1015 c.last_challenge;
  let first, rest = Option.get (Relchunks.take_challenge k full) in
  check int "one is taken" 15 (List.length (List.hd rest).challenges);
  check int "topped up, after the last one even with an old clock" 1016 (List.hd (add 5 rest)).last_challenge;
  let key = Distribution.chunk_challenge_key aid k (string_of_int first.number) in
  check bool "not the tag key" true (key <> Distribution.chunk_tag_key aid k);
  let respond () =
    let size, mac = Distribution.respond (Distribution.FS (fs_sink local base)) k key in
    (* through the line format *)
    match Probeio.answer_of_line (Probeio.answer_to_line k (size, mac)) with
    | Some (_, (size, mac)) -> Probeio.result_name (Distribution.challenge_verdict size mac first.expected)
    | None -> "no answer" in
  check string "healthy" "ok" (respond ());
  Out_channel.with_open_gen [Open_wronly; Open_binary] 0o600 (Filename.concat base k)
    (fun oc -> seek_out oc 100000; output_string oc "damaged");
  check string "damaged" "corrupt" (respond ());
  write_file (Filename.concat base k) 10;
  check string "truncated" "wrong-size" (respond ());
  Sys.remove (Filename.concat base k);
  check string "gone" "missing" (respond ());
  let line k' key = Probeio.challenge_of_line (Probeio.challenge_to_line ~key:k' ~k:key) in
  let good = Distribution.chunk_key_of_cid (String.make 64 'b') in
  check bool "request" true (line good key = Ok (good, key));
  check bool "no path traversal" true (Result.is_error (line "../x" key));
  check bool "no empty key" true (Result.is_error (line good ""))

let test_sourcing_config () =
  let open Alcotest in
  let c = config () in
  let parse ?(top = "") extra =
    let j = Yojson.Basic.from_string (Printf.sprintf
      {|{ %s "sinks": [ { "type": "FS", "name": "s", "credentials": { "user": "*" }, "access": { "basepath": "/x" } %s } ] }|} top extra) in
    let sinks = List.filter_map Fun.id (Sinkconfig.from_json_sinks ~insecure:false c j) in
    Sinkconfig.sourcing j sinks, Sinkconfig.time_value j in
  let get extra = match fst (parse extra) with Ok [ "s", s ] -> s | _ -> fail ("not accepted: " ^ extra) in
  let d = get "" in
  check bool "both roles" true (d.may_put && d.may_get);
  check (pair int int) "defaults of FS" (100, 1_000_000_000) (d.prior_lat_us, d.prior_bw);
  let h = get {|, "roles": ["get"], "hints": { "latency_ms": 1.5, "bandwidth_mbps": 80 }|} in
  check bool "source only" true (h.may_get && not h.may_put);
  check (pair int int) "hints" (1500, 80_000_000) (h.prior_lat_us, h.prior_bw);
  List.iter (fun e -> check bool e true (Result.is_error (fst (parse e))))
    [ {|, "roles": []|}; {|, "roles": ["read"]|}; {|, "roles": "get"|};
      {|, "hints": { "bandwidth_mbps": 0 }|}; {|, "hints": { "latency_ms": -1 }|}; {|, "hints": 1|} ];
  check bool "default time value" true (snd (parse "") = Ok 3600);
  check bool "cost ignored" true (snd (parse ~top:{|"defaults": { "time-value": 0 },|} "") = Ok 0);
  check bool "not a number" true (Result.is_error (snd (parse ~top:{|"defaults": { "time-value": "1" },|} "")))

let test =
  let open Alcotest in
  "LXR Utils",
  [
    test_case "read_block short read" `Quick test_read_block;
    test_case "consolidate files" `Quick test_consolidate_files;
    test_case "fsutils" `Quick test_fsutils;
    test_case "cid subdir" `Quick test_mk_cid_subdir;
    test_case "S3 signing region" `Quick test_s3_region;
    test_case "sink configuration" `Quick test_sinkconfig;
    test_case "sinks.json example" `Quick test_sinks_example;
    test_case "unique sink names" `Quick test_sink_names;
    test_case "chunk record" `Quick test_chunk_record;
    test_case "relutils" `Quick test_relutils;
    test_case "counting tracer" `Quick test_tracing;
    test_case "nchunks range" `Quick test_nchunks_spec;
    test_case "FS sink put/get/list_n" `Quick test_fssink;
    test_case "retry scheduler" `Quick test_scheduler;
    test_case "probe requests and results" `Quick test_probe_lines;
    test_case "probe verdict" `Quick test_probe;
    test_case "selection of copies to check" `Quick test_select;
    test_case "choice of sources" `Quick test_assign;
    test_case "transfer statistics" `Quick test_statistics;
    test_case "fetch with fallback" `Quick test_fetch;
    test_case "sourcing configuration" `Quick test_sourcing_config;
    test_case "95th percentile and abandoned transfers" `Quick test_p95;
    test_case "second sources" `Quick test_hedges;
    test_case "racing transfers" `Quick test_race;
    test_case "results of object sinks" `Quick test_object_results;
    test_case "configuration of the other sinks" `Quick test_new_sink_config;
    test_case "repair of a copy" `Quick test_repair;
    test_case "tags next to the chunks" `Quick test_tags;
    test_case "challenges" `Quick test_challenges;
  ]

let test_relchunks_roundtrip _ () =
  let path_db = Filename.temp_dir "lxr_relchunks" "" in
  let%lwt db = Relchunks.new_map (config ~path_db ()) in
  let chunks : Relchunks.chunk list =
    [ { cid = 1; key = "aa/bb/k.lxr"; sha3 = "h"; segments = ["a"; "b"]; copies = [ { sink = "s1"; stored = "t" } ];
        last_challenge = 7; challenges = [ { number = 7; expected = "e" } ] } ] in
  let aid = "abcdef0123" in
  let%lwt none = Relchunks.find aid db in
  Alcotest.(check bool) "nothing recorded" true (none = Ok None);
  let%lwt added = Relchunks.add aid chunks db in
  Alcotest.(check bool) "stored" true (Result.is_ok added);
  let%lwt found = Relchunks.find aid db in
  Alcotest.(check bool) "found" true (found = Ok (Some chunks));
  let%lwt aids = Relchunks.aids db in
  Alcotest.(check (list string)) "assemblies" [aid] aids;
  Relchunks.close_map db

let test_relmetrics_roundtrip _ () =
  let path_db = Filename.temp_dir "lxr_relmetrics" "" in
  let%lwt db = Relmetrics.new_map (config ~path_db ()) in
  let checks : Relmetrics.check list =
    [ { key = "aa/bb/k.lxr"; sink = "s1"; result = "ok"; mode = "range"; checked = "t2"; sampled = "t2";
        full_checked = "t1"; verified_full = "" } ] in
  let aid = "abcdef0123" in
  let%lwt none = Relmetrics.find aid db in
  Alcotest.(check bool) "no checks" true (none = Ok []);
  let%lwt added = Relmetrics.add_all [(aid, checks)] db in
  Alcotest.(check bool) "stored" true (Result.is_ok added);
  let%lwt found = Relmetrics.find aid db in
  Alcotest.(check bool) "found" true (found = Ok checks);
  Relmetrics.close_map db

let test_transfers_roundtrip _ () =
  let path_db = Filename.temp_dir "lxr_transfers" "" in
  let%lwt db = Relmetrics.new_map (config ~path_db ()) in
  let entry = { Relmetrics.no_transfer with get = Some { Relmetrics.stats = stats ~lat:1 ~bw:2 ~samples:3 ~consec:4 ~recent:[7; 8] (); updated_s = 5 } } in
  let%lwt none = Relmetrics.find_transfer ~host:"h" "a/b" db in
  Alcotest.(check bool) "nothing measured" true (none = Ok Relmetrics.no_transfer);
  let%lwt added = Relmetrics.add_transfers ~host:"h" [ "a/b", entry ] db in
  Alcotest.(check bool) "stored" true (Result.is_ok added);
  let%lwt found = Relmetrics.find_transfer ~host:"h" "a/b" db in
  Alcotest.(check bool) "found" true (found = Ok entry);
  let%lwt other = Relmetrics.find_transfer ~host:"other" "a/b" db in
  Alcotest.(check bool) "per machine" true (other = Ok Relmetrics.no_transfer);
  Relmetrics.close_map db

(* a file name need not be UTF-8 *)
let test_relfiles_bytes _ () =
  let path_db = Filename.temp_dir "lxr_test_bytes" "" in
  let fi : Filesupport.fileinformation =
    { fname = "a\xffb"; fhash = "abcdef0123456789"; fsize = Conversion.i2n 1
    ; fowner = "0"; fpermissions = Conversion.i2n 600; fmodified = ""; fchecksum = "c" } in
  let%lwt db = Relfiles.new_map (config ~path_db ()) in
  let%lwt _ = Relfiles.add fi.fhash { rfi = fi; rfbs = [] } db in
  let%lwt found = Relfiles.find fi.fhash db in
  let%lwt () = Relfiles.close_map db in
  ignore (Sys.command (Filename.quote_command "rm" ["-rf"; path_db]));
  Alcotest.(check (option string)) "name" (Some fi.fname)
    (Option.map (fun (r : Relfiles.relation) -> r.rfi.fname) found);
  Lwt.return ()

(* a listing of a directory that cannot be read is no "not found": it is not written over,
   unless the run is told to repair, and each one is named *)
let test_listing_damaged _ () =
  let dir = Filename.temp_dir "lxr_test_damaged" "" in
  let path_db = Filename.concat dir "db" in
  let src = Filename.concat dir "src" in
  Sys.mkdir src 0o700;
  Out_channel.with_open_bin (Filename.concat src "f") (fun oc -> output_string oc "x");
  let%lwt db = Relfiles.new_map (config ~path_db ()) in
  let scan size =
    let s = Reldirs.new_scan () in
    Reldirs.saw_file s (Filename.concat src "f") ~size ~fchecksum:"c" ~fhash:"h"; s in
  let apply = function
    | Ok changes -> let%lwt r = Relfiles.add_all ~changes [] db in Alcotest.(check bool) "stored" true (Result.is_ok r); Lwt.return ()
    | Error msg -> Alcotest.fail msg in
  let%lwt first = Reldirs.changes (scan 1) db in
  let%lwt () = apply first in
  let dirname = Option.get (Reldirs.norm src) in
  let%lwt listed = Reldirs.find dirname db in
  Alcotest.(check (option (list string))) "listed" (Some ["f"])
    (Option.map (List.map (fun (e : Reldirs.entry) -> e.name)) listed);
  (* damage it: a value that is encrypted for this place, but is no listing *)
  let h = Metacrypt.name "dirs" (Elykseer_crypto.Sha3_256.string dirname) in
  let p = [!Relfiles.my_id; "dirs"; String.sub h 4 2; h] in
  let%lwt _ = Relfiles.add_all ~changes:[(p, Some (Metacrypt.seal p (`O ["version", `String "x"])))] [] db in
  let%lwt () = match%lwt Reldirs.find dirname db with
    | _ -> Alcotest.fail "a damaged listing was found"
    | exception Metacrypt.Unreadable _ -> Lwt.return () in
  let%lwt refused = Reldirs.changes (scan 2) db in
  (match refused with
   | Ok _ -> Alcotest.fail "a damaged listing was written over"
   | Error msg ->
     Alcotest.(check bool) "names the directory" true
       (Re.execp (Re.compile (Re.str dirname)) msg);
     Alcotest.(check bool) "says what to do" true (Re.execp (Re.compile (Re.str "--repair")) msg));
  let named = ref [] in
  let%lwt repaired = Reldirs.changes ~repair:true ~repaired:(fun m -> named := m :: !named) (scan 2) db in
  Alcotest.(check int) "one repaired, and named" 1 (List.length !named);
  let%lwt () = apply repaired in
  let%lwt after = Reldirs.find dirname db in
  Alcotest.(check (option (list int))) "listed again" (Some [2])
    (Option.map (List.map (fun (e : Reldirs.entry) -> e.size)) after);
  let%lwt () = Relfiles.close_map db in
  ignore (Sys.command (Filename.quote_command "rm" ["-rf"; dir]));
  Lwt.return ()

(* a snapshot keeps the state it named, also after git packed the repository *)
let test_snapshots _ () =
  let path_db = Filename.temp_dir "lxr_test_snapshot" "" in
  let c = config ~path_db () in
  let fi n : Filesupport.fileinformation =
    { fname = "f"; fhash = "abcdef0123456789"; fsize = Conversion.i2n n
    ; fowner = "0"; fpermissions = Conversion.i2n 600; fmodified = ""; fchecksum = "c" } in
  let store n db =
    let%lwt _ = Relfiles.add (fi n).fhash { rfi = fi n; rfbs = [] } db in
    let%lwt r = Relfiles.snapshot db in
    Alcotest.(check (result unit string)) "snapshot" (Ok ()) r;
    Lwt.return () in
  let size db which =
    match%lwt Relfiles.at_snapshot db which with
    | Error _ -> Lwt.return None
    | Ok view ->
      let%lwt r = Relfiles.find (fi 0).fhash view in
      Lwt.return (Option.map (fun (r : Relfiles.relation) -> Conversion.n2i r.rfi.fsize) r) in
  let check_all db =
    let%lwt names = Relfiles.snapshots db in
    Alcotest.(check int) "two snapshots" 2 (List.length names);
    let%lwt first = size db (List.hd names) in
    let%lwt full = size db ("snapshot/" ^ c.my_id ^ "/" ^ List.hd names) in
    let%lwt latest = size db "latest" in
    let%lwt unknown = size db "19700101T000000.000000Z" in
    let%lwt invalid = size db "../main" in
    Alcotest.(check (list (option int))) "states"
      [Some 1; Some 1; Some 2; None; None] [first; full; latest; unknown; invalid];
    Lwt.return () in
  let%lwt db = Relfiles.new_map c in
  let%lwt none = size db "latest" in
  Alcotest.(check (option int)) "no snapshot yet" None none;
  let%lwt () = store 1 db in
  let%lwt () = store 2 db in
  let%lwt () = check_all db in
  let%lwt () = Relfiles.close_map db in
  let git = Filename.quote_command "git" ["--git-dir=" ^ Filename.concat path_db ".git"; "gc"; "-q"] in
  let%lwt () =
    if Sys.command git <> 0 then Lwt.return () else
      let%lwt db = Relfiles.new_map c in
      let%lwt () = check_all db in
      Relfiles.close_map db in
  ignore (Sys.command (Filename.quote_command "rm" ["-rf"; path_db]));
  Lwt.return ()

(* the chunk directory is filled when an assembly is read; with retry again later,
   which a long running reader needs after a sink was not available *)
let test_on_demand _ () =
  let dir = Filename.temp_dir "lxr_test_demand" "" in
  let sub name = let d = Filename.concat dir name in Sys.mkdir d 0o700; d in
  let sink = sub "sink" and path_db = sub "db" in
  let sinks = Filename.concat dir "sinks.json" in
  Out_channel.with_open_text sinks (fun oc ->
      Printf.fprintf oc {|{ "sinks": [ { "type": "FS", "name": "s", "credentials": { "user": "*" }, "access": { "basepath": "%s" } } ] }|} sink);
  let aid = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef" in
  let nchunks = Nchunks.from_int 16 in
  let ki : Assembly.keyinformation = { ivec = ""; pkey = ""; localnchunks = Conversion.i2p 16 } in
  let attempt ~retry =
    let chunks = sub (if retry then "retry" else "once") in
    let c = { (config ~path_db ()) with path_chunks = chunks } in
    let keys = Distribution.enumerate_chunk_keys c aid nchunks in
    let present () = List.length (List.filter (fun k -> Sys.file_exists (Filename.concat chunks k)) keys) in
    let%lwt src = match%lwt Sourcing.load ~insecure:false c ~configpath:sinks ~metrics:"" Distribution.GET with
      | Ok src -> Lwt.return src
      | Error msg -> Alcotest.fail msg in
    let%lwt () = Sourcing.on_demand ~verbose:false ~retry src aid ki in
    ignore (Sys.command (Filename.quote_command "rm" ["-rf"; sink]));
    Sys.mkdir sink 0o700;
    !Elykseer_base.Source_hook.hook aid;
    Alcotest.(check int) "the sink is empty" 0 (present ());
    List.iter (fun k ->
        let file = Filename.concat sink k in
        ignore (Sys.command (Filename.quote_command "mkdir" ["-p"; Filename.dirname file]));
        Out_channel.with_open_bin file (fun oc -> output_string oc (String.make 262144 'x'))) keys;
    !Elykseer_base.Source_hook.hook aid;
    Alcotest.(check int) (if retry then "fetched on the next read" else "only tried once")
      (if retry then 16 else 0) (present ());
    Lwt.return () in
  let%lwt () = attempt ~retry:true in
  let%lwt () = attempt ~retry:false in
  Elykseer_base.Source_hook.hook := ignore;
  ignore (Sys.command (Filename.quote_command "rm" ["-rf"; dir]));
  Lwt.return ()

(* Reader: any byte range of a backed up file, or an error *)
let reader_test ~recipients () =
  let dir = Filename.temp_dir "lxr_test_reader" "" in
  let path name = Filename.concat dir name in
  let random n = String.init n (fun _ -> Char.chr (Random.int 256)) in
  (* more than one assembly of 16 chunks, NUL bytes, and nothing *)
  let files = [ "small", random 100; "zeros", String.make 70000 '\000'; "empty", "";
                "big", random (6 * 1024 * 1024 + 123) ] in
  Sys.mkdir (path "src") 0o700;
  List.iter (fun (n, data) ->
      Out_channel.with_open_bin (path ("src/" ^ n)) (fun oc -> output_string oc data)) files;
  let tool name =
    let t = Filename.concat (Filename.dirname Sys.executable_name) ("../bin/" ^ name ^ ".exe") in
    Filename.quote (if Filename.is_relative t then Filename.concat (Sys.getcwd ()) t else t) in
  (* the keyring of the identity, signed by LXR_SIGNER, for the tool and for this process *)
  let cmd = Printf.sprintf "cd %s && %s init -d db -i 4242 %s > keyring.log 2>&1"
      (Filename.quote dir) (tool "lxr_keyring")
      (String.concat " " (List.map (fun r -> "--recipient " ^ r) recipients)) in
  Alcotest.(check int) "keyring" 0 (Sys.command cmd);
  let cmd = Printf.sprintf "cd %s && %s -x chunks -d db -n 16 -i 4242 -D src > backup.log 2>&1"
      (Filename.quote dir) (tool "lxr_backup") in
  Alcotest.(check int) "backup" 0 (Sys.command cmd);
  let%lwt () =
    let%lwt kr = Keyring.open_repo (path "db") in
    let%lwt loaded = Keyring.load kr ~my_id:"4242" ~signer:(Sys.getenv "LXR_SIGNER") in
    let%lwt () = Keyring.close kr in
    match loaded with
    | Ok (keys, _) -> Metacrypt.install keys; Lwt.return ()
    | Error msg -> Alcotest.fail msg in
  let c = { (config ~path_db:(path "db") ()) with path_chunks = path "chunks" } in
  let%lwt db = Relfiles.new_map c in
  let%lwt keys = Relkeys.new_map c in
  let%lwt view = match%lwt Relfiles.at_snapshot db "latest" with
    | Ok v -> Lwt.return v
    | Error msg -> Alcotest.fail msg in
  let reader = Reader.create ~cached:1 c keys in
  let lookup = Reldirs.lookup view in
  let entry n = match%lwt lookup ("src/" ^ n) with
    | Some e -> Lwt.return e
    | None -> Alcotest.fail (n ^ " is not listed") in
  let opened r n =
    let%lwt e = entry n in
    match%lwt Reader.open_file r view e with
    | Ok f -> Lwt.return f
    | Error msg -> Alcotest.fail msg in
  let expect f data off len =
    let n = max 0 (min len (String.length data - off)) in
    let want = if n = 0 then "" else String.sub data off n in
    match Reader.read reader f ~off ~len with
    | Ok got -> if got <> want then Alcotest.failf "wrong data at %d, %d bytes" off len
    | Error msg -> Alcotest.fail msg in
  let%lwt () = Lwt_list.iter_s (fun (n, data) ->
      let%lwt f = opened reader n in
      let size = String.length data in
      expect f data 0 (size + 10);
      expect f data size 10;
      expect f data (size + 100000) 10;
      List.iter (fun off -> if off >= 0 then expect f data off 3)
        [ 32767; 32768; 32769; 65535; size - 1 ];
      for _ = 1 to 100 do expect f data (Random.int (size + 1)) (Random.int 200000) done;
      Lwt.return ()) files in
  let%lwt big = entry "big" in
  let%lwt wrong = Reader.open_file reader view { big with fchecksum = "other" } in
  Alcotest.(check bool) "meta data that does not agree" true (Result.is_error wrong);
  (* without the chunks there is no data, and with them again there is *)
  Sys.rename (path "chunks") (path "away");
  let fresh = Reader.create ~cached:1 c keys in
  let%lwt f = opened fresh "big" in
  Alcotest.(check bool) "no chunks" true (Result.is_error (Reader.read fresh f ~off:0 ~len:10));
  Sys.rename (path "away") (path "chunks");
  Alcotest.(check (result string string)) "chunks are back"
    (Ok (String.sub (List.assoc "big" files) 0 10)) (Reader.read fresh f ~off:0 ~len:10);
  let%lwt () = Relkeys.close_map keys in
  let%lwt () = Relfiles.close_map db in
  ignore (Sys.command (Filename.quote_command "rm" ["-rf"; dir]));
  Lwt.return ()

(* the tools need a GnuPG home with keys; skipped without gpg *)
let test_reader _ () =
  if not (TestKeyring.have_gpg ()) then (print_endline "  no gpg: skipped"; Lwt.return ())
  else begin
    let home = TestKeyring.gpg_home () in
    Unix.putenv "GNUPGHOME" home;
    let writer = TestKeyring.new_key "writer" in
    let recipients = [ TestKeyring.new_key "reader"; TestKeyring.new_key "recovery" ] in
    Unix.putenv "LXR_SIGNER" writer;
    Lwt.finalize (reader_test ~recipients) (fun () ->
        Unix.putenv "LXR_SIGNER" "";
        ignore (Sys.command ("GNUPGHOME=" ^ home ^ " gpgconf --kill all > /dev/null 2>&1; rm -rf " ^ home));
        Lwt.return ())
  end

let test_lwt =
  let open Alcotest_lwt in
  "LXR Relfiles",
  [
    test_case "add and find" `Quick test_relfiles_roundtrip;
    test_case "name that is not UTF-8" `Quick test_relfiles_bytes;
    test_case "snapshots" `Quick test_snapshots;
    test_case "damaged listing" `Quick test_listing_damaged;
    test_case "chunks on demand" `Quick test_on_demand;
    test_case "read byte ranges" `Quick test_reader;
    test_case "chunk record add and find" `Quick test_relchunks_roundtrip;
    test_case "audit results add and find" `Quick test_relmetrics_roundtrip;
    test_case "transfer measurements add and find" `Quick test_transfers_roundtrip;
  ]
