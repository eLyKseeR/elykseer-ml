(* sealed, linearised cache slots: the content equals the striped model of assembly.cxx *)
open Elykseer_base
open Mlcpp_cstdio

let chunk = 262144

(* the striping of assembly.cxx: logical byte i of an assembly with n chunks *)
let phys n i = (i mod n) * chunk + (i / n)

let random_striped st n =
  let len = n * chunk in
  let b = Bytes.create len in
  let rec fill i = if i + 8 <= len then (Bytes.set_int64_le b i (Random.State.int64 st Int64.max_int); fill (i + 8)) in
  fill 0;
  b

let buffer_of_bytes b = Cstdio.File.Buffer.from_string (Bytes.unsafe_to_string b)

(* adopt a random striped assembly of n chunks, return it with the plaintext reference *)
let adopted st n =
  let striped = random_striped st n in
  let src = buffer_of_bytes striped in
  (Slot.adopt src, striped, src)

let get_string slot ~pos ~len =
  let tgt = Cstdio.File.Buffer.create len in
  let r = Slot.get ~src:slot ~sz:len ~pos ~tgt in
  Alcotest.(check int) "bytes copied" len r;
  Cstdio.File.Buffer.to_string tgt

let expected striped n ~pos ~len = String.init len (fun i -> Bytes.get striped (phys n (pos + i)))

let check_range slot striped n ~pos ~len =
  Alcotest.(check string) (Printf.sprintf "n=%d pos=%d len=%d" n pos len)
    (expected striped n ~pos ~len) (get_string slot ~pos ~len)

let test_content n () =
  let st = Random.State.make [| n |] in
  let slot, striped, _ = adopted st n in
  let total = n * chunk in
  Alcotest.(check int) "length" total (Slot.length slot);
  List.iter (fun (pos, len) -> check_range slot striped n ~pos ~len)
    [ (0, 1); (0, 128); (total - 1, 1); (total - 16, 16); (63, 130); (chunk - 5, 10); (15, 17) ];
  for _ = 1 to 25 do
    let len = 1 + Random.State.int st 70000 in
    let pos = Random.State.int st (total - len + 1) in
    check_range slot striped n ~pos ~len
  done

let test_source_wiped () =
  let st = Random.State.make [| 7 |] in
  let _, _, src = adopted st 16 in
  let zero = ref true in
  for i = 0 to 16 * chunk - 1 do if Cstdio.File.Buffer.get src i <> '\000' then zero := false done;
  Alcotest.(check bool) "striped plaintext overwritten" true !zero

let test_sealed () =
  let st = Random.State.make [| 9 |] in
  let slot, striped, _ = adopted st 16 in
  let raw = Slot.Debug.raw slot ~pos:4096 ~len:4096 in
  let same = ref 0 in
  String.iteri (fun i c -> if c = Bytes.get striped (phys 16 (4096 + i)) then incr same) raw;
  (* with sealing on (default) the stored bytes are not the plaintext: ~16 of 4096 may match by chance *)
  Alcotest.(check bool) "stored bytes sealed" true (!same < 64)

let test_two_slots_differ () =
  let zeros () = Cstdio.File.Buffer.from_string (String.make (16 * chunk) '\000') in
  let a = Slot.adopt (zeros ()) and b = Slot.adopt (zeros ()) in
  Alcotest.(check bool) "per slot nonce" true (Slot.Debug.raw a ~pos:0 ~len:256 <> Slot.Debug.raw b ~pos:0 ~len:256)

let test_errors () =
  let st = Random.State.make [| 3 |] in
  let slot, _, _ = adopted st 16 in
  let tgt = Cstdio.File.Buffer.create 64 in
  let total = 16 * chunk in
  let err op sz pos msg =
    Alcotest.check_raises msg (Assembly.Content_error (Printf.sprintf "get_content of %d bytes at %d failed: %s" sz pos msg))
      (fun () -> ignore (op ~sz ~pos))
  in
  let get ~sz ~pos = Slot.get ~src:slot ~sz ~pos ~tgt in
  err get 0 0 "size < 1 (-3)";
  err get 4 (-1) "negative position (-4)";
  err get 4 (total - 3) "source buffer too small (-1)";
  err get 65 0 "target buffer too small (-2)"

let test_bad_size () =
  Alcotest.check_raises "not a multiple of the chunk size"
    (Assembly.Content_error "adopt: assembly size not a multiple of the chunk size (-5)")
    (fun () -> ignore (Slot.adopt (Cstdio.File.Buffer.create 1000)))

let test =
  let open Alcotest in
  "Slot", [
    test_case "n=16" `Quick (test_content 16);
    test_case "n=17" `Quick (test_content 17);
    test_case "n=64" `Quick (test_content 64);
    test_case "n=145" `Slow (test_content 145);
    test_case "n=256" `Slow (test_content 256);
    test_case "source wiped" `Quick test_source_wiped;
    test_case "sealed at rest" `Quick test_sealed;
    test_case "nonce per slot" `Quick test_two_slots_differ;
    test_case "error codes" `Quick test_errors;
    test_case "bad size" `Quick test_bad_size;
  ]

(* ---- AssemblyCache: reads over more assemblies than the cache holds ---- *)
module L = Elykseer__Lxr

let cache_config chunkdir : L.Configuration.configuration =
  { L.Configuration.config_nchunks = L.Nchunks.from_int 16
  ; path_chunks = chunkdir
  ; path_db = "/tmp/lxr_test_slot_db"
  ; my_id = "1234567890"
  ; trace = L.Tracer.nullTracer }

let test_assemblycache () =
  let chunkdir = Filename.temp_dir "lxr_test_slot_chunks" "" in
  let conf = cache_config chunkdir in
  let sz = 60000 in
  let content i = String.init sz (fun j -> Char.chr ((i * 31 + j * 7) land 0xff)) in
  (* write blocks until four assemblies are finalised: (aid, key info, [(block no, block info)]) *)
  let rec fill e i cur done_ =
    if List.length done_ >= 4 then List.rev done_
    else
      let b = L.Cstdio.BufferPlain.from_buffer (Cstdio.File.Buffer.from_string (content i)) in
      let e', (bi, ki) = Option.get (L.Environment.EnvironmentWritable.backup e "f" (L.Conversion.i2n (i * sz)) b) in
      match ki with
      | Some (aid, ki) -> fill e' (i + 1) [ (i, bi) ] ((aid, ki, List.rev cur) :: done_)
      | None -> fill e' (i + 1) ((i, bi) :: cur) done_ in
  let asms = fill (L.Environment.EnvironmentWritable.initial_environment conf) 0 [] [] in
  Alcotest.(check int) "assemblies written" 4 (List.length asms);
  let ac0 = L.AssemblyCache.prepare_assemblycache conf (L.Conversion.i2p 2) false in   (* the cache holds 2; only reads *)
  let ac0 = { ac0 with L.AssemblyCache.ackstore =
      List.fold_left (fun r (aid, ki, _) -> L.Store.KeyListStore.add aid ki r) ac0.L.AssemblyCache.ackstore asms } in
  let entry (i, (bi : L.Assembly.blockinformation)) =
    { L.AssemblyCache.rqaid = bi.blockaid; rqapos = bi.blockapos; rqrlen = bi.blocksize
    ; rqfpos = bi.filepos; rqchecksum = bi.bchecksum }, i in
  (* one block from each assembly, in an order that evicts and revisits: 0 1 2 3 0 2 *)
  let pick k = let (_, _, bis) = List.nth asms k in List.nth bis (List.length bis / 2) in
  let order = [ 0; 1; 2; 3; 0; 2; 2; 1 ] in
  let ac = List.fold_left (fun ac k ->
      let req, i = entry (pick k) in
      let ok, ac = L.AssemblyCache.enqueue_read_request ac req in
      Alcotest.(check bool) "enqueued" true ok;
      let res, ac = L.AssemblyCache.iterate_read_queue ac in
      Alcotest.(check int) "one result" 1 (List.length res);
      let got = L.Cstdio.BufferPlain.to_buffer (List.hd res).L.AssemblyCache.rresult |> Cstdio.File.Buffer.to_string in
      Alcotest.(check string) (Printf.sprintf "block %d of assembly %d" i k) (content i) got;
      let (aid, _, _) = List.nth asms k in
      (match ac.L.AssemblyCache.acenvs with
       | e :: _ -> Alcotest.(check string) "most recent assembly first" aid (L.Environment.cur_assembly e).L.Assembly.aid
       | [] -> Alcotest.fail "no assembly cached");
      Alcotest.(check bool) "at most acsize assemblies" true (List.length ac.L.AssemblyCache.acenvs <= 2);
      ac) ac0 order in
  (* an unreadable request must not drop the requests behind it, whatever the order in the queue *)
  let bogus = { L.AssemblyCache.rqaid = "no such assembly"; rqapos = L.Conversion.i2n 0
              ; rqrlen = L.Conversion.i2n 10; rqfpos = L.Conversion.i2n 0; rqchecksum = "" } in
  let good, _ = entry (pick 1) in
  List.iter (fun reqs ->
      let ac = List.fold_left (fun ac r -> snd (L.AssemblyCache.enqueue_read_request ac r)) ac reqs in
      let (res, failed), _ = L.AssemblyCache.iterate_read_queue_report ac in
      Alcotest.(check int) "the readable request is served" 1 (List.length res);
      Alcotest.(check int) "the unreadable request is reported" 1 (List.length failed);
      Alcotest.(check string) "the reported one" "no such assembly" (List.hd failed).L.AssemblyCache.rqaid)
    [ [ bogus; good ]; [ good; bogus ] ];
  ignore ac;
  ignore (Sys.command (Filename.quote_command "rm" ["-rf"; chunkdir]))

let test =
  let name, cases = test in
  name, cases @ [ Alcotest.test_case "assembly cache LRU" `Quick test_assemblycache ]
