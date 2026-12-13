(* Encrypted entries of the meta data repository. The relations are tested
   again with encryption in test.ml; here: what is not in the repository,
   and what is refused *)

open Elykseer__Lxr
open Elykseer_utils

let random_keys kid : Keyring.keys =
  { kid
  ; data_key = Elykseer_crypto.(Key256.to_hex (Key256.mk ()))
  ; name_key = Elykseer_crypto.(Key256.to_hex (Key256.mk ())) }

let output cmd =
  let ic = Unix.open_process_in cmd in
  let s = In_channel.input_all ic in
  ignore (Unix.close_process_in ic); s

let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  n > 0 && go 0

let raises_unreadable what f =
  Lwt.catch (fun () -> let%lwt _ = f () in Alcotest.failf "%s: accepted" what)
    (function
      | Metacrypt.Unreadable _ -> Lwt.return ()
      | e -> Lwt.fail e)

let test_sealed _ () =
  let path_db = Filename.temp_dir "lxr_test_metacrypt" "" in
  let c = TestUtils.config ~path_db () in
  let fhash = "abcdef0123456789" and aid = "aidSECRET01" and pkey = "99887766554433221100" in
  let fi : Filesupport.fileinformation =
    { fname = "secret/file name.txt"; fhash; fsize = Conversion.i2n 30; fowner = "1000"
    ; fpermissions = Conversion.i2n 640; fmodified = "2026-10-05 12:00:00"; fchecksum = "chk" } in
  let rel : Relfiles.relation = { rfi = fi; rfbs = [TestUtils.block ~aid 0 10] } in
  let keys : Assembly.keyinformation = { pkey; ivec = "9876543210123456"; localnchunks = Conversion.i2p 16 } in
  let chunks : Relchunks.chunk list =
    [ { cid = 1; key = "aa/bb/k.lxr"; sha3 = "h"; segments = []; copies = [ { sink = "sinkNAME"; stored = "t" } ];
        last_challenge = 0; challenges = [] } ] in
  let k1 = random_keys "k1" in
  Metacrypt.install k1;
  Lwt.finalize (fun () ->
      let%lwt db = Relfiles.new_map c in
      let ok r = match r with Ok _ -> () | Error m -> Alcotest.fail m in
      let%lwt r = Relfiles.add fhash rel db in
      ok r;
      let%lwt kdb = Relkeys.new_map c in
      let%lwt r = Relkeys.add aid keys kdb in
      ok r;
      let%lwt cdb = Relchunks.new_map c in
      let%lwt r = Relchunks.add aid chunks cdb in
      ok r;

      (* nothing readable in the repository *)
      let objects = output (Printf.sprintf "git --git-dir %s cat-file --batch-all-objects --batch"
                              (Filename.quote (Filename.concat path_db ".git"))) in
      List.iter (fun secret ->
          Alcotest.(check bool) ("not in the repository: " ^ secret) false (contains objects secret))
        [ "secret"; "file name"; fhash; aid; pkey; "sinkNAME"; "aa/bb" ];
      Alcotest.(check bool) "but something was written" true (contains objects "relfiles");

      (* read back *)
      let%lwt r = Relfiles.find fhash db in
      Alcotest.(check bool) "relation" true (match r with Some r -> r.rfi.fname = fi.fname | None -> false);
      let%lwt hs = Relfiles.hashes db in
      Alcotest.(check (list string)) "hashes are read from the entries" [fhash] hs;
      let%lwt aids = Relchunks.aids cdb in
      Alcotest.(check (list string)) "aids are read from the entries" [aid] aids;

      (* an entry moved to another name *)
      let path_of h = let n = Metacrypt.name "relfiles" h in [ c.my_id; "relfiles"; String.sub n 4 2; n ] in
      let%lwt v = Relfiles.value (path_of fhash) db in
      let other = "0123456789abcdef" in
      let%lwt moved = Relfiles.add_all ~changes:[ (path_of other, v) ] [] db in
      ok moved;
      let%lwt () = raises_unreadable "moved entry" (fun () -> Relfiles.find other db) in

      (* other keys, the same key id and another one *)
      Metacrypt.install { k1 with data_key = (random_keys "k1").data_key };
      let%lwt () = raises_unreadable "other data key" (fun () -> Relfiles.find fhash db) in
      let%lwt () = raises_unreadable "other data key (keys)" (fun () -> Relkeys.find aid kdb) in
      let%lwt cr = Relchunks.find aid cdb in
      Alcotest.(check bool) "other data key: an error, not nothing recorded" true (Result.is_error cr);
      (* other names would find nothing: the same name key *)
      Metacrypt.install { k1 with kid = "k2" };
      let%lwt () = raises_unreadable "other key id" (fun () -> Relfiles.find fhash db) in

      (* no keys (the names are not hidden then, so the entry itself is given), and an entry that is not encrypted *)
      Metacrypt.uninstall ();
      (match v with
       | Some sealed ->
         (match Metacrypt.unseal (path_of fhash) sealed with
          | _ -> Alcotest.fail "no keys: accepted"
          | exception Metacrypt.Unreadable _ -> ())
       | None -> Alcotest.fail "no entry");
      Metacrypt.install k1;
      let%lwt planted = Relfiles.add_all ~changes:[ (path_of fhash, Some (`O [ "fileinformation", `O [] ])) ] [] db in
      ok planted;
      let%lwt () = raises_unreadable "an entry that is not encrypted" (fun () -> Relfiles.find fhash db) in
      Lwt.return ())
    (fun () -> Metacrypt.uninstall (); Lwt.return ())

let test_lwt =
  let open Alcotest_lwt in
  "LXR Metacrypt", [ test_case "sealed entries" `Quick test_sealed ]
