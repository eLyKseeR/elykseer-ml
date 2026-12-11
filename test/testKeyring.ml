(* Keyring, with keys made for the test in a GnuPG home of its own.
   Skipped if there is no gpg program *)

open Elykseer_utils

module Store = Irmin_git_unix.FS.KV(Irmin.Contents.Json_value)
module Info = Irmin_unix.Info(Store.Info)

let sh fmt =
  Printf.ksprintf (fun cmd ->
      if Sys.command ("( " ^ cmd ^ " ) > /dev/null 2>&1") <> 0 then Alcotest.fail ("command failed: " ^ cmd)) fmt

let output cmd =
  let ic = Unix.open_process_in cmd in
  let s = In_channel.input_all ic in
  ignore (Unix.close_process_in ic); String.trim s

(* short: the socket of gpg-agent lies in it, and its path is limited *)
let gpg_home () =
  let d = Printf.sprintf "/tmp/lxrkr%d-%d" (Unix.getpid ()) (Random.bits () land 0xffff) in
  Unix.mkdir d 0o700; d

let gpg = "gpg --batch --pinentry-mode loopback --passphrase ''"

let new_key name =
  sh "%s --quick-gen-key %s default default never" gpg name;
  output (Printf.sprintf "gpg --batch --with-colons --list-keys '=%s' 2> /dev/null | awk -F: '$1==\"fpr\"{print $10; exit}'" name)

let have_gpg () = Sys.command "gpg --version > /dev/null 2>&1" = 0

let get what = function Ok x -> x | Error e -> Alcotest.failf "%s: %s" what e
let refused what r = Lwt.map (function Ok _ -> Alcotest.failf "%s: accepted" what | Error e -> Alcotest.(check bool) (what ^ ": a reason") true (e <> "")) r

let write_entry path my_id value =
  let%lwt repo = Store.Repo.v (Irmin_git.config ~bare:true path) in
  let%lwt db = Store.main repo in
  let%lwt () = Store.set_exn ~info:(Info.v ~author:"test" "%s" "set") db [ my_id; "keyring"; "keys" ] value in
  Store.Repo.close repo

let read_entry path my_id =
  let%lwt repo = Store.Repo.v (Irmin_git.config ~bare:true path) in
  let%lwt db = Store.main repo in
  let%lwt v = Store.find db [ my_id; "keyring"; "keys" ] in
  let%lwt () = Store.Repo.close repo in
  Lwt.return (Option.get v)

(* every object of the repository, as text *)
let all_objects path =
  output (Printf.sprintf "git --git-dir %s cat-file --batch-all-objects --batch" (Filename.quote path))

let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  n > 0 && go 0

let test_keyring _ () =
  if not (have_gpg ()) then (print_endline "  no gpg: skipped"; Lwt.return ())
  else begin
    Random.self_init ();
    let home = gpg_home () and empty = gpg_home () in
    Lwt.finalize (fun () ->
    Unix.putenv "GNUPGHOME" home;
    let writer = new_key "writer" and reader = new_key "reader"
    and recovery = new_key "recovery" and stranger = new_key "stranger" in
    let path = Filename.temp_dir "lxr_test_keyring" "" in
    let%lwt db = Keyring.open_repo path in

    let ids r = Lwt.map (Result.map (fun _ -> ())) r in
    let%lwt () = refused "one recipient" (ids (Keyring.init db ~my_id:"a" ~signer:writer ~recipients:[ reader ])) in
    let%lwt () = refused "the same recipient twice" (ids (Keyring.init db ~my_id:"a" ~signer:writer ~recipients:[ reader; reader ])) in
    let%lwt () = refused "a name, not a fingerprint" (ids (Keyring.init db ~my_id:"a" ~signer:writer ~recipients:[ "reader"; recovery ])) in
    let%lwt () = refused "a signer without a key" (ids (Keyring.init db ~my_id:"a" ~signer:(String.make 40 'A') ~recipients:[ reader; recovery ])) in
    let%lwt () = refused "nothing made yet" (ids (Keyring.load db ~my_id:"a" ~signer:writer)) in

    let%lwt k = Keyring.init db ~my_id:"a" ~signer:writer ~recipients:[ reader; recovery ] in
    let k = get "init" k in
    Alcotest.(check int) "data key" 64 (String.length k.data_key);
    Alcotest.(check int) "name key" 64 (String.length k.name_key);
    Alcotest.(check bool) "keys differ" true (k.data_key <> k.name_key);
    let%lwt l = Keyring.load db ~my_id:"a" ~signer:writer in
    let k', rs = get "load" l in
    Alcotest.(check bool) "same keys" true (k = k');
    Alcotest.(check (list string)) "recipients" (List.sort compare [ reader; recovery ]) rs;
    let%lwt l = Keyring.load db ~my_id:"a" ~signer:(String.lowercase_ascii writer) in
    Alcotest.(check bool) "fingerprint in lower case" true (fst (get "load" l) = k);
    let%lwt () = refused "init again" (ids (Keyring.init db ~my_id:"a" ~signer:writer ~recipients:[ reader; recovery ])) in
    let%lwt () = refused "another signer is pinned" (ids (Keyring.load db ~my_id:"a" ~signer:stranger)) in
    let%lwt () = refused "another identity" (ids (Keyring.load db ~my_id:"b" ~signer:writer)) in

    (* nothing of the keys, or of the identity's names, in the repository *)
    let objects = all_objects path in
    Alcotest.(check bool) "no data key in the objects" false (contains objects k.data_key);
    Alcotest.(check bool) "no name key in the objects" false (contains objects k.name_key);

    (* a private key of a recipient is needed *)
    Unix.putenv "GNUPGHOME" empty;
    let%lwt () = refused "no private key" (ids (Keyring.load db ~my_id:"a" ~signer:writer)) in
    Unix.putenv "GNUPGHOME" home;

    (* a copy of the keyring of another identity *)
    let%lwt other = Keyring.init db ~my_id:"b" ~signer:writer ~recipients:[ reader; recovery ] in
    let other = get "init b" other in
    Alcotest.(check bool) "other keys" true (other.data_key <> k.data_key);
    let%lwt () = Keyring.close db in
    let%lwt entry_a = read_entry path "a" in
    let%lwt () = write_entry path "b" entry_a in
    let%lwt db = Keyring.open_repo path in
    let%lwt () = refused "keyring of a under b" (ids (Keyring.load db ~my_id:"b" ~signer:writer)) in

    (* the signer is the writer, not whoever writes to the repository *)
    let%lwt () = write_entry path "c" (`O [ "version", `String "1"; "kid", `String "x"; "message", `String "nonsense" ]) in
    let%lwt () = refused "damaged message" (ids (Keyring.load db ~my_id:"c" ~signer:writer)) in
    let%lwt () = write_entry path "c" (`String "?") in
    let%lwt () = refused "damaged entry" (ids (Keyring.load db ~my_id:"c" ~signer:writer)) in

    (* other recipients, the same keys *)
    let%lwt () = refused "one recipient left" (Keyring.set_recipients db ~my_id:"a" ~signer:writer [ reader ]) in
    let%lwt r = Keyring.set_recipients db ~my_id:"a" ~signer:writer [ reader; recovery; stranger ] in
    get "recipients" r;
    let%lwt l = Keyring.load db ~my_id:"a" ~signer:writer in
    let k2, rs = get "load" l in
    Alcotest.(check bool) "same keys after the change" true (k2 = k);
    Alcotest.(check int) "three recipients" 3 (List.length rs);
    Keyring.close db)
      (fun () ->
         List.iter (fun h ->
             ignore (Sys.command ("GNUPGHOME=" ^ h ^ " gpgconf --kill all > /dev/null 2>&1"));
             ignore (Sys.command ("rm -rf " ^ h))) [ home; empty ];
         Lwt.return ())
  end

let test_lwt =
  let open Alcotest_lwt in
  "LXR Keyring", [ test_case "keys of an identity" `Quick test_keyring ]
