let plain = [
  TestPBT.test;
  TestAssembly.test;
  TestSecurity.test;
  TestSlot.test;
  TestUtils.test;
]

(* the same tests with the meta data encrypted *)
let encrypted (name, cases) =
  name ^ " (encrypted)",
  List.filter_map (fun ((n, _, _) as c) -> if n = "read byte ranges" then None else Some c) cases
  |> List.map (fun (n, speed, f) ->
      n, speed, (fun x ->
          let open Elykseer_utils in
          Metacrypt.install { kid = "test"
                            ; data_key = Elykseer_crypto.(Key256.to_hex (Key256.mk ()))
                            ; name_key = Elykseer_crypto.(Key256.to_hex (Key256.mk ())) };
          Lwt.finalize (fun () -> f x) (fun () -> Metacrypt.uninstall (); Lwt.return ())))

let lwt = [
  TestRelkeys.test;
  TestUtils.test_lwt;
  encrypted TestUtils.test_lwt;
  TestKeyring.test_lwt;
  TestMetacrypt.test_lwt;
]

(* Alcotest exits 1 when a name filter (`test NAME ...`) matches nothing in a
   suite, so with a filter only the suite that has a group NAME runs.
   shortcut: NAME is compared literally, not as the regex Alcotest accepts *)
let selected groups =
  match Array.to_list Sys.argv with
  | _ :: "test" :: name :: _ -> List.mem_assoc name groups
  | _ -> true

(* Alcotest.run exits the process by default; ~and_exit:false lets the
   Lwt tests run afterwards, a failure is still raised as Test_error *)
let () =
  if selected plain then Alcotest.run ~and_exit:false "LXR Assembly" plain;
  if selected lwt then Lwt_main.run (Alcotest_lwt.run "LXR Relkeys" lwt)
