let plain = [
  TestPBT.test;
  TestAssembly.test;
  TestSecurity.test;
  TestSlot.test;
  TestUtils.test;
]

let lwt = [
  TestRelkeys.test;
  TestUtils.test_lwt;
  TestKeyring.test_lwt;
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
