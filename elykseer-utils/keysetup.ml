let signer_spec r =
  ("--signer", Arg.Set_string r,
   "full fingerprint of the key that signed the keyring of the meta data (or environment variable LXR_SIGNER)")

let die msg = prerr_endline ("error: " ^ msg); exit 1

(* an uncaught exception ends with exit code 2, which means a usage error *)
let () =
  Printexc.set_uncaught_exception_handler (fun e bt ->
      match e with
      | Metacrypt.Unreadable why -> die ("meta data cannot be read: " ^ why)
      | _ -> Printexc.default_uncaught_exception_handler e bt)

let unlock ~signer ~db ~my_id =
  let signer = if signer <> "" then signer else Option.value (Sys.getenv_opt "LXR_SIGNER") ~default:"" in
  if signer = "" then die "the signer of the keyring is not given: use --signer or set LXR_SIGNER";
  let%lwt repo = Keyring.open_repo db in
  let%lwt r = Keyring.load repo ~my_id ~signer in
  let%lwt () = Keyring.close repo in
  match r with
  | Ok (keys, _) -> Metacrypt.install keys; Lwt.return ()
  | Error why -> die why

let ephemeral () =
  let hex () = Elykseer_crypto.(Key256.to_hex (Key256.mk ())) in
  Metacrypt.install { kid = "ephemeral"; data_key = hex (); name_key = hex () }
