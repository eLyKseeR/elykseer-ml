(* the keys that encrypt the meta data of an identity, see elykseer-utils/keyring.mli *)

open Elykseer_utils

let arg_dbpath = ref ""
let arg_myid = ref Cli.default_myid
let arg_signer = ref ""
let arg_recipients = ref []
let arg_words = ref []

let usage_msg = "lxr_keyring init|show|recipients -d dbpath -i myid --signer fingerprint [--recipient fingerprint]..."

let argspec =
  [
    ("-d", Arg.Set_string arg_dbpath, "sets database path");
    ("-i", Arg.Set_string arg_myid, "sets own identifier");
    ("--signer", Arg.Set_string arg_signer, "full fingerprint of the key that signs the keyring: the only one that is trusted (or environment variable LXR_SIGNER)");
    ("--recipient", Arg.String (fun r -> arg_recipients := r :: !arg_recipients),
     "full fingerprint of a key that can read the keyring (init, recipients: at least two, one for recovery)");
  ]

let fail msg = prerr_endline ("lxr_keyring: " ^ msg); exit 1

let main () =
  Arg.parse argspec (fun w -> arg_words := w :: !arg_words) usage_msg;
  let cmd = match !arg_words with
    | [ ("init" | "show" | "recipients") as c ] -> c
    | _ -> Cli.usage_error argspec usage_msg "one command is needed: init, show or recipients" in
  if !arg_signer = "" then arg_signer := Option.value (Sys.getenv_opt "LXR_SIGNER") ~default:"";
  Cli.require argspec usage_msg [ ("-d", !arg_dbpath); ("--signer", !arg_signer) ];
  if cmd = "init" then Cli.note_new_db !arg_dbpath else Cli.require_db !arg_dbpath;
  Cli.warn_default_myid !arg_myid;
  let my_id = !arg_myid and signer = !arg_signer in
  let%lwt db = Keyring.open_repo !arg_dbpath in
  let%lwt () = match cmd with
    | "init" ->
      (match%lwt Keyring.init db ~my_id ~signer ~recipients:!arg_recipients with
       | Ok k -> Lwt_io.printlf "keyring made, key id %s" k.kid
       | Error e -> fail e)
    | "show" ->
      (match%lwt Keyring.load db ~my_id ~signer with
       | Ok (k, recipients) ->
         let%lwt () = Lwt_io.printlf "key id   %s" k.kid in
         let%lwt () = Lwt_io.printlf "signer   %s" (String.uppercase_ascii signer) in
         Lwt_list.iter_s (Lwt_io.printlf "reader   %s") recipients
       | Error e -> fail e)
    | _ ->
      (match%lwt Keyring.set_recipients db ~my_id ~signer !arg_recipients with
       | Ok () -> Lwt_io.printl "recipients changed"
       | Error e -> fail e) in
  Keyring.close db

let () = Lwt_main.run (main ())
