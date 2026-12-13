(* How the tools get the keys that encrypt the meta data: from the keyring of
   the identity (Keyring), whose signer the user names, and which a recipient
   with a secret key in GNUPGHOME can read *)

(* "--signer": the full fingerprint of the key that signed the keyring *)
val signer_spec : string ref -> (Arg.key * Arg.spec * Arg.doc)

(* Reads the keyring of [my_id] in the database at [db] and installs its keys
   (Metacrypt). The signer is [signer] if it is not empty, otherwise the
   environment variable LXR_SIGNER. Exits with code 1 and says why if that is
   not possible. Also turns a meta data entry that cannot be read into a
   message and exit code 1 *)
val unlock : signer:string -> db:string -> my_id:string -> unit Lwt.t

(* keys for this process only, for a dry run without a database: nothing that is
   stored with them can be read again *)
val ephemeral : unit -> unit
