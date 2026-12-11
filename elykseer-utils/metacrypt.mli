(* Encryption of the entries of the meta data repository.

   An entry is sealed with the data key of the keyring (Keyring): the value
   becomes {kid, nonce, data}, AES-256-GCM with a random nonce, the path of the
   entry as authenticated data, so that an entry moved to another path is
   refused. The names in the paths are hidden with HMAC-SHA3-256 under the name key.

   The keys are installed once per process. Without installed keys the entries
   are stored as they were (plain). shortcut: this plain mode only exists until
   the tools take their keys from the keyring (M4.4), then it goes.

   An entry that cannot be read is an error, never "not found": a record that
   is missing is made again, and would replace the one that was damaged or
   tampered with *)

(* the entry cannot be read: damaged, tampered with, moved, or of other keys *)
exception Unreadable of string

val install : Keyring.keys -> unit
val uninstall : unit -> unit
val installed : unit -> bool

(* [name kind id] is the name of [id] in a path: hidden, and different for
   every kind; [id] itself without keys *)
val name : string -> string -> string

(* the stored value of [json] at [path] *)
val seal : string list -> Irmin.Contents.json -> Irmin.Contents.json

(* the value that [seal] was given. Raises [Unreadable] *)
val unseal : string list -> Irmin.Contents.json -> Irmin.Contents.json
