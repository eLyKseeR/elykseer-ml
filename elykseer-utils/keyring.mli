(* The keys that encrypt the meta data of one identity, kept in the repository
   (path [my_id/keyring/keys]) as an OpenPGP message: encrypted to the recipients,
   so that every one of them can read it, and signed. A reader names the
   fingerprint of the signer it trusts (pinned) and accepts nothing else: without
   that, anyone who can write to the repository could plant keys of their own
   and receive everything that is encrypted afterwards.

   Needs the keys of GnuPG (GNUPGHOME): the secret key of the signer to write,
   one of the recipients to read. Fingerprints are the full fingerprints of the
   primary keys (40 or 64 hexadecimal digits), no names.

   Visible without a key: that the identity has a keyring, and its random key id *)

type keys = {
  kid : string;       (* key id, random: tells entries of different keys apart *)
  data_key : string;  (* 256 bit, hexadecimal: encrypts the entries *)
  name_key : string;  (* 256 bit, hexadecimal: hides the names of the entries *)
}

type t

(* the repository (irmin git store) at the path *)
val open_repo : string -> t Lwt.t
val close : t -> unit Lwt.t

(* makes new keys for the identity. At least two different recipients are
   required: one of them should be a recovery key that is kept offline, because
   without a private key of a recipient everything that is encrypted is lost.
   Does not replace an existing keyring *)
val init : t -> my_id:string -> signer:string -> recipients:string list -> (keys, string) result Lwt.t

(* the keys and the recipients (normalised fingerprints) *)
val load : t -> my_id:string -> signer:string -> (keys * string list, string) result Lwt.t

(* encrypts the same keys to another list of recipients (at least two). A
   recipient that is removed can still read what it has seen: this does not take
   back keys, only the access to later copies of the keyring *)
val set_recipients : t -> my_id:string -> signer:string -> string list -> (unit, string) result Lwt.t
