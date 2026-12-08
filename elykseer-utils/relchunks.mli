open Elykseer__Lxr

(* relation "relchunks": per assembly, which sinks hold which of its chunks,
   with the hashes of the encrypted chunks (see doc/11_Sinks_and_Sources.md) *)

type t

type aid = string

type copy = { sink : string; stored : string (* UTC time *) }

(* an unused challenge: its number and the HMAC the answer must have *)
type challenge = { number : int; expected : string }

type chunk = {
  cid : int;
  key : string;
  sha3 : string;              (* of the encrypted chunk; "" if unknown *)
  segments : string list;     (* of its segments of [segment_size] bytes *)
  copies : copy list;
  last_challenge : int;       (* the highest number ever made; 0: none *)
  challenges : challenge list (* the unused ones *)
}

val segment_size : int

val utc_now : unit -> string

(* the chunks with keys [keys] (in the order of their cid, from 1) as found in
   [chunkpath], with a copy for every (sink name, key) in [copied] *)
val describe : chunkpath:string -> stored:string -> string list -> copied:(string * string) list -> chunk list

(* [merge old fresh]: copies add up; the first record of a copy and of the hashes
   is kept. A chunk whose hashes differ from the old ones keeps its old entry,
   and its key is returned in the second list *)
val merge : chunk list -> chunk list -> chunk list * string list

(* tops the unused challenges up, for every chunk whose file in [chunkpath] has the
   recorded hash; [now] in seconds *)
val add_challenges : aid:aid -> chunkpath:string -> now:int -> chunk list -> chunk list

(* takes one unused challenge of the chunk [key] out of the record. The record has to
   be stored before the challenge is sent *)
val take_challenge : string -> chunk list -> (challenge * chunk list) option

val drop_challenges : chunk list -> chunk list

(* the names of the sinks that hold the chunk [key] *)
val sinks_of : string -> chunk list -> string list

val new_map : Configuration.configuration -> t Lwt.t
(* fails if the store rejects the update *)
val add : aid -> chunk list -> t -> (t, string) result Lwt.t
(* [Ok None]: nothing recorded; [Error _]: the entry cannot be read *)
val find : aid -> t -> (chunk list option, string) result Lwt.t
(* the assemblies with a record, sorted *)
val aids : t -> aid list Lwt.t

val close_map : t -> unit Lwt.t
