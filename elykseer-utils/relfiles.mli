open Elykseer__Lxr

type t

type relation = {
    rfi : Filesupport.fileinformation;
    rfbs : Assembly.blockinformation list
}

type filehash = string

val new_map : Configuration.configuration -> t Lwt.t
(* fails if the store rejects the update *)
val add : filehash -> relation -> t -> (t, string) result Lwt.t
(** all entries in one commit, together with [changes] of other values
    (path, None removes) *)
val add_all : ?changes:(string list * Irmin.Contents.json option) list ->
  (filehash * relation) list -> t -> (t, string) result Lwt.t
(* for the other relations that are committed with the files (Reldirs) *)
val my_id : string ref
val value : string list -> t -> Irmin.Contents.json option Lwt.t
(** names the current state "snapshot/<identifier>/<UTC time>" (a git branch) *)
val snapshot : t -> (unit, string) result Lwt.t
(** the times of the snapshots of the identifier, oldest first *)
val snapshots : t -> string list Lwt.t
(** read-only view of a snapshot: "latest", one of [snapshots], or its full
    branch name *)
val at_snapshot : t -> string -> (t, string) result Lwt.t
val find : filehash -> t -> relation option Lwt.t
val find_v : filehash -> t -> (string * relation) option Lwt.t
(* all file hashes of the current identifier, sorted *)
val hashes : t -> filehash list Lwt.t
val close_map : t -> unit Lwt.t
