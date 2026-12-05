open Elykseer__Lxr

(* relation relmetrics: the last check of each copy of a chunk. It has its own
   repository: nothing in it is needed for a restore *)

type t

type aid = string

(* times are UTC as in relchunks, "" is never *)
type check = {
  key : string;
  sink : string;
  result : string;          (* as remembered: see Distribution.remember *)
  mode : string;            (* of the last check *)
  checked : string;         (* the last check *)
  sampled : string;         (* the last check that read data *)
  full_checked : string;    (* the last check that read the whole chunk *)
  verified_full : string    (* the last time the whole chunk was found healthy *)
}

val new_map : Configuration.configuration -> t Lwt.t

(* sets the checks of several assemblies in one commit *)
val add_all : (aid * check list) list -> t -> (t, string) result Lwt.t

(* no entry is an empty list *)
val find : aid -> t -> (check list, string) result Lwt.t

val close_map : t -> unit Lwt.t
