(* reads byte ranges of backed up files through an assembly cache, for lxr_mount.
   Not thread safe *)

open Elykseer__Lxr

type t

(* [cached] decrypted assemblies are kept. [announce] is called with the key of
   an assembly before it is first read, see Sourcing.on_demand *)
val create : ?announce:(Relkeys.aid -> Assembly.keyinformation -> unit Lwt.t) ->
  cached:int -> Configuration.configuration -> Relkeys.t -> t

type file

(* a file of a directory listing; the relations are read from the same view as
   the listing *)
val open_file : t -> Relfiles.t -> Reldirs.entry -> (file, string) result Lwt.t

(* at most [len] bytes from [off], less only at the end of the file. Every block
   is verified against its checksum; if one cannot be read it is an error *)
val read : t -> file -> off:int -> len:int -> (string, string) result
