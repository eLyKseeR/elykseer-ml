(* directory listings of the backed up files, one value per directory in the
   meta data repository. Relfiles holds the blocks of a file, the listing holds
   what a directory contains and the attributes of each entry *)

type kind = File | Dir | Symlink

type entry = {
  name : string;
  kind : kind;
  mode : int;           (* permission bits, 0o7777 *)
  uid : int;
  gid : int;
  mtime_us : int;       (* microseconds since the epoch *)
  size : int;
  fchecksum : string;   (* files: of the backed up content *)
  fhash : string;       (* files: key of the relation in Relfiles *)
  target : string;      (* symlinks *)
}

(* a path as it appears in the listings, like Pathutils.restore_relpath; ""
   is the top directory. None for a path with '..' *)
val norm : string -> string option

(* what one backup run saw *)
type scan
val new_scan : unit -> scan

(* a backed up file with the content that is in the meta data *)
val saw_file : scan -> string -> size:int -> fchecksum:string -> fhash:string -> unit
(* a file that could not be backed up keeps its previous entry *)
val saw_failure : scan -> string -> unit
(* records the content of a directory: what is not seen here is removed from its
   listing. Without [recursive], entries of subdirectories stay as they were *)
val saw_dir : scan -> string -> recursive:bool -> (unit, string) result

(* the listing of a directory given by its normalised path. None: there is none. Raises
   Metacrypt.Unreadable when there is a value that cannot be read (damaged, of an unknown
   version, or encrypted with other keys): that is not "not found" *)
val find : string -> Relfiles.t -> entry list option Lwt.t

(* [lookup db] looks up the entries of files given as they were backed up. A
   listing holds a whole directory: it is read once and kept, so make one lookup
   for many files, of a repository that does not change meanwhile *)
val lookup : Relfiles.t -> string -> entry option Lwt.t

(* the changes of the repository that bring the listings up to date, for Relfiles.add_all.
   An unreadable listing is never written over: the result is an Error that names each of them.
   Only with [repair] they are replaced, and each one is reported to [repaired]. (Of a directory that
   is gone and whose listing cannot be read only that listing goes: what is below it stays.) *)
val changes : ?repair:bool -> ?repaired:(string -> unit) -> scan -> Relfiles.t
  -> ((string list * Irmin.Contents.json option) list, string) result Lwt.t
