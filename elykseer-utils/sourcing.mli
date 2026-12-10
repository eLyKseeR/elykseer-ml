open Elykseer__Lxr

(* the shell around the sourcing of theories/Distribution.v, shared by
   lxr_distribute, lxr_restore and lxr_mount: the sinks with their settings and measurements,
   the record of the distribution, and fetching the chunks of an assembly *)

type t = {
  conf : Configuration.configuration;
  direction : Distribution.direction;
  sinks : Distribution.sink_type list;
  settings : (string * Sinkconfig.sourcing) list;     (* by sink name *)
  costs : (string * Sinkconfig.cost) list;            (* by sink name *)
  currency : string;
  time_value : int;
  responders : (string * string list) list;           (* by sink name *)
  metrics : string;                                   (* repository of the measurements; "": none *)
  table : (string, Relmetrics.transfer) Hashtbl.t;
  mutable changed : string list                       (* sinks with new measurements *)
}

(* reads the sink configuration and, if there is a repository of measurements, what
   is known about transfers in [direction] from this machine *)
val load : insecure:bool -> Configuration.configuration -> configpath:string -> metrics:string ->
  Distribution.direction -> (t, string) result Lwt.t

(* the sinks that may be fetched from, with what is known about them *)
val sources : t -> Distribution.source list

val note : t -> Distribution.measurement list -> unit

(* writes the new measurements, in one commit; nothing without a repository *)
val save : t -> (unit, string) result Lwt.t

val find_record : Configuration.configuration -> Relchunks.aid -> (Relchunks.chunk list option, string) result Lwt.t

(* merges the copies, pairs of (sink name, key), into the record, with the hashes of
   the local chunks unless [hashes] is false; false if they are not all in it now (the
   reason is on stderr). With [challenges], new ones are made from the local chunks *)
val record_copies : ?hashes:bool -> ?challenges:bool -> Configuration.configuration -> Relchunks.aid -> string list -> (string * string) list -> bool Lwt.t

type found = {
  held : (string * string list) list;     (* the holders of every chunk *)
  copied : (string * string) list;        (* the copies, pairs of (sink name, key) *)
  complete : bool                         (* every sink answered about every chunk *)
}

(* asks every sink for every chunk of an assembly without a record; nothing is
   recorded *)
val ask : t -> Relchunks.aid -> string list -> (found, string) result

(* [ask], and the answers are recorded, without hashes, but only if all sinks gave
   one: a partial record would hide the other copies from the next GET. Returns the
   holders of every chunk and whether recording went well *)
val discover : t -> Relchunks.aid -> string list ->
  ((string * string list) list * bool, string) result Lwt.t

(* the recorded hash of a chunk, "" if unknown *)
val expected : Relchunks.chunk list -> string -> string

type fetched = {
  results : (Distribution.sink_type, string) Distribution.final list;
  missing : string list       (* the chunks that are not in the chunk directory *)
}

(* brings the chunks [held] (key, names of the sinks that hold it) into the chunk
   directory, each from the best source, verified against [expected]; a chunk without
   a hash against the tags on the sink, with the key [tagkey] ("": not checked) *)
val fetch : t -> expected:(string -> string) -> tagkey:(string -> string) -> (string * string list) list -> fetched

(* lets the assembly cache of this process fetch the missing chunks of an assembly
   when it reads it (Assembly.recall). Returns the function that announces an
   assembly and its key: this has to happen before it is read, because recall cannot
   wait for the database. With [retry] the sinks are used again every time the
   assembly is read, otherwise only the first time *)
val on_demand : verbose:bool -> retry:bool -> t ->
  (Relchunks.aid -> Assembly.keyinformation -> unit Lwt.t)
