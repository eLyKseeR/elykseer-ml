open Elykseer__Lxr

(* parses the sink configuration of lxr_distribute (see sinks.json);
   an invalid sink is reported on stderr and returned as None *)
val from_json_sinks : insecure:bool -> Configuration.configuration -> Yojson.Basic.t -> Distribution.sink_type option list

(* "FS" | "S3" | "WebDAV" | "SFTP" | "rclone" | "IMAP" *)
val kind : Distribution.sink_type -> string

(* true if any sink holds a key, password or passphrase inline, not from env *)
val has_inline_secrets : Yojson.Basic.t -> bool

(* for the retry policy of a sink *)
val nat_of_int : int -> nat
val int_of_nat : nat -> int

(* reads the configuration file, checks its mode and parses it: the JSON and the sinks *)
val load : insecure:bool -> Configuration.configuration -> string ->
  (Yojson.Basic.t * Distribution.sink_type list, string) result

(* the optional "cost" object of a sink; prices in one currency, 0 if not given *)
type cost = { storage_gb_month : float; egress_gb : float; get_per_1000 : float; put_per_1000 : float }

val no_cost : cost

(* the costs by sink name *)
val costs : Yojson.Basic.t -> ((string * cost) list, string) result

(* "defaults.currency", or "" *)
val currency : Yojson.Basic.t -> string

(* "defaults.time-value" (default 3600): seconds one accepts to wait to save one unit
   of currency; 0 ignores cost *)
val time_value : Yojson.Basic.t -> (int, string) result

(* the optional "roles" and "hints" of a sink, with the defaults of its type *)
type sourcing = { may_put : bool; may_get : bool; prior_lat_us : int; prior_bw : int (* bytes per second *) }

(* by sink name, in the order of the sinks *)
val sourcing : Yojson.Basic.t -> Distribution.sink_type list -> ((string * sourcing) list, string) result

(* the optional "respond" of a sink, by sink name: the command that runs lxr_respond
   next to its data, as an argument vector (no shell) *)
val responders : Yojson.Basic.t -> ((string * string list) list, string) result
