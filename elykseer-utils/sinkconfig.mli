open Elykseer__Lxr

(* parses the sink configuration of lxr_distribute (see sinks.json);
   an invalid sink is reported on stderr and returned as None *)
val from_json_sinks : insecure:bool -> Configuration.configuration -> Yojson.Basic.t -> Distribution.sink_type option list

(* true if any sink holds its access or secret key inline, not from env *)
val has_inline_secrets : Yojson.Basic.t -> bool

(* for the retry policy of a sink *)
val nat_of_int : int -> nat
val int_of_nat : nat -> int

(* reads the configuration file, checks its mode and parses it: the JSON and the sinks *)
val load : insecure:bool -> Configuration.configuration -> string ->
  (Yojson.Basic.t * Distribution.sink_type list, string) result

(* the optional "cost" object of a sink; prices in one currency, 0 if not given *)
type cost = { storage_gb_month : float; egress_gb : float; get_per_1000 : float }

(* the costs by sink name *)
val costs : Yojson.Basic.t -> ((string * cost) list, string) result

(* "defaults.currency", or "" *)
val currency : Yojson.Basic.t -> string
