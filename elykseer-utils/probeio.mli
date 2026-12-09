open Elykseer__Lxr

(* the lines lxr_audit and lxr_probe exchange: one JSON object per request and
   per result *)

type request = {
  sink : string;
  key : string;
  mode : Distribution.probe_mode;
  tagkey : string           (* "": against the hash of the mode; else against the tags on the sink *)
}

type response = {
  rsink : string;
  rkey : string;
  result : Distribution.probe_result;
  lat_us : int;             (* until the sink told the size *)
  us : int;                 (* the whole probe *)
  bytes : int               (* data downloaded and compared *)
}

(* true for a chunk key "ab/cd/<cident>.lxr" *)
val valid_key : string -> bool

(* "ok" | "missing" | "wrong-size" | "corrupt" | "unreachable" *)
val result_name : Distribution.probe_result -> string
val result_of_name : ?code:z -> string -> Distribution.probe_result option

(* "exists" | "range" | "full" *)
val mode_name : Distribution.probe_mode -> string

val request_to_line : request -> string
(* validates the input: Error for anything but a well formed request *)
val request_of_line : string -> (request, string) result

val response_to_line : response -> string
val response_of_line : string -> response option

(* the lines lxr_audit and lxr_respond exchange: a challenge is a chunk key and the
   key of the challenge; the answer is that of [Distribution.respond] *)
val challenge_to_line : key:string -> k:string -> string
val challenge_of_line : string -> (string * string, string) result
val answer_to_line : string -> n Distribution.lookup * string -> string
val answer_of_line : string -> (string * (n Distribution.lookup * string)) option
