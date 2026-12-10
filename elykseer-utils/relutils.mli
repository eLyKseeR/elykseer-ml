(* a missing field raises Not_found, a field of the wrong type raises Failure *)
val get_int : string -> (string * [> `String of string ]) list -> int
val get_str : string -> (string * [> `String of string ]) list -> string
val get_obj : string -> (string * [> `O of 'b list]) list -> 'b list
val get_arr : string -> (string * [> `A of 'b list]) list -> 'b list
(* a string of any bytes, e.g. a file name *)
val of_bytes : string -> [> `String of string | `O of (string * [> `String of string ]) list ]
val get_bytes : string -> (string * [> `String of string | `O of (string * [> `String of string ]) list ]) list -> string
