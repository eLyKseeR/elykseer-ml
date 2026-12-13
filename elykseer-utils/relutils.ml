(* helper routines for extraction from assoc lists;
   a missing field raises Not_found, a field of the wrong type raises Failure *)
let wrong_type nm = failwith (nm ^ ": unexpected type")

let get_int nm bs =
  match List.assoc nm bs with
  | `String s -> int_of_string s
  | _ -> wrong_type nm
let get_str nm bs =
  match List.assoc nm bs with
  | `String s -> s
  | _ -> wrong_type nm
(* the store cannot read back text that is not UTF-8, which a file name may be:
   such bytes are kept in base64 *)
let of_bytes s =
  if String.is_valid_utf_8 s then `String s
  else `O ["base64", `String (Base64.encode_exn s)]
let get_bytes nm bs =
  match List.assoc nm bs with
  | `String s -> s
  | `O ["base64", `String b] ->
    (match Base64.decode b with Ok s -> s | Error _ -> wrong_type nm)
  | _ -> wrong_type nm
let get_obj nm bs =
  match List.assoc nm bs with
  | `O os -> os
  | _ -> wrong_type nm
let get_arr nm bs =
  match List.assoc nm bs with
  | `A ls -> ls
  | _ -> wrong_type nm
