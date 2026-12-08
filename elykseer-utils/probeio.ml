open Elykseer__Lxr

type request = { sink : string; key : string; mode : Distribution.probe_mode; tagkey : string }

type response = {
  rsink : string;
  rkey : string;
  result : Distribution.probe_result;
  lat_us : int;
  us : int;
  bytes : int
}

let is_hex64 s =
  String.length s = 64 && String.for_all (function '0'..'9' | 'a'..'f' -> true | _ -> false) s

(* "ab/cd/<cident>.lxr" with a SHA3-256 as identifier: nothing else reaches a sink *)
let valid_key k =
  String.length k = 74 &&
  let cident = String.sub k 6 64 in
  is_hex64 cident && Distribution.chunk_key_of_cid cident = k

let result_name = function
  | Distribution.Healthy -> "ok"
  | Distribution.Lost -> "missing"
  | Distribution.WrongSize -> "wrong-size"
  | Distribution.Damaged -> "corrupt"
  | Distribution.NoAnswer _ -> "unreachable"

let result_of_name ?(code = Distribution.no_result) = function
  | "ok" -> Some Distribution.Healthy
  | "missing" -> Some Distribution.Lost
  | "wrong-size" -> Some Distribution.WrongSize
  | "corrupt" -> Some Distribution.Damaged
  | "unreachable" -> Some (Distribution.NoAnswer code)
  | _ -> None

let mode_name = function
  | Distribution.ProbeExists -> "exists"
  | Distribution.ProbeRange _ -> "range"
  | Distribution.ProbeFull _ -> "full"

let request_to_line r =
  let against sha3 = if r.tagkey = "" then [ "sha3", `String sha3 ] else [ "tagkey", `String r.tagkey ] in
  let data = match r.mode with
    | Distribution.ProbeExists -> []
    | Distribution.ProbeRange (segment, sha3) -> ("segment", `Int (Conversion.n2i segment)) :: against sha3
    | Distribution.ProbeFull sha3 -> against sha3 in
  Yojson.Basic.to_string
    (`Assoc ([ "sink", `String r.sink; "key", `String r.key; "mode", `String (mode_name r.mode) ] @ data))

let request_of_line line =
  let open Yojson.Basic.Util in
  try
    let j = Yojson.Basic.from_string line in
    let str k = member k j |> to_string in
    let tagkey = match member "tagkey" j |> to_string_option with
      | None -> ""
      | Some k when is_hex64 k -> k
      | Some _ -> failwith "not a tag key" in
    (* with a tag key the expected value comes from the sink *)
    let sha3 () = if tagkey <> "" then "" else match str "sha3" with "" -> failwith "empty sha3" | h -> h in
    let key = str "key" in
    if not (valid_key key) then failwith (Printf.sprintf "not a chunk key: '%s'" key);
    let mode = match str "mode" with
      | "exists" -> Distribution.ProbeExists
      | "full" -> Distribution.ProbeFull (sha3 ())
      | "range" ->
        let i = member "segment" j |> to_int in
        if i < 0 || i >= Conversion.n2i Distribution.segments then failwith "no such segment";
        Distribution.ProbeRange (Conversion.i2n i, sha3 ())
      | m -> failwith (Printf.sprintf "unknown mode '%s'" m) in
    Ok { sink = str "sink"; key; mode; tagkey = if mode = Distribution.ProbeExists then "" else tagkey }
  with Failure msg | Yojson.Json_error msg | Type_error (msg, _) -> Error msg

let response_to_line r =
  let code = match r.result with
    | Distribution.NoAnswer c -> [ "code", `Int (Conversion.z2i c) ]
    | _ -> [] in
  Yojson.Basic.to_string
    (`Assoc ([ "sink", `String r.rsink; "key", `String r.rkey; "result", `String (result_name r.result) ]
             @ code @ [ "lat_us", `Int r.lat_us; "us", `Int r.us; "bytes", `Int r.bytes ]))

let response_of_line line =
  let open Yojson.Basic.Util in
  try
    let j = Yojson.Basic.from_string line in
    let str k = member k j |> to_string and int k = member k j |> to_int in
    let code = Option.map Conversion.i2z (member "code" j |> to_int_option) in
    Option.map (fun result ->
        { rsink = str "sink"; rkey = str "key"; result; lat_us = int "lat_us"; us = int "us"; bytes = int "bytes" })
      (result_of_name ?code (str "result"))
  with Yojson.Json_error _ | Type_error _ -> None
