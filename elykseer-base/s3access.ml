(* low-level S3 access for the S3 sink in theories/Distribution.v (s3_* axioms).
   Every function makes one synchronous request and returns the HTTP status code,
   or a negated curl error code; the decisions are made in Coq. *)

let extract_s3_region host =
  let ls = String.split_on_char '.' host in
  if List.length ls > 2 then
    List.rev ls |> List.to_seq |> Seq.drop 2 |> List.of_seq |> List.hd
  else
    "us-east-1"

(* requests are signed with AWS SigV4 by curl, using the access and secret key
   that are set as username and password on each request; one client per region
   and per kind of request: ezcurl does not reset the options of a client, so a
   HEAD or a range must not share one with other requests. Sinks run in parallel
   domains, and each has its own clients *)
let client_table : (string * Ezcurl.meth * bool, Ezcurl.t) Hashtbl.t Domain.DLS.key =
  Domain.DLS.new_key (fun () -> Hashtbl.create 2)

(* the time to the first byte of the last request of this domain, in microseconds *)
let latency_us : int ref Domain.DLS.key = Domain.DLS.new_key (fun () -> ref 0)

(* reads and resets it: 0 if there was no request since the last call *)
let take_latency () =
  let l = Domain.DLS.get latency_us in
  let v = !l in
  l := 0; v

let client_for ~meth ~ranged host =
  let clients = Domain.DLS.get client_table in
  let region = extract_s3_region host in
  match Hashtbl.find_opt clients (region, meth, ranged) with
  | Some c -> c
  | None ->
    let c = Ezcurl.make ~set_opts:(fun c ->
        Curl.set_aws_sigv4 c (Printf.sprintf "aws:amz:%s:s3" region);
        (* a hung connection must end, so that the retry scheduler gets its turn:
           30 s to connect, and give up below 1 byte/s for 60 s *)
        Curl.set_connecttimeout c 30;
        Curl.set_lowspeedlimit c 1;
        Curl.set_lowspeedtime c 60;
        (* otherwise curl waits for the body that a HEAD announces *)
        if meth = Ezcurl.HEAD then Curl.set_nobody c true) () in
    Hashtbl.add clients (region, meth, ranged) c; c

(* the one request helper *)
let request ~protocol ~host ~port ~user ~password ~meth ?content ?range path =
  let url = Printf.sprintf "%s://%s:%s%s" protocol host port path in
  let config = Ezcurl.Config.default |>
               Ezcurl.Config.verbose false |> (* DEBUG: set verbose to true *)
               Ezcurl.Config.username user |>
               Ezcurl.Config.password password in
  let client = client_for ~meth ~ranged:(range <> None) host in
  match Ezcurl.http ~config ~client ~headers:[] ~url ~meth ?content ?range () with
  | Ok resp ->
    (* the answer to an upload only comes after it: count the time until it starts *)
    let first = if meth = Ezcurl.PUT then Curl.get_pretransfertime client else Curl.get_starttransfertime client in
    Domain.DLS.get latency_us := int_of_float (first *. 1e6);
    Ok resp
  | Error (code, msg) ->
    Printf.eprintf "error %d : %s\n" (Curl.int_of_curlCode code) msg;
    Error (- (Curl.int_of_curlCode code))

let is_2xx code = code >= 200 && code < 300

(* below the negated curl error codes; next to the local codes in theories/Distribution.v *)
let local_io_error = -1007

let put_object ~protocol ~host ~port ~user ~password ~resource ~file =
  match In_channel.with_open_bin file In_channel.input_all with
  | exception Sys_error msg -> Printf.eprintf "error reading chunk: %s\n" msg; local_io_error
  | data ->
    match request ~protocol ~host ~port ~user ~password ~meth:Ezcurl.PUT ~content:(`String data) resource with
    | Ok resp ->
      if not (is_2xx resp.code) then Printf.eprintf "error HTTP %d for %s\n" resp.code resource;
      resp.code
    | Error code -> code

(* writes the file only on an HTTP success, and never over an existing one *)
let get_object ~protocol ~host ~port ~user ~password ~resource ~file =
  match request ~protocol ~host ~port ~user ~password ~meth:Ezcurl.GET resource with
  | Error code -> code
  | Ok resp when not (is_2xx resp.code) ->
    Printf.eprintf "error HTTP %d for %s\n" resp.code resource;
    resp.code
  | Ok resp ->
    let open Mlcpp_filesystem.Filesystem in
    let _ = create_directories (Path.parent (Path.from_string file)) in
    let existed = Sys.file_exists file in
    match Out_channel.with_open_gen [Open_wronly; Open_creat; Open_excl; Open_binary] 0o666 file
            (fun oc -> Out_channel.output_string oc resp.body) with
    | () -> resp.code
    | exception Sys_error msg ->
      Printf.eprintf "error writing chunk: %s\n" msg;
      (* only remove what this call created *)
      if not existed then (try Sys.remove file with Sys_error _ -> ());
      local_io_error

(* the status and the size of the object; a missing one is an answer, not an error *)
let head_object ~protocol ~host ~port ~user ~password ~resource =
  match request ~protocol ~host ~port ~user ~password ~meth:Ezcurl.HEAD resource with
  | Error code -> code, 0
  | Ok resp when not (is_2xx resp.code) -> resp.code, 0
  | Ok resp ->
    match List.find_map (fun (k, v) ->
        if String.lowercase_ascii k = "content-length" then int_of_string_opt v else None) resp.headers with
    | Some n -> resp.code, n
    | None -> Printf.eprintf "no size in the answer for %s\n" resource; local_io_error, 0

(* the status, the number of bytes received and their SHA3; nothing is written *)
let get_range ~protocol ~host ~port ~user ~password ~resource ~offset ~length =
  let range = Printf.sprintf "%d-%d" offset (offset + length - 1) in
  match request ~protocol ~host ~port ~user ~password ~meth:Ezcurl.GET ~range resource with
  | Error code -> code, 0, ""
  | Ok resp -> resp.code, String.length resp.body, Elykseer_crypto.Sha3_256.string resp.body

(* the text of every <tag>..</tag> in s *)
let extract_all tag s =
  let o = "<" ^ tag ^ ">" and c = "</" ^ tag ^ ">" in
  let find sub from =
    let n = String.length sub and l = String.length s in
    let rec go i = if i + n > l then None else if String.sub s i n = sub then Some i else go (i + 1) in
    go from in
  let rec loop from acc =
    match find o from with
    | None -> List.rev acc
    | Some i ->
      let j = i + String.length o in
      match find c j with
      | None -> List.rev acc
      | Some k -> loop (k + String.length c) (String.sub s j (k - j) :: acc) in
  loop 0 []

(* shortcut: only the first page (1000 objects) of ListObjectsV2; follow NextContinuationToken when a sample over all chunks is needed *)
let list_objects ~protocol ~host ~port ~user ~password ~prefix =
  let pre = if prefix = "" then "" else prefix ^ "/" in
  match request ~protocol ~host ~port ~user ~password ~meth:Ezcurl.GET ("/?list-type=2&prefix=" ^ pre) with
  | Ok resp when is_2xx resp.code ->
    let n = String.length pre in
    extract_all "Key" resp.body
    |> List.filter_map (fun k ->
        if String.length k > n && String.sub k 0 n = pre then Some (String.sub k n (String.length k - n)) else None)
  | Ok resp -> Printf.eprintf "error HTTP %d listing %s\n" resp.code pre; []
  | Error _ -> []
