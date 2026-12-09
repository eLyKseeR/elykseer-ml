(* low-level S3 access for the S3 sink in theories/Distribution.v (s3_* axioms).
   Every function makes one synchronous request and returns the HTTP status code,
   or a negated curl error code; the decisions are made in Coq. *)

(* "eu-west-3", "us-west-004": two letters, words, a number *)
let is_region label =
  match String.split_on_char '-' label with
  | cc :: (_ :: _ :: _ as rest) ->
    String.length cc = 2 && String.for_all (function 'a'..'z' -> true | _ -> false) cc
    && (let digits = List.nth rest (List.length rest - 1) in
        digits <> "" && String.for_all (function '0'..'9' -> true | _ -> false) digits)
    && List.for_all (fun w -> w <> "") rest
  | _ -> false

(* the region that signs a request: the label of the host that names one
   (s3.eu-west-3.amazonaws.com), else the default of S3 servers *)
let extract_s3_region host =
  Option.value (List.find_opt is_region (String.split_on_char '.' host)) ~default:"us-east-1"

(* requests are signed with AWS SigV4 by curl, using the access and secret key
   that are set as username and password on each request; one client per region
   and per kind of request: ezcurl does not reset the options of a client, so a
   HEAD or a range must not share one with other requests. Sinks run in parallel
   domains, and each has its own clients *)
let client_table : (string * Ezcurl.meth * bool, Ezcurl.t * Curl.t) Hashtbl.t Domain.DLS.key =
  Domain.DLS.new_key (fun () -> Hashtbl.create 2)

let client_for ~meth ~ranged host =
  let clients = Domain.DLS.get client_table in
  let region = extract_s3_region host in
  match Hashtbl.find_opt clients (region, meth, ranged) with
  | Some c -> c
  | None ->
    (* the handle is taken in set_opts: ezcurl versions differ in what a client is *)
    let handle = ref None in
    let c = Ezcurl.make ~set_opts:(fun c ->
        handle := Some c;
        Curl.set_aws_sigv4 c (Printf.sprintf "aws:amz:%s:s3" region);
        Curlio.limits c;
        (* otherwise curl waits for the body that a HEAD announces *)
        if meth = Ezcurl.HEAD then Curl.set_nobody c true) () in
    let c = (c, Option.get !handle) in
    Hashtbl.add clients (region, meth, ranged) c; c

(* the one request helper *)
let request ~protocol ~host ~port ~user ~password ~meth ?content ?range path =
  let url = Printf.sprintf "%s://%s:%s%s" protocol host port path in
  let config = Ezcurl.Config.default |>
               Ezcurl.Config.verbose false |> (* DEBUG: set verbose to true *)
               Ezcurl.Config.username user |>
               Ezcurl.Config.password password in
  let client, handle = client_for ~meth ~ranged:(range <> None) host in
  match Ezcurl.http ~config ~client ~headers:[] ~url ~meth ?content ?range () with
  | Ok resp ->
    Curlio.note_latency ~upload:(meth = Ezcurl.PUT) handle;
    Ok resp
  | Error (code, msg) ->
    Printf.eprintf "error %d : %s\n" (Curl.int_of_curlCode code) msg;
    Error (- (Curl.int_of_curlCode code))

let is_2xx code = code >= 200 && code < 300


let put_object ~protocol ~host ~port ~user ~password ~resource ~file =
  match Curlio.read_file file with
  | None -> Curlio.local_io_error
  | Some data ->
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
  | Ok resp -> if Curlio.write_new file resp.body then resp.code else Curlio.local_io_error

let delete_object ~protocol ~host ~port ~user ~password ~resource =
  match request ~protocol ~host ~port ~user ~password ~meth:Ezcurl.DELETE resource with
  | Ok resp -> resp.code
  | Error code -> code

(* the status and the size of the object; a missing one is an answer, not an error *)
let head_object ~protocol ~host ~port ~user ~password ~resource =
  match request ~protocol ~host ~port ~user ~password ~meth:Ezcurl.HEAD resource with
  | Error code -> code, 0
  | Ok resp when not (is_2xx resp.code) -> resp.code, 0
  | Ok resp ->
    match List.find_map (fun (k, v) ->
        if String.lowercase_ascii k = "content-length" then int_of_string_opt v else None) resp.headers with
    | Some n -> resp.code, n
    | None -> Printf.eprintf "no size in the answer for %s\n" resource; Curlio.local_io_error, 0

(* the status, the number of bytes received and their digest; nothing is written *)
let get_range ~protocol ~host ~port ~user ~password ~resource ~key ~offset ~length =
  let range = Printf.sprintf "%d-%d" offset (offset + length - 1) in
  match request ~protocol ~host ~port ~user ~password ~meth:Ezcurl.GET ~range resource with
  | Error code -> code, 0, ""
  | Ok resp -> resp.code, String.length resp.body, Curlio.digest ~key ~offset ~length resp.body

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
        if String.length k > n && String.sub k 0 n = pre && Filename.check_suffix k ".lxr" then Some (String.sub k n (String.length k - n)) else None)
  | Ok resp -> Printf.eprintf "error HTTP %d listing %s\n" resp.code pre; []
  | Error _ -> []
