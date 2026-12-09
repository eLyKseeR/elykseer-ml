(* shared by the low-level sink access: libcurl handles, local files, the time to
   the first byte, and cancelling a transfer *)

(* the flag that cancels the transfer running in this domain (Parallel.race) *)
let cancel : bool Atomic.t option ref Domain.DLS.key = Domain.DLS.new_key (fun () -> ref None)

let cancelled () = match !(Domain.DLS.get cancel) with Some f -> Atomic.get f | None -> false

(* the time to the first byte of the last request of this domain, in microseconds *)
let latency_us : int ref Domain.DLS.key = Domain.DLS.new_key (fun () -> ref 0)

(* reads and resets it: 0 if there was no request since the last call *)
let take_latency () =
  let l = Domain.DLS.get latency_us in
  let v = !l in
  l := 0; v

(* the answer to an upload only comes after it: count the time until it starts *)
let note_latency ~upload c =
  let first = if upload then 0. else Curl.get_starttransfertime c in
  let first = if first > 0. then first else Curl.get_pretransfertime c in
  Domain.DLS.get latency_us := int_of_float (first *. 1e6)

(* a hung connection must end, so that the retry scheduler gets its turn: 30 s to
   connect, and give up below 1 byte/s for 60 s. A cancelled transfer is aborted *)
let limits c =
  Curl.set_nosignal c true;
  Curl.set_connecttimeout c 30;
  Curl.set_lowspeedlimit c 1;
  Curl.set_lowspeedtime c 60;
  Curl.set_noprogress c false;
  Curl.set_progressfunction c (fun _ _ _ _ -> cancelled ())

(* closed when the domain ends *)
let handles : (string, Curl.t) Hashtbl.t Domain.DLS.key =
  Domain.DLS.new_key (fun () ->
      let table = Hashtbl.create 3 in
      Domain.at_exit (fun () -> Hashtbl.iter (fun _ c -> Curl.cleanup c) table);
      table)

(* one request: the response code and the body, or a negated curl error code. There
   is one handle per domain and [kind], so that curl keeps its connections; reset
   clears the options of the last request *)
let request ~kind ?upload ~url setup =
  let table = Domain.DLS.get handles in
  let c = match Hashtbl.find_opt table kind with
    | Some c -> Curl.reset c; c
    | None -> let c = Curl.init () in Hashtbl.add table kind c; c in
  limits c;
  Curl.set_url c url;
  let body = Buffer.create 1024 in
  Curl.set_writefunction c (fun d -> Buffer.add_string body d; String.length d);
  Option.iter (fun data ->
      let sent = ref 0 in
      Curl.set_upload c true;
      Curl.set_infilesize c (String.length data);
      Curl.set_readfunction c (fun n ->
          let k = min n (String.length data - !sent) in
          let part = String.sub data !sent k in
          sent := !sent + k; part))
    upload;
  setup c;
  match Curl.perform c with
  | () ->
    note_latency ~upload:(upload <> None) c;
    Ok (Curl.get_responsecode c, Buffer.contents body, c)
  | exception Curl.CurlException (code, _, _) ->
    if not (cancelled ()) then
      Printf.eprintf "error %d : %s\n%!" (Curl.int_of_curlCode code) (Curl.strerror code);
    Error (- (Curl.int_of_curlCode code))

(* the tag of a part of a chunk: HMAC-SHA3-256 over its offset and length (8 bytes
   each, big endian) and its bytes; hex *)
let mac ~key ~offset ~length data =
  let at = Bytes.create 16 in
  Bytes.set_int64_be at 0 (Int64.of_int offset);
  Bytes.set_int64_be at 8 (Int64.of_int length);
  Elykseer_crypto.Hmac.Sha3_256.string key (Bytes.unsafe_to_string at ^ data)

(* what a ranged read answers: the tag with a tag key, else the SHA3 *)
let digest ~key ~offset ~length data =
  if key = "" then Elykseer_crypto.Sha3_256.string data else mac ~key ~offset ~length data

(* below the negated curl error codes; next to the local codes in theories/Distribution.v *)
let local_io_error = -1007

let read_file file =
  match In_channel.with_open_bin file In_channel.input_all with
  | data -> Some data
  | exception Sys_error msg -> Printf.eprintf "error reading chunk: %s\n%!" msg; None

(* creates the file and its directory; never writes over an existing one *)
let write_new file data =
  let open Mlcpp_filesystem.Filesystem in
  let _ = create_directories (Path.parent (Path.from_string file)) in
  let existed = Sys.file_exists file in
  match Out_channel.with_open_gen [Open_wronly; Open_creat; Open_excl; Open_binary] 0o666 file
          (fun oc -> Out_channel.output_string oc data) with
  | () -> true
  | exception Sys_error msg ->
    Printf.eprintf "error writing chunk: %s\n%!" msg;
    (* only remove what this call created *)
    if not existed then (try Sys.remove file with Sys_error _ -> ());
    false

(* percent encodes a path for a URL, keeping the '/' *)
let encode_path p =
  let b = Buffer.create (String.length p) in
  String.iter (function
      | ('a'..'z' | 'A'..'Z' | '0'..'9' | '-' | '_' | '.' | '~' | '/') as c -> Buffer.add_char b c
      | c -> Printf.bprintf b "%%%02X" (Char.code c))
    p;
  Buffer.contents b

(* the chunk keys "ab/cd/<name>.lxr" below [base]; [entries dir] gives the names in
   a directory *)
let walk_keys entries base =
  let join a b = if a = "" then b else a ^ "/" ^ b in
  List.concat_map (fun d1 ->
      List.concat_map (fun d2 ->
          List.filter_map (fun f ->
              if Filename.check_suffix f ".lxr" then Some (String.concat "/" [d1; d2; f]) else None)
            (entries (join (join base d1) d2)))
        (List.filter (fun d -> String.length d = 2) (entries (join base d1))))
    (List.filter (fun d -> String.length d = 2) (entries base))
