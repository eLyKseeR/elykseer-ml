(* low-level IMAP access through libcurl for the IMAP sink in
   theories/Distribution.v (imap_* axioms). A chunk is one message in a mailbox,
   with "[prefix/key]" as its subject and the chunk, base64 encoded, as its body.
   Every function returns 200 on success, 404 if there is no message with the
   subject, or a negated curl error code; the decisions are made in Coq *)

type server = {
  protocol : string;
  host : string;
  port : string;
  mailbox : string;
  user : string;
  password : string
}

let ok = 200
let not_found = 404

(* the size of a chunk, and the length of its encoded body: lines of 76 characters.
   shortcut: a body that is one or two bytes short encodes to the same length; its
   content differs, which a probe of the data finds *)
let chunk_size = 262144
let body_length n =
  let chars = 4 * ((n + 2) / 3) in
  chars + 2 * ((chars + 75) / 76)

let encode data =
  let b64 = Base64.encode_string data in
  let n = String.length b64 in
  let b = Buffer.create (body_length (String.length data)) in
  let rec lines i =
    if i < n then begin
      Buffer.add_string b (String.sub b64 i (min 76 (n - i)));
      Buffer.add_string b "\r\n";
      lines (i + 76)
    end in
  lines 0;
  Buffer.contents b

let decode body =
  let b64 = String.concat "" (List.map String.trim (String.split_on_char '\n' body)) in
  match Base64.decode b64 with
  | Ok data -> Some data
  | Error (`Msg msg) -> Printf.eprintf "a message that is not base64: %s\n%!" msg; None

let request s ?upload ?command suffix =
  let url = Printf.sprintf "%s://%s:%s/%s%s" s.protocol s.host s.port (Curlio.encode_path s.mailbox) suffix in
  Curlio.request ~kind:"imap" ?upload ~url (fun c ->
      Curl.set_username c s.user;
      Curl.set_password c s.password;
      Option.iter (Curl.set_customrequest c) command)

let command s cmd =
  match request s ~command:cmd "" with
  | Ok (_, body, _) -> Ok body
  | Error code -> Error code

(* the messages with this text in their subject; the subject holds no quotes *)
let search s subject =
  Result.map (fun body ->
      String.split_on_char '\n' body
      |> List.concat_map (fun line ->
          match String.split_on_char ' ' (String.trim line) with
          | "*" :: "SEARCH" :: uids -> List.filter_map int_of_string_opt uids
          | _ -> []))
    (command s (Printf.sprintf "UID SEARCH UNDELETED HEADER SUBJECT \"%s\"" subject))

(* the messages with exactly this subject. A search is looser than that: Dovecot 2.4
   also answers "[x.lxr.tag]" to "[x.lxr]". One request per message found: libcurl
   returns nothing for a FETCH of several.
   shortcut: a server that sends the subject as a literal is not understood *)
let messages s subject =
  let quoted = "\"" ^ subject ^ "\"" in
  let n = String.length quoted in
  let rec holds answer i =
    i + n <= String.length answer && (String.sub answer i n = quoted || holds answer (i + 1)) in
  Result.bind (search s subject) (fun uids ->
      List.fold_left (fun found uid ->
          Result.bind found (fun found ->
              Result.map (fun answer -> if holds answer 0 then uid :: found else found)
                (command s (Printf.sprintf "UID FETCH %d (ENVELOPE)" uid))))
        (Ok []) uids)

(* the newest message with the subject *)
let find s subject =
  match messages s subject with
  | Error code -> Error code
  | Ok [] -> Error not_found
  | Ok (u :: us) -> Ok (List.fold_left max u us)

let fetch s uid =
  match request s (Printf.sprintf ";UID=%d/;SECTION=TEXT" uid) with
  | Error code -> Error code
  | Ok (_, body, _) -> match decode body with Some d -> Ok d | None -> Error Curlio.local_io_error

let content s subject = Result.bind (find s subject) (fetch s)

(* appends a message; the server stores it whole or not at all *)
let put s ~subject ~file =
  match Curlio.read_file file with
  | None -> Curlio.local_io_error
  | Some data ->
    let message =
      "Subject: " ^ subject ^ "\r\nMIME-Version: 1.0\r\nContent-Type: application/octet-stream\r\n"
      ^ "Content-Transfer-Encoding: base64\r\n\r\n" ^ encode data in
    match request s ~upload:message "" with
    | Ok _ -> ok
    | Error code -> code

let get s ~subject ~file =
  match content s subject with
  | Error code -> code
  | Ok data -> if Curlio.write_new file data then ok else Curlio.local_io_error

(* the number before which BODYSTRUCTURE names the encoding: the size of the body *)
let body_octets answer =
  let a = String.lowercase_ascii answer and tag = "\"base64\" " in
  let n = String.length a and t = String.length tag in
  let rec find i =
    if i + t > n then None
    else if String.sub a i t <> tag then find (i + 1)
    else
      let rec digits j = if j < n && a.[j] >= '0' && a.[j] <= '9' then digits (j + 1) else j in
      let stop = digits (i + t) in
      int_of_string_opt (String.sub a (i + t) (stop - i - t)) in
  find 0

(* the size of the chunk; only a message of another length is downloaded *)
let head s ~subject =
  match find s subject with
  | Error code -> code, 0
  | Ok uid ->
    match command s (Printf.sprintf "UID FETCH %d (BODYSTRUCTURE)" uid) with
    | Error code -> code, 0
    | Ok answer when body_octets answer = Some (body_length chunk_size) -> ok, chunk_size
    | Ok _ ->
      match fetch s uid with
      | Ok data -> ok, String.length data
      | Error code -> code, 0

(* shortcut: the whole message is downloaded for a part of it *)
let range s ~subject ~key ~offset ~length =
  match content s subject with
  | Error code -> code, 0, ""
  | Ok data ->
    let n = max 0 (min length (String.length data - offset)) in
    let part = if n = 0 then "" else String.sub data offset n in
    ok, n, Curlio.digest ~key ~offset ~length part

(* removes every message with the subject. UID EXPUNGE (UIDPLUS) removes only that
   message: a plain EXPUNGE would also remove others that are marked as deleted *)
let delete s ~subject =
  match messages s subject with
  | Error code -> code
  | Ok [] -> not_found
  | Ok uids ->
    List.fold_left (fun code uid ->
        if code <> ok then code else
          match command s (Printf.sprintf "UID STORE %d +FLAGS.SILENT (\\Deleted)" uid) with
          | Error code -> code
          | Ok _ -> match command s (Printf.sprintf "UID EXPUNGE %d" uid) with
            | Error code -> code
            | Ok _ -> ok)
      ok uids

(* the chunk keys with this prefix *)
let list s ~prefix =
  let tag = "[" ^ prefix ^ "/" in
  match search s tag with
  | Error _ | Ok [] -> []
  | Ok uids ->
    match command s (Printf.sprintf "UID FETCH %s (ENVELOPE)" (String.concat "," (List.map string_of_int uids))) with
    | Error _ -> []
    | Ok answer ->
      let t = String.length tag in
      let rec keys i acc =
        match String.index_from_opt answer i '[' with
        | None -> List.rev acc
        | Some j ->
          match String.index_from_opt answer j ']' with
          | Some k when k - j >= t && String.sub answer j t = tag ->
            keys (k + 1) (String.sub answer (j + t) (k - j - t) :: acc)
          | _ -> keys (j + 1) acc in
      List.sort_uniq compare (List.filter (fun k -> Filename.check_suffix k ".lxr") (keys 0 []))
