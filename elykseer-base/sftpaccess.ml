(* low-level SFTP access through libcurl (needs one built with libssh2) for the
   SFTP sink in theories/Distribution.v (sftp_* axioms). Every function returns
   200 on success or a negated curl error code; the decisions are made in Coq *)

type server = {
  host : string;
  port : string;
  known_hosts : string;     (* "": the host key is not checked *)
  user : string;
  keyfile : string;         (* "": none *)
  passphrase : string;
  password : string         (* "": none *)
}

let ok = 200

let url s path = Printf.sprintf "sftp://%s:%s%s" s.host s.port (Curlio.encode_path path)

let request s ?upload ?(setup = fun _ -> ()) path =
  Curlio.request ~kind:"sftp" ?upload ~url:(url s path) (fun c ->
      Curl.set_username c s.user;
      if s.known_hosts <> "" then Curl.set_sshknownhosts c s.known_hosts;
      if s.keyfile <> "" then begin
        Curl.set_sshprivatekeyfile c s.keyfile;
        Curl.set_sshpublickeyfile c "";      (* derived from the private key *)
        if s.passphrase <> "" then Curl.set_sslkeypasswd c s.passphrase
      end;
      if s.password <> "" then Curl.set_password c s.password;
      (* without a key file or password: whatever ssh offers, e.g. an agent *)
      begin match (if s.keyfile <> "" then [Curl.SSHAUTH_PUBLICKEY] else [])
                  @ (if s.password <> "" then [Curl.SSHAUTH_PASSWORD] else []) with
        | [] -> ()
        | types -> Curl.set_sshauthtypes c types
      end;
      setup c)

let status = function
  | Ok _ -> ok
  | Error code -> code

(* a command on the server; the paths hold no quotes (checked by the configuration) *)
let command s commands =
  status (request s ~setup:(fun c -> Curl.set_nobody c true; Curl.set_quote c commands) "/")

let quoted p = "\"" ^ p ^ "\""

let delete s ~resource = command s [ "rm " ^ quoted resource ]

(* uploads to [part] and renames it. SFTP does not rename over a file: one that is
   in the way (of the wrong size, or content) is removed first *)
let put s ~resource ~part ~file =
  match Curlio.read_file file with
  | None -> Curlio.local_io_error
  | Some data ->
    let code = status (request s ~upload:data part ~setup:(fun c ->
        Curl.set_ftpcreatemissingdirs c true;
        Curl.set_postquote c [ "*rm " ^ quoted resource;     (* '*': may fail *)
                               "rename " ^ quoted part ^ " " ^ quoted resource ])) in
    if code <> ok then ignore (delete s ~resource:part);
    code

let get s ~resource ~file =
  match request s resource with
  | Error code -> code
  | Ok (_, body, _) -> if Curlio.write_new file body then ok else Curlio.local_io_error

let head s ~resource =
  match request s ~setup:(fun c -> Curl.set_nobody c true) resource with
  | Error code -> code, 0
  | Ok (_, _, c) ->
    let n = int_of_float (Curl.get_contentlengthdownload c) in
    if n >= 0 then ok, n
    else (Printf.eprintf "no size for %s\n%!" resource; Curlio.local_io_error, 0)

let range s ~resource ~key ~offset ~length =
  match request s ~setup:(fun c -> Curl.set_range c (Printf.sprintf "%d-%d" offset (offset + length - 1))) resource with
  | Error code -> code, 0, ""
  | Ok (_, body, _) -> ok, String.length body, Curlio.digest ~key ~offset ~length body

let entries s dir =
  match request s ~setup:(fun c -> Curl.set_ftplistonly c true) (dir ^ "/") with
  | Error _ -> []
  | Ok (_, body, _) -> String.split_on_char '\n' body |> List.filter (fun n -> n <> "" && n <> "." && n <> "..")

(* the chunk keys below the directory [base] *)
let list s ~base = Curlio.walk_keys (entries s) base
