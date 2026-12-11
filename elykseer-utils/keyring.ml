open Lwt.Syntax

module Gpg = Elykseer_crypto_gpg.Gpg
module Git_store = Irmin_git_unix.FS.KV(Irmin.Contents.Json_value)
module Git_info = Irmin_unix.Info(Git_store.Info)

type keys = { kid : string; data_key : string; name_key : string }

type t = Git_store.t

let version = "1"

let open_repo path =
  let* repo = Git_store.Repo.v (Irmin_git.config ~bare:true path) in
  Git_store.main repo

let close db = Git_store.Repo.close (Git_store.repo db)

let repo_path my_id = [my_id; "keyring"; "keys"]

let is_hex s = s <> "" && String.for_all (function '0'..'9' | 'a'..'f' | 'A'..'F' -> true | _ -> false) s

(* the full fingerprint, in upper case *)
let fingerprint s =
  let s = String.concat "" (String.split_on_char ' ' (String.trim s)) in
  if is_hex s && (String.length s = 40 || String.length s = 64)
  then Ok (String.uppercase_ascii s)
  else Error (Printf.sprintf "'%s' is not a full fingerprint (40 or 64 hexadecimal digits)" s)

let all_ok l =
  List.fold_right (fun r acc -> match r, acc with
      | Ok x, Ok xs -> Ok (x :: xs)
      | Error e, _ | _, Error e -> Error e) l (Ok [])

let recipient_list l =
  match all_ok (List.map fingerprint l) with
  | Error e -> Error e
  | Ok fprs ->
    let fprs = List.sort_uniq compare fprs in
    if List.length fprs < 2
    then Error "at least two different recipients are needed: the second one is for recovery, kept offline"
    else Ok fprs

(* what is signed and encrypted. my_id and kid bind it to its place, so that a
   copy under another identity is refused *)
let payload my_id k recipients =
  Yojson.Safe.to_string
    (`Assoc [ "version", `String version
            ; "my_id", `String my_id
            ; "kid", `String k.kid
            ; "data_key", `String k.data_key
            ; "name_key", `String k.name_key
            ; "recipients", `List (List.map (fun r -> `String r) recipients) ])

let info = Git_info.v ~author:"lxr_keyring" "%s"

let store db my_id k recipients signer =
  match Gpg.sign_encrypt ~recipients ~signer (payload my_id k recipients) with
  | Error why -> Lwt.return (Error ("cannot encrypt the keyring: " ^ why))
  | Ok message ->
    try%lwt
      let* () = Git_store.set_exn ~info:(info "keyring") db (repo_path my_id)
          (`O [ "version", `String version; "kid", `String k.kid; "message", `String message ]) in
      Lwt.return (Ok ())
    with e -> Lwt.return (Error ("cannot store the keyring: " ^ Printexc.to_string e))

let hex_key what s =
  if String.length s = 64 && is_hex s then Ok s else Error (what ^ " is damaged")

let parse my_id ~kid payload =
  try
    let open Yojson.Safe.Util in
    let j = Yojson.Safe.from_string payload in
    let str f = j |> member f |> to_string in
    if str "version" <> version then Error "unknown version of the keyring"
    else if str "my_id" <> my_id then Error "the keyring belongs to another identity"
    else if str "kid" <> kid then Error "the keyring does not match its key id"
    else
      match hex_key "the data key" (str "data_key"), hex_key "the name key" (str "name_key") with
      | Ok data_key, Ok name_key ->
        let recipients = j |> member "recipients" |> to_list |> List.map to_string in
        Ok ({ kid; data_key; name_key }, recipients)
      | Error e, _ | _, Error e -> Error e
  with Yojson.Json_error _ | Yojson.Safe.Util.Type_error _ -> Error "the keyring is damaged"

let load db ~my_id ~signer =
  match fingerprint signer with
  | Error e -> Lwt.return (Error e)
  | Ok signer ->
    let* v = Git_store.find db (repo_path my_id) in
    Lwt.return @@ match v with
    | None -> Error (Printf.sprintf "no keyring for identity '%s': make one with lxr_keyring init" my_id)
    | Some (`O fields) ->
      (match List.assoc_opt "kid" fields, List.assoc_opt "message" fields with
       | Some (`String kid), Some (`String message) ->
         (match Gpg.decrypt_verify ~signer message with
          | Error why -> Error ("cannot read the keyring: " ^ why)
          | Ok plain -> parse my_id ~kid plain)
       | _ -> Error "the keyring is damaged")
    | Some _ -> Error "the keyring is damaged"

(* shortcut: two writers that start at the same time may both pass this check;
   keyrings are made once, by hand *)
let init db ~my_id ~signer ~recipients =
  match fingerprint signer, recipient_list recipients with
  | Error e, _ | _, Error e -> Lwt.return (Error e)
  | Ok signer, Ok recipients ->
    let* existing = Git_store.mem db (repo_path my_id) in
    if existing then Lwt.return (Error (Printf.sprintf "identity '%s' has a keyring already" my_id))
    else
      let k = { kid = Elykseer_crypto.Key128.(to_hex (mk ()))
              ; data_key = Elykseer_crypto.Key256.(to_hex (mk ()))
              ; name_key = Elykseer_crypto.Key256.(to_hex (mk ())) } in
      let* r = store db my_id k recipients signer in
      Lwt.return (Result.map (fun () -> k) r)

let set_recipients db ~my_id ~signer recipients =
  match fingerprint signer, recipient_list recipients with
  | Error e, _ | _, Error e -> Lwt.return (Error e)
  | Ok signer, Ok recipients ->
    let* cur = load db ~my_id ~signer in
    match cur with
    | Error e -> Lwt.return (Error e)
    | Ok (k, _) -> store db my_id k recipients signer
