module C = Elykseer_crypto
(* not Elykseer_crypto.Base64: it stops at the first zero byte *)
module Buffer = Mlcpp_cstdio.Cstdio.File.Buffer

exception Unreadable of string

type keys = { kid : string; data_key : C.Key256.t; name_key : string }

let current : keys option ref = ref None

let install (k : Keyring.keys) =
  current := Some { kid = k.kid; data_key = C.Key256.from_hex k.data_key; name_key = k.name_key }

let uninstall () = current := None

let installed () = !current <> None

let name kind id =
  match !current with
  | None -> id
  | Some k -> C.Hmac.Sha3_256.string k.name_key (kind ^ "\000" ^ id)

let json_type = Irmin.Contents.Json_value.t

let aad path = String.concat "/" path

let seal path value =
  match !current with
  | None -> value
  | Some k ->
    let plain = Irmin.Type.to_json_string json_type value in
    let len = String.length plain in
    let nonce = C.Key96.mk () in
    let buf = Buffer.create (len + 16) in
    Buffer.copy_string plain buf 0;
    let n, buf = C.Aes256gcm.encrypt nonce k.data_key (aad path) (Buffer.size buf) buf len in
    if n <> len + 16 then raise (Unreadable "cannot encrypt an entry");
    let data = String.init n (Buffer.get buf) in
    `O [ "kid", `String k.kid
       ; "nonce", `String (C.Key96.to_hex nonce)
       ; "data", `String (Base64.encode_string data) ]

let is_sealed = function
  | `O o -> List.mem_assoc "data" o && List.mem_assoc "nonce" o && List.mem_assoc "kid" o
  | _ -> false

let unseal path value =
  match !current, is_sealed value with
  | None, false -> value
  | None, true -> raise (Unreadable "the entry is encrypted, and there are no keys")
  | Some _, false -> raise (Unreadable "the entry is not encrypted")
  | Some k, true ->
    let field f = match value with
      | `O o -> (match List.assoc_opt f o with Some (`String s) -> s | _ -> raise (Unreadable "the entry is damaged"))
      | _ -> raise (Unreadable "the entry is damaged") in
    if field "kid" <> k.kid then raise (Unreadable "the entry is encrypted with other keys");
    let nonce = try C.Key96.from_hex (field "nonce") with _ -> raise (Unreadable "the entry is damaged") in
    let data = match Base64.decode (field "data") with
      | Ok d when String.length d > 16 -> d
      | _ -> raise (Unreadable "the entry is damaged") in
    let buf = Buffer.create (String.length data) in
    Buffer.copy_string data buf 0;
    let n, buf = C.Aes256gcm.decrypt nonce k.data_key (aad path) (String.length data) buf in
    if n < 0 then raise (Unreadable "the entry does not authenticate: tampered with, or moved");
    let plain = String.init n (Buffer.get buf) in
    match Irmin.Type.of_json_string json_type plain with
    | Ok v -> v
    | Error _ -> raise (Unreadable "the entry is damaged")
