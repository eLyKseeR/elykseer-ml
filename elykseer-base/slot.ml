type t
type b = Mlcpp_cstdio.Cstdio.File.Buffer.ta
type cipher = Chacha20 | Aes256ctr

external cpp_slot_configure : bool -> int -> int -> unit = "cpp_slot_configure"
external cpp_slot_adopt : b -> t = "cpp_slot_adopt"
external cpp_slot_get : t -> int -> int -> b -> int = "cpp_slot_get"
external cpp_slot_length : t -> int = "cpp_slot_length"
external cpp_slot_raw : t -> int -> int -> string = "cpp_slot_raw"

let cipher_to_int = function Chacha20 -> 0 | Aes256ctr -> 1

let env_seal () =
  match Sys.getenv_opt "LXR_SEAL" with
  | Some ("0" | "off" | "no" | "false") -> false
  | _ -> true

let env_cipher () =
  match Sys.getenv_opt "LXR_CIPHER" with
  | Some "chacha20" -> Chacha20
  | _ -> Aes256ctr

let env_threads () =
  match Option.bind (Sys.getenv_opt "LXR_THREADS") int_of_string_opt with
  | Some n when n >= 0 -> n
  | _ -> 0

let configure ?(seal = env_seal ()) ?(cipher = env_cipher ()) ?(threads = env_threads ()) () =
  cpp_slot_configure seal (cipher_to_int cipher) threads

let () = configure ()

let adopt b =
  try cpp_slot_adopt b
  with Failure m -> raise (Assembly.Content_error ("adopt: " ^ m))

let get ~src ~sz ~pos ~tgt =
  cpp_slot_get src sz pos tgt |> Assembly.check "get_content" sz pos

let length = cpp_slot_length

module Debug = struct
  let raw t ~pos ~len = cpp_slot_raw t pos len
end
