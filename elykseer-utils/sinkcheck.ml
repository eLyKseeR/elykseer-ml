let is_local_host host =
  match String.lowercase_ascii host with
  | "localhost" | "::1" | "[::1]" -> true
  | h -> String.starts_with ~prefix:"127." h

let check_protocol ?(secure = "https") ?(plain = "http") ~insecure ~host protocol =
  match String.lowercase_ascii protocol with
  | p when p = secure -> Ok ()
  | p when p = plain && (insecure || is_local_host host) -> Ok ()
  | p when p = plain ->
    Error (Printf.sprintf "refusing to send credentials in clear over %s to '%s' (use %s, or --insecure)" plain host secure)
  | p -> Error (Printf.sprintf "unsupported protocol '%s'" p)

(* values that end up in a URL, a command to a server or an argument of a program *)

let printable c = c >= ' ' && c <> '\127'

let valid_host h =
  h <> "" && h.[0] <> '-'
  && String.for_all (function 'a'..'z' | 'A'..'Z' | '0'..'9' | '.' | '-' | ':' | '[' | ']' | '_' -> true | _ -> false) h

let valid_port p = p <> "" && String.length p <= 5 && String.for_all (function '0'..'9' -> true | _ -> false) p

(* no control characters (they would end a command), quotes or backslashes *)
let valid_path p = String.for_all (fun c -> printable c && c <> '"' && c <> '\\') p

let valid_remote r = r <> "" && r.[0] <> '-' && String.for_all printable r

(* a prefix inside "[..]" in a search of a mailbox *)
let valid_prefix p =
  valid_path p && String.for_all (fun c -> c < '\128' && c <> '[' && c <> ']') p

let member_string j key =
  match j with
  | `Assoc _ -> Yojson.Basic.Util.member key j |> Yojson.Basic.Util.to_string_option
  | _ -> None

let resolve_secret ?(getenv = Sys.getenv_opt) j key =
  match member_string j (key ^ "-env") with
  | Some var -> getenv var
  | None -> member_string j key

let has_inline_secret j key =
  member_string j (key ^ "-env") = None && member_string j key <> None

let check_config_mode ~insecure ~inline_secrets fp =
  match Unix.stat fp with
  | exception Unix.Unix_error (e, _, _) ->
    Error (Printf.sprintf "cannot access '%s': %s" fp (Unix.error_message e))
  | st ->
    if inline_secrets && not insecure && st.Unix.st_perm land 0o077 <> 0 then
      Error (Printf.sprintf "'%s' contains secrets but is accessible by group or others (mode %o); run: chmod 600 %s" fp st.Unix.st_perm fp)
    else Ok ()
