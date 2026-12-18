open Elykseer__Lxr

(* the rules are in theories/SinkRules.v *)

let is_local_host = SinkRules.is_local_host

let check_protocol ?(secure = "https") ?(plain = "http") ~insecure ~host protocol =
  match SinkRules.check_protocol secure plain insecure host protocol with
  | SinkRules.ProtoOk -> Ok ()
  | SinkRules.ProtoClear ->
    Error (Printf.sprintf "refusing to send credentials in clear over %s to '%s' (use %s, or --insecure)" plain host secure)
  | SinkRules.ProtoUnsupported -> Error (Printf.sprintf "unsupported protocol '%s'" (String.lowercase_ascii protocol))

let valid_host = SinkRules.valid_host
let valid_port = SinkRules.valid_port
let valid_path = SinkRules.valid_path
let valid_remote = SinkRules.valid_remote
let valid_prefix = SinkRules.valid_prefix

let member_string j key =
  match j with
  | `Assoc _ -> Yojson.Basic.Util.member key j |> Yojson.Basic.Util.to_string_option
  | _ -> None

let resolve_secret ?(getenv = Sys.getenv_opt) j key =
  SinkRules.resolve_secret getenv (member_string j (key ^ "-env")) (member_string j key)

let has_inline_secret j key =
  SinkRules.has_inline_secret (member_string j (key ^ "-env")) (member_string j key)

let check_config_mode ~insecure ~inline_secrets fp =
  match Unix.stat fp with
  | exception Unix.Unix_error (e, _, _) ->
    Error (Printf.sprintf "cannot access '%s': %s" fp (Unix.error_message e))
  | st ->
    if SinkRules.config_mode_ok insecure inline_secrets (Conversion.i2n st.Unix.st_perm) then Ok ()
    else Error (Printf.sprintf "'%s' contains secrets but is accessible by group or others (mode %o); run: chmod 600 %s" fp st.Unix.st_perm fp)
