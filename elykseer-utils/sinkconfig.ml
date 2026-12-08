open Elykseer__Lxr

let from_json_fs_sink c nm cs ac =
  match nm with
  | None -> None
  | Some name ->
    match Yojson.Basic.Util.member "user" cs |> Yojson.Basic.Util.to_string_option with
    | None -> None
    | Some user ->
      match Yojson.Basic.Util.member "basepath" ac |> Yojson.Basic.Util.to_string_option with
      | None -> None
      | Some basepath ->
        let smap = List.fold_left (fun acc (k,v) -> Distribution.SMap.add k v acc ) Distribution.SMap.empty  [("name", name); ("user", user); ("basepath", basepath)] in
        match Distribution.FSSink.init c smap with
        | None -> None
        | Some s -> Some (Distribution.FS s)

let from_json_s3_sink ~insecure c nm cs ac =
  match nm with
  | None -> None
  | Some name ->
    match Sinkcheck.resolve_secret cs "access-key" with
    | None -> Printf.eprintf "sink '%s': missing access-key (or access-key-env)\n" name; None
    | Some user ->
      match Sinkcheck.resolve_secret cs "secret-key" with
      | None -> Printf.eprintf "sink '%s': missing secret-key (or secret-key-env)\n" name; None
      | Some password ->
        match Yojson.Basic.Util.member "bucket" ac |> Yojson.Basic.Util.to_string_option with
        | None -> None
        | Some bucket ->
          let prefix = match Yojson.Basic.Util.member "prefix" ac |> Yojson.Basic.Util.to_string_option with
            | None -> ""
            | Some prefix -> prefix
            in
            match Yojson.Basic.Util.member "host" ac |> Yojson.Basic.Util.to_string_option with
            | None -> None
            | Some host ->
              match Yojson.Basic.Util.member "port" ac |> Yojson.Basic.Util.to_string_option with
              | None -> None
              | Some port ->
                match Yojson.Basic.Util.member "protocol" ac |> Yojson.Basic.Util.to_string_option with
                | None -> None
                | Some protocol ->
                  match Sinkcheck.check_protocol ~insecure ~host protocol with
                  | Error msg -> Printf.eprintf "sink '%s': %s\n" name msg; None
                  | Ok () ->
                  let smap = List.fold_left (fun acc (k,v) -> Distribution.SMap.add k v acc ) Distribution.SMap.empty  [("name", name); ("access", user); ("secret", password); ("bucket", bucket); ("prefix", prefix); ("protocol", protocol); ("host", host); ("port", port)] in
                  Distribution.S3Sink.init c smap

(** the sinks added in 1.1: each has a name, fields that are checked, and secrets *)

let ( let* ) = Result.bind

let member_opt j k = match j with `Assoc _ -> Yojson.Basic.Util.member k j | _ -> `Null

(* a field of an object; [Error] names what is wrong with it *)
let checked ?default j key valid =
  match member_opt j key, default with
  | `String v, _ when valid v -> Ok v
  | `Null, Some d -> Ok d
  | `Null, None -> Error ("missing " ^ key)
  | _ -> Error ("invalid " ^ key)

(* "" if not configured; a variable that is named must be set *)
let secret cs key =
  match Sinkcheck.resolve_secret cs key with
  | Some v -> Ok v
  | None when member_opt cs (key ^ "-env") = `Null -> Ok ""
  | None -> Error (Printf.sprintf "the environment variable of %s-env is not set" key)

let required key = function
  | Ok "" -> Error (Printf.sprintf "missing %s (or %s-env)" key key)
  | r -> r

let smap_of kvs = List.fold_left (fun acc (k,v) -> Distribution.SMap.add k v acc) Distribution.SMap.empty kvs

(* no trailing '/' *)
let rec trim_slash p =
  if String.ends_with ~suffix:"/" p then trim_slash (String.sub p 0 (String.length p - 1)) else p

let non_empty v = v <> "" && Sinkcheck.valid_path v

let dav_fields ~insecure cs ac =
  let* user = checked cs "user" non_empty in
  let* password = required "password" (secret cs "password") in
  let* host = checked ac "host" Sinkcheck.valid_host in
  let* protocol = checked ~default:"https" ac "protocol" non_empty in
  let* () = Sinkcheck.check_protocol ~insecure ~host protocol in
  let* port = checked ~default:(if protocol = "http" then "80" else "443") ac "port" Sinkcheck.valid_port in
  let* base = checked ~default:"" ac "basepath" Sinkcheck.valid_path in
  let base = trim_slash base in
  let base = if base = "" || base.[0] = '/' then base else "/" ^ base in
  Ok [ "user", user; "password", password; "protocol", protocol; "host", host; "port", port; "basepath", base ]

let sftp_fields ~insecure cs ac =
  let* user = checked cs "user" non_empty in
  let* identity = checked ~default:"" cs "identity-file" Sinkcheck.valid_path in
  let* passphrase = secret cs "passphrase" in
  let* password = secret cs "password" in
  let* _ = checked ~default:"sftp" ac "protocol" (( = ) "sftp") in
  let* host = checked ac "host" Sinkcheck.valid_host in
  let* port = checked ~default:"22" ac "port" Sinkcheck.valid_port in
  let* base = checked ac "basepath" (fun p -> non_empty p && p.[0] = '/') in
  (* the host key is checked, unless --insecure and no file is named *)
  let default_hosts =
    if insecure then "" else Filename.concat (Option.value (Sys.getenv_opt "HOME") ~default:"") ".ssh/known_hosts" in
  let* known_hosts = checked ~default:default_hosts ac "known-hosts" non_empty in
  Ok [ "user", user; "identity-file", identity; "passphrase", passphrase; "password", password;
       "host", host; "port", port; "basepath", trim_slash base; "known-hosts", known_hosts ]

(* the credentials are in the configuration of rclone *)
let rclone_fields ac =
  let* remote = checked ac "remote" Sinkcheck.valid_remote in
  let* path = checked ~default:"" ac "path" Sinkcheck.valid_path in
  let* config = checked ~default:"" ac "config" Sinkcheck.valid_path in
  let path = if path = "/" then path else trim_slash path in
  Ok [ "remote", remote; "path", path; "config", config ]

let imap_fields ~insecure cs ac =
  let* user = checked cs "user" non_empty in
  let* password = required "password" (secret cs "password") in
  let* host = checked ac "host" Sinkcheck.valid_host in
  let* protocol = checked ~default:"imaps" ac "protocol" non_empty in
  let* () = Sinkcheck.check_protocol ~secure:"imaps" ~plain:"imap" ~insecure ~host protocol in
  let* port = checked ~default:(if protocol = "imap" then "143" else "993") ac "port" Sinkcheck.valid_port in
  let* mailbox = checked ~default:"INBOX" ac "mailbox" (fun m -> non_empty m && Sinkcheck.valid_prefix m) in
  let* prefix = checked ~default:"lxr" ac "prefix" Sinkcheck.valid_prefix in
  Ok [ "user", user; "password", password; "protocol", protocol; "host", host; "port", port;
       "mailbox", mailbox; "prefix", prefix ]

let from_fields c nm fields init wrap =
  match nm with
  | None -> Printf.eprintf "a sink without a name\n"; None
  | Some name ->
    match fields with
    | Error msg -> Printf.eprintf "sink '%s': %s\n" name msg; None
    | Ok kvs -> Option.map wrap (init c (smap_of (("name", name) :: kvs)))

let rec nat_of_int n = if n <= 0 then O else S (nat_of_int (n - 1))
let rec int_of_nat = function O -> 0 | S n -> 1 + int_of_nat n

(* attempts are counted in unary (nat): keep them small *)
let max_max_attempts = 100

(* the optional "retry" object of a sink overrides the defaults of its type *)
let with_retry name s (p : Distribution.retrypolicy) : Distribution.retrypolicy option =
  match Yojson.Basic.Util.member "retry" s with
  | `Null -> Some p
  | `Assoc _ as r ->
    let field k = match Yojson.Basic.Util.member k r with
      | `Null -> Ok None
      | `Int i when i >= 0 && (k <> "max_attempts" || i <= max_max_attempts) -> Ok (Some i)
      | _ -> Error k in
    begin match field "max_attempts", field "base_delay_ms", field "max_delay_ms", field "deadline_ms" with
    | Ok a, Ok b, Ok m, Ok d ->
      let n o dflt = match o with Some i -> Conversion.i2n i | None -> dflt in
      Some { Distribution.max_attempts = (match a with Some i -> nat_of_int i | None -> p.max_attempts);
             base_delay_ms = n b p.base_delay_ms;
             max_delay_ms = n m p.max_delay_ms;
             deadline_ms = n d p.deadline_ms }
    | Error k, _, _, _ | _, Error k, _, _ | _, _, Error k, _ | _, _, _, Error k ->
      Printf.eprintf "sink '%s': retry.%s must be a non-negative integer%s\n" name k
        (if k = "max_attempts" then Printf.sprintf " up to %d" max_max_attempts else ""); None
    end
  | _ -> Printf.eprintf "sink '%s': retry must be an object\n" name; None

let set_retry s sink =
  let set name policy wrap = Option.map wrap (with_retry name s policy) in
  match sink with
  | None -> None
  | Some (Distribution.FS x) -> set x.name x.retry (fun r -> Distribution.FS { x with retry = r })
  | Some (Distribution.S3 x) -> set x.name x.retry (fun r -> Distribution.S3 { x with retry = r })
  | Some (Distribution.DAV x) -> set x.name x.retry (fun r -> Distribution.DAV { x with retry = r })
  | Some (Distribution.SFTP x) -> set x.name x.retry (fun r -> Distribution.SFTP { x with retry = r })
  | Some (Distribution.RCLONE x) -> set x.name x.retry (fun r -> Distribution.RCLONE { x with retry = r })
  | Some (Distribution.IMAP x) -> set x.name x.retry (fun r -> Distribution.IMAP { x with retry = r })

let kind = function
  | Distribution.FS _ -> "FS"
  | Distribution.S3 _ -> "S3"
  | Distribution.DAV _ -> "WebDAV"
  | Distribution.SFTP _ -> "SFTP"
  | Distribution.RCLONE _ -> "rclone"
  | Distribution.IMAP _ -> "IMAP"

let from_json_sink ~insecure c s =
  let ty = Yojson.Basic.Util.member "type" s |> Yojson.Basic.Util.to_string_option
  and nm = Yojson.Basic.Util.member "name" s |> Yojson.Basic.Util.to_string_option
  and cs = Yojson.Basic.Util.member "credentials" s
  and ac = Yojson.Basic.Util.member "access" s in
  (* let () = Printf.printf "   sink: %s\n" (match nm with | None -> "??" | Some nm' -> nm') in *)
  set_retry s @@ match ty with
  | Some "FS" -> from_json_fs_sink c nm cs ac
  | Some "S3" -> Option.map (fun s -> Distribution.S3 s) (from_json_s3_sink ~insecure c nm cs ac)
  | Some "WebDAV" ->
    from_fields c nm (dav_fields ~insecure cs ac) Distribution.DavSink.init (fun s -> Distribution.DAV s)
  | Some "SFTP" ->
    from_fields c nm (sftp_fields ~insecure cs ac) Distribution.SftpSink.init (fun s -> Distribution.SFTP s)
  | Some "rclone" ->
    from_fields c nm (rclone_fields ac) Distribution.RcloneSink.init (fun s -> Distribution.RCLONE s)
  | Some "IMAP" ->
    from_fields c nm (imap_fields ~insecure cs ac) Distribution.ImapSink.init (fun s -> Distribution.IMAP s)
  | other ->
    Printf.eprintf "sink '%s': unknown type '%s' (known: FS, S3, WebDAV, SFTP, rclone, IMAP)\n"
      (Option.value nm ~default:"?") (Option.value other ~default:"");
    None

(* the record of a distribution refers to a sink by its name: a name used twice is invalid *)
let unique_names sinks =
  List.fold_left_map (fun seen sink ->
      match sink with
      | None -> (seen, None)
      | Some s ->
        let n = Distribution.sink_name s in
        if List.mem n seen then begin
          Printf.eprintf "sink name '%s' is used twice\n" n; (seen, None) end
        else (n :: seen, sink))
    [] sinks |> snd

let from_json_sinks ~insecure c j =
  match Yojson.Basic.Util.member "sinks" j with
  | `Null -> []
  | j' -> Yojson.Basic.Util.to_list j' |> List.map (from_json_sink ~insecure c) |> unique_names

let has_inline_secrets j =
  match Yojson.Basic.Util.member "sinks" j with
  | `List ss -> List.exists (fun s ->
                  let cs = Yojson.Basic.Util.member "credentials" s in
                  List.exists (Sinkcheck.has_inline_secret cs) ["access-key"; "secret-key"; "password"; "passphrase"]) ss
  | _ -> false

let load ~insecure c path =
  try
    let j = Yojson.Basic.from_file path in
    match Sinkcheck.check_config_mode ~insecure ~inline_secrets:(has_inline_secrets j) path with
    | Error msg -> Error msg
    | Ok () ->
      let sinks = from_json_sinks ~insecure c j in
      if List.exists Option.is_none sinks then Error (Printf.sprintf "invalid sink configuration in '%s'" path)
      else Ok (j, List.filter_map Fun.id sinks)
  with Sys_error msg | Yojson.Json_error msg | Yojson.Basic.Util.Type_error (msg, _) ->
    Error (Printf.sprintf "cannot read sink configuration '%s': %s" path msg)

type cost = { storage_gb_month : float; egress_gb : float; get_per_1000 : float; put_per_1000 : float }

let no_cost = { storage_gb_month = 0.; egress_gb = 0.; get_per_1000 = 0.; put_per_1000 = 0. }

(* a price that is not given counts as 0 *)
let cost_of_json name c =
  let field k = match Yojson.Basic.Util.member k c with
    | `Null -> Ok 0.
    | `Int i when i >= 0 -> Ok (float_of_int i)
    | `Float f when f >= 0. -> Ok f
    | _ -> Error (Printf.sprintf "sink '%s': cost.%s must be a non-negative number" name k) in
  match field "storage-gb-month", field "egress-gb", field "get-per-1000", field "put-per-1000" with
  | Ok storage_gb_month, Ok egress_gb, Ok get_per_1000, Ok put_per_1000 ->
    Ok { storage_gb_month; egress_gb; get_per_1000; put_per_1000 }
  | Error e, _, _, _ | _, Error e, _, _ | _, _, Error e, _ | _, _, _, Error e -> Error e

let costs j =
  let open Yojson.Basic.Util in
  try
    List.fold_left (fun acc s ->
        match acc, member "cost" s with
        | Error _, _ | _, `Null -> acc
        | Ok l, c ->
          let name = member "name" s |> to_string in
          Result.map (fun cost -> (name, cost) :: l) (cost_of_json name c))
      (Ok []) (match member "sinks" j with `Null -> [] | l -> to_list l)
  with Type_error (msg, _) -> Error ("invalid cost in the sink configuration: " ^ msg)

let currency j =
  let open Yojson.Basic.Util in
  try member "defaults" j |> member "currency" |> to_string_option |> Option.value ~default:""
  with Type_error _ -> ""

let default_time_value = 3600

(* "defaults.time-value": seconds one accepts to wait to save one unit of currency *)
let time_value j =
  let open Yojson.Basic.Util in
  let invalid = Error "defaults.time-value must be a non-negative number" in
  try match member "defaults" j with
    | `Null -> Ok default_time_value
    | d -> match member "time-value" d with
      | `Null -> Ok default_time_value
      | `Int i when i >= 0 -> Ok i
      | `Float f when f >= 0. -> Ok (Float.to_int (Float.round f))
      | _ -> invalid
  with Type_error _ -> invalid

type sourcing = { may_put : bool; may_get : bool; prior_lat_us : int; prior_bw : int (* bytes per second *) }

(* without hints: a local disk, and a remote object store *)
let default_sourcing = function
  | Distribution.FS _ -> { may_put = true; may_get = true; prior_lat_us = 100; prior_bw = 1_000_000_000 }
  | Distribution.S3 _ -> { may_put = true; may_get = true; prior_lat_us = 50_000; prior_bw = 50_000_000 }
  | Distribution.DAV _ -> { may_put = true; may_get = true; prior_lat_us = 80_000; prior_bw = 20_000_000 }
  | Distribution.SFTP _ -> { may_put = true; may_get = true; prior_lat_us = 100_000; prior_bw = 20_000_000 }
  (* a process per transfer *)
  | Distribution.RCLONE _ -> { may_put = true; may_get = true; prior_lat_us = 500_000; prior_bw = 10_000_000 }
  | Distribution.IMAP _ -> { may_put = true; may_get = true; prior_lat_us = 1_000_000; prior_bw = 1_000_000 }

let sourcing_of_json name j (d : sourcing) =
  let open Yojson.Basic.Util in
  let error msg = Error (Printf.sprintf "sink '%s': %s" name msg) in
  let roles = match member "roles" j with
    | `Null -> Ok (d.may_put, d.may_get)
    | `List (_ :: _ as l) when List.for_all (fun r -> r = `String "put" || r = `String "get") l ->
      Ok (List.mem (`String "put") l, List.mem (`String "get") l)
    | _ -> error {|roles must be a list of "put" and "get"|} in
  let hint hints key ~positive ~scale dflt =
    let valid f = if f > 0. || (f = 0. && not positive) then Ok (Float.to_int (Float.round (f *. scale)))
      else error (Printf.sprintf "hints.%s must be a %s number" key (if positive then "positive" else "non-negative")) in
    match member key hints with
    | `Null -> Ok dflt
    | `Int i -> valid (float_of_int i)
    | `Float f -> valid f
    | _ -> valid (-1.) in
  match roles, (match member "hints" j with `Null -> Ok (`Assoc []) | `Assoc _ as h -> Ok h | _ -> error "hints must be an object") with
  | Error e, _ | _, Error e -> Error e
  | Ok (may_put, may_get), Ok h ->
    match hint h "latency_ms" ~positive:false ~scale:1e3 d.prior_lat_us,
          hint h "bandwidth_mbps" ~positive:true ~scale:1e6 d.prior_bw with
    | Ok prior_lat_us, Ok prior_bw -> Ok { may_put; may_get; prior_lat_us; prior_bw }
    | Error e, _ | _, Error e -> Error e

let sourcing j sinks =
  let open Yojson.Basic.Util in
  try
    let entries = match member "sinks" j with `Null -> [] | l -> to_list l in
    List.fold_right (fun sink acc ->
        let name = Distribution.sink_name sink in
        let entry = List.find (fun e -> member "name" e = `String name) entries in
        match acc, sourcing_of_json name entry (default_sourcing sink) with
        | Error e, _ | _, Error e -> Error e
        | Ok l, Ok s -> Ok ((name, s) :: l))
      sinks (Ok [])
  with Type_error (msg, _) -> Error ("invalid sink configuration: " ^ msg)

let responders j =
  let open Yojson.Basic.Util in
  try
    let entries = match member "sinks" j with `Null -> [] | l -> to_list l in
    List.fold_right (fun e acc ->
        match acc, member "respond" e with
        | Error _, _ | _, `Null -> acc
        | Ok l, v ->
          let name = member "name" e |> to_string in
          match v with
          | `List (`String p :: _ as args) when p <> "" -> Ok ((name, List.map to_string args) :: l)
          | _ -> Error (Printf.sprintf "sink '%s': respond must be a command: a list of strings" name))
      entries (Ok [])
  with Type_error (msg, _) -> Error ("invalid respond in the sink configuration: " ^ msg)
