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

let set_retry s = function
  | Some (Distribution.FS x) ->
    Option.map (fun r -> Distribution.FS { x with retry = r }) (with_retry x.name s x.retry)
  | Some (Distribution.S3 x) ->
    Option.map (fun r -> Distribution.S3 { x with retry = r }) (with_retry x.name s x.retry)
  | None -> None

let from_json_sink ~insecure c s =
  let ty = Yojson.Basic.Util.member "type" s |> Yojson.Basic.Util.to_string_option
  and nm = Yojson.Basic.Util.member "name" s |> Yojson.Basic.Util.to_string_option
  and cs = Yojson.Basic.Util.member "credentials" s
  and ac = Yojson.Basic.Util.member "access" s in
  (* let () = Printf.printf "   sink: %s\n" (match nm with | None -> "??" | Some nm' -> nm') in *)
  set_retry s @@ match ty with
  | Some "FS" -> from_json_fs_sink c nm cs ac
  | Some "S3" -> Option.map (fun s -> Distribution.S3 s) (from_json_s3_sink ~insecure c nm cs ac)
  | _ -> None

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
                  Sinkcheck.has_inline_secret cs "access-key" || Sinkcheck.has_inline_secret cs "secret-key") ss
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

type cost = { storage_gb_month : float; egress_gb : float; get_per_1000 : float }

(* a price that is not given counts as 0 *)
let cost_of_json name c =
  let field k = match Yojson.Basic.Util.member k c with
    | `Null -> Ok 0.
    | `Int i when i >= 0 -> Ok (float_of_int i)
    | `Float f when f >= 0. -> Ok f
    | _ -> Error (Printf.sprintf "sink '%s': cost.%s must be a non-negative number" name k) in
  match field "storage-gb-month", field "egress-gb", field "get-per-1000" with
  | Ok storage_gb_month, Ok egress_gb, Ok get_per_1000 -> Ok { storage_gb_month; egress_gb; get_per_1000 }
  | Error e, _, _ | _, Error e, _ | _, _, Error e -> Error e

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
