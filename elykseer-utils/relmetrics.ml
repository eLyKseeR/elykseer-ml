open Elykseer__Lxr

open Lwt.Syntax

module Git_store = Irmin_git_unix.FS.KV(Irmin.Contents.Json_value)
module Git_info = Irmin_unix.Info(Git_store.Info)

type t = Git_store.t

type aid = string

type check = {
  key : string;
  sink : string;
  result : string;
  mode : string;
  checked : string;
  sampled : string;
  full_checked : string;
  verified_full : string
}

let my_id = ref "unset"
let my_log = ref "unset (0.0.1)"

let new_map (config : Configuration.configuration) =
  my_id := Printf.sprintf "%s" config.my_id;
  my_log := Printf.sprintf "%s (%s)" config.my_id Version.version;
  let git_config = Irmin_git.config ~bare:true config.path_db in
  let* repo = Git_store.Repo.v git_config in
  Git_store.main repo

let repo_path aid =
  let h = Metacrypt.name "audit" aid in
  [!my_id;"relmetrics";"audit";String.sub h 4 2;h]

let version_obj : Git_store.contents =
  `O [ "major", `String Version.major
     ; "minor", `String Version.minor
     ; "build", `String Version.build ]

let check2json c : Git_store.contents =
  `O [ "key", `String c.key
     ; "sink", `String c.sink
     ; "result", `String c.result
     ; "mode", `String c.mode
     ; "checked", `String c.checked
     ; "sampled", `String c.sampled
     ; "full_checked", `String c.full_checked
     ; "verified_full", `String c.verified_full ]

let record2json checks : Git_store.contents =
  `O [ "version", version_obj
     ; "copies", `A (List.map check2json checks) ]

let msg_info msg = Git_info.v ~author:!my_log "%s" msg

let add_all records db =
  let msg = "update" in
  try%lwt
    let%lwt () = Git_store.with_tree_exn ~info:(msg_info msg) db [] (fun t ->
      let t0 = Option.value t ~default:(Git_store.Tree.empty ()) in
      let%lwt t' = Lwt_list.fold_left_s (fun t (aid, checks) ->
                     let path = repo_path aid in
                     Git_store.Tree.add t path (Metacrypt.seal path (record2json checks))) t0 records in
      Lwt.return (Some t')) in
    Lwt.return (Ok db)
  with e -> Lwt.return (Error (Printf.sprintf "cannot store the results of the audit: %s" (Printexc.to_string e)))

let json2check = function
  | `O o ->
    let str k = Relutils.get_str k o in
    { key = str "key"; sink = str "sink"; result = str "result"; mode = str "mode"
    ; checked = str "checked"; sampled = str "sampled"
    ; full_checked = str "full_checked"; verified_full = str "verified_full" }
  | _ -> failwith "not an object"

let json2record = function
  | `O o ->
    begin match Relutils.get_int "major" (Relutils.get_obj "version" o) with
      | 0 | 1 -> List.map json2check (Relutils.get_arr "copies" o)
      | v -> failwith (Printf.sprintf "unknown major version %d" v)
    end
  | _ -> failwith "not an object"

let find aid db =
  let path = repo_path aid in
  match%lwt Git_store.find db path with
  | None -> Lwt.return (Ok [])
  | Some j ->
    Lwt.return (try Ok (json2record (Metacrypt.unseal path j))
                with Failure _ | Not_found ->
                       Error (Printf.sprintf "the audit results of assembly %s are damaged" (Assembly.short_aid aid))
                   | Metacrypt.Unreadable why ->
                     Error (Printf.sprintf "the audit results of assembly %s cannot be read: %s" (Assembly.short_aid aid) why))

type measured = { stats : Distribution.stats; updated_s : int }

type transfer = { get : measured option; put : measured option }

let no_transfer = { get = None; put = None }

(* a '/' would start another level of the tree *)
let step s = String.map (function '/' -> '_' | c -> c) s

let transfer_path ~host sink =
  [!my_id;"relmetrics";"transfer"; Metacrypt.name "host" (step host); Metacrypt.name "sink" (step sink)]

let measured2json (m : measured) : Git_store.contents =
  let s = m.stats in
  let n v = `String (string_of_int (Conversion.n2i v)) in
  `O [ "lat_us", n s.st_lat_us
     ; "bw_bytes_s", n s.st_bw
     ; "samples", n s.st_samples
     ; "ok", n s.st_ok
     ; "failed", n s.st_failed
     ; "consecutive_failures", n s.st_consec
     ; "recent_us", `A (List.map n s.st_recent)
     ; "updated_s", `String (string_of_int m.updated_s) ]

let json2measured = function
  | `O o ->
    let n k = Conversion.i2n (max 0 (Relutils.get_int k o)) in
    (* entries written before hedging have none *)
    let recent = if not (List.mem_assoc "recent_us" o) then [] else
        List.map (function
            | `String v -> Conversion.i2n (max 0 (int_of_string v))
            | _ -> failwith "not a number")
          (Relutils.get_arr "recent_us" o) in
    { stats = { Distribution.st_lat_us = n "lat_us"; st_bw = n "bw_bytes_s"; st_samples = n "samples";
                st_ok = n "ok"; st_failed = n "failed"; st_consec = n "consecutive_failures"; st_recent = recent }
    ; updated_s = Relutils.get_int "updated_s" o }
  | _ -> failwith "not an object"

let transfer2json t : Git_store.contents =
  let field name = function None -> [] | Some m -> [ name, measured2json m ] in
  `O ([ "version", version_obj ] @ field "get" t.get @ field "put" t.put)

let json2transfer = function
  | `O o ->
    begin match Relutils.get_int "major" (Relutils.get_obj "version" o) with
      | 0 | 1 ->
        let field name = Option.map json2measured (List.assoc_opt name o) in
        { get = field "get"; put = field "put" }
      | v -> failwith (Printf.sprintf "unknown major version %d" v)
    end
  | _ -> failwith "not an object"

let add_transfers ~host entries db =
  let msg = "update" in
  try%lwt
    let%lwt () = Git_store.with_tree_exn ~info:(msg_info msg) db [] (fun t ->
      let t0 = Option.value t ~default:(Git_store.Tree.empty ()) in
      let%lwt t' = Lwt_list.fold_left_s (fun t (sink, e) ->
                     let path = transfer_path ~host sink in
                     Git_store.Tree.add t path (Metacrypt.seal path (transfer2json e))) t0 entries in
      Lwt.return (Some t')) in
    Lwt.return (Ok db)
  with e -> Lwt.return (Error (Printf.sprintf "cannot store the transfer measurements: %s" (Printexc.to_string e)))

let find_transfer ~host sink db =
  let path = transfer_path ~host sink in
  match%lwt Git_store.find db path with
  | None -> Lwt.return (Ok no_transfer)
  | Some j ->
    Lwt.return (try Ok (json2transfer (Metacrypt.unseal path j))
                with Failure _ | Not_found ->
                       Error (Printf.sprintf "the transfer measurements of sink '%s' are damaged" sink)
                   | Metacrypt.Unreadable why ->
                     Error (Printf.sprintf "the transfer measurements of sink '%s' cannot be read: %s" sink why))

let close_map db = Git_store.Repo.close (Git_store.repo db)
