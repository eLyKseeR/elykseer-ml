open Elykseer__Lxr

open Lwt.Syntax

module Git_store = Irmin_git_unix.FS.KV(Irmin.Contents.Json_value)
module Git_info = Irmin_unix.Info(Git_store.Info)

type t = Git_store.t

type aid = string

type copy = { sink : string; stored : string }

type chunk = {
  cid : int;
  key : string;
  sha3 : string;
  segments : string list;
  copies : copy list
}

let segment_size = Conversion.n2i Distribution.segment_size

let my_id = ref "unset"
let my_log = ref "unset (0.0.1)"

let utc_now () =
  let t = Unix.gmtime (Unix.time ()) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ"
    (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec

(* the hashes of a complete chunk file *)
let hash_chunk_file path =
  match In_channel.with_open_bin path In_channel.input_all with
  | exception Sys_error _ -> None
  | data when String.length data <> Conversion.n2i Distribution.chunk_size -> None
  | data ->
    let hash = Elykseer_crypto.Sha3_256.string in
    Some (hash data,
          List.init (String.length data / segment_size)
            (fun i -> hash (String.sub data (i * segment_size) segment_size)))

let describe ~chunkpath ~stored keys ~copied =
  List.mapi (fun i key ->
      let sha3, segments = match hash_chunk_file (Filename.concat chunkpath key) with
        | Some h -> h
        | None -> "", [] in
      let copies = List.filter_map (fun (sink, k) -> if k = key then Some { sink; stored } else None) copied in
      { cid = i + 1; key; sha3; segments; copies })
    keys

let merge_chunk o f =
  if o.sha3 <> "" && f.sha3 <> "" && o.sha3 <> f.sha3 then Error o.key
  else
    let sha3, segments = if o.sha3 = "" then f.sha3, f.segments else o.sha3, o.segments in
    let added = List.filter (fun c -> not (List.exists (fun d -> d.sink = c.sink) o.copies)) f.copies in
    Ok { o with sha3; segments; copies = o.copies @ added }

let merge old fresh =
  let same a b = a.key = b.key in
  let merged, conflicts =
    List.fold_left (fun (acc, conflicts) f ->
        match List.find_opt (same f) old with
        | None -> (f :: acc, conflicts)
        | Some o ->
          match merge_chunk o f with
          | Ok c -> (c :: acc, conflicts)
          | Error k -> (o :: acc, k :: conflicts))
      ([], []) fresh in
  let kept = List.filter (fun o -> not (List.exists (same o) fresh)) old in
  (List.sort (fun a b -> compare a.cid b.cid) (kept @ merged), List.rev conflicts)

let sinks_of key chunks =
  List.concat_map (fun c -> if c.key = key then List.map (fun d -> d.sink) c.copies else []) chunks

let new_map (config : Configuration.configuration) =
  my_id := Printf.sprintf "%s" config.my_id;
  my_log := Printf.sprintf "%s (%s)" config.my_id Version.version;
  let git_config = Irmin_git.config ~bare:true config.path_db in
  let* repo = Git_store.Repo.v git_config in
  Git_store.main repo

let repo_path aid =
  let d1 = String.sub aid 4 2 in
  [!my_id;"relchunks";d1;aid]

let version_obj : Git_store.contents =
  `O [ "major", `String Version.major
     ; "minor", `String Version.minor
     ; "build", `String Version.build ]

let copy2json c : Git_store.contents =
  `O [ "sink", `String c.sink; "stored", `String c.stored ]

let chunk2json c : Git_store.contents =
  `O [ "cid", `String (string_of_int c.cid)
     ; "key", `String c.key
     ; "sha3", `String c.sha3
     ; "segments", `A (List.map (fun s -> `String s) c.segments)
     ; "copies", `A (List.map copy2json c.copies) ]

let record2json chunks : Git_store.contents =
  `O [ "version", version_obj
     ; "chunks", `A (List.map chunk2json chunks) ]

let msg_info msg = Git_info.v ~author:!my_log "%s" msg

let add aid chunks db =
  let msg = Fmt.str "distribution of assembly %s" (Assembly.short_aid aid) in
  try%lwt
    let%lwt () = Git_store.set_exn ~info:(msg_info msg) db (repo_path aid) (record2json chunks) in
    Lwt.return (Ok db)
  with e -> Lwt.return (Error (Printf.sprintf "cannot store the record of assembly %s: %s" (Assembly.short_aid aid) (Printexc.to_string e)))

let assoc = function
  | `O l -> l
  | _ -> failwith "not an object"

let json2copy j =
  let o = assoc j in
  { sink = Relutils.get_str "sink" o; stored = Relutils.get_str "stored" o }

let json2chunk j =
  let o = assoc j in
  { cid = Relutils.get_int "cid" o
  ; key = Relutils.get_str "key" o
  ; sha3 = Relutils.get_str "sha3" o
  ; segments = List.map (function `String s -> s | _ -> failwith "segments") (Relutils.get_arr "segments" o)
  ; copies = List.map json2copy (Relutils.get_arr "copies" o) }

let json2record j =
  let o = assoc j in
  match Relutils.get_int "major" (Relutils.get_obj "version" o) with
  | 0 | 1 -> List.map json2chunk (Relutils.get_arr "chunks" o)
  | v -> failwith (Printf.sprintf "unknown major version %d" v)

(* a damaged entry is an error, not "nothing recorded": a new record must not replace it *)
let find aid db =
  match%lwt Git_store.find db (repo_path aid) with
  | None -> Lwt.return (Ok None)
  | Some j ->
    Lwt.return (try Ok (Some (json2record j))
                with Failure _ | Not_found ->
                  Error (Printf.sprintf "the record of assembly %s is damaged" (Assembly.short_aid aid)))

let aids db =
  let names path = Lwt.map (List.map fst) (Git_store.list db path) in
  let* d1s = names [!my_id;"relchunks"] in
  let* ls = Lwt_list.map_s (fun d1 -> names [!my_id;"relchunks";d1]) d1s in
  Lwt.return (List.sort compare (List.concat ls))

let close_map db = Git_store.Repo.close (Git_store.repo db)
