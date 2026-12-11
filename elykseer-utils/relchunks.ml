open Elykseer__Lxr

open Lwt.Syntax

module Git_store = Irmin_git_unix.FS.KV(Irmin.Contents.Json_value)
module Git_info = Irmin_unix.Info(Git_store.Info)

type t = Git_store.t

type aid = string

type copy = { sink : string; stored : string }

type challenge = { number : int; expected : string }

type chunk = {
  cid : int;
  key : string;
  sha3 : string;
  segments : string list;
  copies : copy list;
  last_challenge : int;
  challenges : challenge list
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
      { cid = i + 1; key; sha3; segments; copies; last_challenge = 0; challenges = [] })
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

let add_challenges ~aid ~chunkpath ~now chunks =
  List.map (fun c ->
      let numbers = Distribution.new_challenges (Conversion.i2n c.last_challenge) (Conversion.i2n now)
          (Conversion.i2n (List.length c.challenges)) in
      let made = Distribution.make_challenges aid c.key c.sha3 (Filename.concat chunkpath c.key)
          (List.map (fun i -> string_of_int (Conversion.n2i i)) numbers)
                 |> List.map (fun (i, expected) -> { number = int_of_string i; expected }) in
      { c with challenges = c.challenges @ made;
               last_challenge = List.fold_left (fun m x -> max m x.number) c.last_challenge made })
    chunks

let take_challenge key chunks =
  match List.find_opt (fun c -> c.key = key) chunks with
  | Some ({ challenges = first :: rest; _ } as c) ->
    Some (first, List.map (fun d -> if d == c then { c with challenges = rest } else d) chunks)
  | _ -> None

let drop_challenges chunks = List.map (fun c -> { c with challenges = [] }) chunks

let sinks_of key chunks =
  List.concat_map (fun c -> if c.key = key then List.map (fun d -> d.sink) c.copies else []) chunks

let new_map (config : Configuration.configuration) =
  my_id := Printf.sprintf "%s" config.my_id;
  my_log := Printf.sprintf "%s (%s)" config.my_id Version.version;
  let git_config = Irmin_git.config ~bare:true config.path_db in
  let* repo = Git_store.Repo.v git_config in
  Git_store.main repo

let repo_path aid =
  let h = Metacrypt.name "relchunks" aid in
  [!my_id;"relchunks";String.sub h 4 2;h]

let version_obj : Git_store.contents =
  `O [ "major", `String Version.major
     ; "minor", `String Version.minor
     ; "build", `String Version.build ]

let copy2json c : Git_store.contents =
  `O [ "sink", `String c.sink; "stored", `String c.stored ]

let challenge2json c : Git_store.contents =
  `O [ "i", `String (string_of_int c.number); "expected", `String c.expected ]

let chunk2json c : Git_store.contents =
  (* only chunks that ever had a challenge carry them *)
  let challenges = if c.last_challenge = 0 then [] else
      [ "challenge", `String (string_of_int c.last_challenge)
      ; "challenges", `A (List.map challenge2json c.challenges) ] in
  `O ([ "cid", `String (string_of_int c.cid)
     ; "key", `String c.key
     ; "sha3", `String c.sha3
     ; "segments", `A (List.map (fun s -> `String s) c.segments)
     ; "copies", `A (List.map copy2json c.copies) ] @ challenges)

(* the assembly id is in the value: with hidden names, the path does not tell it *)
let record2json aid chunks : Git_store.contents =
  `O [ "version", version_obj
     ; "aid", `String aid
     ; "chunks", `A (List.map chunk2json chunks) ]

let msg_info msg = Git_info.v ~author:!my_log "%s" msg

let add aid chunks db =
  let msg = "update" in
  let path = repo_path aid in
  try%lwt
    let%lwt () = Git_store.set_exn ~info:(msg_info msg) db path (Metacrypt.seal path (record2json aid chunks)) in
    Lwt.return (Ok db)
  with e -> Lwt.return (Error (Printf.sprintf "cannot store the record of assembly %s: %s" (Assembly.short_aid aid) (Printexc.to_string e)))

let assoc = function
  | `O l -> l
  | _ -> failwith "not an object"

let json2copy j =
  let o = assoc j in
  { sink = Relutils.get_str "sink" o; stored = Relutils.get_str "stored" o }

let json2challenge j =
  let o = assoc j in
  { number = Relutils.get_int "i" o; expected = Relutils.get_str "expected" o }

let json2chunk j =
  let o = assoc j in
  { cid = Relutils.get_int "cid" o
  ; key = Relutils.get_str "key" o
  ; sha3 = Relutils.get_str "sha3" o
  ; segments = List.map (function `String s -> s | _ -> failwith "segments") (Relutils.get_arr "segments" o)
  ; copies = List.map json2copy (Relutils.get_arr "copies" o)
  ; last_challenge = if List.mem_assoc "challenge" o then Relutils.get_int "challenge" o else 0
  ; challenges = if List.mem_assoc "challenges" o then List.map json2challenge (Relutils.get_arr "challenges" o) else [] }

let json2record j =
  let o = assoc j in
  match Relutils.get_int "major" (Relutils.get_obj "version" o) with
  | 0 | 1 -> List.map json2chunk (Relutils.get_arr "chunks" o)
  | v -> failwith (Printf.sprintf "unknown major version %d" v)

(* a damaged entry is an error, not "nothing recorded": a new record must not replace it *)
let find aid db =
  let path = repo_path aid in
  match%lwt Git_store.find db path with
  | None -> Lwt.return (Ok None)
  | Some j ->
    Lwt.return (try Ok (Some (json2record (Metacrypt.unseal path j)))
                with Failure _ | Not_found ->
                       Error (Printf.sprintf "the record of assembly %s is damaged" (Assembly.short_aid aid))
                   | Metacrypt.Unreadable why ->
                     Error (Printf.sprintf "the record of assembly %s cannot be read: %s" (Assembly.short_aid aid) why))

let aids db =
  let names path = Lwt.map (List.map fst) (Git_store.list db path) in
  let* d1s = names [!my_id;"relchunks"] in
  let* ls = Lwt_list.map_s (fun d1 ->
      let* ns = names [!my_id;"relchunks";d1] in
      if not (Metacrypt.installed ()) then Lwt.return ns
      else
        Lwt_list.map_s (fun n ->
            let path = [!my_id;"relchunks";d1;n] in
            let* v = Git_store.find db path in
            match v with
            | Some j ->
              (match Metacrypt.unseal path j with
               | `O o -> (match List.assoc_opt "aid" o with
                   | Some (`String aid) -> Lwt.return aid
                   | _ -> raise (Metacrypt.Unreadable "the entry is damaged"))
               | _ -> raise (Metacrypt.Unreadable "the entry is damaged"))
            | None -> raise (Metacrypt.Unreadable "the entry is damaged")) ns) d1s in
  Lwt.return (List.sort compare (List.concat ls))

let close_map db = Git_store.Repo.close (Git_store.repo db)
