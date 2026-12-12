
open Elykseer__Lxr

type kind = File | Dir | Symlink

type entry = {
  name : string;
  kind : kind;
  mode : int;
  uid : int;
  gid : int;
  mtime_us : int;
  size : int;
  fchecksum : string;
  fhash : string;
  target : string;
}

let norm path =
  match Pathutils.restore_relpath path with
  | Ok p -> Some p
  | Error _ ->
    (* "." and "/" are the top directory *)
    if List.for_all (fun c -> c = "" || c = ".") (String.split_on_char '/' path) then Some "" else None

let split p =
  match String.rindex_opt p '/' with
  | None -> ("", p)
  | Some i -> (String.sub p 0 i, String.sub p (i + 1) (String.length p - i - 1))

(* what is known about one name in a directory: its new entry, or only that
   there is still something of this kind *)
type seen = Seen of entry | Keep of kind

type dir = {
  absolute : bool;                    (* to find the directory again *)
  mutable walked : bool;
  names : (string, seen) Hashtbl.t;
}

type scan = (string, dir) Hashtbl.t

let new_scan () : scan = Hashtbl.create 16

let dir_of (scan : scan) ~absolute path =
  match Hashtbl.find_opt scan path with
  | Some d -> d
  | None ->
    let d = { absolute; walked = false; names = Hashtbl.create 16 } in
    Hashtbl.add scan path d; d

let entry_of kind (st : Unix.stats) =
  { name = ""; kind; mode = st.st_perm; uid = st.st_uid; gid = st.st_gid
  ; mtime_us = Float.to_int (Float.round (st.st_mtime *. 1e6))
  ; size = 0; fchecksum = ""; fhash = ""; target = "" }

let see scan path what =
  match norm path with
  | None | Some "" -> ()
  | Some p ->
    let parent, name = split p in
    let d = dir_of scan ~absolute:(not (Filename.is_relative path)) parent in
    Hashtbl.replace d.names name
      (match what with Seen e -> Seen { e with name } | k -> k)

let saw_file scan path ~size ~fchecksum ~fhash =
  match Unix.stat path with
  | st -> see scan path (Seen { (entry_of File st) with size; fchecksum; fhash })
  | exception Unix.Unix_error _ -> see scan path (Keep File)

let saw_failure scan path = see scan path (Keep File)

let saw_dir scan path ~recursive =
  match norm path with
  | None -> Error (Printf.sprintf "directory name '%s' contains '..': it is not listed" path)
  | Some p ->
    try
      let names = Sys.readdir path in
      let d = dir_of scan ~absolute:(not (Filename.is_relative path)) p in
      d.walked <- true;
      Array.iter (fun name ->
          let child = Filename.concat path name in
          match Unix.lstat child with
          | exception Unix.Unix_error _ -> ()
          | st ->
            match st.st_kind with
            | S_LNK -> see scan child (Seen { (entry_of Symlink st) with target = Unix.readlink child })
            | S_DIR -> see scan child (if recursive then Seen (entry_of Dir st) else Keep Dir)
            (* the backup of the file has recorded it, unless it appeared since *)
            | S_REG -> if not (Hashtbl.mem d.names name) then see scan child (Keep File)
            | _ -> ()
        ) names;
      Ok ()
    with Sys_error msg -> Error msg
       | Unix.Unix_error (e, _, _) -> Error (path ^ ": " ^ Unix.error_message e)

let repo_path path =
  let h = Metacrypt.name "dirs" (Elykseer_crypto.Sha3_256.string path) in
  [!Relfiles.my_id; "dirs"; String.sub h 4 2; h]

let kind_to_string = function File -> "file" | Dir -> "dir" | Symlink -> "symlink"
let kind_of_string = function
  | "file" -> File | "dir" -> Dir | "symlink" -> Symlink
  | s -> failwith ("unknown kind " ^ s)

let entry2json e : Irmin.Contents.json =
  let s v = `String v and i v = `String (string_of_int v) in
  `O [ "name", Relutils.of_bytes e.name; "kind", s (kind_to_string e.kind); "mode", i e.mode
     ; "uid", i e.uid; "gid", i e.gid; "mtime_us", i e.mtime_us; "size", i e.size
     ; "fchecksum", s e.fchecksum; "fhash", s e.fhash; "target", Relutils.of_bytes e.target ]

let json2entry = function
  | `O o ->
    let s n = Relutils.get_str n o and i n = Relutils.get_int n o in
    { name = Relutils.get_bytes "name" o; kind = kind_of_string (s "kind"); mode = i "mode"; uid = i "uid"
    ; gid = i "gid"; mtime_us = i "mtime_us"; size = i "size"
    ; fchecksum = s "fchecksum"; fhash = s "fhash"; target = Relutils.get_bytes "target" o }
  | _ -> failwith "entry: unexpected type"

let listing2json path entries : Irmin.Contents.json =
  `O [ "version", `O [ "major", `String Version.major
                     ; "minor", `String Version.minor
                     ; "build", `String Version.build ]
     ; "path", Relutils.of_bytes path
     ; "entries", `A (List.map entry2json entries) ]

let find path db =
  let repo_path = repo_path path in
  Lwt.map (function
      | Some (`O _ as v) ->
        let o = match Metacrypt.unseal repo_path v with `O o -> o | _ -> [] in
        (* as for the other relations, a damaged value reads as not found *)
        (try
           match Relutils.get_int "major" (Relutils.get_obj "version" o) with
           | 0 | 1 -> Some (List.map json2entry (Relutils.get_arr "entries" o))
           | _ -> None
         with Failure _ | Not_found -> None)
      | _ -> None)
    (Relfiles.value repo_path db)

let lookup db =
  let listings = Hashtbl.create 16 in
  fun path ->
    match norm path with
    | None | Some "" -> Lwt.return None
    | Some p ->
      let parent, name = split p in
      let%lwt names = match Hashtbl.find_opt listings parent with
        | Some names -> Lwt.return names
        | None ->
          let%lwt entries = find parent db in
          let names = Hashtbl.create 16 in
          List.iter (fun e -> Hashtbl.replace names e.name e) (Option.value entries ~default:[]);
          Hashtbl.replace listings parent names;
          Lwt.return names in
      Lwt.return (Hashtbl.find_opt names name)

(* the directories above those that were seen must list them *)
let add_parents (scan : scan) =
  let rec up path absolute =
    if path <> "" then begin
      let parent, name = split path in
      let d = dir_of scan ~absolute parent in
      (match Hashtbl.find_opt d.names name with
       | Some (Seen { kind = Dir; _ }) -> ()
       | _ ->
         match Unix.stat (if absolute then "/" ^ path else path) with
         | st -> Hashtbl.replace d.names name (Seen { (entry_of Dir st) with name })
         | exception Unix.Unix_error _ -> ());
      up parent absolute
    end in
  List.iter (fun (path, d) -> up path d.absolute) (List.of_seq (Hashtbl.to_seq scan))

(* removals of the listings of a directory and of those below it *)
let rec removals path db =
  match%lwt find path db with
  | None -> Lwt.return []
  | Some entries ->
    let%lwt below = Lwt_list.map_s (fun e ->
        if e.kind = Dir then removals (if path = "" then e.name else path ^ "/" ^ e.name) db
        else Lwt.return []) entries in
    Lwt.return ((repo_path path, None) :: List.concat below)

let changes (scan : scan) db =
  add_parents scan;
  let%lwt per_dir = Lwt_list.map_s (fun (path, d) ->
      let%lwt old = find path db in
      let previous = Hashtbl.create 16 in
      List.iter (fun e -> Hashtbl.replace previous e.name e) (Option.value old ~default:[]);
      let now = if d.walked then Hashtbl.create 16 else Hashtbl.copy previous in
      Hashtbl.iter (fun name -> function
          | Seen e -> Hashtbl.replace now name e
          | Keep k ->
            match Hashtbl.find_opt previous name with
            | Some e when e.kind = k -> Hashtbl.replace now name e
            | _ -> ()
        ) d.names;
      let entries = Hashtbl.fold (fun _ e acc -> e :: acc) now []
                    |> List.sort (fun a b -> compare a.name b.name) in
      let%lwt gone = Lwt_list.map_s (fun e ->
          match Hashtbl.find_opt now e.name with
          | Some { kind = Dir; _ } -> Lwt.return []
          | _ when e.kind = Dir -> removals (if path = "" then e.name else path ^ "/" ^ e.name) db
          | _ -> Lwt.return []) (Option.value old ~default:[]) in
      let update = if old = Some entries then []
        else let p = repo_path path in [(p, Some (Metacrypt.seal p (listing2json path entries)))] in
      Lwt.return (List.concat gone, update)
    ) (List.of_seq (Hashtbl.to_seq scan)) in
  (* removals first: a listing that is written again wins *)
  Lwt.return (List.concat_map fst per_dir @ List.concat_map snd per_dir)
