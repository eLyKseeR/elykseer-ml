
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

(* "." and "/" are the top directory; the rules are in theories/Paths.v *)
let norm = Paths.norm_dir

let split = Paths.split_dir

(* what is known about one name in a directory: its new entry, or only that
   there is still something of this kind *)
type seen = (entry, kind) ListingRules.seen
let seen_entry e : seen = ListingRules.Seen e
let kept k : seen = ListingRules.Keep k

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
      (match what with ListingRules.Seen e -> ListingRules.Seen { e with name } | k -> k)

let saw_file scan path ~size ~fchecksum ~fhash =
  match Unix.stat path with
  | st -> see scan path (seen_entry { (entry_of File st) with size; fchecksum; fhash })
  | exception Unix.Unix_error _ -> see scan path (kept File)

let saw_failure scan path = see scan path (kept File)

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
            | S_LNK -> see scan child (seen_entry { (entry_of Symlink st) with target = Unix.readlink child })
            | S_DIR -> see scan child (if recursive then seen_entry (entry_of Dir st) else kept Dir)
            (* the backup of the file has recorded it, unless it appeared since *)
            | S_REG -> if not (Hashtbl.mem d.names name) then see scan child (kept File)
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

(* Ok None: there is no listing. Error: there is a value that cannot be read *)
let read path db =
  let repo_path = repo_path path in
  let damaged why = Error (Printf.sprintf "listing of directory '%s' is unreadable: %s" path why) in
  Lwt.map (function
      | None -> Ok None
      | Some v ->
        try
          match Metacrypt.unseal repo_path v with
          | `O o ->
            (match Relutils.get_int "major" (Relutils.get_obj "version" o) with
             | 0 | 1 -> Ok (Some (List.map json2entry (Relutils.get_arr "entries" o)))
             | n -> damaged (Printf.sprintf "version %d is not known" n))
          | _ -> damaged "not an object"
        with Metacrypt.Unreadable why | Failure why -> damaged why
           | Not_found -> damaged "a field is missing")
    (Relfiles.value repo_path db)

(* raises Metacrypt.Unreadable when there is a value that cannot be read: it is not "not found" *)
let find path db =
  Lwt.map (function Ok l -> l | Error msg -> raise (Metacrypt.Unreadable msg)) (read path db)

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
       | Some (ListingRules.Seen { kind = Dir; _ }) -> ()
       | _ ->
         match Unix.stat (if absolute then "/" ^ path else path) with
         | st -> Hashtbl.replace d.names name (seen_entry { (entry_of Dir st) with name })
         | exception Unix.Unix_error _ -> ());
      up parent absolute
    end in
  List.iter (fun (path, d) -> up path d.absolute) (List.of_seq (Hashtbl.to_seq scan))

(* what the run could not do, as the messages of the unreadable listings, unless [repair] *)
exception Refused of string list

(* the state of a listing: the message of a damaged one is kept for the report *)
let state path db =
  Lwt.map (function
      | Ok None -> ListingRules.Absent, ""
      | Ok (Some l) -> ListingRules.Listed l, ""
      | Error msg -> ListingRules.Damaged, msg) (read path db)

(* removals of the listings of a directory and of those below it. The entries of a damaged
   listing cannot be read: only that one goes, with [repair] *)
let rec removals ~repair ~repaired path db =
  match%lwt state path db with
  | ListingRules.Absent, _ -> Lwt.return []
  | ListingRules.Damaged, msg ->
    if repair then (repaired msg; Lwt.return [(repo_path path, None)]) else raise (Refused [msg])
  | ListingRules.Listed entries, _ ->
    let%lwt below = Lwt_list.map_s (fun e ->
        if e.kind = Dir then removals ~repair ~repaired (if path = "" then e.name else path ^ "/" ^ e.name) db
        else Lwt.return []) entries in
    Lwt.return ((repo_path path, None) :: List.concat below)

let decide = ListingRules.decide (fun e -> e.kind) (=)

(* [repair]: an unreadable listing is replaced (and removed, below a directory that is gone), each
   one reported to [repaired]. Without it the run is refused, with the messages of all of them *)
let changes ?(repair = false) ?(repaired = ignore) (scan : scan) db =
  add_parents scan;
  let is_dir e = e.kind = Dir in
  let child path name = if path = "" then name else path ^ "/" ^ name in
  let refused = ref [] in
  let guard f = try%lwt f () with Refused l -> refused := l @ !refused; Lwt.return [] in
  let%lwt per_dir = Lwt_list.map_s (fun (path, d) ->
      let%lwt st, msg = state path db in
      let old = match st with ListingRules.Listed l -> l | _ -> [] in
      let previous = Hashtbl.create 16 in
      List.iter (fun e -> Hashtbl.replace previous e.name e) old;
      let now = Hashtbl.create 16 in
      let add name = match decide d.walked (Hashtbl.find_opt previous name) (Hashtbl.find_opt d.names name) with
        | Some e -> Hashtbl.replace now name e
        | None -> () in
      Hashtbl.iter (fun name _ -> add name) previous;
      Hashtbl.iter (fun name _ -> add name) d.names;
      let entries = Hashtbl.fold (fun _ e acc -> e :: acc) now []
                    |> List.sort (fun a b -> compare a.name b.name) in
      let%lwt gone = Lwt_list.map_s (fun e ->
          if ListingRules.dir_gone is_dir e (Hashtbl.find_opt now e.name)
          then guard (fun () -> removals ~repair ~repaired (child path e.name) db)
          else Lwt.return []) old in
      let p = repo_path path in
      let update = match ListingRules.plan repair (fun l -> l = entries) st with
        | ListingRules.NoWrite -> []
        | ListingRules.Write ->
          if st = ListingRules.Damaged then repaired msg;
          [(p, Some (Metacrypt.seal p (listing2json path entries)))]
        | ListingRules.Refuse -> refused := msg :: !refused; [] in
      Lwt.return (List.concat gone, update)
    ) (List.of_seq (Hashtbl.to_seq scan)) in
  if !refused <> [] then
    Lwt.return (Error (String.concat "\n" (List.rev !refused)
                       ^ "\nnothing is written; to replace the unreadable listings run with --repair"))
  else
    (* removals first: a listing that is written again wins *)
    Lwt.return (Ok (List.concat_map fst per_dir @ List.concat_map snd per_dir))
