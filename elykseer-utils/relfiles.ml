
open Elykseer__Lxr

open Lwt.Syntax

module Git_store = Irmin_git_unix.FS.KV(Irmin.Contents.Json_value)
module Git_info = Irmin_unix.Info(Git_store.Info)

type t = Git_store.t

type relation = {
  rfi : Filesupport.fileinformation;
  rfbs : Assembly.blockinformation list
}

type filehash = string

let my_id = ref "unset"
let my_log = ref "unset (0.0.1)"
let my_db = ref "unset"

let new_map (config : Configuration.configuration) =
  my_id := Printf.sprintf "%s" config.my_id;
  my_log := Printf.sprintf "%s (%s)" config.my_id Version.version;
  my_db := config.path_db;
  let git_config = Irmin_git.config ~bare:true config.path_db in
  let* repo = Git_store.Repo.v git_config in
  Git_store.main repo

let repo_path fhash =
  let h = Metacrypt.name "relfiles" fhash in
  [!my_id;"relfiles";String.sub h 4 2;h]

let version_obj : Git_store.contents =
  `O[ "major", `String Version.major
    ; "minor", `String Version.minor
    ; "build", `String Version.build ]

let fi2json_v1 (fi : Filesupport.fileinformation) : Git_store.contents =
  `O [ "fname", Relutils.of_bytes fi.fname
     ; "fhash", `String fi.fhash
     ; "fsize", `String (string_of_int (Conversion.n2i fi.fsize))
     ; "fowner", `String fi.fowner
     ; "fpermissions", `String (string_of_int (Conversion.n2i fi.fpermissions))
     ; "fmodified", `String fi.fmodified
     ; "fchecksum", `String fi.fchecksum
  ]

let block2json_v1 (fb : Assembly.blockinformation) : Git_store.contents =
  `O [ "blockid", `String (string_of_int (Conversion.p2i fb.blockid))
     ; "bchecksum", `String fb.bchecksum
     ; "blocksize", `String (string_of_int (Conversion.n2i fb.blocksize))
     ; "filepos", `String (string_of_int (Conversion.n2i fb.filepos))
     ; "blockaid", `String fb.blockaid
     ; "blockapos", `String (string_of_int (Conversion.n2i fb.blockapos)) ]
let rel2json_v1 (rel : relation) : Git_store.contents =
  `O [ "version", version_obj
     ; "fileinformation", fi2json_v1 rel.rfi
     ; "blocks", `A (List.fold_left (fun acc fb -> block2json_v1 fb :: acc) [] (rel.rfbs)) ]

let msg_info msg = Git_info.v ~author:!my_log "%s" msg

(** add_all: sets fhash -> relation for all entries in one commit,
    together with other [changes] of the repository (None removes) *)
let add_all ?(changes = []) rels db =
  let msg = "update" in
  try%lwt
    let%lwt () = Git_store.with_tree_exn ~info:(msg_info msg) db [] (fun t ->
      let t0 = Option.value t ~default:(Git_store.Tree.empty ()) in
      let%lwt t' = Lwt_list.fold_left_s (fun t (fhash, rel) ->
                     let path = repo_path fhash in
                     Git_store.Tree.add t path (Metacrypt.seal path (rel2json_v1 rel))) t0 rels in
      let%lwt t'' = Lwt_list.fold_left_s (fun t (path, v) ->
                      match v with
                      | Some v -> Git_store.Tree.add t path v
                      | None -> Git_store.Tree.remove t path) t' changes in
      Lwt.return (Some t'')) in
    Lwt.return (Ok db)
  with e -> Lwt.return (Error (Printf.sprintf "cannot store meta data of %d files: %s" (List.length rels) (Printexc.to_string e)))

(** add: sets fhash -> relation *)
let add fhash relation db = add_all [(fhash, relation)] db

let json2fi_v1 fi : Filesupport.fileinformation =
    { fname = Relutils.get_bytes "fname" fi
    ; fhash = Relutils.get_str "fhash" fi
    ; fsize = Relutils.get_int "fsize" fi |> Conversion.i2n
    ; fowner = Relutils.get_str "fowner" fi
    ; fpermissions = Relutils.get_int "fpermissions" fi |> Conversion.i2n
    ; fmodified = Relutils.get_str "fmodified" fi
    ; fchecksum = Relutils.get_str "fchecksum" fi
    }

let json2block_v1 obs : Assembly.blockinformation option =
  match obs with
  | `O bs -> Some
    { blockid = Relutils.get_int "blockid" bs |> Conversion.i2p
    ; bchecksum = Relutils.get_str "bchecksum" bs
    ; blocksize = Relutils.get_int "blocksize" bs |> Conversion.i2n
    ; filepos = Relutils.get_int "filepos" bs |> Conversion.i2n
    ; blockaid = Relutils.get_str "blockaid" bs
    ; blockapos = Relutils.get_int "blockapos" bs |> Conversion.i2n
    }
  | _ -> None
let json2blocks_v1 blocks =
  match blocks with
  | [] -> []
  | bs -> List.fold_left (fun acc b -> match json2block_v1 b with Some e -> e :: acc | None -> acc) [] bs

let json2relation_versioned vmajor vminor vbuild vfi varr =
  let version = Printf.sprintf "%d.%d.%d" vmajor vminor vbuild in
  match vmajor with
  | 0
  | 1 -> let bs = json2blocks_v1 varr in
         let fi = json2fi_v1 vfi in
         Some (version, { rfi = fi; rfbs = bs })
  | _ -> None

let json2blocks_opt (el : (string * Git_store.contents) list) =
  match el with
  | [] -> None
  | rs ->
    (* a damaged entry reads as not found *)
    try
      let vobj = Relutils.get_obj "version" rs in
      let vmajor = Relutils.get_int "major" vobj in
      let vminor = Relutils.get_int "minor" vobj in
      let vbuild = Relutils.get_int "build" vobj in
      let vfi = Relutils.get_obj "fileinformation" rs in
      let varr = Relutils.get_arr "blocks" rs in
      json2relation_versioned vmajor vminor vbuild vfi varr
    with Failure _ | Not_found -> None

(** find_v: gets fhash -> (version * relation) option *)
let find_v fhash db =
  let fp = repo_path fhash in
  let%lwt res = Git_store.find db fp in
  Lwt.return @@ match res with
  | Some (`O _ as v) -> (match Metacrypt.unseal fp v with `O el -> json2blocks_opt el | _ -> None)
  | _ -> None


(** find: gets fhash -> relation option *)
let find fhash db =
  Lwt.map (Option.map snd) (find_v fhash db)

(** value: the stored value at a path *)
let value path db = Git_store.find db path

(* git ref names allow less than identifiers do *)
let ref_part id =
  let plain = function 'a'..'z' | 'A'..'Z' | '0'..'9' | '-' | '_' -> true | _ -> false in
  if id <> "" && String.for_all plain id then id else Elykseer_crypto.Sha3_256.string id

let snapshot_prefix () = "snapshot/" ^ ref_part !my_id ^ "/"

(** snapshot: names the current state "snapshot/<identifier>/<UTC time>" *)
let snapshot db =
  let now = Unix.gettimeofday () in
  let tm = Unix.gmtime now in
  let name = Printf.sprintf "%s%04d%02d%02dT%02d%02d%02d.%06dZ" (snapshot_prefix ())
      (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec
      (int_of_float (Float.rem now 1. *. 1e6)) in
  try%lwt
    match%lwt Git_store.Head.find db with
    | None -> Lwt.return (Ok ())    (* nothing was ever stored *)
    | Some head ->
      let%lwt () = Git_store.Branch.set (Git_store.repo db) name head in
      Lwt.return (Ok ())
  with e -> Lwt.return (Error (Printf.sprintf "cannot create the snapshot %s: %s" name (Printexc.to_string e)))

(* the git library lists only the refs that have a file of their own; after
   "git gc" they are in packed-refs *)
let packed_branches () =
  let file = Filename.concat !my_db ".git/packed-refs" in
  let heads = "refs/heads/" in
  let n = String.length heads in
  if not (Sys.file_exists file) then [] else
    In_channel.with_open_text file In_channel.input_lines
    |> List.filter_map (fun line ->
        match String.split_on_char ' ' line with
        | [_; r] when String.starts_with ~prefix:heads r -> Some (String.sub r n (String.length r - n))
        | _ -> None)

(** snapshots: the times of the snapshots of the identifier, oldest first *)
let snapshots db =
  let prefix = snapshot_prefix () in
  let n = String.length prefix in
  let%lwt branches = Git_store.Branch.list (Git_store.repo db) in
  Lwt.return (List.filter_map (fun b ->
                  if String.starts_with ~prefix b then Some (String.sub b n (String.length b - n)) else None)
                  (branches @ packed_branches ())
              |> List.sort_uniq compare)

(** at_snapshot: the state named by a snapshot: "latest", a time as in
    [snapshots], or the full branch name. It does not change any more *)
let at_snapshot db which =
  let prefix = snapshot_prefix () in
  let%lwt name = match which with
    | "latest" -> Lwt.map (fun l -> match List.rev l with t :: _ -> Some (prefix ^ t) | [] -> None) (snapshots db)
    | w -> Lwt.return (Some (if String.starts_with ~prefix w then w else prefix ^ w)) in
  let unknown = Error (Printf.sprintf "no snapshot '%s' of identifier '%s'" which !my_id) in
  match name with
  | None -> Lwt.return unknown
  | Some name ->
    try%lwt
      match%lwt Git_store.Branch.find (Git_store.repo db) name with
      | None -> Lwt.return unknown
      | Some commit -> Lwt.map Result.ok (Git_store.of_commit commit)
    with e -> Lwt.return (Error (Printf.sprintf "cannot read snapshot '%s': %s" which (Printexc.to_string e)))

(** hashes: all file hashes of the current identifier in the store. The names
    in the paths are hidden when the entries are encrypted: the hash is read from the entry *)
let hashes db =
  let%lwt d1s = Git_store.list db [!my_id; "relfiles"] in
  let%lwt hs = Lwt_list.map_s (fun (d1, _) ->
                 let%lwt fs = Git_store.list db [!my_id; "relfiles"; d1] in
                 if not (Metacrypt.installed ()) then Lwt.return (List.map fst fs)
                 else
                   Lwt_list.map_s (fun (name, _) ->
                       let path = [!my_id; "relfiles"; d1; name] in
                       match%lwt Git_store.find db path with
                       | Some (`O _ as v) ->
                         (match Metacrypt.unseal path v with
                          | `O el -> (match json2blocks_opt el with
                              | Some (_, rel) -> Lwt.return rel.rfi.fhash
                              | None -> raise (Metacrypt.Unreadable "the entry is damaged"))
                          | _ -> raise (Metacrypt.Unreadable "the entry is damaged"))
                       | _ -> raise (Metacrypt.Unreadable "the entry is damaged")) fs) d1s in
  Lwt.return (List.concat hs |> List.sort compare)

let close_map db = Git_store.Repo.close (Git_store.repo db)