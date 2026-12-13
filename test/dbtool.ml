(* Reads and changes the encrypted meta data, for the tests of the tools:
     dbtool list -d db -i id [-r snapshot] <directory>   the listing of a directory
     dbtool dropkey -d db -i id <aid>                    removes the key of an assembly
     dbtool setapos -d db -i id <fhash> <apos>           every block of the file points to <apos>
     dbtool transfer -d metrics -k db -i id <host> <sink>  the GET latency measured (-k: the database of the keyring)
   The signer of the keyring is LXR_SIGNER. *)

open Elykseer__Lxr
open Elykseer_utils

module Store = Irmin_git_unix.FS.KV(Irmin.Contents.Json_value)
module Info = Irmin_unix.Info(Store.Info)

let db = ref "" and keydb = ref "" and id = ref "" and rev = ref "" and words = ref []

let spec = [ "-d", Arg.Set_string db, "database"; "-i", Arg.Set_string id, "identity"
           ; "-r", Arg.Set_string rev, "snapshot"; "-k", Arg.Set_string keydb, "database of the keyring" ]

let die msg = prerr_endline ("dbtool: " ^ msg); exit 1

let config : Configuration.configuration =
  { config_nchunks = Nchunks.from_int 16; path_chunks = ""; path_db = !db; my_id = !id; trace = Tracer.nullTracer }

let list dir =
  let c = { config with path_db = !db; my_id = !id } in
  let%lwt relf = Relfiles.new_map c in
  let%lwt view = if !rev = "" then Lwt.return relf else
      match%lwt Relfiles.at_snapshot relf !rev with Ok v -> Lwt.return v | Error m -> die m in
  let%lwt entries = Reldirs.find dir view in
  match entries with
  | None -> Lwt.return ()
  | Some es ->
    let%lwt () = Lwt_io.printlf "listing %s" dir in
    Lwt_list.iter_s (fun (e : Reldirs.entry) ->
        Lwt_io.printlf "name=%s kind=%s mode=%d size=%d target=%s" e.name
          (match e.kind with File -> "file" | Dir -> "dir" | Symlink -> "symlink") e.mode e.size e.target) es

let dropkey aid =
  let%lwt repo = Store.Repo.v (Irmin_git.config ~bare:true !db) in
  let%lwt t = Store.main repo in
  let h = Metacrypt.name "relkeys" aid in
  let%lwt () = Store.remove_exn ~info:(Info.v ~author:"dbtool" "%s" "drop key") t [ !id; "relkeys"; String.sub h 4 2; h ] in
  Store.Repo.close repo

let setapos fhash apos =
  let c = { config with path_db = !db; my_id = !id } in
  let%lwt relf = Relfiles.new_map c in
  match%lwt Relfiles.find fhash relf with
  | None -> die "no such file"
  | Some r ->
    let rfbs = List.map (fun (b : Assembly.blockinformation) -> { b with blockapos = Conversion.i2n (int_of_string apos) }) r.rfbs in
    (match%lwt Relfiles.add fhash { r with rfbs } relf with
     | Ok _ -> Lwt.return ()
     | Error m -> die m)

let transfer host sink =
  let c = { config with path_db = !db; my_id = !id } in
  let%lwt m = Relmetrics.new_map c in
  match%lwt Relmetrics.find_transfer ~host sink m with
  | Error e -> die e
  | Ok t ->
    (match t.get with
     | Some g -> Lwt_io.printlf "get lat_us=%d" (Conversion.n2i g.stats.st_lat_us)
     | None -> Lwt.return ())

let () =
  (match Array.to_list Sys.argv with
   | _ :: cmd :: rest ->
     Arg.parse_argv (Array.of_list ("dbtool" :: rest)) spec (fun w -> words := !words @ [ w ]) "dbtool";
     Lwt_main.run (
       let%lwt () = Keysetup.unlock ~signer:"" ~db:(if !keydb = "" then !db else !keydb) ~my_id:!id in
       match cmd, !words with
       | "list", [ dir ] -> list dir
       | "dropkey", [ aid ] -> dropkey aid
       | "setapos", [ fhash; apos ] -> setapos fhash apos
       | "transfer", [ host; sink ] -> transfer host sink
       | _ -> die "usage: dbtool list|dropkey|setapos ...")
   | _ -> die "usage: dbtool list|dropkey|setapos ...")
